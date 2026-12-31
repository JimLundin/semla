open Syntax
module Names = Map.Make (String)
module Name_set = Set.Make (String)

type built_in =
  | Take
  | Put
  | Remove
  | Map_len
  | Len
  | Split
  | Chars
  | Contains
  | To_int
  | To_number
  | Code
  | To_bytes
  | Round
  | Abs
  | Char
  | Byte
  | Bytes_len
  | Bytes_add
  | To_text

type owner = Maps | Texts | Numbers | All_bytes | A of int
type 'a named = { called : string; at : place; exported : bool; is : 'a }

type fill = { label : string; at : place; is_private : bool; value : value }
and value = Own of expr | Built_in of built_in | From of int * ty list

type promise = { label : string; says : ty }

type type_ = {
  id : int;
  inputs : string list;
  is_hidden : bool;
  mutable definition : ty;
  mutable fills : fill list;
  mutable unfilled : string list;
  mutable promises : promise list;
}

type effect_ = { inputs : string list; signature : signature }
type choice = { of_type : int; number : int;  (** among those of its type *) holds : ty option }

type meaning =
  | Local of expr option  (** a name inside a function, with what a line gave it *)
  | Value of expr named
  | Effect of effect_ named
  | Type of type_ named
  | Choice of choice named
  | File of int
  | Several_choices of choice named list  (** two types have a choice with this name *)
  | Assert

type file = {
  name : string;  (** as it is imported *)
  items : item list;
  is_library : bool;
  imports : int Names.t;  (** the files that it imports whole *)
  sources_of : int Names.t;  (** and these too, if only some names are imported *)
  mutable top : meaning Names.t;
}

type t = {
  sources : Source.t array;
  files : file array;  (** a place in here is that of a [Source.place] *)
  order : int list;  (** each file after those that it imports, so the last one is what was asked for *)
  types : type_ named Dynarray.t;
  raw : (int, ty * Syntax.fill list) Hashtbl.t;  (** the types as they are written, until their rows are put together *)
  mutable for_all : (owner * fill) list;  (** what every map, text and number has *)
  meanings : (int, meaning) Hashtbl.t;  (** of every expression that is a name *)
  used : (int, Name_set.t) Hashtbl.t;  (** the names from around it that a function uses *)
  errors : Diagnostic.t Dynarray.t;
}

let built_in =
  let row (owner, label, f) =
    (owner, { label; at = { file = 0; start = 0; stop = 0 }; is_private = false; value = Built_in f })
  in
  List.map row
    [
      (Maps, "take", Take);
      (Maps, "put", Put);
      (Maps, "remove", Remove);
      (Maps, "len", Map_len);
      (Texts, "len", Len);
      (Texts, "split", Split);
      (Texts, "chars", Chars);
      (Texts, "contains", Contains);
      (Texts, "to_int", To_int);
      (Texts, "to_number", To_number);
      (Texts, "code", Code);
      (Texts, "bytes", To_bytes);
      (Numbers, "round", Round);
      (Numbers, "abs", Abs);
      (Numbers, "char", Char);
      (Numbers, "byte", Byte);
      (All_bytes, "len", Bytes_len);
      (All_bytes, "add", Bytes_add);
      (All_bytes, "to_text", To_text);
    ]

let file program (place : place) = program.files.(place.file)
let main_file program = program.files.(Must.last program.order ~why:"a program has a file")
let is_start name = name = "main" || String.starts_with ~prefix:"test_" name
let meaning program (e : expr) = Hashtbl.find_opt program.meanings e.id
let same_effect (a : effect_ named) (b : effect_ named) = a.at = b.at

(** Whether some file of the program can write it without the name of its file. *)
let has_short_name program (effect_ : effect_ named) =
  let names_it file =
    match Names.find_opt effect_.called file.top with
    | Some (Effect found) -> (not file.is_library) && same_effect found effect_
    | _ -> false
  in
  Array.exists names_it program.files

let effect_name program (effect_ : effect_ named) =
  if has_short_name program effect_ then effect_.called else (file program effect_.at).name ^ "." ^ effect_.called

let sign = function Add -> "+" | Subtract -> "-" | Multiply -> "*" | Divide -> "/" | Whole -> "//" | Remainder -> "%"
let choices_of (definition : ty) = match definition.is with Choices all -> all | _ -> []

(* --- errors *)

let error ?help program place message = Dynarray.add_last program.errors (Diagnostic.make ?help place message)
let error_ program ?help place = Printf.ksprintf (error ?help program place)

let not_imported program (name : name) =
  error_ program name.at "`%s` isn't imported" name.name
    ~help:(Printf.sprintf "write `import %s` at the top of the file" name.name)

(** An effect that has this name if its first letter is a capital, as in the older forms. *)
let with_capital program file name =
  match Names.find_opt (String.capitalize_ascii name) program.files.(file).top with
  | Some (Effect effect_) -> Some effect_
  | _ -> None

(* --- loading *)

let library = Library.files

(** Reads a file and everything that it imports. *)
let load ~(read : string -> (string, string) result) path =
  let sources = Dynarray.create () and files = Hashtbl.create 16 and order = ref [] in
  let ids = ref 0 in
  let by_path = Hashtbl.create 16 in
  let errors = ref [] in
  let add ~is_library ~name ~shown text imported =
    let number = Dynarray.length sources in
    let source : Source.t = { name = shown; text } in
    Dynarray.add_last sources source;
    match Parser.read ~file:number ~ids text with
    | Error found ->
        errors := !errors @ found;
        None
    | Ok { items; _ } ->
        let sources_of = List.fold_left imported Names.empty items in
        let is_whole name _ =
          List.exists (fun (item : item) -> match item.item with Import n -> n.name = name | _ -> false) items
        in
        let imports = Names.filter is_whole sources_of in
        Hashtbl.replace files number { name; items; is_library; imports; sources_of; top = Names.empty };
        order := number :: !order;
        Some number
  in
  List.iter
    (fun (name, text) ->
      let shown = name ^ ".semla (comes with the language)" in
      Hashtbl.replace by_path name (add ~is_library:true ~name ~shown text (fun imports _ -> imports)))
    library;
  let wrong place message ~help = errors := !errors @ [ Diagnostic.make ?help place message ] in
  let rec user_file ~loading path text =
    let imported imports (item : item) =
      match item.item with
      | (Import name | Import_from (name, _)) when Names.mem name.name imports -> imports
      | Import name | Import_from (name, _) -> (
          let folder = Filename.dirname path in
          let beside = name.name ^ ".semla" in
          let beside = if folder = Filename.current_dir_name then beside else Filename.concat folder beside in
          let known = if Hashtbl.mem by_path name.name then name.name else beside in
          let found =
            match Hashtbl.find_opt by_path known with
            | Some found -> found
            | None when List.mem beside loading ->
                wrong name.at "these files import each other in a circle"
                  ~help:(Some "move what both of them need to a third file");
                None
            | None -> (
                match read beside with
                | Ok text -> user_file ~loading:(beside :: loading) beside text
                | Error reason ->
                    wrong name.at (Printf.sprintf "%s can't be read: %s" beside reason) ~help:None;
                    None)
          in
          match found with Some file -> Names.add name.name file imports | None -> imports)
      | _ -> imports
    in
    let name = Filename.remove_extension (Filename.basename path) in
    let found = add ~is_library:false ~name ~shown:path text imported in
    Hashtbl.replace by_path path found;
    found
  in
  (match read path with
  | Ok text ->
      let (_ : int option) = user_file ~loading:[ path ] path text in
      ()
  | Error reason ->
      let file = Dynarray.length sources in
      Dynarray.add_last sources { Source.name = path; text = "" };
      wrong { file; start = 0; stop = 0 } ("this file can't be read: " ^ reason) ~help:None);
  let sources = Dynarray.to_array sources in
  if !errors <> [] then (sources, Error !errors)
  else
    let files = Array.init (Array.length sources) (fun file -> Must.find files file ~why:"every source has a file") in
    ( sources,
      Ok
        {
          sources;
          files;
          order = List.rev !order;
          types = Dynarray.create ();
          raw = Hashtbl.create 16;
          for_all = built_in;
          meanings = Hashtbl.create 1024;
          used = Hashtbl.create 64;
          errors = Dynarray.create ();
        } )

(* --- the names at the top of a file *)

let find program (path : path) =
  let here = file program path.name.at in
  let named (file : file) = Names.find_opt path.name.name file.top in
  match path.from with
  | None -> named here
  | Some from -> (
      match Option.bind (Names.find_opt from.name here.imports) (fun file -> named program.files.(file)) with
      | Some (Type { exported = true; _ } | Choice { exported = true; _ } | Effect { exported = true; _ }) as found ->
          found
      | _ -> None)

let taken program (name : name) = error_ program name.at "`%s` already has a meaning in this file" name.name

let add_top program (name : name) meaning =
  let file = file program name.at in
  let add meaning = file.top <- Names.add name.name meaning file.top in
  match (Names.find_opt name.name file.top, meaning) with
  | None, _ -> add meaning
  | Some (Choice other), Choice choice when other.is.of_type <> choice.is.of_type ->
      add (Several_choices [ other; choice ])
  | Some (Several_choices others), Choice choice when List.for_all (fun o -> o.is.of_type <> choice.is.of_type) others
    ->
      add (Several_choices (others @ [ choice ]))
  | Some _, _ -> taken program name

(** The order in which the choices of a type are written means nothing, so they are kept by name. *)
let by_name (definition : ty) =
  let compare (a : Syntax.choice) (b : Syntax.choice) = String.compare a.name.name b.name.name in
  match definition.is with
  | Choices all -> { definition with is = Choices (List.stable_sort compare all) }
  | _ -> definition

let new_type program ?(is_hidden = false) ~exported ~inputs called at definition =
  let id = Dynarray.length program.types and definition = by_name definition in
  let is = { id; inputs; is_hidden; definition; fills = []; unfilled = []; promises = [] } in
  let made = { called; at; exported; is } in
  Dynarray.add_last program.types made;
  made

(** The types that only the library can write rows for. *)
let owner_of program (name : name) =
  if not (file program name.at).is_library then None
  else
    match name.name with
    | "Map" -> Some Maps
    | "String" -> Some Texts
    | "Number" -> Some Numbers
    | "Bytes" -> Some All_bytes
    | _ -> None

let add_type program ~exported (name : name) inputs holds fills =
  match owner_of program name with
  | Some owner ->
      let row ({ name; value; is_private } : Syntax.fill) =
        (owner, { label = name.name; at = name.at; is_private; value = Own value })
      in
      program.for_all <- program.for_all @ List.map row fills
  | None ->
      if List.mem name.name [ "Int"; "Number"; "String"; "Bytes" ] then
        error_ program name.at "`%s` comes with the language" name.name
          ~help:(Printf.sprintf "make a type of your own, `Title: (...%s, .loud = ..)`" name.name);
      let inputs = List.map (fun (name : name) -> name.name) inputs in
      let made = new_type program ~exported ~inputs name.name name.at holds in
      Hashtbl.replace program.raw made.is.id (by_name holds, fills);
      add_top program name (Type made)

let add_choices program (type_ : type_ named) =
  let choice number (choice : Syntax.choice) =
    let is = { of_type = type_.is.id; number; holds = choice.holds } in
    let { name; at } = choice.name in
    add_top program choice.name (Choice { called = name; at; exported = type_.exported; is })
  in
  List.iteri choice (choices_of type_.is.definition)

(** Gives a name from another file its meaning here. *)
let import_name program ~(from : name) file { name; is_effect } =
  let other = program.files.(file) and here = program.files.(name.at.file) in
  let is_new () =
    match Names.find_opt name.name here.top with
    | None -> true
    | Some found ->
        let place =
          match found with
          | Value { at; _ } | Effect { at; _ } | Type { at; _ } | Choice { at; _ } -> Some at.file
          | Local _ | File _ | Several_choices _ | Assert -> None
        in
        let first = Option.map (fun file -> program.files.(file).name) place in
        error_ program name.at "`%s` is imported twice%s" name.name
          (Option.fold first ~none:"" ~some:(fun first -> Printf.sprintf ", from `%s` and `%s`" first from.name))
          ~help:
            (Printf.sprintf "write `import %s`, and then `%s.%s%s`" from.name from.name name.name
               (if is_effect then "!" else ""));
        false
  in
  let add meaning = if is_new () then here.top <- Names.add name.name meaning here.top in
  match (Names.find_opt name.name other.top, is_effect) with
  | Some (Effect { exported = true; _ } as found), true -> add found
  | Some (Effect { exported = true; _ }), false ->
      error_ program name.at "`%s` is an effect" name.name ~help:(Printf.sprintf "write `%s!`" name.name)
  | Some ((Value { exported = true; _ } | Type { exported = true; _ } | Choice { exported = true; _ }) as found), false
    ->
      add found
  | _ -> (
      match with_capital program file name.name with
      | Some effect_ ->
          error_ program name.at "an effect starts with a capital" ~help:(Printf.sprintf "write `%s!`" effect_.called)
      | None -> error_ program name.at "`%s` exports no `%s`" from.name name.name)

(** Puts numbers in the place of the names that stand for any type. *)
let number_inputs names (t : ty) =
  match t.is with
  | Named ({ from = None; name }, []) ->
      Option.map (fun at -> { t with is = Input at }) (List.find_index (( = ) name.name) names)
  | _ -> None

let add_item program (item : item) =
  let named (name : name) is = { called = name.name; at = name.at; exported = item.exported; is } in
  let source (name : name) =
    Must.some (Names.find_opt name.name (file program name.at).sources_of) ~why:"every import is read"
  in
  match item.item with
  | Import name -> (
      match Names.find_opt name.name (file program name.at).top with
      | Some (File _) -> error_ program name.at "`%s` is imported twice" name.name
      | _ -> add_top program name (File (source name)))
  | Import_from (name, all) -> List.iter (import_name program ~from:name (source name)) all
  | Type { name; inputs; holds; fills } -> add_type program ~exported:item.exported name inputs holds fills
  | Effect { name; inputs; signature } ->
      let inputs = List.map (fun (name : name) -> name.name) inputs in
      let signature = replace_in (number_inputs inputs) signature in
      add_top program name (Effect (named name { inputs; signature }))
  | Value (name, value) -> add_top program name (Value (named name value))

(* --- putting the rows of a type together *)

(** What stands after [...] is a type with its inputs, so what it is made of has those in it. *)
let with_inputs all = replace (fun t -> match t.is with Input at -> List.nth_opt all at | _ -> None)

let is_memory program (place : place) name (named : 'a named) =
  let file = program.files.(place.file) in
  file.is_library && file.name = "memory" && named.called = name

let is_place program (type_ : type_ named) = is_memory program type_.at "Place" type_

type memory = New | Load | Save

let memory_effect program (effect_ : effect_ named) =
  let is name = is_memory program effect_.at name effect_ in
  if is "New" then Some New else if is "Load" then Some Load else if is "Save" then Some Save else None

(** A type without the places where it is written, to compare it with others. *)
type shape = Shape of string * shape list

let rec shape program (t : ty) =
  let go = shape program in
  let of_id id all = Shape ("type " ^ string_of_int id, List.map go all) in
  let label (l : label) = Shape ("." ^ l.name.name, [ go l.ty ]) in
  let sorted all = List.sort compare all in
  let key (key : expr) =
    match key.it with Number n -> Q.to_string n | Text [ Plain text ] -> "\"" ^ text | _ -> "\""
  in
  match t.is with
  | Int -> Shape ("Int", [])
  | Number -> Shape ("Number", [])
  | String -> Shape ("String", [])
  | Bytes -> Shape ("Bytes", [])
  | Input at -> Shape ("input " ^ string_of_int at, [])
  | Numbered (id, all) -> of_id id all
  | Named (path, all) -> (
      match find program path with Some (Type found) -> of_id found.is.id all | _ -> Shape ("?", []))
  | Product labels -> Shape ("(", sorted (List.map label labels))
  | Rows { labels; written; open_ } | Product_with { labels; written; open_; _ } ->
      let rows = List.map (fun (at, t) -> Shape (key at, [ go t ])) written in
      Shape ("(", sorted (List.map label labels @ rows) @ List.map go (Option.to_list open_))
  | Choices all | Choices_with { own = all; _ } ->
      let choice (c : Syntax.choice) = Shape (c.name.name, List.map go (Option.to_list c.holds)) in
      Shape ("{", List.map choice all)
  | Either all -> Shape ("{", sorted (List.map go all))
  | Function { takes; gives; fails; reaches } ->
      let reach (path : path) = Shape ("!" ^ path.name.name, []) in
      let fails = Shape ("?", List.map go (Option.to_list fails)) in
      Shape ("->", (go gives :: fails :: List.map go takes) @ List.map reach reaches)

(** Whether a type that is a part of a definition has this input in it. *)
let uses_input at (t : ty) =
  let found = ref false in
  let look (t : ty) =
    if t.is = Input at then found := true;
    None
  in
  let (_ : ty) = replace look t in
  !found

(** Whether a value can hold this. A function with an answer for every key, or with a [?] for the others, is a map. *)
let rec is_map program (signature : signature) =
  let holds (t : ty) = match t.is with Function s -> is_map program s | _ -> true in
  let rec has_few (t : ty) =
    match t.is with
    | Named (path, _) -> ( match find program path with Some (Type found) -> has_few found.is.definition | _ -> false)
    | Choices all -> List.for_all (fun (c : Syntax.choice) -> c.holds = None) all
    | _ -> false
  in
  match signature with
  | { takes = [ key ]; gives; fails; reaches = [] } -> (
      holds gives && match fails with None -> has_few key | Some { is = Product []; _ } -> true | Some _ -> false)
  | _ -> false

(** What has been put together for a type so far. [Some name] is the type that something comes from. *)
type rows = {
  mutable labels : (label * string option) list;
  mutable written : (expr * ty) list;
  mutable open_ : ty option;
  mutable of_core : ty option;
  mutable taken : (fill * string) list;
}

let source program (place : place) = program.sources.(place.file).text

let add_label program rows ~called ~from ~at (label : label) =
  let same ((other : label), _) = other.name.name = label.name.name in
  match List.find_opt same rows.labels with
  | None -> rows.labels <- rows.labels @ [ (label, from) ]
  | Some (_, None) when from = None -> () (* the row that is written twice is an error already *)
  | Some (other, before) ->
      let default (l : label) =
        Option.map (fun (e : expr) -> Source.slice (source program e.place) e.place) l.default
      in
      let name = Option.value ~default:called in
      let what =
        if shape program other.ty <> shape program label.ty then Some "types"
        else if default other <> default label then Some "values from the start"
        else None
      in
      let tell what =
        error_ program at "`%s` and `%s` have different %s for `.%s`" (name before) (name from) what label.name.name
          ~help:(Printf.sprintf "fill it in, `.%s = ..`, or leave one of them out" label.name.name)
      in
      Option.iter tell what

let set_core program rows (t : ty) =
  if rows.of_core <> None then
    error_ program t.place "a type can only be one other thing, and this would make it two"
      ~help:"one sum, one text or one number can stand after `...` in it";
  rows.of_core <- Some t

let set_open program rows (at : place) (t : ty) =
  match rows.open_ with
  | Some other when shape program other <> shape program t ->
      error_ program at "a type has one row for any other key at most" ~help:"more of them aren't built"
  | _ -> rows.open_ <- Some t

(** Puts the rows of a type in the ones that take it in. *)
let rec take_in program doing rows ~called (t : ty) =
  match t.is with
  | Int | Number | String | Bytes -> set_core program rows t
  | Input _ ->
      error program t.place "nothing says what rows any type has, so it can't be taken in"
        ~help:"give it a label, `.item -> Item`"
  | Named (path, all) -> (
      match find program path with
      | Some (Type found) when is_place program found ->
          error program t.place "a place can't be taken in" ~help:"give it a label, `.place -> Place(Int)`"
      | Some (Type found) when List.mem found.is.id doing ->
          error_ program t.place "`%s` would take in everything from itself" called
      | Some (Type found) ->
          define program doing found;
          let definition = with_inputs all found.is.definition in
          let at = t.place and from = Some found.called in
          (match definition.is with
          | Product labels -> List.iter (add_row program rows ~called ~from ~at) labels
          | Rows { labels; written; open_ } ->
              List.iter (add_row program rows ~called ~from ~at) labels;
              rows.written <- rows.written @ written;
              Option.iter (set_open program rows at) open_
          | Function _ -> set_open program rows at definition
          | _ -> set_core program rows t);
          let fill (fill : fill) = ({ fill with value = From (found.is.id, all) }, found.called) in
          rows.taken <- rows.taken @ List.map fill found.is.fills
      | _ -> ())
  | _ -> error program t.place "only a type with a name can be taken in here"

and add_row program rows ~called ~from ~at (label : label) =
  if label.name.name = core then set_core program rows label.ty else add_label program rows ~called ~from ~at label

(** The types inside a type, which have no rows with [=] of their own. *)
and flat program doing ~called (t : ty) =
  let look (t : ty) =
    match t.is with
    | Product_with { labels; written; open_; puts_in } ->
        let rows = { labels = []; written; open_; of_core = None; taken = [] } in
        let label (l : label) = { l with ty = flat program doing ~called l.ty } in
        List.iter (fun l -> add_label program rows ~called ~from:None ~at:t.place (label l)) labels;
        List.iter (take_in program doing rows ~called) puts_in;
        List.iter
          (fun ((fill : fill), from) ->
            error_ program t.place "`%s` fills in `.%s`, and only a type with a name can take that in" from fill.label)
          (List.filteri (fun at _ -> at = 0) rows.taken);
        Some { t with is = made_of_rows rows }
    | Choices _ | Choices_with _ ->
        error program t.place "new choices only stand right after the name of a type"
          ~help:"give them a type of their own, `Name: { .. }`";
        Some { t with is = Product [] }
    | _ -> None
  in
  replace look t

(** Without a label or a key, it is what stood after [...]. *)
and made_of_rows rows : ty_is =
  let labels = List.map fst rows.labels in
  match (rows.of_core, rows) with
  | Some core, { labels = []; written = []; open_ = None; _ } -> core.is
  | None, { labels = []; written = []; open_ = Some map; _ } -> map.is
  | of_core, { written; open_; _ } ->
      let core (ty : ty) = { name = { name = core; at = ty.place }; ty; default = None; is_private = false } in
      let labels = List.map core (Option.to_list of_core) @ labels in
      if written = [] && open_ = None then Product labels else Rows { labels; written; open_ }

(** Works out what a type is made of in the end, and what it fills in. *)
and define program doing (type_ : type_ named) =
  match Hashtbl.find_opt program.raw type_.is.id with
  | None -> ()
  | Some (holds, fills) ->
      Hashtbl.remove program.raw type_.is.id;
      let is = type_.is and called = type_.called in
      let doing = is.id :: doing in
      let holds = replace (number_inputs is.inputs) holds in
      let flat = flat program doing ~called in
      let choice (c : Syntax.choice) = { c with holds = Option.map flat c.holds } in
      let itself = List.mapi (fun at _ -> { holds with is = Input at }) is.inputs in
      let hidden (at : place) definition : ty =
        let { exported; _ } = type_ in
        let made =
          new_type program ~is_hidden:true ~exported ~inputs:is.inputs called at { place = at; is = definition }
        in
        { place = at; is = Numbered (made.is.id, itself) }
      in
      let sum (at : place) own puts_in : ty_is =
        List.iter (check_sum program) puts_in;
        let own = if own = [] then [] else [ hidden at (Choices (List.map choice own)) ] in
        Either (puts_in @ own)
      in
      let rows = { labels = []; written = []; open_ = None; of_core = None; taken = [] } in
      let add_new_choices (t : ty) =
        match t.is with
        | Choices own -> (
            let choices = Choices (List.map choice own) in
            match made_of_rows rows with
            | Product [] -> Some choices
            | _ ->
                set_core program rows (hidden t.place choices);
                None)
        | Choices_with { own; puts_in } ->
            set_core program rows (hidden t.place (sum t.place own puts_in));
            None
        | _ -> None
      in
      let is_new (t : ty) = match t.is with Choices _ | Choices_with _ -> true | _ -> false in
      let own_rows ~labels ~written ~open_ ~puts_in =
        rows.written <- List.map (fun (key, t) -> (key, flat t)) written;
        rows.open_ <- Option.map flat open_;
        List.iter
          (fun (l : label) -> add_label program rows ~called ~from:None ~at:l.name.at { l with ty = flat l.ty })
          labels;
        let new_, others = List.partition is_new puts_in in
        List.iter (take_in program doing rows ~called) others;
        fill_in program type_ rows fills;
        match (new_, List.filter_map add_new_choices new_) with [ _ ], [ choices ] -> choices | _ -> made_of_rows rows
      in
      let definition : ty_is =
        match holds.is with
        | Choices own -> Choices (List.map choice own)
        | Choices_with { own; puts_in } -> sum holds.place own puts_in
        | Product labels -> own_rows ~labels ~written:[] ~open_:None ~puts_in:[]
        | Rows { labels; written; open_ } -> own_rows ~labels ~written ~open_ ~puts_in:[]
        | Product_with { labels; written; open_; puts_in } -> own_rows ~labels ~written ~open_ ~puts_in
        | _ ->
            let whole : ty = flat holds in
            whole.is
      in
      is.definition <- { holds with is = definition }

(** Only a type with choices, or one made of such types, can stand after [...] in braces. *)
and check_sum program (t : ty) =
  let rec is_sum steps (t : ty) =
    match t.is with
    | Choices _ | Choices_with _ | Either _ -> true
    | Numbered _ -> true
    | Named (path, _) when steps > 0 -> (
        match find program path with
        | Some (Type found) ->
            let raw = Option.map fst (Hashtbl.find_opt program.raw found.is.id) in
            is_sum (steps - 1) (Option.value raw ~default:found.is.definition)
        | _ -> true)
    | Product_with { labels = []; written = []; open_ = None; puts_in = [ one ] } -> is_sum steps one
    | _ -> false
  in
  if not (is_sum 20 t) then
    error program t.place "only a type with choices can stand after `...` in braces"
      ~help:"write a choice that holds it, `Sold(Drink)`"

(** What the type fills in, and what the types that it takes in do. Its own rows win. *)
and fill_in program (type_ : type_ named) rows (fills : Syntax.fill list) =
  let own seen ({ name; value; is_private } : Syntax.fill) =
    let is_it ((label : label), from) = from = None && label.name.name = name.name in
    if List.exists (fun (fill : fill) -> fill.label = name.name) seen || List.exists is_it rows.labels then
      error_ program name.at "there are two labels called `%s`" name.name;
    seen @ [ { label = name.name; at = name.at; is_private; value = Own value } ]
  in
  let own = List.fold_left own [] fills in
  let add found ((fill : fill), from) =
    let is_it ((other : fill), _) = other.label = fill.label in
    match List.find_opt is_it found with
    | Some (_, None) -> found
    | Some ((other : fill), Some before) ->
        if other.at <> fill.at then
          error_ program type_.at "`%s` and `%s` both fill in `.%s`" before from fill.label
            ~help:(Printf.sprintf "write its own, `.%s = ..`, in `%s`" fill.label type_.called);
        found
    | None ->
        (match List.find_opt (fun ((l : label), from) -> from = None && l.name.name = fill.label) rows.labels with
        | Some (label, _) ->
            error_ program label.name.at "`%s` fills in `.%s` already" from fill.label
              ~help:"write it with `=` to fill it in another way"
        | None -> ());
        found @ [ (fill, Some from) ]
  in
  let all = List.fold_left add (List.map (fun fill -> (fill, None)) own) rows.taken in
  let fills = List.map fst all in
  let is_filled ((label : label), _) = List.exists (fun (fill : fill) -> fill.label = label.name.name) fills in
  let filled, left = List.partition is_filled rows.labels in
  let promise ((label : label), from) = Option.map (fun _ -> { label = label.name.name; says = label.ty }) from in
  let is_function ((label : label), _) =
    match label.ty.is with Function signature -> not (is_map program signature) | _ -> false
  in
  rows.labels <- left;
  type_.is.fills <- fills;
  type_.is.promises <- List.filter_map promise filled;
  type_.is.unfilled <- List.map (fun ((label : label), _) -> label.name.name) (List.filter is_function left)

(** A type can only hold itself for the same types, since it would never end otherwise. *)
let check_ending program (name : name) (type_ : type_) =
  let itself = List.mapi (fun at _ -> Shape ("input " ^ string_of_int at, [])) type_.inputs in
  let seen = Hashtbl.create 16 in
  let rec visit id (all : ty list) =
    let key = (id, List.map (shape program) all) in
    let is_other = id = type_.id && snd key <> itself in
    (not is_other) && (Hashtbl.mem seen key || (Hashtbl.length seen <= 200 && holds id all key))
  and holds id all key =
    Hashtbl.replace seen key ();
    let fine = ref true in
    let look (t : ty) =
      (match t.is with
      | Numbered (id, all) -> fine := !fine && visit id all
      | Named (path, all) -> (
          match find program path with Some (Type found) -> fine := !fine && visit found.is.id all | _ -> ())
      | _ -> ());
      None
    in
    let (_ : ty) = replace look (with_inputs all (Dynarray.get program.types id).is.definition) in
    !fine
  in
  let start = List.mapi (fun at _ : ty -> { place = name.at; is = Input at }) type_.inputs in
  if type_.inputs <> [] && not (visit type_.id start) then
    error_ program name.at "`%s` would never end, since it holds itself for other types" name.name
      ~help:"a type can hold itself only with the same types, in the same order"

(** What an owner fills in under this label. *)
let fill program owner name =
  match owner with
  | A id -> List.find_opt (fun (fill : fill) -> fill.label = name) (Dynarray.get program.types id).is.fills
  | Maps | Texts | Numbers | All_bytes ->
      Option.map snd (List.find_opt (fun (of_, (fill : fill)) -> of_ = owner && fill.label = name) program.for_all)

(* --- what every name means *)
(* --- what every name means *)

(** The names that can be used in one place, with what a line gave them. *)
type scope = expr option Names.t

let bind program ?from (scope : scope) (name : name) : scope =
  if Names.mem name.name scope then
    error_ program name.at "`%s` already has a value here" name.name
      ~help:"a name gets its value once, so give this one another name";
  Names.add name.name from scope

(** Finds a type or a choice, or says why it isn't there. *)
let look_up program (path : path) =
  let found = find program path in
  (match (found, path.from) with
  | Some (Type _ | Choice _), _ -> ()
  | Some (Several_choices all), _ ->
      let type_ (choice : choice named) = "`" ^ (Dynarray.get program.types choice.is.of_type).called ^ "`" in
      error_ program path.name.at "`%s` is a choice of %s" path.name.name
        (String.concat " and " (List.map type_ all))
        ~help:"give one of them another name"
  | _, Some from when Names.mem from.name (file program from.at).imports ->
      let help =
        match found with
        | Some (Effect _) -> Some (Printf.sprintf "write `%s.%s!`, with a `!`" from.name path.name.name)
        | _ -> None
      in
      error_ program path.name.at "`%s` exports no `%s`" from.name path.name.name ?help
  | _, Some from -> not_imported program from
  | Some (Effect _), None ->
      error_ program path.name.at "`%s` is an effect" path.name.name
        ~help:(Printf.sprintf "write `%s!`, with a `!`" path.name.name)
  | _ -> error_ program path.name.at "there is no type or choice called `%s`" path.name.name);
  found

let same_literal (a : expr) (b : expr) =
  match (a.it, b.it) with Number a, Number b -> Q.equal a b | Text a, Text b -> a = b | _ -> false

let may_be_one_of (key : expr) written =
  match key.it with Number _ | Text ([] | [ Plain _ ]) -> List.exists (same_literal key) written | _ -> written <> []

(** What is being read: the names from around each function are collected on the way. *)
type reader = { program : t; mutable uses : Name_set.t }

(** [inputs] are the names that stand for any type here. *)
let rec ty r ?(inputs = []) (t : ty) =
  let ty = ty r ~inputs in
  let label seen ({ name; ty = t; default; _ } : label) =
    if List.mem name.name seen then error_ r.program name.at "there are two labels called `%s`" name.name;
    ty t;
    Option.iter (expr r Names.empty) default;
    name.name :: seen
  in
  let labels all =
    let (_ : string list) = List.fold_left label [] all in
    ()
  in
  let one_key seen ((key : expr), t) =
    if List.exists (same_literal key) seen then error_ r.program key.place "this key is written twice";
    ty t;
    key :: seen
  in
  let written all =
    let (_ : expr list) = List.fold_left one_key [] all in
    ()
  in
  let choices = List.iter (fun (choice : Syntax.choice) -> Option.iter ty choice.holds) in
  match t.is with
  | Int | Number | String | Bytes | Input _ | Numbered _ -> ()
  | Named ({ from = None; name }, all) when List.mem name.name inputs ->
      if all <> [] then error_ r.program t.place "`%s` stands for any type, so it takes no types itself" name.name
  | Named (path, all) -> (
      List.iter ty all;
      match look_up r.program path with
      | Some (Choice { called; _ }) ->
          error_ r.program t.place "`%s` is a choice, not a type" called
            ~help:"new choices only stand right after the name of a type, `Name: { .. }`"
      | Some (Type { called; is; _ }) when List.compare_lengths all is.inputs <> 0 ->
          let wanted = String.concat ", " is.inputs in
          if is.inputs = [] then error_ r.program t.place "`%s` takes no types" called
          else
            error_ r.program t.place "`%s` needs %s" called
              (match is.inputs with [ _ ] -> "one type" | all -> string_of_int (List.length all) ^ " types")
              ~help:(Printf.sprintf "it is declared as `%s(%s)`" called wanted)
      | _ -> ())
  | Product all -> labels all
  | Rows { labels = all; written = rows; open_ } ->
      labels all;
      written rows;
      Option.iter ty open_
  | Product_with { labels = all; written = rows; open_; puts_in } ->
      labels all;
      written rows;
      List.iter ty (Option.to_list open_ @ puts_in)
  | Choices all -> choices all
  | Choices_with { own; puts_in } ->
      choices own;
      List.iter ty puts_in
  | Either all ->
      let is wanted (t : Syntax.ty) = t.is = wanted in
      (match List.find_opt (is Int) all with
      | Some int when List.exists (is Number) all -> error_ r.program int.place "`Number` takes every `Int` already"
      | _ -> ());
      List.iter ty all
  | Function s -> signature r ~inputs s

and signature r ?(inputs = []) { takes; gives; fails; reaches } =
  List.iter (ty r ~inputs) (takes @ (gives :: Option.to_list fails));
  let reach path =
    let (_ : effect_ named option) = effect_of r.program path in
    ()
  in
  List.iter reach reaches

(* --- patterns *)

and pattern r ?from scope (p : pattern) : scope =
  match p.takes with
  | Any -> scope
  | Named_as name -> bind r.program ?from scope name
  | Is_number _ | Is_text _ -> scope
  | Choice_is (path, inside) ->
      let name = path.name.name in
      (match (look_up r.program path, inside) with
      | Some (Choice { is = { holds = None; _ }; _ }), Some _ -> error_ r.program p.from "`%s` holds nothing" name
      | Some (Type { is = { definition; _ }; _ }), _ when choices_of definition <> [] ->
          error_ r.program p.from "`%s` is a type, not a choice" name
      | _ -> ());
      Option.fold inside ~none:scope ~some:(pattern r scope)
  | Map_is { slots; others } -> (
      let slot (seen, scope) (key, inside) =
        let twice = function
          | At_field name when List.mem (At_field { name with at = p.from }) seen ->
              error_ r.program name.at "`%s` is written twice" name.name
          | (At_number _ | At_text _) when List.exists (same_key key) seen ->
              error r.program p.from "a key is written twice"
          | _ -> ()
        in
        twice key;
        let key = match key with At_field name -> At_field { name with at = p.from } | key -> key in
        (key :: seen, pattern r scope inside)
      in
      let _, scope = List.fold_left slot ([], scope) slots in
      match others with Kept name -> bind r.program scope name | None_left | Ignored -> scope)

and same_key a b =
  match (a, b) with At_number a, At_number b -> Q.equal a b | At_text a, At_text b -> a = b | _ -> false

(* --- expressions *)

and expr r scope (e : expr) =
  let expr = expr r in
  match e.it with
  | Number _ -> ()
  | Text pieces -> List.iter (function Plain _ -> () | Hole { value; _ } -> expr scope value) pieces
  | Name name -> name_ r scope e name
  | Make (path, inside) ->
      make r e path inside;
      Option.iter (expr scope) inside
  | Record all -> parts r scope all
  | Effect_name path -> (
      match effect_of r.program path with
      | Some found -> Hashtbl.replace r.program.meanings e.id (Effect found)
      | None -> ())
  | Access (value, name) -> if not (from_file r scope e value name) then expr scope value
  | Call { f; args; _ } -> List.iter (expr scope) (f :: args)
  | Calculate (operator, left, right) ->
      expr scope left;
      expr scope right;
      let is_zero = match right.it with Number n | Negate { it = Number n; _ } -> Q.sign n = 0 | _ -> false in
      if is_zero && List.mem operator [ Divide; Whole; Remainder ] then
        error r.program right.place "nothing can be divided by 0"
  | Compare (_, a, b) | And (a, b) | Or (a, b) ->
      expr scope a;
      expr scope b
  | Negate value | Not value | Fail value | Pass value | Fits (_, value) -> expr scope value
  | If { test; then_; else_ } -> List.iter (expr scope) (test :: then_ :: Option.to_list else_)
  | Match { ask; answers; failures; effects } ->
      expr scope ask;
      List.iter (arm r scope) (answers @ failures);
      let answer { effect_; arm = one } =
        (match effect_of r.program effect_ with
        | Some found when memory_effect r.program found <> None ->
            error_ r.program effect_.name.at "only the world outside answers `%s!`" found.called
              ~help:"an effect of your own can be answered here"
        | _ -> ());
        arm r scope one
      in
      List.iter answer effects
  | Function { takes; body } ->
      let before = r.uses in
      r.uses <- Name_set.empty;
      arm r scope (only_arm e takes body);
      let used = Name_set.filter (fun name -> Names.mem name scope) r.uses in
      Hashtbl.replace r.program.used e.id used;
      r.uses <- Name_set.union before used
  | Block all -> steps r scope all

and name_ r scope (e : expr) name =
  let here = file r.program e.place in
  let found =
    match Names.find_opt name scope with
    | Some from ->
        r.uses <- Name_set.add name r.uses;
        Some (Local from)
    | None when name = "this" -> None
    | None -> ( match Names.find_opt name here.top with None when name = "assert" -> Some Assert | found -> found)
  in
  match found with
  | Some (File _) ->
      error_ r.program e.place "`%s` is a file, not a value" name
        ~help:(Printf.sprintf "name something in it, as in `%s.first`" name)
  | Some found -> Hashtbl.replace r.program.meanings e.id found
  | None when name = "this" ->
      error r.program e.place "there is no value here that `this` or a label without one in front could be about"
        ~help:"both only work in what a type fills in, `.price = .each * 2`"
  | None ->
      let help =
        match name with
        | "true" | "false" -> Some "a test succeeds or fails; it gives no value"
        | _ when List.mem_assoc name library && not (List.mem name [ "map"; "text"; "number" ]) ->
            Some (Printf.sprintf "write `import %s` at the top of the file" name)
        | _ -> None
      in
      error_ r.program e.place "there is nothing called `%s` here" name ?help

(** Whether this is something in another file, such as [stock.total]. *)
and from_file r scope (e : expr) (value : expr) (name : name) =
  let named (from : string) file =
    let other = r.program.files.(file) in
    match Names.find_opt name.name other.top with
    | Some (Value { exported = true; _ } as found) -> Hashtbl.replace r.program.meanings e.id found
    | _ when with_capital r.program file name.name <> None ->
        error_ r.program name.at "an effect starts with a capital"
          ~help:(Printf.sprintf "write `%s.%s!(..)`" from (String.capitalize_ascii name.name))
    | _ -> error_ r.program name.at "`%s` exports no `%s`" from name.name
  in
  match value.it with
  | Name from when not (Names.mem from scope) -> (
      match Names.find_opt from (file r.program value.place).top with
      | Some (File file) ->
          named from file;
          true
      | _ -> false)
  | _ -> false

(** A type or a choice by its name. *)
and make r (e : expr) (path : path) inside =
  let name = path.name.name in
  let error ?help place = error_ r.program ?help place in
  match look_up r.program path with
  | Some (Choice { is = { holds; _ }; _ } as found) -> (
      Hashtbl.replace r.program.meanings e.id found;
      match (holds, inside) with
      | None, Some _ -> error e.place "`%s` holds nothing, so it has no brackets" name
      | Some _, None -> error e.place "`%s` holds a value, so write `%s(..)`" name name
      | _ -> ())
  | Some (Type { is = { definition; _ }; _ } as found) -> (
      Hashtbl.replace r.program.meanings e.id found;
      match (definition.is, inside) with _, None -> error e.place "`%s` is a type, not a value" name | _ -> ())
  | _ -> ()

and parts r scope all =
  let part (fields, keys) = function
    | Spread value ->
        expr r scope value;
        (fields, keys)
    | Field_is (path, value) ->
        let names = List.map (fun (name : name) -> name.name) path in
        if List.mem names fields then
          error_ r.program (Must.first path ~why:"a change names a field").at "`%s` is written twice"
            (String.concat "." names);
        expr r scope value;
        (names :: fields, keys)
    | Key_is (key, value) ->
        expr r scope key;
        expr r scope value;
        let written =
          match key.it with
          | Number n -> Some (`Number (Q.to_string n))
          | Text [] -> Some (`Text "")
          | Text [ Plain text ] -> Some (`Text text)
          | Make ({ from; name }, None) -> Some (`Choice (Option.map (fun (from : name) -> from.name) from, name.name))
          | _ -> None
        in
        (match written with
        | Some same when List.mem same keys -> error r.program key.place "this key is written twice"
        | _ -> ());
        (fields, Option.to_list written @ keys)
  in
  let (_ : string list list * _) = List.fold_left part ([], []) all in
  ()

and effect_of program ({ from; name } as path) : effect_ named option =
  match find program path with
  | Some (Effect found) -> Some found
  | _ ->
      (match from with
      | Some from when not (Names.mem from.name (file program name.at).imports) -> not_imported program from
      | Some from -> error_ program name.at "`%s` exports no effect `%s!`" from.name name.name
      | None ->
          let has_it (_, text) =
            List.exists
              (fun word -> String.starts_with ~prefix:("export " ^ name.name ^ "!") word)
              (String.split_on_char '\n' text)
          in
          let from = List.map fst (List.filter has_it library) in
          let help =
            match from with
            | file :: _ -> Some (Printf.sprintf "write `from %s import %s!` at the top of the file" file name.name)
            | [] -> None
          in
          error_ program name.at "there is no effect `%s!` here" name.name ?help);
      None

and arm r scope { at; choices; body; _ } =
  let names scope' =
    List.filter (fun (name, _) -> not (Names.mem name scope)) (Names.bindings scope') |> List.map fst
  in
  let all = List.map (fun patterns -> List.fold_left (fun scope p -> pattern r scope p) scope patterns) choices in
  match all with
  | [] -> expr r scope body
  | first :: others ->
      if List.exists (fun other -> names other <> names first) others then
        error r.program at "every choice of an arm has to give the same names";
      expr r first body

and steps r scope = function
  | [] -> ()
  | [ Let (p, value) ] ->
      expr r scope value;
      error r.program p.from "the last line of a function has to be what it gives" ~help:"add a line after this one"
  | Let (p, value) :: rest ->
      expr r scope value;
      steps r (pattern r ~from:value scope p) rest
  | Do value :: rest ->
      expr r scope value;
      steps r scope rest

(** The names that stand for any type are new, and each of them is needed. *)
let check_inputs program (names : name list) ~is_used =
  let one seen (name : name) =
    let is_taken =
      Names.mem name.name (file program name.at).top || List.mem name.name [ "Int"; "Number"; "String"; "Bytes" ]
    in
    if is_taken then
      error_ program name.at "`%s` has a meaning already, so it can't stand for any type" name.name
        ~help:"take a new name, such as `Item`"
    else if List.mem name.name seen then error_ program name.at "`%s` is written twice" name.name
    else is_used (List.length seen) name;
    name.name :: seen
  in
  let (_ : string list) = List.fold_left one [] names in
  ()

let resolve program (item : item) =
  let r = { program; uses = Name_set.empty } in
  let names = List.map (fun (name : name) -> name.name) in
  match item.item with
  | Import _ | Import_from _ -> ()
  | Type { name; inputs; holds; fills } -> (
      ty r ~inputs:(names inputs) holds;
      List.iter (fun ({ value; _ } : Syntax.fill) -> expr r Names.empty value) fills;
      match Names.find_opt name.name (file program name.at).top with
      | Some (Type { is; _ }) when owner_of program name = None ->
          let is_used at (input : name) =
            if not (uses_input at is.definition) then
              error_ program input.at "`%s` never uses `%s`" name.name input.name ~help:"leave it out"
          in
          check_inputs program inputs ~is_used;
          check_ending program name is
      | _ -> ())
  | Effect { name; inputs; signature = s } ->
      signature r ~inputs:(names inputs) s;
      let number at = replace (number_inputs (names inputs)) at in
      let is_used at (input : name) =
        if not (List.exists (fun t -> uses_input at (number t)) s.takes) then
          error_ program input.at "nothing says what `%s` is when `%s!` is asked" input.name name.name
            ~help:"it has to stand in what the effect takes too"
      in
      check_inputs program inputs ~is_used
  | Value (_, value) -> expr r Names.empty value

(** Finds out what all names mean, or what is wrong with them. *)
let understand program =
  let file number =
    let { items; _ } = program.files.(number) in
    let first = Dynarray.length program.types in
    List.iter (add_item program) items;
    let rec each at go =
      if at < Dynarray.length program.types then (
        go (Dynarray.get program.types at);
        each (at + 1) go)
    in
    each first (fun type_ -> define program [] type_);
    each first (add_choices program);
    List.iter (resolve program) items
  in
  List.iter file program.order;
  if Dynarray.is_empty program.errors then Ok program else Error (Dynarray.to_list program.errors)

let read ~read path =
  let sources, loaded = load ~read path in
  (sources, Result.bind loaded understand)
