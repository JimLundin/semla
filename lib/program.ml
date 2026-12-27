(** A program with the files it imports, and what every name in it means.

    What is wrong with names shows here, before any type is worked out. *)

open Syntax
module Names = Map.Make (String)
module Name_set = Set.Make (String)

(** Functions that can't be written in Rostfri itself. *)
type built_in =
  | Len
  | Split
  | Chars
  | Contains
  | To_int
  | To_number
  | Divide
  | Remainder
  | Round
  | Abs

(** What a method belongs to. An [Int] has those of a number. *)
type owner = Maps | Texts | Numbers | A of int

let built_in =
  [ (Texts, "len", Len); (Texts, "split", Split); (Texts, "chars", Chars); (Texts, "contains", Contains);
    (Texts, "to_int", To_int); (Texts, "to_number", To_number);
    (Numbers, "divide", Divide); (Numbers, "remainder", Remainder); (Numbers, "round", Round); (Numbers, "abs", Abs) ]

(** Something at the top of a file, with a name. [is] tells what it is. *)
type 'a named = { called : string; at : place; exported : bool; is : 'a }

(** A type inside another one that has choices gets a name too, such as [Order.delivery]. *)
type type_ = { id : int; definition : ty }

type choice = { of_type : int; number : int;  (** among those of its type *) holds : ty option }

type body = Written of expr | Built_in of built_in

type method_ = {
  owner : owner;
  keeps : int option;  (** the file with its trait *)
  file : int option;  (** the file that it stands in *)
  is_private : bool;
  body : body;
}

type meaning =
  | Local of expr option  (** a name inside a function, with what a line gave it *)
  | Value of expr named
  | Effect of signature named
  | Type of type_ named
  | Choice of choice named
  | File of int
  | Assert

type file = {
  name : string;  (** as it is imported *)
  source : Source.t;
  items : item list;
  is_library : bool;
  imports : int Names.t;
  mutable top : meaning Names.t;
  mutable traits : signature named Names.t;
}

type t = {
  sources : Source.t array;
  files : file array;  (** a place in here is that of a [Source.place] *)
  order : int list;  (** each file after those that it imports, so the last one is what was asked for *)
  types : type_ named Dynarray.t;
  inner : (place, int) Hashtbl.t;  (** the types inside others that got a name *)
  mutable methods : method_ named list;
  meanings : (int, meaning) Hashtbl.t;  (** of every expression that is a name *)
  used : (int, Name_set.t) Hashtbl.t;  (** the names from around it that a function uses *)
  errors : Diagnostic.t Dynarray.t;
}

let file program (place : place) = program.files.(place.file)
let main_file program = program.files.(List.nth program.order (List.length program.order - 1))

(** Whether running or testing the program starts with the function that has this name. *)
let is_start name = name = "main" || String.starts_with ~prefix:"test_" name

let meaning program (e : expr) = Hashtbl.find_opt program.meanings e.id

(** The name of an effect in a type: [file.read], or [roll] for one of the program's own. *)
let effect_name program (effect_ : signature named) =
  let file = file program effect_.at in
  if file.is_library then file.name ^ "." ^ effect_.called else effect_.called

let same_effect (a : signature named) (b : signature named) = a.at = b.at

(** Whether [! word] in a type stands for this effect: [file] is for everything in that file. *)
let covers program (word : name) (effect_ : signature named) =
  word.name = effect_.called || word.name = (file program effect_.at).name

let choices_of (definition : ty) = match definition.is with Choices all -> all | _ -> []

(* --- errors *)

let error ?help program place message = Dynarray.add_last program.errors (Diagnostic.make ?help place message)
let error_ program ?help place = Printf.ksprintf (error ?help program place)

let not_imported program (name : name) =
  error_ program name.at "`%s` isn't imported" name.name
    ~help:(Printf.sprintf "write `import %s` at the top of the file" name.name)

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
        let imports = List.fold_left imported Names.empty items in
        Hashtbl.replace files number { name; source; items; is_library; imports; top = Names.empty; traits = Names.empty };
        order := number :: !order;
        Some number
  in
  List.iter
    (fun (name, text) ->
      let shown = name ^ ".fri (comes with the language)" in
      Hashtbl.replace by_path name (add ~is_library:true ~name ~shown text (fun imports _ -> imports)))
    library;
  let wrong place message ~help = errors := !errors @ [ Diagnostic.make ?help place message ] in
  let rec user_file ~loading path text =
    let imported imports (item : item) =
      match item.item with
      | Import name -> (
          let folder = Filename.dirname path in
          let beside = name.name ^ ".fri" in
          let beside = if folder = Filename.current_dir_name then beside else Filename.concat folder beside in
          let known = if Hashtbl.mem by_path name.name then name.name else beside in
          if Names.mem name.name imports then
            wrong name.at (Printf.sprintf "`%s` is imported twice" name.name) ~help:None;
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
  | Ok text -> ignore (user_file ~loading:[ path ] path text)
  | Error reason ->
      let file = Dynarray.length sources in
      Dynarray.add_last sources { name = path; text = "" };
      wrong { file; start = 0; stop = 0 } ("this file can't be read: " ^ reason) ~help:None);
  let sources = Dynarray.to_array sources in
  if !errors <> [] then (sources, Error !errors)
  else
    let files = Array.init (Array.length sources) (Hashtbl.find files) in
    ( sources,
      Ok
        { sources; files; order = List.rev !order; types = Dynarray.create (); inner = Hashtbl.create 16;
          methods = []; meanings = Hashtbl.create 1024; used = Hashtbl.create 64; errors = Dynarray.create () } )

(* --- the names at the top of a file *)

(** The type or the choice with this name, as seen from the file where it is written. *)
let find program (path : path) =
  let here = file program path.name.at in
  let named (file : file) = Names.find_opt path.name.name file.top in
  match path.from with
  | None -> named here
  | Some from -> (
      match Names.find_opt from.name here.imports with
      | None -> None
      | Some file -> (
          match named program.files.(file) with
          | Some (Type { exported = true; _ } | Choice { exported = true; _ }) as found -> found
          | _ -> None))

(** Gives a name to every type that has choices, also when it is written inside another one. *)
let rec add_type program ~exported (name : name) called (definition : ty) =
  let id = Dynarray.length program.types in
  let made = { called; at = name.at; exported; is = { id; definition } } in
  Dynarray.add_last program.types made;
  Hashtbl.replace program.inner definition.place id;
  let inside (name : name) (ty : ty) = add_inside program ~exported name (called ^ "." ^ name.name) ty in
  List.iteri
    (fun number (choice : Syntax.choice) ->
      let is = { of_type = id; number; holds = choice.holds } in
      add_top program choice.name (Choice { called = choice.name.name; at = choice.name.at; exported; is });
      Option.iter (inside choice.name) choice.holds)
    (choices_of definition);
  if choices_of definition = [] then add_inside program ~exported name called definition;
  made

and add_inside program ~exported (name : name) called (ty : ty) =
  match ty.is with
  | Choices _ -> ignore (add_type program ~exported name called ty)
  | Product rows ->
      List.iter
        (function
          | Field { name; ty; _ } -> add_inside program ~exported name (called ^ "." ^ name.name) ty
          | Keys (_, value) -> add_inside program ~exported name (called ^ ".value") value)
        rows
  | _ -> ()

and add_top program (name : name) meaning =
  let file = file program name.at in
  if Names.mem name.name file.top then error_ program name.at "`%s` already has a meaning in this file" name.name
  else file.top <- Names.add name.name meaning file.top

let add_item program (item : item) =
  let named (name : name) is = { called = name.name; at = name.at; exported = item.exported; is } in
  match item.item with
  | Import name ->
      let file = file program name.at in
      add_top program name (File (Names.find name.name file.imports))
  | Type (name, definition) ->
      add_top program name (Type (add_type program ~exported:item.exported name name.name definition))
  | Trait (name, signature) ->
      let file = file program name.at in
      if Names.mem name.name file.traits then error_ program name.at "there are two traits called `%s`" name.name;
      file.traits <- Names.add name.name (named name signature) file.traits
  | Effect (name, signature) -> add_top program name (Effect (named name signature))
  | Value (name, value) -> add_top program name (Value (named name value))
  | Method _ -> ()

(* --- methods *)

let has_field (definition : ty) name =
  match definition.is with
  | Product rows -> List.exists (function Field f -> f.name.name = name | Keys _ -> false) rows
  | _ -> false

let add_method program (item : item) =
  match item.item with
  | Method { owner; trait; name; value; is_private } -> (
      let place = name.at in
      let here = file program place in
      let own_trait = Names.mem name.name here.traits in
      let elsewhere ?(from : name option) () =
        let place = item.place in
        match from with
        | Some from ->
            error_ program place "this file has neither the type nor the trait `%s`" name.name
              ~help:(Printf.sprintf "write it in `%s`, make a type of your own, or send a function" from.name)
        | None ->
            error_ program place "`%s` is no trait in this file, and the type isn't from here" name.name
              ~help:(Printf.sprintf "write a function, or a trait first: `export %s: This => ..`" name.name)
      in
      let keeps () =
        match trait with
        | None -> if own_trait then Some place.file else None
        | Some from -> (
            match Names.find_opt from.name here.imports with
            | None ->
                not_imported program from;
                None
            | Some file ->
                (match Names.find_opt name.name program.files.(file).traits with
                | Some { exported = true; _ } -> ()
                | _ -> error_ program place "`%s` exports no trait `%s`" from.name name.name);
                Some file)
      in
      let add owner =
        let keeps = keeps () in
        let is_same (other : method_ named) =
          other.called = name.name && other.is.owner = owner && other.is.keeps = keeps && other.is.file = Some place.file
        in
        if List.exists is_same program.methods then error_ program place "this type already has a method `%s`" name.name;
        let is = { owner; keeps; file = Some place.file; is_private; body = Written value } in
        program.methods <- program.methods @ [ { called = name.name; at = place; exported = true; is } ]
      in
      let everywhere owner =
        if own_trait || here.is_library then add owner else elsewhere ?from:trait ()
      in
      match owner with
      | Every_map -> everywhere Maps
      | Every_text -> everywhere Texts
      | Every_number -> everywhere Numbers
      | Of path -> (
          match find program path with
          | Some (Type found) ->
              if found.at.file <> place.file && not own_trait then elsewhere ?from:trait ()
              else (
                (match found.is.definition.is with
                | Either _ ->
                    error program path.name.at "a type joined with `|` can't have methods"
                      ~help:"a plain value doesn't know that it belongs to it; make it a type with choices"
                | _ -> ());
                if has_field found.is.definition name.name then
                  error_ program place "`%s` already has a field `%s`" found.called name.name;
                add (A found.is.id))
          | _ -> error_ program path.name.at "there is no type `%s` here" path.name.name))
  | _ -> ()

type pick =
  | Picked of method_ named
  | Not_there
  | Not_imported of string  (** it is there, but this file doesn't import the trait *)
  | Several of string list

(** The method with this name, as seen from the file [here]. *)
let pick program ~here owner name =
  let all = List.filter (fun (m : method_ named) -> m.called = name && m.is.owner = owner) program.methods in
  let keeps file (m : method_ named) = m.is.keeps = Some file in
  let file_name (m : method_ named) =
    match (m.is.keeps, m.is.file) with
    | Some file, _ | None, Some file -> program.files.(file).name
    | None, None -> "the language"
  in
  if Names.mem name program.files.(here).traits then
    match List.find_opt (keeps here) all with Some m -> Picked m | None -> Not_there
  else
    let is_seen (m : method_ named) =
      match m.is.keeps with
      | None -> true
      | Some trait -> Names.exists (fun _ file -> file = trait) program.files.(here).imports
    in
    match List.partition is_seen all with
    | [ m ], _ -> Picked m
    | [], [] -> Not_there
    | [], hidden :: _ -> Not_imported (file_name hidden)
    | seen, _ -> Several (List.map file_name seen)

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
  | _, Some from when Names.mem from.name (file program from.at).imports ->
      error_ program path.name.at "`%s` exports no `%s`" from.name path.name.name
  | _, Some from -> not_imported program from
  | _ -> error_ program path.name.at "there is no type or choice called `%s`" path.name.name);
  found

(** What is being read: the names from around each function are collected on the way. *)
type reader = {
  program : t;
  mutable uses : Name_set.t;
  mutable elsewhere : (string * string) list;  (** names that have a value somewhere near, and why they have none here *)
}

let rec ty r ?(this = false) (t : ty) =
  let ty = ty r ~this in
  match t.is with
  | Int | Number | String -> ()
  | Named { from = None; name = { name = "This"; _ } } when this -> ()
  | Named path -> (
      match look_up r.program path with
      | Some (Choice { called; _ }) -> error_ r.program t.place "`%s` is a choice, not a type" called
      | _ -> ())
  | Product rows ->
      let row seen = function
        | Keys (key, value) ->
            ty key;
            ty value;
            seen
        | Field { name; ty = t; default; _ } ->
            if List.mem name.name seen then error_ r.program name.at "there are two fields called `%s`" name.name;
            ty t;
            Option.iter (expr r Names.empty) default;
            name.name :: seen
      in
      ignore (List.fold_left row [] rows)
  | Choices all -> List.iter (fun (choice : Syntax.choice) -> Option.iter ty choice.holds) all
  | Either all ->
      let is wanted (t : Syntax.ty) = t.is = wanted in
      (match List.find_opt (is Int) all with
      | Some int when List.exists (is Number) all -> error_ r.program int.place "`Number` takes every `Int` already"
      | _ -> ());
      List.iter ty all
  | Function s -> signature r ~this s

and signature r ?(this = false) { takes; gives; fails; reaches } =
  List.iter (ty r ~this) (takes @ (gives :: Option.to_list fails));
  let reach (name : name) =
    let here = file r.program name.at in
    let is_there =
      List.mem_assoc name.name library || Names.mem name.name here.imports || here.name = name.name
      || match Names.find_opt name.name here.top with Some (Effect _) -> true | _ -> false
    in
    if not is_there then error_ r.program name.at "there is no effect `%s`" name.name
  in
  List.iter reach reaches

(* --- patterns *)

and pattern r ?from scope (p : pattern) : scope =
  match p.takes with
  | Any t ->
      Option.iter (ty r) t;
      scope
  | Named_as (name, t) ->
      Option.iter (ty r) t;
      bind r.program ?from scope name
  | Is_number _ | Is_text _ -> scope
  | Choice_is (path, inside) ->
      let name = path.name.name in
      (match (look_up r.program path, inside) with
      | Some (Choice { is = { holds = Some _; _ }; _ }), None ->
          error_ r.program p.from "`%s` holds a value" name
            ~help:(Printf.sprintf "write `%s -> _` if you don't need it" name)
      | Some (Choice { is = { holds = None; _ }; _ }), Some _ -> error_ r.program p.from "`%s` holds nothing" name
      | Some (Type _), _ ->
          error_ r.program p.from "`%s` is a type, not a choice" name ~help:(Printf.sprintf "write `value: %s`" name)
      | _ -> ());
      Option.fold inside ~none:scope ~some:(pattern r scope)
  | Map_is { slots; others } ->
      let slot (seen, scope) (key, inside) =
        let twice = function
          | At_field name when List.mem (At_field { name with at = p.from }) seen ->
              error_ r.program name.at "`%s` is written twice" name.name
          | (At_number _ | At_text _) when List.exists (same_key key) seen ->
              error r.program p.from "a key is written twice"
          | _ -> ()
        in
        twice key;
        let scope = match key with First key -> pattern r scope key | _ -> scope in
        let key = match key with At_field name -> At_field { name with at = p.from } | key -> key in
        (key :: seen, pattern r scope inside)
      in
      let _, scope = List.fold_left slot ([], scope) slots in
      (match others with Kept name -> bind r.program scope name | None_left | Ignored -> scope)

and same_key a b =
  match (a, b) with At_number a, At_number b -> Q.equal a b | At_text a, At_text b -> a = b | _ -> false

(* --- expressions *)

(** Goes on with other names that have a value [elsewhere]. *)
and telling r elsewhere go =
  let outer = r.elsewhere in
  r.elsewhere <- elsewhere;
  go ();
  r.elsewhere <- outer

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
  | Access (value, name) -> if not (from_file r scope e value name) then expr scope value
  | Call { f; args; _ } -> List.iter (expr scope) (f :: args)
  | Calculate (operator, left, right) ->
      expr scope left;
      expr scope right;
      let safe = match right.it with Number n -> Q.sign n <> 0 | Negate { it = Number n; _ } -> Q.sign n <> 0 | _ -> false in
      let instead word =
        if not safe then
          error r.program right.place "only a written number other than 0 can stand here"
            ~help:(Printf.sprintf "use `a.%s(b)`, which fails if `b` is 0" word)
      in
      (match operator with Divide -> instead "divide" | Remainder -> instead "remainder" | _ -> ())
  | Lookup (a, b) | Compare (_, a, b) | Up_to (a, b) | And (a, b) | Or (a, b) ->
      expr scope a;
      expr scope b
  | Negate value | Not value | Fail value | Pass value | Fits (_, value) -> expr scope value
  | When { ask; branches } ->
      let inside = checks r scope ask in
      branches_ r ~then_:inside ~else_:scope ~with_:scope branches
  | Row { key; value; so_far } ->
      let own = Option.fold so_far ~none:[] ~some:names_in in
      (match key with
      | With_key key -> expr scope key
      | With_name name when Names.mem name.name scope && not (List.mem name.name own) ->
          error_ r.program name.at "a key that comes from a value stands in `[ ]`"
            ~help:(Printf.sprintf "write `[%s] -> ..`. A row with a name of its own needs a new one" name.name)
      | With_name name when so_far = None ->
          error_ r.program name.at "a row with a name needs a `from`"
            ~help:(Printf.sprintf "there may be no rows, and `%s` needs a value then too. A text as the key is written `[\"%s\"]`" name.name name.name)
      | With_name _ -> ());
      telling r [] (fun () -> expr (Option.fold so_far ~none:scope ~some:(pattern r scope)) value)
  | For { loops; ask; carry; branches } ->
      let loop scope ({ key; item; source } : loop) =
        expr scope source;
        pattern r (pattern r scope key) item
      in
      let in_start ({ start; _ } : carry) =
        let of_loop (loop : loop) = names_in loop.key @ names_in loop.item in
        let of_ask check = List.concat_map names_in (Option.to_list check.fits) in
        let names = List.concat_map of_loop loops @ List.concat_map of_ask ask in
        telling r (List.map (fun name -> (name, "a loop starts before its first row, so the start can't use what a row has")) names)
          (fun () -> expr scope start)
      in
      Option.iter in_start carry;
      let row = List.fold_left loop scope loops in
      let own = Option.fold carry ~none:[] ~some:(fun (carry : carry) -> names_in carry.names) in
      let is_own name = (name, Printf.sprintf "every key has its own `%s`, so it only stands after the `->` of a row, as in `all -> %s`" name name) in
      telling r (List.map is_own own) (fun () ->
          let inside = checks r row ask in
          branches_ r ~then_:inside ~else_:row ~with_:scope branches)
  | Function arms ->
      let before = r.uses in
      r.uses <- Name_set.empty;
      List.iter (arm r scope) arms;
      let used = Name_set.filter (fun name -> Names.mem name scope) r.uses in
      Hashtbl.replace r.program.used e.id used;
      r.uses <- Name_set.union before used
  | Block all -> steps r scope all

and name_ r scope e name =
  let here = file r.program e.place in
  let found =
    match Names.find_opt name scope with
    | Some from ->
        r.uses <- Name_set.add name r.uses;
        Some (Local from)
    | None -> (
        match Names.find_opt name here.top with
        | None when name = "assert" -> Some Assert
        | found -> found)
  in
  match found with
  | Some (File _) ->
      error_ r.program e.place "`%s` is a file, not a value" name
        ~help:(Printf.sprintf "name something in it, as in `%s.first`" name)
  | Some found -> Hashtbl.replace r.program.meanings e.id found
  | None ->
      let help =
        match name with
        | _ when List.mem_assoc name r.elsewhere -> List.assoc_opt name r.elsewhere
        | "true" | "false" -> Some "a test succeeds or fails; it gives no value"
        | "if" | "is" | "match" -> Some "a question is written `when count > 0 then .. else ..`"
        | _ when List.mem_assoc name library && not (List.mem name [ "map"; "text"; "number" ]) ->
            Some (Printf.sprintf "write `import %s` at the top of the file" name)
        | _ when Names.mem name here.traits -> Some (Printf.sprintf "call it on a value, `thing.%s()`" name)
        | _ -> None
      in
      error_ r.program e.place "there is nothing called `%s` here" name ?help

(** Whether this is something in another file, such as [stock.total]. *)
and from_file r scope e (value : expr) name =
  let named (from : string) file =
    let other = r.program.files.(file) in
    match Names.find_opt name.name other.top with
    | Some (Value { exported = true; _ } | Effect { exported = true; _ }) as found ->
        Hashtbl.replace r.program.meanings e.id (Option.get found)
    | _ when Names.mem name.name other.traits ->
        error_ r.program name.at "`%s` is a trait" name.name
          ~help:(Printf.sprintf "call it on a value, `thing.%s()`" name.name)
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
and make r e path inside =
  let name = path.name.name in
  let error ?help place = error_ r.program ?help place in
  match look_up r.program path with
  | Some (Choice { is = { holds; _ }; _ } as found) -> (
      Hashtbl.replace r.program.meanings e.id found;
      match (holds, inside) with
      | None, Some _ -> error e.place "`%s` holds nothing, so it stands alone" name
      | Some _, None -> error e.place "`%s` holds a value, so write `%s -> ..`" name name
      | _ -> ())
  | Some (Type { is = { definition; _ }; _ } as found) -> (
      Hashtbl.replace r.program.meanings e.id found;
      match (definition.is, inside) with
      | _, None -> error e.place "`%s` is a type, not a value" name
      | (Choices _ | Either _), Some _ ->
          error e.place "`%s` is one of several things, so it can't be made by its name" name
            ~help:"write the choice or the value itself"
      | _ -> ())
  | _ -> ()

and parts r scope all =
  let part (fields, keys) = function
    | Spread value | Rows value ->
        expr r scope value;
        (fields, keys)
    | Field_is (path, value) ->
        let names = List.map (fun (name : name) -> name.name) path in
        if List.mem names fields then error_ r.program (List.hd path).at "`%s` is written twice" (String.concat "." names);
        expr r scope value;
        (names :: fields, keys)
    | Key_is (key, value) ->
        expr r scope key;
        expr r scope value;
        let written =
          match key.it with
          | Number n -> Some (At_number n)
          | Text [] -> Some (At_text "")
          | Text [ Plain text ] -> Some (At_text text)
          | _ -> None
        in
        (match written with
        | Some key' when List.exists (same_key key') keys -> error r.program key.place "this key is written twice"
        | _ -> ());
        (fields, Option.to_list written @ keys)
  in
  ignore (List.fold_left part ([], []) all)

and checks r scope all =
  let check scope { fits; value } =
    expr r scope value;
    Option.fold fits ~none:scope ~some:(pattern r ~from:value scope)
  in
  List.fold_left check scope all

and branches_ r ~then_ ~else_ ~with_ (all : branches) =
  let branch scope = function Gives value -> expr r scope value | Arms arms -> List.iter (arm r scope) arms in
  Option.iter (branch then_) all.then_;
  Option.iter (branch else_) all.else_;
  let answer { effect_ = { library; called }; arm = one } =
    ignore (effect_of r.program ~report:true library called);
    arm r with_ one
  in
  List.iter answer all.with_

(** The effect that an arm after [with] answers. *)
and effect_of program ?(report = false) (from : name option) (called : name) =
  let here = file program called.at in
  let found =
    match from with
    | None -> Names.find_opt called.name here.top
    | Some from ->
        Option.bind (Names.find_opt from.name here.imports) (fun file ->
            Names.find_opt called.name program.files.(file).top)
  in
  match (found, from) with
  | Some (Effect found), _ -> Some found
  | _, Some from when report && not (Names.mem from.name here.imports) ->
      not_imported program from;
      None
  | _ ->
      if report then error_ program called.at "there is no effect `%s`" called.name;
      None

and arm r scope { at; choices; body; _ } =
  let names scope' = List.filter (fun (name, _) -> not (Names.mem name scope)) (Names.bindings scope') |> List.map fst in
  let all = List.map (fun patterns -> List.fold_left (pattern r) scope patterns) choices in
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

let resolve program (item : item) =
  let r = { program; uses = Name_set.empty; elsewhere = [] } in
  match item.item with
  | Import _ -> ()
  | Type (_, definition) -> ty r definition
  | Trait (_, s) -> signature r ~this:true s
  | Effect (_, s) -> signature r s
  | Value (_, value) | Method { value; _ } -> expr r Names.empty value

(** Finds out what all names mean, or what is wrong with them. *)
let understand program =
  program.methods <-
    List.map
      (fun (owner, called, body) ->
        let at : place = { file = 0; start = 0; stop = 0 } in
        let is = { owner; keeps = None; file = None; is_private = false; body = Built_in body } in
        { called; at; exported = true; is })
      built_in;
  let file number =
    let { items; _ } = program.files.(number) in
    List.iter (add_item program) items;
    List.iter (add_method program) items;
    List.iter (resolve program) items
  in
  List.iter file program.order;
  if Dynarray.is_empty program.errors then Ok program else Error (Dynarray.to_list program.errors)

(** A whole program, ready to be checked, or the errors that stop it. *)
let read ~read path =
  let sources, loaded = load ~read path in
  (sources, Result.bind loaded understand)
