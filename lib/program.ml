open Syntax
module Names = Map.Make (String)
module Name_set = Set.Make (String)

type built_in =
  | Take
  | Put
  | Remove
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

type owner = Maps | Texts | Numbers | A of int

let built_in =
  [
    (Maps, "take", Take);
    (Maps, "put", Put);
    (Maps, "remove", Remove);
    (Texts, "len", Len);
    (Texts, "split", Split);
    (Texts, "chars", Chars);
    (Texts, "contains", Contains);
    (Texts, "to_int", To_int);
    (Texts, "to_number", To_number);
    (Numbers, "divide", Divide);
    (Numbers, "remainder", Remainder);
    (Numbers, "round", Round);
    (Numbers, "abs", Abs);
  ]

type 'a named = { called : string; at : place; exported : bool; is : 'a }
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
  | Several_choices of choice named list  (** two types have a choice with this name *)
  | Assert

type file = {
  name : string;  (** as it is imported *)
  items : item list;
  is_library : bool;
  imports : int Names.t;  (** the files that it imports whole *)
  sources_of : int Names.t;  (** and these too, if only some names are imported *)
  mutable top : meaning Names.t;
  mutable traits : signature named Names.t;
  mutable picked_traits : int list Names.t;  (** the traits that are imported by their name, and their files *)
}

type t = {
  sources : Source.t array;
  files : file array;  (** a place in here is that of a [Source.place] *)
  order : int list;  (** each file after those that it imports, so the last one is what was asked for *)
  types : type_ named Dynarray.t;
  fronts : (place, meaning) Hashtbl.t;  (** what stands in front of a method, which knows its type *)
  mutable methods : method_ named list;
  meanings : (int, meaning) Hashtbl.t;  (** of every expression that is a name *)
  used : (int, Name_set.t) Hashtbl.t;  (** the names from around it that a function uses *)
  errors : Diagnostic.t Dynarray.t;
}

let file program (place : place) = program.files.(place.file)
let main_file program = program.files.(Must.last program.order ~why:"a program has a file")
let is_start name = name = "main" || String.starts_with ~prefix:"test_" name
let meaning program (e : expr) = Hashtbl.find_opt program.meanings e.id
let same_effect (a : signature named) (b : signature named) = a.at = b.at

(** Whether some file of the program can write it without the name of its file. *)
let has_short_name program (effect_ : signature named) =
  let names_it file =
    match Names.find_opt effect_.called file.top with
    | Some (Effect found) -> (not file.is_library) && same_effect found effect_
    | _ -> false
  in
  Array.exists names_it program.files

let effect_name program (effect_ : signature named) =
  if has_short_name program effect_ then effect_.called else (file program effect_.at).name ^ "." ^ effect_.called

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
        let empty = Names.empty in
        Hashtbl.replace files number
          { name; items; is_library; imports; sources_of; top = empty; traits = empty; picked_traits = empty };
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
      | (Import name | Import_from (name, _)) when Names.mem name.name imports -> imports
      | Import name | Import_from (name, _) -> (
          let folder = Filename.dirname path in
          let beside = name.name ^ ".fri" in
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
          fronts = Hashtbl.create 16;
          methods = [];
          meanings = Hashtbl.create 1024;
          used = Hashtbl.create 64;
          errors = Dynarray.create ();
        } )

(* --- the names at the top of a file *)

let find program (path : path) =
  let here = file program path.name.at in
  let named (file : file) = Names.find_opt path.name.name file.top in
  match (Hashtbl.find_opt program.fronts path.name.at, path.from) with
  | (Some _ as found), _ -> found
  | None, None -> named here
  | None, Some from -> (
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

let add_type program ~exported (name : name) (definition : ty) =
  let id = Dynarray.length program.types in
  let made = { called = name.name; at = name.at; exported; is = { id; definition } } in
  Dynarray.add_last program.types made;
  add_top program name (Type made);
  let choice number (choice : Syntax.choice) =
    let is = { of_type = id; number; holds = choice.holds } in
    add_top program choice.name (Choice { called = choice.name.name; at = choice.name.at; exported; is })
  in
  List.iteri choice (choices_of definition)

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
      match (Names.find_opt name.name other.traits, with_capital program file name.name) with
      | Some { exported = true; _ }, _ ->
          let before = Option.value (Names.find_opt name.name here.picked_traits) ~default:[] in
          here.picked_traits <- Names.add name.name (file :: before) here.picked_traits
      | _, Some effect_ ->
          error_ program name.at "an effect starts with a capital" ~help:(Printf.sprintf "write `%s!`" effect_.called)
      | _ -> error_ program name.at "`%s` exports no `%s`" from.name name.name)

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
  | Type (name, definition, _) -> add_type program ~exported:item.exported name definition
  | Trait (name, signature) ->
      let file = file program name.at in
      if Names.mem name.name file.traits then error_ program name.at "there are two traits called `%s`" name.name;
      file.traits <- Names.add name.name (named name signature) file.traits
  | Effect (name, signature) -> add_top program name (Effect (named name signature))
  | Value (name, value) -> add_top program name (Value (named name value))
  | More _ -> ()

(* --- methods *)

let has_label (definition : ty) name =
  List.exists (fun (label : label) -> label.name.name = name) (labels_of definition)

(** The files with a trait of this name that a file can see. *)
let files_with_trait program ~here name =
  let file = program.files.(here) in
  let whole = List.map snd (Names.bindings file.imports) in
  let is_exported other =
    match Names.find_opt name program.files.(other).traits with Some trait -> trait.exported | None -> false
  in
  let own = if Names.mem name file.traits then [ here ] else [] in
  let picked = Option.value (Names.find_opt name file.picked_traits) ~default:[] in
  List.sort_uniq Int.compare (own @ picked @ List.filter is_exported whole)

(** What stands in front of a method belongs to its type, also if another type has a choice with the same name. *)
let add_front program (type_ : type_ named) (front : pattern) =
  match front.takes with
  | Choice_is (({ name = { name; at }; _ } as path), _) -> (
      let is_named (other : type_ named) = other.is.id = type_.is.id in
      let rec number at = function
        | (choice : Syntax.choice) :: _ when choice.name.name = name -> Some (at, choice)
        | _ :: rest -> number (at + 1) rest
        | [] -> None
      in
      match (find program path, number 0 (choices_of type_.is.definition)) with
      | Some (Type found), _ when is_named found -> ()
      | _, Some (number, choice) ->
          let is = { of_type = type_.is.id; number; holds = choice.holds } in
          let found = { called = name; at = choice.name.at; exported = type_.exported; is } in
          Hashtbl.replace program.fronts at (Choice found)
      | _ ->
          let what = if choices_of type_.is.definition = [] then "isn't" else "is no choice of" in
          error_ program front.from "`%s` %s `%s`" name what type_.called
            ~help:"a method starts with a value of its type, or with a name for it")
  | _ -> ()

let add_method program owner ~is_beside (method_ : Syntax.method_) =
  let { name; value; is_private } = method_ in
  let place = name.at in
  let here = file program place in
  let is_free = here.is_library in
  let keeps =
    match files_with_trait program ~here:place.file name.name with
    | [ file ] -> Some file
    | [] ->
        if not (is_beside || is_free) then
          error_ program place "`%s` is no trait in this file, and the type isn't from here" name.name
            ~help:(Printf.sprintf "write a function, or a trait first: `export %s: This => ..`" name.name);
        None
    | files ->
        let names = List.map (fun file -> "`" ^ program.files.(file).name ^ "`") files in
        error_ program place "`%s` is a trait in %s, and a method can only be one of them" name.name
          (String.concat " and " names) ~help:"write this method in a file that imports only one of them";
        None
  in
  (match keeps with
  | Some file when (not is_beside) && file <> place.file ->
      error_ program place "this file has neither the type nor the trait `%s`" name.name
        ~help:(Printf.sprintf "write it in `%s`, make a type of your own, or send a function" program.files.(file).name)
  | _ -> ());
  let is_same (other : method_ named) =
    other.called = name.name && other.is.owner = owner && other.is.keeps = keeps && other.is.file = Some place.file
  in
  if List.exists is_same program.methods then error_ program place "this type already has a method `%s`" name.name;
  let is = { owner; keeps; file = Some place.file; is_private; body = Written value } in
  program.methods <- program.methods @ [ { called = name.name; at = place; exported = true; is } ]

(** What stands before the dot in each arm. *)
let fronts (method_ : Syntax.method_) =
  let of_arm arm = List.filter_map (fun patterns -> List.nth_opt patterns 0) arm.choices in
  match method_.value.it with Function arms -> List.concat_map of_arm arms | _ -> []

let add_methods program (item : item) =
  let of_type (type_ : type_ named) ~is_beside methods =
    let one (method_ : Syntax.method_) =
      List.iter (add_front program type_) (fronts method_);
      if has_label type_.is.definition method_.name.name then
        error_ program method_.name.at "`%s` already has a label `%s`" type_.called method_.name.name;
      add_method program (A type_.is.id) ~is_beside method_
    in
    List.iter one methods
  in
  match item.item with
  | Type (name, _, methods) -> (
      match Names.find_opt name.name (file program name.at).top with
      | Some (Type found) -> of_type found ~is_beside:true methods
      | _ -> ())
  | More (owner, methods) -> (
      let everywhere owner =
        let front (p : pattern) =
          match p.takes with
          | Any _ | Named_as _ -> ()
          | _ -> error_ program p.from "a name stands in front of this method"
        in
        List.iter (fun m -> List.iter front (fronts m)) methods;
        List.iter (add_method program owner ~is_beside:false) methods
      in
      match owner with
      | Every_map when (file program item.place).is_library -> everywhere Maps
      | Every_map ->
          error_ program item.place "`Map` is no type, so it can't get methods"
            ~help:"give your map a type of its own, as in `Shelf: String => Int ? with { .. }`, or write a function"
      | Every_text -> everywhere Texts
      | Every_number -> everywhere Numbers
      | Of path -> (
          match find program path with
          | Some (Type found) when found.at.file = item.place.file ->
              error_ program path.name.at "the methods of `%s` stand where it is written" found.called
                ~help:(Printf.sprintf "write `%s: .. with { .. }`" found.called)
          | Some (Type found) -> of_type found ~is_beside:false methods
          | _ -> error_ program path.name.at "there is no type `%s` here" path.name.name))
  | _ -> ()

type pick =
  | Picked of method_ named
  | Not_there
  | Not_imported of string  (** it is there, but this file doesn't import the trait *)
  | Several of string list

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
      match m.is.keeps with None -> true | Some trait -> List.mem trait (files_with_trait program ~here name)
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

let rec ty r ?(this = false) (t : ty) =
  let ty = ty r ~this in
  match t.is with
  | Int | Number | String -> ()
  | Named { from = None; name = { name = "This"; _ } } when this -> ()
  | Named path -> (
      match look_up r.program path with
      | Some (Choice { called; _ }) -> error_ r.program t.place "`%s` is a choice, not a type" called
      | _ -> ())
  | Product _ | Rows _ -> (
      let label seen ({ name; ty = t; default; _ } : label) =
        if List.mem name.name seen then error_ r.program name.at "there are two labels called `%s`" name.name;
        ty t;
        Option.iter (expr r Names.empty) default;
        name.name :: seen
      in
      let (_ : string list) = List.fold_left label [] (labels_of t) in
      match t.is with
      | Rows { written; open_; _ } ->
          let one seen ((key : expr), t) =
            if List.exists (same_literal key) seen then error_ r.program key.place "this key is written twice";
            ty t;
            key :: seen
          in
          let (_ : expr list) = List.fold_left one [] written in
          Option.iter ty open_
      | _ -> ())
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
  let reach path =
    let (_ : signature named option) = effect_of r.program path in
    ()
  in
  List.iter reach reaches

(* --- patterns *)

and pattern r ?from scope (p : pattern) : scope =
  match p.takes with
  | Any t ->
      Option.iter (fun t -> ty r t) t;
      scope
  | Named_as (name, t) ->
      Option.iter (fun t -> ty r t) t;
      bind r.program ?from scope name
  | Is_number _ | Is_text _ -> scope
  | Choice_is (path, inside) ->
      let name = path.name.name in
      (match (look_up r.program path, inside) with
      | Some (Choice { is = { holds = Some _; _ }; _ }), None ->
          error_ r.program p.from "`%s` holds a value" name
            ~help:(Printf.sprintf "write `%s(_)` if you don't need it" name)
      | Some (Choice { is = { holds = None; _ }; _ }), Some _ -> error_ r.program p.from "`%s` holds nothing" name
      | Some (Type { is = { definition; _ }; _ }), inside when choices_of definition <> [] || inside = None ->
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
  | Calculate (operator, left, right) -> (
      expr scope left;
      expr scope right;
      let safe =
        match right.it with Number n -> Q.sign n <> 0 | Negate { it = Number n; _ } -> Q.sign n <> 0 | _ -> false
      in
      match operator with
      | Divide when not safe ->
          error r.program right.place "only a written number other than 0 can stand here"
            ~help:"use `a.divide(b)`, which fails if `b` is 0"
      | _ -> ())
  | Compare (_, a, b) | Up_to (a, b) | And (a, b) | Or (a, b) ->
      expr scope a;
      expr scope b
  | Negate value | Not value | Fail value | Pass value | Fits (_, value) -> expr scope value
  | If { test; then_; else_ } -> List.iter (expr scope) (test :: then_ :: Option.to_list else_)
  | Match { ask; answers; failures; effects } ->
      expr scope ask;
      List.iter (arm r scope) (answers @ failures);
      let answer { effect_; arm = one } =
        let (_ : signature named option) = effect_of r.program effect_ in
        arm r scope one
      in
      List.iter answer effects
  | Function arms ->
      let before = r.uses in
      r.uses <- Name_set.empty;
      List.iter (arm r scope) arms;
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
    | None -> ( match Names.find_opt name here.top with None when name = "assert" -> Some Assert | found -> found)
  in
  match found with
  | Some (File _) ->
      error_ r.program e.place "`%s` is a file, not a value" name
        ~help:(Printf.sprintf "name something in it, as in `%s.first`" name)
  | Some found -> Hashtbl.replace r.program.meanings e.id found
  | None ->
      let help =
        match name with
        | "true" | "false" -> Some "a test succeeds or fails; it gives no value"
        | _ when List.mem_assoc name library && not (List.mem name [ "map"; "text"; "number" ]) ->
            Some (Printf.sprintf "write `import %s` at the top of the file" name)
        | _ when Names.mem name here.traits -> Some (Printf.sprintf "call it on a value, `thing.%s()`" name)
        | _ -> None
      in
      error_ r.program e.place "there is nothing called `%s` here" name ?help

(** Whether this is something in another file, such as [stock.total]. *)
and from_file r scope (e : expr) (value : expr) (name : name) =
  let named (from : string) file =
    let other = r.program.files.(file) in
    match Names.find_opt name.name other.top with
    | Some (Value { exported = true; _ } as found) -> Hashtbl.replace r.program.meanings e.id found
    | _ when Names.mem name.name other.traits ->
        error_ r.program name.at "`%s` is a trait" name.name
          ~help:(Printf.sprintf "call it on a value, `thing.%s()`" name.name)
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
      match (definition.is, inside) with
      | _, None -> error e.place "`%s` is a type, not a value" name
      | Choices _, Some _ ->
          error e.place "`%s` is one of its choices, so it can't be made by its name" name
            ~help:"write the choice itself"
      | _ -> ())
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

and effect_of program ({ from; name } as path) =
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

let resolve program (item : item) =
  let r = { program; uses = Name_set.empty } in
  let methods = List.iter (fun (m : Syntax.method_) -> expr r Names.empty m.value) in
  match item.item with
  | Import _ | Import_from _ -> ()
  | Type (_, definition, more) ->
      ty r definition;
      methods more
  | More (_, more) -> methods more
  | Trait (_, s) -> signature r ~this:true s
  | Effect (_, s) -> signature r s
  | Value (_, value) -> expr r Names.empty value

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
    List.iter (add_methods program) items;
    List.iter (resolve program) items
  in
  List.iter file program.order;
  if Dynarray.is_empty program.errors then Ok program else Error (Dynarray.to_list program.errors)

let read ~read path =
  let sources, loaded = load ~read path in
  (sources, Result.bind loaded understand)
