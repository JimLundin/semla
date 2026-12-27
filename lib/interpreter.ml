open Syntax
module Names = Program.Names
module Rows = Value.Rows

exception Failed = Value.Failed

(** A [?] leaves the function, past everything in it that takes care of failures. *)
exception Left of Value.t

(** What a call asks of the world outside. [from] is the place of the call. *)
type _ Effect.t += Reach : { effect_ : signature Program.named; args : Value.t list; from : place } -> Value.t Effect.t

type t = {
  program : Program.t;
  tops : (place, Value.t Lazy.t) Hashtbl.t;  (** the values at the top of all files, by the place of their name *)
  picked : (int * Program.owner * string, Program.pick) Hashtbl.t;  (** the methods found so far, for each file *)
  wait : wait;
}

(** Does a call that something else waits for. A web page has little room for those, so it makes some here. *)
and wait = (unit -> Value.t) -> Value.t

let is_library run (place : place) = (Program.file run.program place).is_library

(** The value at the top of a file whose name stands here. *)
let top_value run at = Lazy.force (Must.find run.tops at ~why:"every name at the top has a value")

(* --- what a value is *)

let rec has_type run (t : ty) (value : Value.t) =
  let has_type = has_type run in
  match (t.is, value) with
  | Int, Number n -> Number.is_whole n
  | Number, Number _ | String, Text _ | Function _, (Function _ | Outside _) -> true
  | Choices _, Choice { of_type; _ } -> Hashtbl.find_opt run.program.inner t.place = Some of_type
  | Either all, _ -> List.exists (fun t -> has_type t value) all
  | Named path, _ -> (
      match (Program.find run.program path, value) with
      | Some (Type { is = { definition = { is = Choices _ | Either _; _ } as definition; _ }; _ }), _ ->
          has_type definition value
      | Some (Type { is = { id; _ }; _ }), Of (other, inside) -> id = other || has_type t inside
      | _ -> false)
  | Product all, Map { fields; rows } ->
      let field = function
        | Field { name; ty; _ } -> Option.fold (Names.find_opt name.name fields) ~none:false ~some:(has_type ty)
        | Keys (key, item) -> Rows.for_all (fun k v -> has_type key k && has_type item v) rows
      in
      let is_open = List.exists (function Keys _ -> true | Field _ -> false) all in
      List.for_all field all
      && Names.cardinal fields = List.length (List.filter (function Field _ -> true | Keys _ -> false) all)
      && (is_open || Rows.is_empty rows)
  | _, Of (_, inside) -> has_type t inside
  | _ -> false

(** The names from around a pattern with its own, if the value fits. *)
let rec bind run env (pattern : pattern) (value : Value.t) =
  let bind = bind run in
  let is_a t = Option.fold t ~none:true ~some:(fun t -> has_type run t value) in
  let only_if fits = if fits then Some env else None in
  match (pattern.takes, value) with
  | Any t, _ -> only_if (is_a t)
  | Named_as (name, t), _ -> if is_a t then Some (Names.add name.name value env) else None
  | _, Of (_, inside) -> bind env pattern inside
  | Is_number n, Number other -> only_if (Q.equal n other)
  | Is_text t, Text other -> only_if (t = other)
  | Choice_is (path, inside), Choice { of_type; number; holds } -> (
      match (Program.find run.program path, inside, holds) with
      | Some (Choice { is; _ }), _, _ when is.of_type <> of_type || is.number <> number -> None
      | _, Some inside, Some value -> bind env inside value
      | _ -> Some env)
  | Map_is { slots; others }, Map { fields; rows } -> (
      let slot found (key, inside) =
        let ( let* ) = Option.bind in
        let* env, fields, rows = found in
        let row key = Option.map (fun value -> (env, value, fields, Rows.remove key rows)) (Rows.find_opt key rows) in
        let* env, value, fields, rows =
          match key with
          | At_field name ->
              let value = Names.find_opt name.name fields in
              Option.map (fun value -> (env, value, Names.remove name.name fields, rows)) value
          | At_number n -> row (Number n)
          | At_text t -> row (Text t)
          | First key ->
              let* first, value = Rows.min_binding_opt rows in
              let* env = bind env key first in
              Some (env, value, fields, Rows.remove first rows)
        in
        let* env = bind env inside value in
        Some (env, fields, rows)
      in
      match (List.fold_left slot (Some (env, fields, rows)) slots, others) with
      | None, _ -> None
      | Some (env, fields, rows), None_left -> if Names.is_empty fields && Rows.is_empty rows then Some env else None
      | Some (env, _, _), Ignored -> Some env
      | Some (env, fields, rows), Kept name -> Some (Names.add name.name (Value.Map { fields; rows }) env))
  | _ -> None

let bind_all run env patterns values =
  List.fold_left2
    (fun env pattern value -> Option.bind env (fun env -> bind run env pattern value))
    (Some env) patterns values

(** The arm that takes these values. One with [...] only gets what the others leave. *)
let choose run env (arms : arm list) values =
  let fits (arm : arm) =
    let env =
      if arm.choices = [] then Some env else List.find_map (fun all -> bind_all run env all values) arm.choices
    in
    Option.map (fun env -> (env, arm.body)) env
  in
  let rest, others = List.partition (fun (arm : arm) -> arm.rest) arms in
  match List.find_map fits (others @ rest) with
  | Some found -> found
  | None -> Value.impossible "a value that no arm takes"

(** The method that belongs to a value, and the value as that method gets it. A [Shelf] can do what its map can. *)
let rec method_of run (name : name) (value : Value.t) : Program.method_ * Value.t =
  let here = name.at.file in
  let pick owner =
    let key = (here, owner, name.name) in
    match Hashtbl.find_opt run.picked key with
    | Some found -> found
    | None ->
        let found = Program.pick run.program ~here owner name.name in
        Hashtbl.replace run.picked key found;
        found
  in
  let owner : Program.owner =
    match value with
    | Of (id, _) | Choice { of_type = id; _ } -> A id
    | Map _ -> Maps
    | Text _ -> Texts
    | Number _ -> Numbers
    | Function _ | Outside _ -> Value.impossible "a method of a function"
  in
  match (pick owner, value) with
  | Picked found, _ -> (found.is, value)
  | _, Of (_, inside) -> method_of run name inside
  | _ -> Value.impossible ("a value without the method " ^ name.name)

(* --- operators *)

let nothing_fits () = raise (Failed Value.nothing)

let calculate operator a b =
  match operator with
  | Add -> Q.add a b
  | Subtract -> Q.sub a b
  | Multiply -> Q.mul a b
  | Divide -> Q.div a b
  | Remainder -> Number.remainder a b

let holds comparison order =
  match comparison with
  | Equal -> order = 0
  | Not_equal -> order <> 0
  | Less -> order < 0
  | Greater -> order > 0
  | Less_or_equal -> order <= 0
  | Greater_or_equal -> order >= 0

(** A map is held in memory as a whole. *)
let longest = 10_000_000

let up_to place a b =
  let count = Q.sub b a in
  if Q.compare count (Q.of_int longest) > 0 then
    Diagnostic.error place (Printf.sprintf "%d numbers are the most that `..` makes" longest);
  let number at = Value.Number (Q.add a (Q.of_int at)) in
  Value.numbered (List.init (max 0 (Q.to_int count)) number)

(** Puts a row in a map that doesn't have its key yet. *)
let add_row run place rows key value =
  if Rows.mem key rows then
    Diagnostic.error place (Printf.sprintf "the key %s is already taken" (Value.write run.program key));
  Rows.add key value rows

(** Changes a field, or something deeper. *)
let rec change path new_ (value : Value.t) : Value.t =
  match (path, value) with
  | [], _ -> new_
  | _, Of (id, value) -> Of (id, change path new_ value)
  | (name : name) :: path, Map { fields; rows } ->
      let inside =
        if path = [] then new_
        else change path new_ (Must.some (Names.find_opt name.name fields) ~why:"the field is there")
      in
      Map { fields = Names.add name.name inside fields; rows }
  | _ -> Value.impossible "a field of something without fields"

(* --- expressions *)

(** With [last], nothing in the function has anything left to do after this, so a call takes the place of the function.
    Then a failure of that call goes to whoever waits for the function. *)
let rec eval run ?(last = false) env (e : expr) : Value.t =
  let value = eval run env in
  let number e = Value.number (value e) in
  match e.it with
  | Number n -> Number n
  | Text pieces ->
      let piece = function
        | Plain text -> text
        | Hole { value = e; as_data = true } -> Value.write run.program (value e)
        | Hole { value = e; as_data = false } -> Value.show (value e)
      in
      Text (String.concat "" (List.map piece pieces))
  | Name name -> (
      match Program.meaning run.program e with
      | Some (Local _) -> Must.some (Names.find_opt name env) ~why:"the name stands around it"
      | meaning -> top run meaning)
  | Make (_, inside) -> make run (Program.meaning run.program e) (Option.map value inside)
  | Record all -> record run env all
  | Access (inside, name) -> (
      match Program.meaning run.program e with
      | None -> (
          match Value.plain (value inside) with
          | Map { fields; _ } -> Must.some (Names.find_opt name.name fields) ~why:"the field is there"
          | _ -> Value.impossible "a field of something without fields")
      | meaning -> top run meaning)
  | Call { f; args; _ } -> (
      match (Program.meaning run.program f, f.it, args) with
      | Some Assert, _, [ test ] -> check run env test
      | None, Access (first, name), _ -> (
          let first = value first in
          let args = List.map value args in
          let found, first = method_of run name first in
          match found.body with
          | Built_in f -> built_in e.place f (first :: args)
          | Written f -> call run ~last e.place (eval run Names.empty f) (first :: args))
      | _ ->
          let f = value f in
          call run ~last e.place f (List.map value args))
  | Lookup (map, key) -> (
      let rows = Value.rows (value map) in
      match Rows.find_opt (value key) rows with Some found -> found | None -> nothing_fits ())
  | Negate e -> Number (Q.neg (number e))
  | Calculate (operator, a, b) ->
      let a = number a in
      Number (calculate operator a (number b))
  | Compare (comparison, a, b) ->
      let a = value a in
      if holds comparison (Value.compare a (value b)) then a else nothing_fits ()
  | Up_to (a, b) ->
      let a = number a in
      up_to e.place a (number b)
  | Not test -> ( match value test with _ -> nothing_fits () | exception Failed _ -> Value.nothing)
  | And (a, b) ->
      let (_ : Value.t) = value a in
      eval run ~last env b
  | Or (a, b) -> ( match value a with found -> found | exception Failed _ -> eval run ~last env b)
  | Fits (pattern, e) ->
      let found = value e in
      if bind run env pattern found = None then nothing_fits () else found
  | Fail reason -> raise (Left (value reason))
  | Pass ({ it = Call _; _ } as call) when last -> eval run ~last env call
  | Pass e -> ( try value e with Failed reason -> raise (Left reason))
  | When { ask; branches = { then_; else_; with_ } } -> (
      match answering run env with_ (fun () -> question run env ask) with
      | inside, found -> branch run ~last inside found (Option.value then_ ~default:(Arms []))
      | exception Failed reason -> Option.fold else_ ~none:Value.nothing ~some:(branch run ~last env reason))
  | For { loops; ask; carry; branches } -> loop run env e.place loops ask carry branches
  | Row { key; value = item; so_far } -> (
      let key = match key with With_key key -> Either.Left (value key) | With_name name -> Either.Right name.name in
      let item : Value.t =
        match so_far with
        | None -> value item
        (* The loop knows what this key has so far. *)
        | Some names ->
            Function
              { arms = [ { at = names.from; rest = false; choices = [ [ names ] ]; body = item } ]; around = env }
      in
      match key with Left key -> Value.of_rows (Rows.singleton key item) | Right name -> Value.record [ (name, item) ])
  | Function arms -> Function { arms; around = env }
  | Block all -> steps run ~last env all

(** Something at the top of a file. *)
and top run : Program.meaning option -> Value.t = function
  | Some (Value { at; _ }) -> top_value run at
  | Some (Effect effect_) -> Outside effect_
  | _ -> Value.impossible "a name without a value"

and steps run ~last env = function
  | [] -> Value.nothing
  | [ (Do e | Let (_, e)) ] -> eval run ~last env e
  | Do e :: rest ->
      let (_ : Value.t) = eval run env e in
      steps run ~last env rest
  | Let (pattern, e) :: rest -> (
      match bind run env pattern (eval run env e) with
      | Some env -> steps run ~last env rest
      | None -> Value.impossible "a value that doesn't fit its pattern")

(** [assert] is a mistake in the program if the test fails. *)
and check run env (test : expr) =
  match eval run env test with
  | _ -> Value.nothing
  | exception Failed reason -> Diagnostic.error test.place ("this isn't so" ^ because run reason)

and because run reason =
  if Value.compare reason Value.nothing = 0 then "" else ", because of " ^ Value.write run.program reason

(* --- making values *)

(** A type or a choice with what it holds. *)
and make run (meaning : Program.meaning option) inside : Value.t =
  match (meaning, inside) with
  | Some (Choice { is = { of_type; number; holds }; _ }), _ ->
      let fill value = Option.fold holds ~none:value ~some:(fun holds -> with_defaults run holds value) in
      Choice { of_type; number; holds = Option.map fill inside }
  | Some (Type { is = { id; definition }; _ }), Some value ->
      (* What is made from another type with a name can still do what that one can. *)
      let value = match definition.is with Named _ -> value | _ -> Value.plain value in
      Of (id, with_defaults run definition value)
  | _ -> Value.impossible "something made from a name without a type"

(** Adds the fields that were left out. *)
and with_defaults run (definition : ty) (value : Value.t) =
  match (definition.is, value) with
  | Product all, Map { fields; rows } ->
      let add fields = function
        | Field { name; default = Some default; _ } when not (Names.mem name.name fields) ->
            Names.add name.name (eval run Names.empty default) fields
        | _ -> fields
      in
      Value.Map { fields = List.fold_left add fields all; rows }
  | _ -> value

(** What is written out wins over [...], and a later [...] wins over an earlier one. *)
and record run env all =
  let value = eval run env in
  let part (spread, written, changes) = function
    | Field_is (path, e) -> (spread, written, (path, value e) :: changes)
    | Key_is (key, e) ->
        let place = key.place in
        let key = value key in
        (spread, add_row run place written key (value e), changes)
    | Rows e -> (
        match value e with
        | Map more ->
            let fields, rows = spread in
            let add key item rows = add_row run e.place rows key item in
            ( (Names.union (fun _ _ field -> Some field) fields more.fields, rows),
              Rows.fold add more.rows written,
              changes )
        | _ -> Value.impossible "a loop that gives no map")
    | Spread e -> (
        let later _ _ value = Some value in
        match (spread, Value.plain (value e)) with
        | (fields, rows), Map more ->
            ((Names.union later fields more.fields, Rows.union later rows more.rows), written, changes)
        | _ -> Value.impossible "a spread of something that is no map")
  in
  let (fields, rows), written, changes = List.fold_left part ((Names.empty, Rows.empty), Rows.empty, []) all in
  let whole = Value.Map { fields; rows = Rows.union (fun _ _ value -> Some value) rows written } in
  List.fold_left (fun whole (path, value) -> change path value whole) whole (List.rev changes)

(* --- calls *)

and call run ~last place (f : Value.t) args =
  match f with
  | Outside effect_ -> Effect.perform (Reach { effect_; args; from = place })
  | Function { arms; around } when last -> body run around arms args
  | Function { arms; around } -> (
      try run.wait (fun () -> body run around arms args) with
      | Left reason -> raise (Failed reason)
      | Stack_overflow ->
          Diagnostic.error place "too many calls are waiting for each other"
            ~help:"does this function ever stop calling itself? A call on the last line can go on forever"
      | Diagnostic.Error error when is_library run error.place && not (is_library run place) ->
          (* Whoever called the library made the mistake. *)
          raise (Diagnostic.Error { error with place; help = None }))
  | _ -> Value.impossible "a call of something that is no function"

and body run around arms args =
  let env, e = choose run around arms args in
  eval run ~last:true env e

and built_in place f args =
  try Built_in.call f args with Built_in.Wrong { message; help } -> Diagnostic.error place message ?help

(* --- when and for *)

(** The names that the parts of a question give, and the value of the last one. *)
and question run env ask =
  let one (env, _) { fits; value } =
    let found = eval run env value in
    match fits with
    | None -> (env, found)
    | Some pattern -> ( match bind run env pattern found with Some env -> (env, found) | None -> nothing_fits ())
  in
  List.fold_left one (env, Value.nothing) ask

and branch run ~last env found = function
  | Gives e -> eval run ~last env e
  | Arms [] -> found
  | Arms arms ->
      let env, e = choose run env arms [ found ] in
      eval run ~last env e

(** Runs something, and answers what it asks the world outside. What has no arm here goes on outwards. *)
and answering : 'a. t -> Value.t Names.t -> answer list -> (unit -> 'a) -> 'a =
 fun run env with_ go ->
  let arms_for (effect_ : signature Program.named) =
    let is_for { effect_ = { library; called }; _ } =
      match Program.effect_of run.program library called with
      | Some other -> Program.same_effect effect_ other
      | None -> false
    in
    List.filter is_for with_ |> List.map (fun (answer : answer) -> answer.arm)
  in
  if with_ = [] then go ()
  else
    match go () with
    | result -> result
    | effect Reach { effect_; args; _ }, k when arms_for effect_ <> [] -> (
        match (body run env (arms_for effect_) args : Value.t) with
        | answer -> Effect.Deep.continue k answer
        (* A [?] in the arm fails the call that asked. *)
        | exception (Left reason | Failed reason) -> Effect.Deep.discontinue k (Failed reason))

and loop run env place loops ask carry ({ then_; else_; with_ } as branches) =
  let start = Option.map (fun carry -> eval run env carry.start) carry in
  let fields =
    ref
      (match start with
      | Some start -> Names.of_list (List.map (fun n -> (n, start)) (row_names branches))
      | None -> Names.empty)
  in
  let rows = ref Rows.empty in
  (* What a row gives with [from] is a function of what its key has so far. *)
  let next so_far (item : Value.t) =
    match item with
    | Function { arms; around } ->
        let env, e = choose run around arms [ so_far ] in
        eval run env e
    | _ -> Value.impossible "a row that doesn't know what is there so far"
  in
  let add_field name item =
    let so_far = Must.some (Names.find_opt name !fields) ~why:"every row with a name has a start" in
    fields := Names.add name (next so_far item) !fields
  in
  let add_item key item =
    rows :=
      match start with
      | None -> add_row run place !rows key item
      | Some start -> Rows.add key (next (Option.value (Rows.find_opt key !rows) ~default:start) item) !rows
  in
  let add : Value.t -> unit = function
    | Map more ->
        Names.iter add_field more.fields;
        Rows.iter add_item more.rows
    | _ -> ()
  in
  let ask_for env go = answering run env with_ go in
  let row outer as_it_was =
    match ask_for env (fun () -> question run outer ask) with
    | inside, found -> add (Option.fold then_ ~none:as_it_was ~some:(branch run ~last:false inside found))
    | exception Failed reason -> Option.iter (fun else_ -> add (branch run ~last:false outer reason else_)) else_
  in
  let rec through inside as_it_was = function
    | [] -> row inside as_it_was
    | { key; item; source } :: rest ->
        let one k value =
          let names = Option.bind (bind run inside key k) (fun names -> bind run names item value) in
          Option.iter (fun names -> through names (Value.of_rows (Rows.singleton k value)) rest) names
        in
        Rows.iter one (Value.rows (ask_for env (fun () -> eval run inside source)))
  in
  through env Value.nothing loops;
  Value.Map { fields = !fields; rows = !rows }

(* --- whole programs *)

type outcome = (unit, Diagnostic.t) result

(** Works out the values at the top of all files, in order, so that every one is there from the start. *)
let start ?(wait : wait = fun go -> go ()) (program : Program.t) =
  (* A stack without end takes a long time to fill, since the garbage collector goes through all of it. *)
  Gc.set { (Gc.get ()) with stack_limit = 10_000_000; minor_heap_size = 1_000_000 };
  let run = { program; tops = Hashtbl.create 64; picked = Hashtbl.create 64; wait } in
  let items = List.concat_map (fun file -> program.files.(file).items) program.order in
  let add (item : item) =
    match item.item with Value (name, e) -> Hashtbl.replace run.tops name.at (lazy (eval run Names.empty e)) | _ -> ()
  in
  List.iter add items;
  run

(** Does something that is a part of the program, with the world around it. [what] and [place] tell what it is. *)
let within run (world : World.t) ~what place go : outcome =
  let failed reason = Error (Diagnostic.make place (Printf.sprintf "%s failed%s" what (because run reason))) in
  let ask (effect_ : signature Program.named) args from =
    let file = Program.file run.program effect_.at in
    if file.is_library then World.reach world ~file:file.name ~name:effect_.called args
    else Diagnostic.error from (Printf.sprintf "nothing answers `%s!`" effect_.called)
  in
  match go () with
  | _ -> Ok ()
  | effect Reach { effect_; args; from }, k -> (
      match ask effect_ args from with
      | answer -> Effect.Deep.continue k answer
      | exception Built_in.Wrong { message; help } ->
          Effect.Deep.discontinue k (Diagnostic.Error (Diagnostic.make from message ?help))
      | exception other -> Effect.Deep.discontinue k other)
  | exception (Failed reason | Left reason) -> failed reason
  | exception Diagnostic.Error error -> Error error
  | exception World.Ended -> Ok ()

let work_out_values run world =
  let value outcome (item : item) =
    match (outcome, item.item) with
    | Ok (), Value (name, _) ->
        within run world ~what:(Printf.sprintf "`%s`" name.name) name.at (fun () -> top_value run name.at)
    | _ -> outcome
  in
  let items = List.concat_map (fun file -> run.program.files.(file).items) run.program.order in
  List.fold_left value (Ok ()) items

let call_top run world (name : name) =
  within run world ~what:(Printf.sprintf "`%s`" name.name) name.at (fun () ->
      call run ~last:false name.at (top_value run name.at) [])

let run ?wait (program : Program.t) world : outcome =
  let main = Program.main_file program in
  match Names.find_opt "main" main.top with
  | Some (Value { called; at; _ }) ->
      let run = start ?wait program in
      Result.bind (work_out_values run world) (fun () -> call_top run world { name = called; at })
  | _ ->
      let place : place = { file = Must.last program.order ~why:"a program has a file"; start = 0; stop = 0 } in
      Error (Diagnostic.make place "this file has no `main`" ~help:"a program starts with `export main = () => ..`")

let test program world : ((string * outcome) list, Diagnostic.t) result =
  let run = start program in
  let one (item : item) =
    match item.item with
    | Value (name, _) when Program.is_start name.name && name.name <> "main" -> Some (name.name, call_top run world name)
    | _ -> None
  in
  Result.map (fun () -> List.filter_map one (Program.main_file program).items) (work_out_values run world)
