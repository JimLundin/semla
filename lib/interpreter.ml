open Syntax
module Names = Program.Names
module Rows = Value.Rows

exception Failed = Value.Failed

(** A [?] leaves the function, past everything in it that takes care of failures. *)
exception Left of Value.t

(** What a call asks of the world outside. [from] is the place of the call. *)
type _ Effect.t +=
  | Reach : { effect_ : Program.effect_ Program.named; args : Value.t list; from : place } -> Value.t Effect.t

(* One bucket per resolved head. Rows in a bucket can still differ inside a payload. *)
type head = Nominal of int | Tag of int * int | Amount of string | Words of string | Structural

module Heads = Map.Make (struct
  type t = head

  let compare = Stdlib.compare
end)

type row = pattern list * expr
type table = { branches : row list Heads.t; remainder : arm option }

type t = {
  program : Program.t;
  tops : (place, Value.t Lazy.t) Hashtbl.t;  (** the values at the top of all files, by the place of their name *)
  fills : (Program.owner * string, Program.fill option) Hashtbl.t;  (** the labels looked up so far *)
  dispatch : (place, table) Hashtbl.t;
  wait : wait;
}

(** Does a call that something else waits for. A web page has little room for those, so it makes some here. *)
and wait = (unit -> Value.t) -> Value.t

let is_library run (place : place) = (Program.file run.program place).is_library

(** The value at the top of a file whose name stands here. *)
let top_value run at = Lazy.force (Must.find run.tops at ~why:"every name at the top has a value")

(* --- what a value is *)

(** What was made with the name of this type. *)
let rec made_with id : Value.t -> Value.t option = function
  | Of (other, inside) when other = id -> Some inside
  | Of (_, inside) -> made_with id inside
  | _ -> None

(** The names from around a pattern with its own, if the value fits. *)
let rec bind run env (pattern : pattern) (value : Value.t) =
  let bind = bind run in
  let only_if fits = if fits then Some env else None in
  match (pattern.takes, value) with
  | Any, _ -> Some env
  | Named_as name, _ -> Some (Names.add name.name value env)
  | Choice_is (path, inside), Of (actual, plain) -> (
      match Program.find run.program path with
      | Some (Type { is = { id; _ }; _ }) when id = actual ->
          Option.fold inside ~none:(Some env) ~some:(fun p -> bind env p plain)
      | Some (Type _) -> None
      | _ -> bind env pattern plain)
  | _, Of (_, inside) -> bind env pattern inside
  | Is_number n, Number other -> only_if (Q.equal n other)
  | Is_text t, Text other -> only_if (t = other)
  | Choice_is (path, inside), Choice { of_type; number; holds; _ } -> (
      match (Program.find run.program path, inside, holds) with
      | Some (Choice { is; _ }), _, _ when is.of_type = of_type && is.number = number -> (
          match (inside, holds) with None, _ -> Some env | Some p, Some v -> bind env p v | Some _, None -> None)
      | _ -> None)
  | (Is_number _ | Is_text _ | Choice_is _), Map { fields; _ } when Names.mem core fields ->
      Option.bind (Names.find_opt core fields) (bind env pattern)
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

let head run = function
  | { takes = Choice_is (path, _); _ } :: _ -> (
      match Program.find run.program path with
      | Some (Choice { is = { of_type; number; _ }; _ }) -> Tag (of_type, number)
      | Some (Type { is = { id; _ }; _ }) -> Nominal id
      | _ -> Value.impossible "an unresolved pattern")
  | { takes = Is_number n; _ } :: _ -> Amount (Q.to_string n)
  | { takes = Is_text text; _ } :: _ -> Words text
  | _ -> Structural

let table run arms =
  let add table (arm : arm) =
    if arm.is_rest then
      match table.remainder with
      | Some _ -> Value.impossible "two remainders"
      | None -> { table with remainder = Some arm }
    else
      let insert branches patterns =
        let row = (patterns, arm.body) in
        Heads.update (head run patterns) (fun rows -> Some (row :: Option.value rows ~default:[])) branches
      in
      { table with branches = List.fold_left insert table.branches arm.choices }
  in
  List.fold_left add { branches = Heads.empty; remainder = None } arms

(** A nominal value can also be inspected through its core. All applicable buckets contribute to one
    selection. A second complete row is a broken check, even if both rows have the same body. *)
let find_arm run env (arms : arm list) values =
  let lookup (first : arm) =
    let table =
      match Hashtbl.find_opt run.dispatch first.at with
      | Some table -> table
      | None ->
          let found = table run arms in
          Hashtbl.replace run.dispatch first.at found;
          found
    in
    let consider found (patterns, body) =
      match (found, bind_all run env patterns values) with
      | _, None -> found
      | None, Some local -> Some (local, body)
      | Some _, Some _ -> Value.impossible "a value accepted by two patterns"
    in
    let bucket found key =
      match Heads.find_opt key table.branches with None -> found | Some rows -> List.fold_left consider found rows
    in
    let rec core found value =
      match (Value.plain value : Value.t) with
      | Number n -> bucket found (Amount (Q.to_string n))
      | Text text -> bucket found (Words text)
      | Choice { of_type; number; _ } -> bucket found (Tag (of_type, number))
      | Map { fields; _ } -> Option.fold (Names.find_opt Syntax.core fields) ~none:found ~some:(core found)
      | _ -> found
    in
    let found = bucket None Structural in
    let found = match values with Value.Of (id, _) :: _ -> bucket found (Nominal id) | _ -> found in
    let found = match values with [] -> found | value :: _ -> core found value in
    match (found, table.remainder) with
    | None, Some { choices = []; body; _ } -> Some (env, body)
    | None, Some { choices = [ patterns ]; body; _ } -> consider None (patterns, body)
    | None, Some _ -> Value.impossible "alternatives in a remainder"
    | _ -> found
  in
  match arms with [] -> None | first :: _ -> lookup first

let choose run env arms values =
  match find_arm run env arms values with Some found -> found | None -> Value.impossible "a value that no arm takes"

(** What an owner fills in under this label. *)
let fill run owner name =
  match Hashtbl.find_opt run.fills (owner, name) with
  | Some found -> found
  | None ->
      let found = Program.fill run.program owner name in
      Hashtbl.replace run.fills (owner, name) found;
      found

type found_label = Kept of Value.t | Filled of Program.fill * Value.t  (** and the value that it gets *)

(** What a value has under a label. A [Shelf] can do what its map can. *)
let rec find_label run (value : Value.t) name =
  let of_ (owner : Program.owner) =
    match fill run owner name with
    | Some fill -> Filled (fill, value)
    | None -> Value.impossible ("a value without the label " ^ name)
  in
  match value with
  | Of (id, inside) -> (
      match fill run (A id) name with Some fill -> Filled (fill, value) | None -> find_label run inside name)
  | Choice { of_type; _ } -> of_ (A of_type)
  | Map { fields; _ } -> ( match Names.find_opt name fields with Some found -> Kept found | None -> of_ Maps)
  | Text _ -> of_ Texts
  | Number _ -> of_ Numbers
  | Bytes _ -> of_ All_bytes
  | Function _ | Built_in _ | Outside _ | Place _ -> Value.impossible "a label of a function"

(* --- operators *)

let nothing_fits () = raise (Failed Value.nothing)

let calculate operator a b =
  let sure by = if Q.sign b = 0 then nothing_fits () else by a b in
  match operator with
  | Add -> Q.add a b
  | Subtract -> Q.sub a b
  | Multiply -> Q.mul a b
  | Divide -> sure Q.div
  | Whole -> sure Number.whole
  | Remainder -> sure Number.remainder

let holds comparison order =
  match comparison with
  | Equal -> order = 0
  | Not_equal -> order <> 0
  | Less -> order < 0
  | Greater -> order > 0
  | Less_or_equal -> order <= 0
  | Greater_or_equal -> order >= 0

(** Puts a row in a map that doesn't have its key yet. *)
let add_row run place rows key value =
  if Rows.mem key rows then
    Diagnostic.error place (Printf.sprintf "the key %s is already taken" (Value.write run.program key));
  Rows.add key value rows

(** Changes a label, or something deeper. *)
let rec change path new_ (value : Value.t) : Value.t =
  match (path, value) with
  | [], _ -> new_
  | _, Of (id, value) -> Of (id, change path new_ value)
  | (name : name) :: path, Map { fields; rows } ->
      let inside =
        if path = [] then new_
        else change path new_ (Must.some (Names.find_opt name.name fields) ~why:"the label is there")
      in
      Map { fields = Names.add name.name inside fields; rows }
  | _ -> Value.impossible "a label of something without labels"

(** A new map for the one in [whole], made with the same names of types. *)
let rec with_names (whole : Value.t) (made : Value.t) : Value.t =
  match whole with Of (id, inside) -> Of (id, with_names inside made) | _ -> made

(** Whether a map has a value for every key. *)
let is_total (t : ty) = match t.is with Function { fails = None; _ } -> true | _ -> false

(** Whether a type can lose a key that it says is always there, as the checker sees it. *)
let rec may_lose run (whole : Value.t) (key : expr) =
  match whole with
  | Of (id, inside) -> (
      match (Dynarray.get run.program.types id).is.definition.is with
      | Rows { written; open_; _ } ->
          Program.may_be_one_of key (List.map fst written) || Option.fold open_ ~none:false ~some:is_total
      | Function _ -> is_total (Dynarray.get run.program.types id).is.definition
      | _ -> may_lose run inside key)
  | _ -> false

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
  | Make (_, inside) ->
      let meaning = Program.meaning run.program e in
      let held (inside : expr) =
        match (inside.it, meaning) with
        | Record all, Some (Type { is = { id; _ }; _ }) -> record run env ~of_type:id all
        | _ -> value inside
      in
      make run meaning (Option.map held inside)
  | Record all -> record run env all
  | Access (inside, name) -> (
      match Program.meaning run.program e with
      | None -> label run ~last e.place (value inside) name.name
      | meaning -> top run meaning)
  | Call { f; args; _ } -> (
      match (Program.meaning run.program f, f.it, args) with
      | Some Assert, _, [ test ] -> check run env test
      | None, Access (first, name), _ -> (
          match (label run ~last:false e.place (value first) name.name : Value.t) with
          | Built_in (Remove, whole) ->
              let less = built_in e.place Program.Remove (whole :: List.map value args) in
              if List.exists (may_lose run whole) args then less else with_names whole less
          | f -> call run ~last e.place f (List.map value args))
      | _ ->
          let f = value f in
          call run ~last e.place f (List.map value args))
  | Effect_name _ -> top run (Program.meaning run.program e)
  | Negate e -> Number (Q.neg (number e))
  | Calculate (operator, a, b) ->
      let a = number a in
      Number (calculate operator a (number b))
  | Compare (comparison, a, b) ->
      let a = value a in
      if holds comparison (Value.compare a (value b)) then a else nothing_fits ()
  | Not test -> ( match value test with _ -> nothing_fits () | exception Failed _ -> Value.nothing)
  | And (a, b) ->
      let (_ : Value.t) = value a in
      eval run ~last env b
  | Or (a, b) -> ( match value a with found -> found | exception Failed _ -> eval run ~last env b)
  | Fits (pattern, e) ->
      let found = value e in
      if bind run env pattern found = None then nothing_fits () else found
  | Fail reason -> raise (Left (value reason))
  | Pass ({ it = Call _ | Match _ | Access _; _ } as value) when last -> eval run ~last env value
  | Pass e -> ( try value e with Failed reason -> raise (Left reason))
  | If { test; then_; else_ } -> (
      match value test with
      | (_ : Value.t) -> eval run ~last env then_
      | exception Failed _ -> Option.fold else_ ~none:Value.nothing ~some:(eval run ~last env))
  | Match { ask; answers; failures; effects } -> (
      let take arms found =
        let env, e = choose run env arms [ found ] in
        eval run ~last env e
      in
      match answering run env effects (fun () -> value ask) with
      | found -> if answers = [] then found else take answers found
      | exception Failed reason -> (
          match find_arm run env failures [ reason ] with
          | Some (env, e) -> eval run ~last env e
          | None -> raise (Failed reason)))
  | Function { takes; body } -> Function { takes; body; around = env }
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
  | Some (Choice { called = name; is = { of_type; number; holds }; _ }), _ ->
      let fill value = Option.fold holds ~none:value ~some:(fun holds -> held_as run holds value) in
      Choice { of_type; number; name; holds = Option.map fill inside }
  | Some (Type { is = { id; _ }; _ }), Some value -> convert run id value
  | _ -> Value.impossible "something made from a name without a type"

(** A value of this type, from what has at least as much: [Person(bo)]. *)
and convert run id (value : Value.t) : Value.t =
  let { definition; _ } : Program.type_ = (Dynarray.get run.program.types id).is in
  if Program.choices_of definition = [] then
    match made_with id value with Some inside -> Of (id, inside) | None -> Of (id, held_as run definition value)
  else core_of value

(** The choice, text or number in a value with labels. *)
and core_of (value : Value.t) : Value.t =
  match (Value.plain value : Value.t) with
  | Map { fields; _ } as whole -> Option.fold (Names.find_opt core fields) ~none:whole ~some:core_of
  | value -> value

(** The value as something with this definition holds it. *)
and held_as run (definition : ty) (value : Value.t) : Value.t =
  let with_labels labels ~keeps_rows : Value.t =
    match value with
    | Map { fields; rows } -> Map { fields = with_defaults run labels fields; rows }
    | _ ->
        let own fields ({ name = { name; _ }; default; _ } : label) =
          let kept = match Value.plain value with Map { fields; _ } -> Names.find_opt name fields | _ -> None in
          let is_there = kept <> None || has_label run value name in
          match (kept, default) with
          | Some found, _ -> Names.add name found fields
          | None, Some _ when not is_there -> fields
          | None, _ when name = core -> Names.add name (core_of value) fields
          | None, _ -> Names.add name (label run ~last:false definition.place value name) fields
        in
        let fields = List.fold_left own Names.empty labels in
        let rows = if keeps_rows then Value.rows value else Rows.empty in
        Map { fields = with_defaults run labels fields; rows }
  in
  match (definition.is, value) with
  | Product labels, _ -> with_labels labels ~keeps_rows:false
  | Rows { labels; _ }, _ -> with_labels labels ~keeps_rows:true
  (* What is made from another type with a name can still do what that one can. *)
  | Named (path, _), Of _ -> (
      match Program.find run.program path with Some (Type { is = { id; _ }; _ }) -> convert run id value | _ -> value)
  | Function _, _ -> ( match Value.plain value with Map { rows; _ } -> Value.of_rows rows | value -> value)
  | (Int | Number | String | Bytes | Either _), Of _ -> core_of value
  | _ -> value

(** Whether something is kept or filled in under this label. *)
and has_label run (value : Value.t) name =
  match value with
  | Of (id, inside) -> fill run (A id) name <> None || has_label run inside name
  | Choice { of_type; _ } -> fill run (A of_type) name <> None
  | Map { fields; _ } -> Names.mem name fields
  | _ -> false

(** Adds the labels that were left out. *)
and with_defaults run labels fields =
  let add fields ({ name; default; _ } : label) =
    match default with
    | Some default when not (Names.mem name.name fields) -> Names.add name.name (eval run Names.empty default) fields
    | _ -> fields
  in
  List.fold_left add fields labels

(** What is written out wins over [...]. Two of those can't have the same label or key. *)
and record run env ?of_type all =
  let value = eval run env in
  (* In a row that was taken in, [this] may have more than its own type. *)
  let own (whole : Value.t) id =
    let has (label : label) = has_label run whole label.name.name in
    let { definition; _ } : Program.type_ = (Dynarray.get run.program.types id).is in
    match whole with
    | Of (other, _) when other <> id && List.for_all has (labels_of definition) -> convert run id whole
    | _ -> whole
  in
  let part (spread, written, changes) = function
    | Field_is (path, e) -> (spread, written, (path, value e) :: changes)
    | Key_is (key, e) ->
        let place = key.place in
        let key = value key in
        (spread, add_row run place written key (value e), changes)
    | Spread e -> (
        let whole = match (e.it, of_type) with Name "this", Some id -> own (value e) id | _ -> value e in
        match (spread, Value.plain whole) with
        | (fields, rows), Map more ->
            let same_label name _ _ =
              Diagnostic.error e.place (Printf.sprintf "two values after `...` have `.%s`" name)
            in
            let same_key key _ _ =
              Diagnostic.error e.place
                (Printf.sprintf "two values after `...` have the key %s" (Value.write run.program key))
            in
            ((Names.union same_label fields more.fields, Rows.union same_key rows more.rows), written, changes)
        | (fields, rows), _ -> ((Names.add core whole fields, rows), written, changes))
  in
  let (fields, rows), written, changes = List.fold_left part ((Names.empty, Rows.empty), Rows.empty, []) all in
  let whole = Value.Map { fields; rows = Rows.union (fun _ _ value -> Some value) rows written } in
  List.fold_left (fun whole (path, value) -> change path value whole) whole (List.rev changes)

(* --- labels *)

(** What a value has under a label. What its type fills in is worked out each time. *)
and label run ~last place value name =
  match find_label run value name with
  | Kept found -> found
  | Filled (fill, first) -> filled run ~last place fill first ~whole:value

and filled run ~last place (fill_ : Program.fill) first ~whole : Value.t =
  match fill_.value with
  | Own { it = Function { takes; body }; _ } ->
      call run ~last place (Function { takes; body; around = Names.empty }) [ first ]
  | Own _ -> Value.impossible "a label without the value it is about"
  | Built_in ((Put | Remove | Split | Contains | Bytes_add) as f) -> Built_in (f, whole)
  | Built_in f -> built_in place f [ whole ]
  | From (id, _) -> (
      match fill run (A id) fill_.label with
      | Some fill -> filled run ~last place fill first ~whole:first
      | None -> Value.impossible "a label that isn't filled in")

(* --- calls *)

and call run ~last place (f : Value.t) args =
  match f with
  | Outside effect_ -> Effect.perform (Reach { effect_; args; from = place })
  | Built_in (Put, whole) -> with_names whole (built_in place Program.Put (whole :: args))
  | Built_in (f, whole) -> built_in place f (whole :: args)
  | Function { takes; body; around } when last -> function_ run around takes body args
  | Function { takes; body; around } -> (
      try run.wait (fun () -> function_ run around takes body args) with
      | Left reason -> raise (Failed reason)
      | Stack_overflow ->
          Diagnostic.error place "too many calls are waiting for each other"
            ~help:"does this function ever stop calling itself? A call on the last line can go on forever"
      | Diagnostic.Error error when is_library run error.place && not (is_library run place) ->
          (* Whoever called the library made the mistake. *)
          raise (Diagnostic.Error { error with place; help = None }))
  | _ -> (
      match (Value.plain f, args) with
      | Bytes b, [ at ] ->
          let at = Value.number at in
          let is_there = Number.is_whole at && Q.sign at >= 0 && Q.compare at (Q.of_int (String.length b)) < 0 in
          if is_there then Value.whole (Char.code b.[Q.to_int at]) else nothing_fits ()
      | Map { rows; _ }, [ key ] -> ( match Rows.find_opt key rows with Some found -> found | None -> nothing_fits ())
      | _ -> Value.impossible "a call of something that is no function")

and function_ run around takes body args =
  match bind_all run around takes args with
  | Some env -> eval run ~last:true env body
  | None -> Value.impossible "a value that a function doesn't take"

and body run around arms args =
  let env, e = choose run around arms args in
  eval run ~last:true env e

and built_in place (f : Program.built_in) args =
  let args =
    match (f, args) with Put, [ whole; sent ] -> whole :: Value.labelled [ "key"; "value" ] sent | _ -> args
  in
  try Built_in.call f args with Built_in.Wrong { message; help } -> Diagnostic.error place message ?help

(* --- match *)

(** Runs something, and answers what it asks the world outside. What has no arm here goes on outwards. *)
and answering : 'a. t -> Value.t Names.t -> effect_arm list -> (unit -> 'a) -> 'a =
 fun run env effects go ->
  let arms_for (effect_ : Program.effect_ Program.named) =
    let is_for (arm : effect_arm) =
      Option.fold (Program.effect_of run.program arm.effect_) ~none:false ~some:(Program.same_effect effect_)
    in
    List.filter is_for effects |> List.map (fun (own : effect_arm) -> own.arm)
  in
  if effects = [] then go ()
  else
    match go () with
    | result -> result
    | effect Reach { effect_; args; _ }, k when arms_for effect_ <> [] -> (
        match (body run env (arms_for effect_) args : Value.t) with
        | answer -> Effect.Deep.continue k answer
        (* A [?] in the arm fails the call that asked. *)
        | exception (Left reason | Failed reason) -> Effect.Deep.discontinue k (Failed reason))

(* --- whole programs *)

type outcome = (unit, Diagnostic.t) result

(** Works out the values at the top of all files, in order, so that every one is there from the start. *)
let start ?(wait : wait = fun go -> go ()) (program : Program.t) =
  (* A stack without end takes a long time to fill, since the garbage collector goes through all of it. *)
  Gc.set { (Gc.get ()) with stack_limit = 10_000_000; minor_heap_size = 1_000_000 };
  let run = { program; tops = Hashtbl.create 64; fills = Hashtbl.create 64; dispatch = Hashtbl.create 64; wait } in
  let items = List.concat_map (fun file -> program.files.(file).items) program.order in
  let add (item : item) =
    match item.item with Value (name, e) -> Hashtbl.replace run.tops name.at (lazy (eval run Names.empty e)) | _ -> ()
  in
  List.iter add items;
  run

(** Does something that is a part of the program, with the world around it. [what] and [place] tell what it is. *)
let within run (world : World.t) ~what place go : outcome =
  let failed reason = Error (Diagnostic.make place (Printf.sprintf "%s failed%s" what (because run reason))) in
  let ask (effect_ : Program.effect_ Program.named) args from =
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
      call run ~last:false name.at (top_value run name.at) [ Value.nothing ])

let run ?wait (program : Program.t) world : outcome =
  let main = Program.main_file program in
  match Names.find_opt "main" main.top with
  | Some (Value { called; at; _ }) ->
      let run = start ?wait program in
      Result.bind (work_out_values run world) (fun () -> call_top run world { name = called; at })
  | _ ->
      let place : place = { file = Must.last program.order ~why:"a program has a file"; start = 0; stop = 0 } in
      Error (Diagnostic.make place "this file has no `main`" ~help:"a program starts with `export main = () -> [ .. ]`")

let test program world : ((string * outcome) list, Diagnostic.t) result =
  let run = start program in
  let one (item : item) =
    match item.item with
    | Value (name, _) when Program.is_start name.name && name.name <> "main" -> Some (name.name, call_top run world name)
    | _ -> None
  in
  Result.map (fun () -> List.filter_map one (Program.main_file program).items) (work_out_values run world)
