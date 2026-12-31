open Syntax
open Wasm
open Wasm_parts
module Names = Program.Names

(* --- how values are held *)

(** What a value is while the program runs. The types say which one it is, so nothing has to ask. *)
type form =
  | Nothing  (** it takes no place at all *)
  | Whole  (** an [i64] *)
  | Words  (** a text, which belongs to the engine *)
  | Anything  (** the one that all others can become *)

let types_of = function Nothing -> [] | Whole -> [ I64 ] | Words -> [ Wasm_text.type_ ] | Anything -> [ Any ]

(** A function value gets itself first, for what it uses from around it. *)
let code_of count =
  let inputs = List.init count (fun _ -> Any) in
  Function (Any :: inputs, [ Any ])

(* --- what is known while the module is made *)

(** What the checker has found in all calls that lead from [main], or only in some of them. *)
type known = {
  seen : (int, Types.t list) Hashtbl.t;  (** the types of every expression *)
  calls : (int, State.key list) Hashtbl.t;  (** what every call can be a call of *)
  keys : (int, State.key list) Hashtbl.t;  (** the types that every function is called with *)
  reasons : (int, Types.t list) Hashtbl.t;  (** why something in a [match] can fail *)
}

(** What decides how a value is held and what its labels mean: those that it keeps, and the type that fills in
    others, with its inputs. *)
type shape = Shape of string list * (int * shape list list) option

type t = {
  checker : State.checker;
  program : Program.t;
  everything : known;
  mutable known : known;  (** in what is being made now *)
  mutable scope : string;  (** goes behind the name of each function that is made only for some calls *)
  scopes : (int * shape list list, string * known) Hashtbl.t;
  answered : (place, unit) Hashtbl.t;  (** the effects that have an arm somewhere *)
  choices : (int * int, int) Hashtbl.t;  (** the number of a choice, by its type and its place there *)
  functions : (string, func option) Hashtbl.t;  (** [None] for one that is being made *)
  mutable order : string list;  (** the last one comes first *)
  imports : (string, import) Hashtbl.t;
  mutable globals : (string * expr * form) list;  (** values at the top of a file, the last one first *)
  mutable outside_fails : bool;
  mutable gives_bytes : bool;  (** to whoever runs the program *)
  mutable ordered : kind list;  (** what the program puts in order *)
  mutable has_order : bool;
  for_maps : func list Lazy.t;  (** what the part of the language for maps became *)
  is_for_maps : bool;  (** whether this is that part, and not a program *)
}

(** A function that is being made. *)
type making = {
  first : int;  (** how many inputs it has *)
  mutable locals : type_ list;  (** the last one comes first *)
  way_out : target;  (** where a [?] goes that has to get past a [Try] *)
  mutable has_way_out : bool;
}

(** Where a failure goes. *)
type goal =
  | Out  (** out of the function, as an exception *)
  | To of { label : target; reason : bool  (** whether it wants to know why *) }

type named = { get : instruction list; form : form; type_ : Types.t }

type around = {
  names : named Names.t;
  making : making;
  fails : goal;
  leaves : goal;  (** where a [?] goes *)
  caught : bool;  (** whether a [Try] stands between here and [leaves] *)
  last : form option;  (** nothing is left to do after this, and the function gives a value in this form *)
}

let refuse place = Printf.ksprintf (fun what -> Diagnostic.error place (what ^ " can't become wasm yet"))

let local making type_ =
  making.locals <- type_ :: making.locals;
  making.first + List.length making.locals - 1

(* --- types *)

let form_of m (t : Types.t) =
  let one t =
    match Fit.base m.checker t with
    | Types.Never -> None
    | Int | Number | Some_number -> Some Whole
    | Text -> Some Words
    | Map (Never, Never) | Record [] | Written_map [] -> Some Nothing
    | _ -> Some Anything
  in
  match List.sort_uniq compare (List.filter_map one (Fit.parts m.checker t)) with
  | [] -> Nothing
  | [ one ] -> one
  | _ -> Anything

let joined m types = Fit.join_general m.checker types

(** The types that something has, one for each way in which its function is called. *)
let types_in_calls m (e : expr) = Option.value (Hashtbl.find_opt m.known.seen e.id) ~default:[]

let type_of m e = joined m (types_in_calls m e)
let form_at m e = form_of m (type_of m e)

(** The labels of a product in the order that it is held in, with their types. *)
let labels_of m place t =
  let all t =
    match Fit.rows_of m.checker t with
    | Some { labels; keys = []; others = None } -> labels
    | _ -> refuse place "labels and keys in one value"
  in
  match List.map all (Fit.parts m.checker t) with
  | [] -> []
  | first :: rest ->
      let names = List.map fst in
      if List.exists (fun other -> names other <> names first) rest then refuse place "one of several products";
      List.map (fun (name, t) -> (name, joined m (t :: List.filter_map (List.assoc_opt name) rest))) first

let place_of_label place labels name =
  match List.find_index (fun (other, _) -> other = name) labels with
  | Some at -> at
  | None -> refuse place "the label `%s` here" name

(** Every choice in the whole program has its own number, so failures of several types can be told apart. The numbers
    follow the names, since that is the order of keys in a map. *)
let numbers_of (program : Program.t) ~first =
  let in_type (t : Program.type_ Program.named) =
    let choice number (one : Syntax.choice) = (one.name.name, (t.is.id, number)) in
    List.mapi choice (Program.choices_of t.is.definition)
  in
  let all = List.sort compare (List.concat_map in_type (Dynarray.to_list program.types)) in
  Hashtbl.of_seq (List.to_seq (List.mapi (fun at (_, choice) -> (choice, first + at)) all))

let number_of m of_type number =
  Must.some (Hashtbl.find_opt m.choices (of_type, number)) ~why:"every choice of the program has a number"

let order_kind m kind = if not (List.mem kind m.ordered) then m.ordered <- kind :: m.ordered

(** Makes sure that values of this type can be put in order. *)
let put_in_order m place t =
  let rec go seen t =
    let of_choices id inputs =
      let all = Program.choices_of (Dynarray.get m.program.types id).is.definition in
      let holds (one : Syntax.choice) =
        Option.iter (fun t -> go ((id, inputs) :: seen) (Fit.held m.checker ~inputs t)) one.holds
      in
      if not (List.mem (id, inputs) seen) then List.iter holds all;
      Choices
    in
    (* A product can only have itself inside through a choice. *)
    let of_labels t =
      match Fit.rows_of m.checker t with
      | Some { labels = _ :: _ as labels; keys = []; others = None } ->
          List.iter (fun (_, t) -> go seen t) labels;
          Products (List.length labels)
      | _ -> refuse place "putting maps in order"
    in
    let kind t =
      match Fit.base m.checker t with
      | Types.Never -> None
      | Int | Number | Some_number -> Some Numbers
      | Text -> Some Texts
      | Bytes -> Some All_bytes
      | Map (Never, Never) -> Some Choices
      | Named (id, inputs) when Program.choices_of (Dynarray.get m.program.types id).is.definition <> [] ->
          Some (of_choices id inputs)
      | t -> Some (of_labels t)
    in
    match List.sort_uniq compare (List.filter_map kind (Fit.parts m.checker t)) with
    | [] -> ()
    | [ one ] -> order_kind m one
    | _ -> refuse place "putting values of several types in order"
  in
  go [] t

(* --- from one form to another *)

let turn from into =
  match (from, into) with
  | Nothing, Nothing | Whole, Whole | Words, Words | Words, Anything | Anything, Anything -> []
  | (Whole | Words | Anything), Nothing -> [ Drop ]
  | Nothing, Anything -> nothing
  (* Only what never gives a value is in this form where another one is wanted. *)
  | Nothing, (Whole | Words) | Whole, Words | Words, Whole -> [ Unreachable ]
  | Whole, Anything -> [ Make boxed ]
  | Anything, Whole -> [ As boxed; Take (boxed, 0) ]
  | Anything, Words -> [ Wasm_text.as_text ]

let into want from code = if ends code then code else code @ turn from want

(** How many rows a map has that isn't empty. *)
let how_many (rows : named) =
  rows.get @ [ As choice; Take (choice, 1); As node; Take (node, 4); As boxed; Take (boxed, 0) ]

(** The nodes of a map for these rows, which are in order. *)
let nodes rows =
  let rec go first count =
    if count = 0 then nothing
    else
      let half = count / 2 in
      let key, value = rows.(first + half) in
      let size = [ Number (Int64.of_int count); Make boxed ] in
      let sides = go first half @ go (first + half + 1) (count - half - 1) in
      (Number_i32 1 :: value) @ key @ sides @ size @ [ Make node; Make choice ]
  in
  go 0 (Array.length rows)

(** Names a value that is on the stack, or already has a name. *)
let keep around type_ form code =
  match (form, code) with
  | Nothing, _ -> (code, { get = []; form; type_ })
  | _, [ Get at ] -> ([], { get = [ Get at ]; form; type_ })
  | _ ->
      let at = local around.making (Must.first (types_of form) ~why:"this form has a place") in
      ((if ends code then code else code @ [ Set at ]), { get = [ Get at ]; form; type_ })

(* --- the functions of the module *)

let use_import m (one : import) = Hashtbl.replace m.imports one.name one

(** Everything that a function calls has to be in the module as well. *)
let rec add_helper m name =
  if name = "order" then m.has_order <- true
  else if not (Hashtbl.mem m.functions name) then
    let find = List.find_opt (fun (one : func) -> one.name = name) in
    let found = find (helpers @ Wasm_text.helpers) in
    match if found = None then find (Lazy.force m.for_maps) else found with
    | Some one ->
        Hashtbl.replace m.functions name (Some one);
        m.order <- name :: m.order;
        add_calls_of m one
    | None -> ()

and add_calls_of m (one : func) =
  List.iter (Wasm.iter (function Call name | Call_last name -> add_helper m name | _ -> ())) one.body

let help m name =
  add_helper m name;
  Call name

let new_making first = { first; locals = []; way_out = new_label (); has_way_out = false }

(** Makes a function once. [make] gives its body. *)
let add_function m name ~takes ~gives make =
  if not (Hashtbl.mem m.functions name) then (
    Hashtbl.replace m.functions name None;
    m.order <- name :: m.order;
    let making = new_making (List.length takes) in
    let body = make making in
    let body =
      if making.has_way_out then
        let done_ = new_label () in
        [
          Block
            ( done_,
              gives,
              [ Block (making.way_out, [ Any ], body @ if ends body then [] else [ Break done_ ]); Throw failure ] );
        ]
      else body
    in
    Hashtbl.replace m.functions name (Some { name; takes; gives; locals = List.rev making.locals; body }))

let start_of making ~names ~last = { names; making; fails = Out; leaves = Out; caught = false; last }

(** The checker also works out functions that nothing calls, as if they called themselves. *)
let real_calls (work : State.work) =
  List.filter (fun ((called : State.key), (e : expr)) -> called.code.id <> e.id) work.calls

(** The work that a function leads to, and nothing else that the checker has looked at. *)
let reachable (c : State.checker) start =
  let found = Hashtbl.create 64 in
  let rec go = function
    | [] -> ()
    | key :: rest when Hashtbl.mem found key -> go rest
    | key :: rest -> (
        match Hashtbl.find_opt c.finished key with
        | None -> go rest
        | Some work ->
            Hashtbl.replace found key work;
            go (List.map fst (real_calls work) @ rest))
  in
  go start;
  found

let add_to table at one =
  let before = Option.value (Hashtbl.find_opt table at) ~default:[] in
  if not (List.mem one before) then Hashtbl.replace table at (one :: before)

(** [is_left_out] are calls that something else takes care of, apart from the fact that they are called. *)
let known_from c ~is_left_out starts =
  let known =
    { seen = Hashtbl.create 256; calls = Hashtbl.create 64; keys = Hashtbl.create 64; reasons = Hashtbl.create 16 }
  in
  let add (key : State.key) (work : State.work) =
    add_to known.keys key.code.id key;
    Hashtbl.iter (add_to known.seen) work.seen;
    Hashtbl.iter (add_to known.reasons) work.reasons;
    List.iter (fun (called, (e : expr)) -> add_to known.calls e.id called) (real_calls work)
  in
  Hashtbl.iter (fun key work -> if not (is_left_out key) then add key work) (reachable c starts);
  known

(* --- labels and maps *)

(** The types that something can have. One that fills in labels stays whole. *)
let owners m t =
  let fills id = (Dynarray.get m.program.types id).is.fills <> [] in
  match State.settled m.checker t with Named (id, _) as t when fills id -> [ t ] | t -> Fit.parts m.checker t

(** The labels that a value keeps itself, in all types that it can have here. *)
let kept_labels m t =
  List.map (fun part -> match Fit.rows_of m.checker part with Some { labels; _ } -> labels | None -> []) (owners m t)

let rec shapes m t =
  let one part =
    let kept = match kept_labels m part with labels :: _ -> List.map fst labels | [] -> [] in
    let filled_by =
      match part with
      | Types.Named (id, inputs) when (Dynarray.get m.program.types id).is.fills <> [] ->
          Some (id, List.map (shapes m) inputs)
      | _ -> None
    in
    Shape (kept, filled_by)
  in
  List.sort_uniq compare (List.map one (owners m t))

let has_label m t name = List.exists (List.mem_assoc name) (kept_labels m t)

(** What a type fills in for a label. *)
let fill_of m place name t : Program.fill =
  let rec own (fill : Program.fill) =
    match fill.value with
    | From (id, _) -> (
        match Program.fill m.program (A id) name with
        | Some fill -> own fill
        | None -> refuse place "the label `%s` here" name)
    | Own _ | Built_in _ -> fill
  in
  let one part =
    match Fit.fill_of m.checker part name with
    | Some (fill, _) -> own fill
    | None -> refuse place "the label `%s` here" name
  in
  match List.map one (owners m t) with
  | [] -> refuse place "the label `%s` here" name
  | first :: rest ->
      let id (one : Program.fill) = match one.value with Own e -> e.id | Built_in _ | From _ -> -1 in
      if List.exists (fun other -> id other <> id first) rest then refuse place "a label that several types fill in";
      first

(** The number, text or choice that a product is too, if it is one. *)
let core_of m t =
  match kept_labels m t with
  | labels :: _ -> Option.map (fun t -> (List.map fst labels, t)) (List.assoc_opt Syntax.core labels)
  | [] -> None

(** The value without its labels, if it has any. *)
let rec without_labels m (value : named) =
  match core_of m value.type_ with
  | Some (labels, type_) when value.form = Anything ->
      let at = Option.value (List.find_index (( = ) Syntax.core) labels) ~default:0 in
      let get = value.get @ [ As (record labels); Take (record labels, at) ] in
      without_labels m { get; form = Anything; type_ }
  | _ -> value

(** What stands for the inputs of a type in a value of it. *)
let inputs_in m t id =
  let count = List.length (Dynarray.get m.program.types id).is.inputs in
  let is_it t =
    match State.settled m.checker t with Types.Named (other, inputs) when other = id -> Some inputs | _ -> None
  in
  Option.value (List.find_map is_it (t :: Fit.parts m.checker t)) ~default:(List.init count (fun _ -> Types.Never))

(** The types in the signature of an effect. What stands for an input can be anything. *)
let in_effect m (effect_ : Program.effect_ Program.named) t =
  Fit.held m.checker ~inputs:(List.map (fun name -> Types.Rigid (name, effect_.at)) effect_.is.inputs) t

let is_bytes m t = match Fit.base m.checker t with Types.Bytes -> true | _ -> false

(** Whether something that is asked with brackets is a map. *)
let is_map m place t =
  let is_function t = match Fit.base m.checker t with Types.Function _ -> true | _ -> false in
  match List.partition is_function (Fit.parts m.checker t) with
  | [], _ -> true
  | _, [] -> false
  | _ -> refuse place "something that is a map or a function"

(** All that is known about the rows of a map. *)
let rows_of m place t : Types.rows list =
  let all = match State.exact m.checker t with Types.Joined all -> all | t -> [ t ] in
  let one t =
    match Fit.rows_of m.checker t with
    | Some { labels = _ :: _; _ } -> refuse place "labels and keys in one value"
    | Some rows -> rows
    | None -> refuse place "this map"
  in
  List.map one (List.filter (fun t -> Fit.parts m.checker t <> [ Types.Never ]) all)

(** What a map has for this key, or for all of them. *)
let value_type m place ?key t =
  let one ({ keys; others; _ } : Types.rows) =
    let others = Option.to_list (Option.map snd others) in
    match key with
    | None -> List.map snd keys @ others
    | Some key -> Option.fold (List.assoc_opt key keys) ~none:others ~some:(fun one -> [ one ])
  in
  joined m (List.concat_map one (rows_of m place t))

(** Makes sure that the keys of maps with these types can be put in order. *)
let put_keys_in_order m place types =
  let keys ({ keys; others; _ } : Types.rows) =
    List.map (fun (key, _) -> Types.Literal key) keys @ Option.to_list (Option.map fst others)
  in
  let one t = put_in_order m place (joined m (List.concat_map keys (rows_of m place t))) in
  List.iter one types

(** Whether a map can have nothing for this key. *)
let may_miss m (map : expr) (key : expr) =
  let asked = List.concat_map (Patterns.literals m.checker) (types_in_calls m key) in
  let has ({ keys; _ } : Types.rows) =
    let is_there = function Types.Literal one -> List.mem_assoc one keys | _ -> false in
    asked <> [] && List.for_all is_there asked
  in
  (* The checker has found that a map with only known keys, or one for all choices of a type, has the key. *)
  let is_sure t =
    match rows_of m map.place t with [ { keys = _ :: _; others = None; _ } ] -> true | all -> List.for_all has all
  in
  not (List.for_all is_sure (types_in_calls m map))

(* --- failures *)

let fail goal reason =
  match goal with
  | Out -> reason @ [ Throw failure ]
  | To { label; reason = true } -> reason @ [ Break label ]
  | To { label; reason = false } -> (
      (* Working out the reason can still do something. *)
      match reason with
      | [ Number_i32 _; Make_small ] | [ Text _ ] | [ Get _ ] -> [ Break label ]
      | _ -> reason @ [ Drop; Break label ])

(** Fails if the number on the stack isn't 0. *)
let fail_if goal reason =
  match goal with To { label; reason = false } -> [ Break_if label ] | goal -> [ If ([], fail goal reason, []) ]

(** Where a [?] goes from here. *)
let leaving around =
  match around.leaves with
  | Out when around.caught ->
      around.making.has_way_out <- true;
      To { label = around.making.way_out; reason = true }
  | goal -> goal

(** [Here] is a jump, and [Thrown] an exception. *)
type failing = Never_fails | Here | Thrown

(** Whether a function that is built in takes something after the label. *)
let takes_more : Program.built_in -> bool = function Put | Remove | Split | Contains | Bytes_add -> true | _ -> false

let is_filled m (first : expr) (name : name) = not (has_label m (type_of m first) name.name)

(** How something can fail, apart from what is in it. *)
let how_it_fails m (e : expr) =
  let by_calls (e : expr) =
    let fails key =
      Option.fold (Hashtbl.find_opt m.checker.table key) ~none:true ~some:(fun (o : Types.outcome) ->
          not (Types.Reasons.is_empty o.fails))
    in
    match Hashtbl.find_opt m.known.calls e.id with
    | None | Some [] -> Thrown
    | Some keys -> if List.exists fails keys then Thrown else Never_fails
  in
  let built_in : Program.built_in -> failing = function
    | Take | Contains | To_int | To_number | Code | Char | Byte | To_text -> Here
    | Put | Remove | Map_len | Len | Split | Chars | Round | Abs | To_bytes | Bytes_len | Bytes_add -> Never_fails
  in
  let by_label (e : expr) (first : expr) (name : name) =
    let t = type_of m first in
    if has_label m t name.name then Never_fails
    else match (fill_of m name.at name.name t).value with Built_in f -> built_in f | Own _ | From _ -> by_calls e
  in
  let by_value (f : expr) args =
    match args with
    | [ _ ] when is_bytes m (type_of m f) -> Here
    | [ key ] when is_map m f.place (type_of m f) -> if may_miss m f key then Here else Never_fails
    | _ -> by_calls e
  in
  match e.it with
  | Calculate ((Divide | Whole | Remainder), _, { it = Number n; _ }) when Q.sign n <> 0 -> Never_fails
  | Calculate ((Divide | Whole | Remainder), _, _) -> Here
  | Access (first, name) when Program.meaning m.program e = None -> by_label e first name
  | Call { f; args; _ } -> (
      match (Program.meaning m.program f, f.it) with
      | Some (Effect effect_), _ -> if effect_.is.signature.fails = None then Never_fails else Thrown
      | Some Assert, _ -> Never_fails
      | Some (Value { is = { it = Function _; _ }; _ }), _ -> by_calls e
      | None, Access (first, name) when is_filled m first name -> (
          match (fill_of m name.at name.name (type_of m first)).value with
          | Built_in f when takes_more f -> built_in f
          | _ -> by_value f args)
      | _ -> by_value f args)
  | _ -> Never_fails

let takes_every_failure (arms : arm list) =
  let every (arm : arm) = arm.choices = [] || List.exists (List.for_all takes_all) arm.choices in
  List.exists every arms

(** Whether something can fail where it stands. With [~thrown] only as an exception, which is what a call does. *)
let rec can_fail m ~thrown (e : expr) =
  let can_fail = can_fail m ~thrown in
  match e.it with
  | Call _ | Access _ | Calculate _ ->
      let itself = match how_it_fails m e with Never_fails -> false | Here -> not thrown | Thrown -> true in
      itself || List.exists can_fail (inside e)
  | Compare (_, a, b) -> (not thrown) || can_fail a || can_fail b
  | Fits (_, a) -> (not thrown) || can_fail a
  | Not _ -> not thrown
  | Pass _ | Fail _ | Function _ -> false
  | Or (a, b) -> can_fail_at_all m a && can_fail b
  | If { then_; else_; _ } -> List.exists can_fail (then_ :: Option.to_list else_)
  | Match { ask; answers; failures; _ } ->
      (can_fail ask && not (takes_every_failure failures))
      || List.exists (fun (arm : arm) -> can_fail arm.body) (answers @ failures)
  | _ -> List.exists can_fail (inside e)

and can_fail_at_all m e = can_fail m ~thrown:false e

(* --- expressions *)

let negated : comparison -> comparison = function
  | Equal -> Not_equal
  | Not_equal -> Equal
  | Less -> Greater_or_equal
  | Greater -> Less_or_equal
  | Less_or_equal -> Greater
  | Greater_or_equal -> Less

let compare_whole : comparison -> Wasm.operator = function
  | Equal -> Equal_i64
  | Not_equal -> Unequal_i64
  | Less -> Less_i64
  | Greater -> Greater_i64
  | Less_or_equal -> Less_or_equal_i64
  | Greater_or_equal -> Greater_or_equal_i64

(** Compares an order, which is less than 0, 0 or more than 0, with 0. *)
let compare_order : comparison -> Wasm.operator = function
  | Equal -> Equal_i32
  | Not_equal -> Unequal_i32
  | Less -> Less_i32
  | Greater -> Greater_i32
  | Less_or_equal -> Less_or_equal_i32
  | Greater_or_equal -> Greater_or_equal_i32

let whole place n =
  if not (Number.is_whole n) then refuse place "a number that isn't whole";
  match Z.to_int64 (Q.num n) with n -> n | exception Z.Overflow -> refuse place "a number this large"

(** Whether working something out again, or later, makes no difference. *)
let rec is_plain m (value : expr) =
  match value.it with
  | Number _ | Name _ | Function _ | Make (_, None) -> true
  | Text pieces -> List.for_all (function Plain _ -> true | Hole _ -> false) pieces
  | Access (e, name) -> Program.meaning m.program value <> None || (is_plain m e && not (is_filled m e name))
  | _ -> false

(** Works out an expression, and leaves its value in the form [want]. *)
let rec expr m around want (e : expr) : instruction list =
  let value ?(around = { around with last = None }) = expr m around in
  let into want form code =
    (* What is a text and has labels too is only the text where one is wanted. *)
    if form <> Anything || (want <> Whole && want <> Words) || core_of m (type_of m e) = None then into want form code
    else
      let first, kept = keep around (type_of m e) form code in
      let plain = without_labels m kept in
      first @ into want plain.form plain.get
  in
  let pass_on = { around with last = (if around.last = Some want then around.last else None) } in
  match e.it with
  | Number n -> into want Whole [ Number (whole e.place n) ]
  | Text pieces -> into want Words (text m { around with last = None } pieces)
  | Name name -> (
      match Program.meaning m.program e with
      | Some (Local _) ->
          let found = Must.some (Names.find_opt name around.names) ~why:"the name stands around it" in
          if want = Nothing then [] else into want found.form found.get
      | meaning -> top m e.place want meaning)
  | Access (inside, name) -> (
      match Program.meaning m.program e with
      | None ->
          let t = type_of m inside in
          let value want = expr m { around with last = None } want inside in
          if has_label m t name.name then
            let labels = labels_of m e.place t in
            let at = place_of_label name.at labels name.name in
            into want Anything (value Anything @ [ As (record labels); Take (record labels, at) ])
          else filled m around ~pass_on want e name t value None
      | meaning -> top m e.place want meaning)
  | Make (path, inside) ->
      let form, code = make m { around with last = None } e path inside in
      into want form code
  | Record [] -> into want Nothing []
  | Record all when labels_in m e = [] -> into want Anything (map m { around with last = None } e all)
  | Record all -> into want Anything (product m { around with last = None } e.place (type_of m e) [] all)
  | Negate { it = Number n; _ } -> into want Whole [ Number (whole e.place (Q.neg n)) ]
  | Negate a -> into want Whole ((Number 0L :: value Whole a) @ [ help m "subtract" ])
  | Calculate (Divide, _, _) -> refuse e.place "`/`"
  | Calculate (((Whole | Remainder) as operator), a, b) ->
      let name = match operator with Whole -> "whole" | _ -> "remainder" in
      if how_it_fails m e = Never_fails then into want Whole (value Whole a @ value Whole b @ [ help m name ])
      else
        let first, a = keep around Types.Int Whole (value Whole a) in
        let second, b = keep around Types.Int Whole (value Whole b) in
        let test = b.get @ (Operate Zero_i64 :: fail_if around.fails nothing) in
        into want Whole (first @ second @ test @ a.get @ b.get @ [ help m name ])
  | Calculate (operator, a, b) ->
      let name = match operator with Add -> "add" | Subtract -> "subtract" | _ -> "multiply" in
      let a = value Whole a in
      let b = value Whole b in
      let code =
        match (operator, b) with
        | Subtract, [ Number n ] when n <> Int64.min_int -> a @ [ Number (Int64.neg n); help m "add" ]
        | _ -> a @ b @ [ help m name ]
      in
      into want Whole code
  | Compare (comparison, a, b) when want = Nothing ->
      compare_ m around (negated comparison) a b @ fail_if around.fails nothing
  | Compare (comparison, a, b) ->
      let form = form_at m a in
      let code, kept = keep around (type_of m a) form (value form a) in
      let test = compare_with m around (negated comparison) kept.get form a b in
      code @ test @ fail_if around.fails nothing @ into want form kept.get
  | Not test ->
      let first code = code @ fail around.fails nothing in
      attempt m around Nothing test ~first ~otherwise:(into want Nothing [])
  | And (a, b) -> value Nothing a @ expr m pass_on want b
  | Or (a, _) when not (can_fail_at_all m a) -> expr m pass_on want a
  | Or (a, b) ->
      let done_ = new_label () in
      let first code = if ends code then code else code @ [ Break done_ ] in
      [ Block (done_, types_of want, attempt m around want a ~first ~otherwise:(expr m pass_on want b)) ]
  | Fits (p, a) ->
      let form = form_at m a in
      let code, kept = keep around (type_of m a) form (value form a) in
      let missed = new_label () and done_ = new_label () in
      let test, _ = pattern m around ~missed ~sure:false kept p in
      code
      @ (if test = [] then []
         else [ Block (done_, [], [ Block (missed, [], test @ [ Break done_ ]) ] @ fail around.fails nothing) ])
      @ into want form kept.get
  | Fail reason ->
      let goal = leaving around in
      fail goal (value Anything reason)
  | Pass ({ it = Call _ | Match _ | Access _; _ } as inside)
    when pass_on.last <> None && around.leaves = Out && not around.caught ->
      expr m { pass_on with fails = Out } want inside
  | Pass inside ->
      let goal = leaving around in
      let around = { around with fails = goal; last = None } in
      if around.caught && can_fail m ~thrown:true inside then
        match goal with
        | To { label; reason = true } ->
            let body = expr m around want inside in
            [ Try { gives = types_of want; catch = failure; goes_to = label; body } ]
        | _ -> Must.broken "a `?` that has to get past a try wants to know why"
      else expr m around want inside
  | If { test; then_; else_ } -> (
      let yes = expr m pass_on want then_ in
      let no = match else_ with Some e -> expr m pass_on want e | None -> into want Nothing [] in
      match condition m around test with
      | Some test -> test @ [ If (types_of want, yes, no) ]
      | None ->
          let done_ = new_label () in
          let first test = (test @ yes) @ if ends yes then [] else [ Break done_ ] in
          [ Block (done_, types_of want, attempt m around Nothing test ~first ~otherwise:no) ])
  | Match { ask; answers; failures; effects } -> match_ m around pass_on want ask answers failures effects
  | Function _ ->
      let types = List.init (inputs_of e) (fun at -> input_type m e.id at) in
      into want Anything (closure m around e types)
  | Effect_name _ -> refuse e.place "an effect that is used as a function"
  | Block all -> steps m around pass_on want all
  | Call { f; args; _ } -> call m around pass_on want e f args

(** What to do if [e] fails, after a block for its failures. [first] gets the code of [e]. *)
and attempt m around want e ~first ~otherwise =
  let failed = new_label () in
  if can_fail m ~thrown:true e then
    (* An exception always brings its reason, so all failures in here do. *)
    let fails = To { label = failed; reason = true } in
    let body = expr m { around with fails; caught = true; last = None } want e in
    let body = [ Try { gives = types_of want; catch = failure; goes_to = failed; body } ] in
    Block (failed, [ Any ], first body) :: Drop :: otherwise
  else
    let body = expr m { around with fails = To { label = failed; reason = false }; last = None } want e in
    Block (failed, [], first body) :: otherwise

and steps m around pass_on want = function
  | [] -> into want Nothing []
  | [ (Do e | Let (_, e)) ] -> expr m { around with last = pass_on.last } want e
  | Do e :: rest ->
      let first = expr m { around with last = None } Nothing e in
      if ends first then first else first @ steps m around pass_on want rest
  | Let (p, e) :: rest ->
      let form = form_at m e in
      let first, kept = keep around (type_of m e) form (expr m { around with last = None } form e) in
      if ends first then first
      else
        let missed = new_label () in
        let take, names = pattern m around ~missed ~sure:true kept p in
        first @ take @ steps m { around with names } { pass_on with names } want rest

(** A test that is a number for wasm, 1 or 0, so no jump is needed to use it. *)
and condition m around (e : expr) =
  match e.it with
  | Compare (comparison, a, b) -> Some (compare_ m around comparison a b)
  | Not { it = Compare (comparison, a, b); _ } -> Some (compare_ m around (negated comparison) a b)
  | And (a, b) -> (
      match (condition m around a, condition m around b) with
      | Some a, Some b -> Some (a @ [ Wasm.If ([ I32 ], b, [ Number_i32 0 ]) ])
      | _ -> None)
  | _ -> None

and compare_ m around comparison (a : expr) (b : expr) =
  let form = form_at m a in
  compare_with m around comparison (expr m { around with last = None } form a) form a b

and compare_with m around comparison first form (a : expr) (b : expr) =
  let other = form_at m b in
  let second form = expr m { around with last = None } form b in
  let in_order () =
    List.iter (put_in_order m a.place) (types_in_calls m a @ types_in_calls m b);
    into Anything form first @ second Anything @ [ help m "order"; Number_i32 0; Operate (compare_order comparison) ]
  in
  match (form, other) with
  | Whole, Whole -> first @ second Whole @ [ Operate (compare_whole comparison) ]
  | Words, Words -> (
      match comparison with
      | Equal -> first @ second Words @ [ Wasm_text.same ]
      | Not_equal -> first @ second Words @ [ Wasm_text.same; Operate Zero_i32 ]
      | _ -> first @ second Words @ [ Wasm_text.order; Number_i32 0; Operate (compare_order comparison) ])
  | Anything, Anything -> (
      let holds_nothing t =
        match Fit.base m.checker t with
        | Types.Named (id, _) ->
            let all = Program.choices_of (Dynarray.get m.program.types id).is.definition in
            all <> [] && List.for_all (fun (one : Syntax.choice) -> one.holds = None) all
        | _ -> false
      in
      let small t = List.for_all holds_nothing (Fit.parts m.checker t) in
      match comparison with
      | (Equal | Not_equal) when small (type_of m a) && small (type_of m b) ->
          let how = if comparison = Equal then Equal_i32 else Unequal_i32 in
          first @ (As_small :: second Anything) @ [ As_small; Operate how ]
      | _ -> in_order ())
  | _ -> in_order ()

and text m around pieces =
  let piece = function
    | Plain text -> [ Text text ]
    | Hole { as_data = true; value } -> refuse value.place "`:?`"
    | Hole { as_data = false; value } -> words m around value
  in
  match List.map piece pieces with
  | [] -> [ Text "" ]
  | first :: rest -> first @ List.concat_map (fun one -> one @ [ Wasm_text.join ]) rest

(** A value as it looks in a text. *)
and words m around (e : expr) =
  let form = form_at m e in
  let code = expr m around form e in
  if ends code then code else code @ shown m form

and shown m = function
  | Words -> []
  | Whole -> [ help m "show" ]
  | Nothing -> [ Unreachable ]
  | Anything -> [ call_helper_shown m ]

(** Where only the running program knows if it is a number or a text. *)
and call_helper_shown m =
  let name = "show_any" in
  add_function m name ~takes:[ Any ] ~gives:[ Wasm_text.type_ ] (fun _ ->
      [
        Get 0;
        Is boxed;
        If ([ Wasm_text.type_ ], [ Get 0; As boxed; Take (boxed, 0); help m "show" ], [ Get 0; Wasm_text.as_text ]);
      ]);
  Call name

(* --- making values *)

and make m around (e : expr) (path : path) inside =
  let whole = type_of m e in
  match (Program.meaning m.program e, inside) with
  | Some (Choice { is = { of_type; number; holds }; _ }), _ -> (
      let number = number_of m of_type number in
      match (inside, holds) with
      | Some inside, Some holds ->
          let t = Fit.held m.checker ~inputs:(inputs_in m whole of_type) holds in
          (Anything, (Number_i32 number :: made_of m around holds t inside) @ [ Make choice ])
      | _ -> (Anything, [ Number_i32 number; Make_small ]))
  | Some (Type { is = { definition; _ }; _ }), Some inside ->
      let form = form_of m whole in
      (form, into form Anything (made_of m around definition whole inside))
  | _ -> refuse path.name.at "this"

(** What is written out gets the labels that were left out. A value with more labels than this loses them. *)
and made_of m around (definition : ty) t (inside : expr) =
  let given = type_of m inside in
  let names t = List.map (List.map fst) (kept_labels m t) in
  let wants = match names t with first :: _ -> first | [] -> [] in
  match (definition.is, inside.it) with
  | Rows { labels = _ :: _; _ }, _ -> refuse inside.place "labels and keys in one value"
  | _, Record all when wants <> [] -> product m around inside.place t (Syntax.labels_of definition) all
  | _ when wants <> [] && List.exists (fun one -> one <> wants) (names given) ->
      product m around inside.place t (Syntax.labels_of definition) [ Spread inside ]
  | _ when wants = [] && core_of m given <> None ->
      let code, kept = keep around given Anything (expr m around Anything inside) in
      let plain = without_labels m kept in
      code @ into Anything plain.form plain.get
  | _ -> expr m around Anything inside

(** The labels of a value that is written out. A map has none. *)
and labels_in m (e : Syntax.expr) =
  let labels t = match Fit.rows_of m.checker t with Some { labels; _ } -> labels | None -> [] in
  List.concat_map labels (Fit.parts m.checker (type_of m e))

(** A map that is written out. If its keys are known, its rows are put in order here. *)
and map m around (e : Syntax.expr) all =
  let part = function
    | Field_is (_, e) -> refuse e.place "labels and keys in one value"
    | Spread e -> Either.Left e
    | Key_is (key, value) -> Either.Right (key, value)
  in
  let spreads, written = List.partition_map part all in
  let anything = expr m around Anything in
  if spreads <> [] then put_keys_in_order m e.place (types_in_calls m e);
  let first = List.concat (List.mapi (fun at e -> anything e @ if at = 0 then [] else [ help m "join" ]) spreads) in
  match written with
  | [] -> first
  | [ (key, value) ] when spreads <> [] -> first @ anything key @ anything value @ [ help m "put" ]
  | _ -> first @ written_rows m around e written @ if spreads = [] then [] else [ help m "join" ]

and written_rows m around (e : Syntax.expr) all =
  (* The engine puts very large signs in another order than the language. *)
  let is_small = String.for_all (fun c -> Char.code c < 0xf0) in
  let known ((key : Syntax.expr), _) =
    match (key.it, Program.meaning m.program key) with
    | Number n, _ -> Some (Q.to_string n, 0, n)
    | Text [], _ -> Some ("", 1, Q.zero)
    | Text [ Plain text ], _ when is_small text -> Some (text, 1, Q.zero)
    | Make (_, None), Some (Choice { is = { of_type; number; _ }; _ }) ->
        Some ("", 2, Q.of_int (number_of m of_type number))
    | _ -> None
  in
  let compare_known (a, kind, n) (b, other, n') =
    match (Int.compare kind other, Q.compare n n') with 0, 0 -> String.compare a b | 0, order | order, _ -> order
  in
  let anything = expr m around Anything in
  let keys = List.map known all in
  if List.length all = 1 || List.for_all Option.is_some keys then
    (* The parts of a node come in another order than they are written in, so what does something has to come first. *)
    let is_simple = List.for_all (fun (key, value) -> is_plain m key && is_plain m value) all in
    let one known (key, value) =
      if is_simple then ([], (known, (anything key, anything value)))
      else
        let first, (key : named) = keep around Types.Any Anything (anything key) in
        let second, (value : named) = keep around Types.Any Anything (anything value) in
        (first @ second, (known, (key.get, value.get)))
    in
    let first, rows = List.split (List.map2 one keys all) in
    let rows = List.sort (fun (a, _) (b, _) -> Option.compare compare_known a b) rows in
    List.concat first @ nodes (Array.of_list (List.map snd rows))
  else (
    put_keys_in_order m e.place (types_in_calls m e);
    (* The same key twice is a mistake. *)
    let one rows (key, value) =
      let first, (rows : named) = keep around Types.Any Anything rows in
      let second, (key : named) = keep around Types.Any Anything (anything key) in
      let look = rows.get @ key.get @ [ help m "find"; Is choice; If ([], [ Unreachable ], []) ] in
      first @ second @ look @ rows.get @ key.get @ anything value @ [ help m "put" ]
    in
    List.fold_left one nothing all)

and product m around place t (declared : label list) all =
  let labels = labels_of m place t in
  let fields =
    List.filter_map
      (function
        | Field_is ([ name ], value) -> Some (name.name, value)
        | Field_is (_, value) -> refuse value.place "a label of something deeper"
        | Key_is (key, _) -> refuse key.place "labels and keys in one value"
        | Spread _ -> None)
      all
  in
  (* What is written is worked out in the order that it is written in. *)
  let in_order = List.map fst labels = List.map fst fields || List.for_all (fun (_, e) -> is_plain m e) fields in
  let first, fields =
    let one (name, (e : Syntax.expr)) =
      if in_order then ([], (name, expr m around Anything e))
      else
        let code, kept = keep around Types.Any Anything (expr m around Anything e) in
        (code, (name, kept.get))
    in
    List.split (List.map one fields)
  in
  let spread = function
    | Spread e ->
        let t = type_of m e in
        let form = form_of m t in
        let code, kept = keep around t form (expr m around form e) in
        let names = match kept_labels m t with [] | [] :: _ -> [] | _ -> labels_of m e.place t in
        Some (code, (e, kept, names))
    | _ -> None
  in
  let before, spreads = List.split (List.filter_map spread all) in
  let field (name, _) =
    let from_spread ((e : Syntax.expr), (kept : named), others) =
      match List.find_index (fun (other, _) -> other = name) others with
      | Some at -> Some (kept.get @ [ As (record others); Take (record others, at) ])
      | None when name = Syntax.core && others = [] -> Some (into Anything kept.form kept.get)
      (* What a type fills in can stand for what another one keeps. *)
      | None when name <> Syntax.core && Fit.fill_of m.checker (joined m [ kept.type_ ]) name <> None ->
          let value want = into want kept.form kept.get in
          let pass_on = { around with last = None } in
          Some (filled m around ~pass_on Anything e { name; at = e.place } kept.type_ value None)
      | None -> None
    in
    let from_default () =
      let is_it (one : label) = one.name.name = name in
      Option.bind (List.find_opt is_it declared) (fun (one : label) ->
          Option.map (expr m { around with names = Names.empty } Anything) one.default)
    in
    match List.assoc_opt name fields with
    | Some code -> code
    | None -> (
        match List.find_map from_spread (List.rev spreads) with
        | Some code -> code
        | None -> (
            match from_default () with Some code -> code | None -> refuse place "leaving out the label `%s` here" name))
  in
  List.concat (before @ first) @ List.concat_map field labels @ [ Make (record labels) ]

(* --- patterns *)

(** Jumps to [missed] if the value doesn't fit, and gives the names around it with those in the pattern. When [sure],
    the checker has found that it fits, so nothing has to be asked. *)
and pattern m around ~missed ~sure (value : named) (p : pattern) =
  let miss_if test = if sure then [] else test @ [ Break_if missed ] in
  let value =
    match p.takes with
    | Any | Named_as _ | Map_is _ -> value
    | Is_number _ | Is_text _ -> without_labels m value
    | Choice_is (path, _) -> (
        match Program.find m.program path with Some (Type _) -> value | _ -> without_labels m value)
  in
  match p.takes with
  | Any -> ([], around.names)
  | Named_as name -> ([], Names.add name.name value around.names)
  | Is_number n ->
      let kind = if value.form = Anything then miss_if (value.get @ [ Is boxed; Operate Zero_i32 ]) else [] in
      let n = whole p.from n in
      (kind @ miss_if (into Whole value.form value.get @ [ Number n; Operate Unequal_i64 ]), around.names)
  | Is_text text ->
      let kind = if value.form = Anything then miss_if (value.get @ [ Wasm_text.is_text; Operate Zero_i32 ]) else [] in
      ( (kind
        @
        if sure then [] else miss_if (into Words value.form value.get @ [ Text text; Wasm_text.same; Operate Zero_i32 ])
        ),
        around.names )
  | Choice_is (path, inside) -> (
      match (Program.find m.program path, inside) with
      | Some (Choice { is = { of_type; number; holds }; _ }), _ -> (
          let number = number_of m of_type number in
          let test =
            if sure then [] else value.get @ [ help m "which"; Number_i32 number; Operate Unequal_i32; Break_if missed ]
          in
          match (inside, holds) with
          | Some inside, Some holds when match inside.takes with Any -> false | _ -> true ->
              let type_ = Fit.held m.checker ~inputs:(inputs_in m value.type_ of_type) holds in
              let form = form_of m type_ in
              let get = value.get @ (As choice :: Take (choice, 1) :: turn Anything form) in
              let get = if form = Nothing then [] else get in
              let code, kept = keep around type_ form get in
              let deeper, names = pattern m around ~missed ~sure kept inside in
              (test @ code @ deeper, names)
          | _ -> (test, around.names))
      | Some (Type { is = { id; _ }; called; _ }), _ -> (
          let is_it t =
            match State.settled m.checker t with Named (other, _) -> other = id | Never -> true | _ -> false
          in
          match (List.for_all is_it (Fit.parts m.checker value.type_), inside) with
          | true, Some inside -> pattern m around ~missed ~sure value inside
          | true, None -> ([], around.names)
          | false, _ -> refuse p.from "asking for `%s`" called)
      | _ -> refuse p.from "this pattern")
  | Map_is { slots = []; others = None_left } ->
      if value.form = Nothing || sure then ([], around.names)
      else (miss_if (value.get @ [ help m "which" ]), around.names)
  | Map_is { slots = []; others = Ignored } -> ([], around.names)
  | Map_is { slots; others }
    when List.for_all (function At_field _, _ -> false | _ -> true) slots
         && not
              (List.exists
                 (fun (rows : Types.rows) -> rows.labels <> [])
                 (List.filter_map (Fit.rows_of m.checker) (Fit.parts m.checker value.type_))) ->
      rows_pattern m around ~missed ~sure value p slots others
  | Map_is { others = Kept name; _ } -> refuse name.at "what is left of a product"
  | Map_is { slots; _ } ->
      let labels = labels_of m p.from value.type_ in
      let slot (code, names) (key, (inside : Syntax.pattern)) =
        match (key, inside.takes) with
        | At_field _, Any -> (code, names)
        | At_field name, _ ->
            let at = place_of_label name.at labels name.name in
            let type_ = snd (Must.at labels at ~why:"the label is there") in
            let form = form_of m type_ in
            let get = value.get @ (As (record labels) :: Take (record labels, at) :: turn Anything form) in
            let first, kept = keep around type_ form (if form = Nothing then [] else get) in
            let more, names = pattern m { around with names } ~missed ~sure kept inside in
            (code @ first @ more, names)
        | (At_number _ | At_text _), _ -> refuse p.from "labels and keys in one value"
      in
      List.fold_left slot ([], around.names) slots

(** Takes the rows out of a map. *)
and rows_pattern m around ~missed ~sure value (p : Syntax.pattern) slots others =
  let miss_unless test = if sure then [] else test @ [ Operate Zero_i32; Break_if missed ] in
  let known = function
    | At_number n ->
        order_kind m Numbers;
        (Types.A_number { text = Number.show n; is_whole = true }, n, "", [ Number (whole p.from n); Make boxed ])
    | At_text text ->
        order_kind m Texts;
        (Types.A_text text, Q.zero, text, [ Text text ])
    | At_field _ -> refuse p.from "labels and keys in one value"
  in
  (* What a row has goes to the pattern inside. *)
  let inside names (get : instruction list) literal pattern_ =
    let type_ = value_type m p.from ~key:literal value.type_ in
    let form = form_of m type_ in
    let first, kept =
      if takes_all pattern_ && not (has_names pattern_) then ([], value)
      else keep around type_ form (if form = Nothing then [] else get @ turn Anything form)
    in
    let more, names = pattern m { around with names } ~missed ~sure kept pattern_ in
    (first @ more, names)
  in
  let start, (all : named) = keep around value.type_ Anything (into Anything value.form value.get) in
  let keys = List.map (fun (key, _) -> known key) slots in
  (* Rows have to go one by one if somebody wants to know what is left. *)
  let removes = match others with Kept _ -> true | _ -> false in
  let one (code, names, (rest : named)) ((literal, _, _, key), (_, pattern_)) =
    let first, (row : named) = keep around Types.Any Anything (rest.get @ key @ [ help m "find" ]) in
    let left = if removes then rest.get @ key @ [ help m "remove" ] else [] in
    let first = first @ miss_unless (row.get @ [ Is choice ]) in
    let more, names = inside names (row.get @ item_of) literal pattern_ in
    let last, rest = if removes then keep around Types.Any Anything left else ([], rest) in
    (code @ first @ more @ last, names, rest)
  in
  let code, names, rest = List.fold_left one (start, around.names, all) (List.combine keys slots) in
  match others with
  | Ignored -> (code, names)
  | None_left when sure -> (code, names)
  | None_left ->
      (* All keys are there, so the size tells if there are more. *)
      (code @ how_many all @ [ Number (Int64.of_int (List.length slots)); Operate Unequal_i64; Break_if missed ], names)
  | Kept name -> (code, Names.add name.name { rest with type_ = value.type_ } names)

(** The arms for these values, each in the form [want]. [otherwise] is what happens if none takes them, and [None] if the
    checker has found that one always does. *)
and arms m around want (values : named list) (all : arm list) otherwise =
  let rest, ordinary = List.partition (fun (arm : arm) -> arm.is_rest) all in
  let done_ = new_label () in
  let row ~sure (patterns, body) =
    let missed = new_label () in
    let test, names =
      List.fold_left2
        (fun (code, names) value p ->
          let more, names = pattern m { around with names } ~missed ~sure value p in
          (code @ more, names))
        ([], around.names) values patterns
    in
    (missed, test, expr m { around with names } want body)
  in
  let sure line =
    let _, bind, body = row ~sure:true line in
    bind @ body
  in
  let absent () =
    match rest with
    | [] -> Option.value otherwise ~default:[ Unreachable ]
    | [ { choices = []; body; _ } ] -> expr m around want body
    | [ { choices = [ patterns ]; body; _ } ] -> sure (patterns, body)
    | _ -> Must.broken "one remainder per lookup"
  in
  let rows =
    List.concat_map (fun (arm : arm) -> List.map (fun patterns -> (patterns, arm.body)) arm.choices) ordinary
  in
  let finish code = if ends code then code else code @ [ Break done_ ] in
  match rows with
  | [] -> absent ()
  | [ line ] when rest = [] && otherwise = None -> sure line
  | [ line ] ->
      let missed, test, body = row ~sure:false line in
      [ Block (done_, types_of want, Block (missed, [], test @ finish body) :: absent ()) ]
  | _ ->
      (* A row owns its bindings. Resolve the unique row before jumping to a body, even for
         alternatives of one arm. Zero denotes the complement of all ordinary patterns. *)
      let selected = local around.making I32 and missing = new_label () in
      let entry at line =
        let missed, test, body = row ~sure:false line in
        let record = [ Get selected; If ([], [ Unreachable ], []); Number_i32 (at + 1); Set selected ] in
        (Block (missed, [], test @ record), new_label (), finish body)
      in
      let entries = List.mapi entry rows in
      let tests = List.map (fun (test, _, _) -> test) entries in
      let labels = List.map (fun (_, label, _) -> label) entries in
      let lookup =
        [ Number_i32 0; Set selected ] @ tests @ [ Get selected; Branch_table (missing :: labels, missing) ]
      in
      let target code (_, label, body) = Block (label, [], code) :: body in
      let cases = List.fold_left target lookup entries in
      [ Block (done_, types_of want, Block (missing, [], cases) :: absent ()) ]

and has_names (p : Syntax.pattern) =
  match p.takes with
  | Named_as _ -> true
  | Choice_is (_, inside) -> Option.fold inside ~none:false ~some:has_names
  | Map_is { slots; others = None_left | Ignored } -> List.exists (fun (_, p) -> has_names p) slots
  | Map_is { others = Kept _; _ } -> true
  | Any | Is_number _ | Is_text _ -> false

(* --- match *)

and match_ m around pass_on want ask answers failures effects =
  let form = if answers = [] then want else form_at m ask in
  let type_ = type_of m ask in
  let is_free = failures = [] && around.fails = Out && around.leaves = Out && not around.caught in
  let asked around =
    if effects = [] then expr m { around with last = None } form ask else answering m around ~is_free form ask effects
  in
  let answer code =
    if answers = [] then code
    else
      let code, kept = keep around type_ form code in
      if ends code then code else code @ arms m pass_on want [ kept ] answers None
  in
  let effects_fail = List.exists (fun (one : effect_arm) -> can_throw m one.arm.body) effects in
  if failures = [] || not (can_fail_at_all m ask || effects_fail) then answer (asked around)
  else
    let done_ = new_label () and failed = new_label () in
    let fails = To { label = failed; reason = true } in
    let first =
      if effects <> [] || can_fail m ~thrown:true ask then
        let body = asked { around with fails; caught = true } in
        [ Try { gives = types_of form; catch = failure; goes_to = failed; body } ]
      else asked { around with fails }
    in
    let first = answer first in
    let reason = joined m (Option.value (Hashtbl.find_opt m.known.reasons ask.id) ~default:[]) in
    let set, why =
      keep around reason Anything [ Block (failed, [ Any ], first @ if ends first then [] else [ Break done_ ]) ]
    in
    let otherwise = if takes_every_failure failures then None else Some (fail around.fails why.get) in
    [ Block (done_, types_of want, set @ arms m pass_on want [ why ] failures otherwise) ]

(** Whether a call anywhere in it can fail. *)
and can_throw m e =
  let found = ref false in
  Syntax.iter
    (fun e ->
      match e.it with
      | (Call _ | Access _) when how_it_fails m e = Thrown -> found := true
      | Fail _ -> found := true
      | _ -> ())
    e;
  !found

(** Works out [ask] on a stack of its own, so that it can wait there for the answers. *)
and answering m around ~is_free form (ask : Syntax.expr) effects =
  (* A [?] in there would only leave the new stack. *)
  let rec leaves (e : Syntax.expr) =
    match e.it with
    | Function _ -> ()
    | Pass _ | Fail _ -> refuse e.place "a `?` in an expression with effect arms"
    | _ -> List.iter leaves (Syntax.inside e)
  in
  (* An exception goes through all stacks, so it does where nothing here would catch it. *)
  if not is_free then leaves ask;
  let used = ref Names.empty in
  Syntax.iter
    (fun e ->
      match e.it with
      | Name name ->
          Option.iter (fun (found : named) -> used := Names.add name found !used) (Names.find_opt name around.names)
      | _ -> ())
    ask;
  let used = List.filter (fun (_, (one : named)) -> one.form <> Nothing) (Names.bindings !used) in
  let takes = List.concat_map (fun (_, (one : named)) -> types_of one.form) used in
  let name = Printf.sprintf "ask %d%s" ask.id m.scope in
  let nowhere = Names.filter (fun _ (one : named) -> one.form = Nothing) around.names in
  let names, _ =
    List.fold_left
      (fun (names, at) (name, (one : named)) -> (Names.add name { one with get = [ Get at ] } names, at + 1))
      (nowhere, 0) used
  in
  add_function m name ~takes:(takes @ [ Any ]) ~gives:(types_of form) (fun making ->
      expr m (start_of making ~names ~last:(Some form)) form ask);
  let arm ((effect_ : Program.effect_ Program.named), (all : arm list)) =
    let takes = List.map (in_effect m effect_) effect_.is.signature.takes in
    let answer around values = arms m around Anything values all None in
    let fails = List.exists (fun (arm : arm) -> can_throw m arm.body || can_leave arm.body) all in
    (effect_, takes, fails, answer)
  in
  let same (a : effect_arm) (b : effect_arm) =
    let effect_ (one : effect_arm) = effect_at m one.effect_ in
    Program.same_effect (effect_ a) (effect_ b)
  in
  let rec by_effect = function
    | [] -> []
    | (first : effect_arm) :: _ as all ->
        let mine, others = List.partition (same first) all in
        (effect_at m first.effect_, List.map (fun (one : effect_arm) -> one.arm) mine) :: by_effect others
  in
  let captured = List.concat_map (fun (_, (one : named)) -> one.get) used in
  handle m around form ~name ~takes ~captured (List.map arm (by_effect effects))

and can_leave (e : Syntax.expr) =
  let found = ref false in
  Syntax.iter (fun e -> match e.it with Pass _ | Fail _ -> found := true | _ -> ()) e;
  !found

and effect_at m (path : path) = Must.some (Program.effect_of m.program path) ~why:"the checker has found this effect"

and tag_of m (effect_ : Program.effect_ Program.named) =
  let input t = types_of (form_of m (in_effect m effect_ t)) in
  let file = (Program.file m.program effect_.at).name in
  { takes = List.concat_map input effect_.is.signature.takes; gives = [ Any ]; called = file ^ "." ^ effect_.called }

(** Runs the function [name] on a new stack, and answers what it asks. Each answer lets it go on until it asks again. *)
and handle m around form ~name ~takes ~captured effects =
  let gives = types_of form in
  let waiting = Continuation (Function ([ Any ], gives)) in
  let task = local around.making (Ref waiting) in
  let answer = local around.making Any in
  let failed = if List.exists (fun (_, _, fails, _) -> fails) effects then Some (local around.making I32) else None in
  let again = new_label () and finished = new_label () in
  let start =
    if takes = [] then [ Function_value name; Continue_new waiting; Set task ]
    else
      let from = Continuation (Function (takes @ [ Any ], gives)) in
      captured @ [ Function_value name; Continue_new from; Continue_with { from; into = waiting }; Set task ]
  in
  let effects =
    List.map (fun (effect_, takes, fails, code) -> (tag_of m effect_, new_label (), takes, fails, code)) effects
  in
  let handlers = List.map (fun (tag, label, _, _, _) -> (tag, label)) effects in
  let go_on =
    let resume = [ Get answer; Get task; Resume (waiting, handlers) ] in
    match failed with
    | None -> resume
    | Some failed ->
        [
          Get failed;
          If
            ( gives,
              [ Number_i32 0; Set failed; Get answer; Get task; Resume_throw (waiting, failure, handlers) ],
              resume );
        ]
  in
  let one inner ((tag : tag), label, takes, fails, code) =
    let inputs =
      List.map
        (fun type_ ->
          let form = form_of m type_ in
          match types_of form with
          | [] -> { get = []; form; type_ }
          | t :: _ -> { get = [ Get (local around.making t) ]; form; type_ })
        takes
    in
    let set (one : named) = match one.get with [ Get at ] -> [ Set at ] | _ -> [] in
    let asked =
      Block (label, tag.takes @ [ Ref waiting ], inner) :: Set task :: List.concat_map set (List.rev inputs)
    in
    let answered = [ Set answer; Break again ] in
    let code =
      if fails then
        let failed = Must.some failed ~why:"there is a place for it when an arm can fail" in
        let label = new_label () in
        let goal = To { label; reason = true } in
        let inside = { around with fails = goal; leaves = goal; caught = false; last = None } in
        let body = [ Try { gives = [ Any ]; catch = failure; goes_to = label; body = code inside inputs } ] in
        [ Block (label, [ Any ], body @ answered); Set answer; Number_i32 1; Set failed; Break again ]
      else
        let code = code { around with last = None } inputs in
        if ends code then code else code @ answered
    in
    asked @ code
  in
  let inner = List.fold_left one (go_on @ [ Break finished ]) effects in
  start @ [ Block (finished, gives, [ Loop (again, gives, inner) ]) ]

(* --- calls *)

and call m around pass_on want (e : Syntax.expr) f args =
  let inner = { around with last = None } in
  let value = expr m inner in
  (* A failure of the last call goes to whoever waits for this function. *)
  let is_last form = pass_on.last = Some form && around.fails = Out && not around.caught in
  let direct (written : Syntax.expr) args =
    let name, forms, form =
      in_scope m written
        (List.map (type_of m) args)
        (fun () ->
          let forms, form = signature_of m written in
          (function_named m written, forms, form))
    in
    let sent = List.concat (List.map2 value forms args) in
    if is_last form && want = form then sent @ [ Call_last name ] else into want form (sent @ [ Call name ])
  in
  match (Program.meaning m.program f, f.it) with
  | Some Assert, _ -> (
      match args with
      | [ test ] -> (
          match condition m inner test with
          | Some test -> test @ [ Operate Zero_i32; If ([], [ Unreachable ], []) ] @ into want Nothing []
          | None ->
              let done_ = new_label () in
              let first test = test @ [ Break done_ ] in
              let test = attempt m inner Nothing test ~first ~otherwise:[ Unreachable ] in
              Block (done_, [], test) :: into want Nothing [])
      | _ -> refuse e.place "this")
  | Some (Effect effect_), _ -> reach m inner want effect_ args
  | Some (Value { is = { it = Function _; _ } as written; _ }), _ -> direct written args
  | None, Access (first, name) when is_filled m first name ->
      filled m around ~pass_on want e name (type_of m first) (fun want -> value want first) (Some args)
  | _ -> call_value m inner is_last want f args

(** What a type fills in for a label. [first] gives the value in some form, and [args] are sent to what is filled in, if it is called. *)
and filled m around ~pass_on want (e : Syntax.expr) (name : name) type_ first args =
  let inner = { around with last = None } in
  let is_last form = pass_on.last = Some form && around.fails = Out && not around.caught in
  let finish made form sent =
    if is_last form && want = form then sent @ [ Call_last made ] else into want form (sent @ [ Call made ])
  in
  let receiver =
    (* What every map has gets a [Shelf] as the map that it is. *)
    let one part = Option.fold (Fit.fill_of m.checker part name.name) ~none:part ~some:snd in
    joined m (List.map one (owners m type_))
  in
  match (fill_of m name.at name.name type_).value with
  | From _ -> refuse name.at "the label `%s` here" name.name
  | Built_in f -> (
      match args with
      | Some args when not (takes_more f) ->
          let code = built_in m inner Anything e name f type_ first [] in
          ask_rows m inner want code (type_of m (asked_of e)) args
      | _ -> built_in m inner want e name f type_ first (Option.value args ~default:[]))
  | Own ({ it = Function { takes = [ this ]; body = inside }; _ } as written) -> (
      match (inside.it, args) with
      | Function _, Some args ->
          let made, own, forms, form =
            in_scope m written ~inside [ receiver ] (fun () ->
                let own = form_of m (input_type m written.id 0) in
                let forms, form = signature_of m inside in
                (method_named m written this inside, own, forms, form))
          in
          finish made form (first own @ List.concat (List.map2 (expr m inner) forms args))
      | _, None ->
          let made, forms, form =
            in_scope m written ~inside [ receiver ] (fun () ->
                let forms, form = signature_of m written in
                (function_named m written, forms, form))
          in
          finish made form (List.concat_map first forms)
      | _, Some args ->
          let made, forms, form =
            in_scope m written ~inside [ receiver ] (fun () ->
                let forms, form = signature_of m written in
                (function_named m written, forms, form))
          in
          let code = into Anything form (List.concat_map first forms @ [ Call made ]) in
          let given = type_of m (asked_of e) in
          if is_map m name.at given then ask_rows m inner want code given args
          else call_code m inner is_last want code given args)
  | Own _ -> refuse name.at "the label `%s` here" name.name

(** What a call calls. *)
and asked_of (e : Syntax.expr) = match e.it with Call { f; _ } -> f | _ -> e

(** A function that a type fills in, together with the value that it is about, which comes first. *)
and method_named m (written : Syntax.expr) this (inside : Syntax.expr) =
  let name = Printf.sprintf "f %d%s" inside.id m.scope in
  let own_type = input_type m written.id 0 in
  let own = form_of m own_type in
  let forms, form = signature_of m inside in
  add_function m name
    ~takes:(List.concat_map types_of (own :: forms))
    ~gives:(types_of form)
    (fun making ->
      let input (all, place) (form, type_) =
        if form = Nothing then ({ get = []; form; type_ } :: all, place)
        else ({ get = [ Get place ]; form; type_ } :: all, place + 1)
      in
      let types = own_type :: List.mapi (fun at _ -> input_type m inside.id at) forms in
      let all, _ = List.fold_left input ([], 0) (List.combine (own :: forms) types) in
      let all = List.rev all in
      let around = start_of making ~names:Names.empty ~last:(Some form) in
      let missed = new_label () in
      let first = Must.first all ~why:"the value comes first" in
      let code, names = pattern m around ~missed ~sure:true first this in
      code @ body m { around with names } form (List.drop 1 all) inside);
  name

(** Values with different labels are held differently, and the same label can mean something else. So a function that gets
    several such types is made once for each of them. [types] are those of this call, and [inside] is the function that a
    type fills in, if it is one. *)
and in_scope : 'a. t -> Syntax.expr -> ?inside:Syntax.expr -> Types.t list -> (unit -> 'a) -> 'a =
 fun m written ?inside types make ->
  let here = List.map (shapes m) types in
  let is_one = function [] | [ _ ] -> true | _ -> false in
  let is_same =
    List.mapi
      (fun at one ->
        match shapes m (input_type m written.id at) with [] -> true | [ _ ] as all -> all = one | _ -> false)
      here
  in
  if List.for_all Fun.id is_same || not (List.for_all is_one here) then make ()
  else
    let scope, known =
      match Hashtbl.find_opt m.scopes (written.id, here) with
      | Some found -> found
      | None ->
          let fit takes =
            List.compare_lengths takes here = 0 && List.for_all2 (fun t one -> shapes m t = one) takes here
          in
          let is_inside (key : State.key) =
            Option.fold inside ~none:false ~some:(fun (e : Syntax.expr) -> key.code.id = e.id)
          in
          let is_own (key : State.key) = key.code.id = written.id || is_inside key in
          let is_it (key : State.key) =
            if is_inside key then List.exists (fun (_, (slot : Types.slot)) -> fit [ slot.ty ]) key.code.around
            else key.code.id = written.id && fit key.takes
          in
          let keys (e : Syntax.expr) = Option.value (Hashtbl.find_opt m.everything.keys e.id) ~default:[] in
          let starts = List.filter is_it (List.concat_map keys (written :: Option.to_list inside)) in
          let known = known_from m.checker starts ~is_left_out:(fun key -> is_own key && not (is_it key)) in
          let found = (Printf.sprintf " for %d" (Hashtbl.length m.scopes + 1), known) in
          Hashtbl.replace m.scopes (written.id, here) found;
          found
    in
    let before = (m.scope, m.known) in
    m.scope <- scope;
    m.known <- known;
    let back () =
      m.scope <- fst before;
      m.known <- snd before
    in
    Fun.protect ~finally:back make

and call_value m around is_last want (f : Syntax.expr) args =
  match args with
  | [ key ] when is_map m f.place (type_of m f) -> ask_map m around want f key
  | _ -> call_function m around is_last want f args

(** What a map has for a key. *)
and ask_map m around want (f : Syntax.expr) key =
  let is_bytes = is_bytes m (type_of m f) in
  if not is_bytes then put_keys_in_order m f.place (types_in_calls m f);
  let code = expr m around Anything f in
  ask_code m around want code ~is_bytes ~may_miss:(is_bytes || may_miss m f key) key

(** The same for a map that is a label, of which only the type is known. *)
and ask_rows m around want code t args =
  match args with
  | [ (key : Syntax.expr) ] ->
      if not (is_bytes m t) then put_in_order m key.place (type_of m key);
      ask_code m around want code ~is_bytes:(is_bytes m t) ~may_miss:true key
  | _ -> Must.broken "a map is asked with one key"

and ask_code m around want code ~is_bytes ~may_miss key =
  if is_bytes then
    let first, all = keep around Types.Bytes Anything code in
    let second, at = keep around Types.Int Whole (expr m around Whole key) in
    let count = all.get @ [ As Octets; On_octets How_many_octets; Operate To_i64 ] in
    let test = at.get @ count @ [ Operate Less_unsigned_i64; Operate Zero_i32 ] @ fail_if around.fails nothing in
    let one = all.get @ (As Octets :: at.get) @ [ Operate To_i32; On_octets Octet_at; Operate To_i64 ] in
    first @ second @ test @ into want Whole one
  else
    let found = code @ expr m around Anything key @ [ help m "find" ] in
    if may_miss then
      let first, (found : named) = keep around Types.Any Anything found in
      let test = found.get @ [ Is choice; Operate Zero_i32 ] @ fail_if around.fails nothing in
      first @ test @ into want Anything (found.get @ item_of)
    else into want Anything (found @ item_of)

and call_function m around is_last want (f : Syntax.expr) args =
  call_code m around is_last want (expr m around Anything f) (type_of m f) args

and call_code m around is_last want code t args =
  let shape_of_code = code_of (List.length args) in
  let shape = Closure { code = shape_of_code; holds = [] } in
  let first, kept = keep around t Anything code in
  let sent = List.concat_map (expr m around Anything) args in
  let all = first @ kept.get @ sent @ kept.get @ [ As shape; Take (shape, 0) ] in
  if want = Anything && is_last Anything then all @ [ Call_value_last shape_of_code ]
  else into want Anything (all @ [ Call_value shape_of_code ])

(** What can't be written in the language itself. [first] gives what stands before the label, which has this type. *)
and built_in m around want (e : Syntax.expr) (name : name) (f : Program.built_in) type_ first args =
  let value = expr m around in
  let before_label = match (asked_of e).it with Access (value, _) -> types_in_calls m value | _ -> [ type_ ] in
  let first want =
    if core_of m type_ = None then first want
    else
      let code, kept = keep around type_ Anything (first Anything) in
      let plain = without_labels m kept in
      code @ into want plain.form plain.get
  in
  let sent = List.concat_map (value Anything) args in
  let texts () = first Words @ List.concat_map (value Words) args in
  (* Why it fails only has to be worked out for somebody who asks. *)
  let wants_reason = match around.fails with To { reason; _ } -> reason | Out -> true in
  let fails_if code = fail_if around.fails (if wants_reason then code () else nothing) in
  match f with
  | Take ->
      let code, (rows : named) = keep around Types.Any Anything (first Anything) in
      let test = rows.get @ [ Is choice; Operate Zero_i32 ] @ fail_if around.fails nothing in
      code @ test @ into want Anything (rows.get @ [ help m "take" ])
  | Put ->
      let sent =
        match args with [ sent ] -> List.concat_map (value Anything) (labelled m sent [ "key"; "value" ]) | _ -> sent
      in
      put_keys_in_order m name.at before_label;
      put_keys_in_order m name.at (types_in_calls m e);
      into want Anything (first Anything @ sent @ [ help m "put" ])
  | Remove ->
      put_keys_in_order m name.at before_label;
      into want Anything (first Anything @ sent @ [ help m "remove" ])
  | Map_len ->
      let code, (rows : named) = keep around Types.Any Anything (first Anything) in
      into want Whole (code @ rows.get @ [ Is choice; If ([ I64 ], how_many rows, [ Number 0L ]) ])
  | Len -> into want Whole (first Words @ Wasm_text.count)
  | Chars -> into want Anything (first Words @ [ help m "chars" ])
  | Split ->
      order_kind m Numbers;
      into want Anything (texts () @ [ help m "split" ])
  | Contains ->
      let test = [ help m "where"; Number_i32 0; Operate Less_i32 ] in
      texts () @ test @ fail_if around.fails nothing @ into want Nothing []
  | To_int ->
      let code, (text : named) = keep around Types.Text Words (first Words) in
      let why () = (Text "\"" :: text.get) @ [ Wasm_text.join; Text "\" is not a whole number"; Wasm_text.join ] in
      code @ text.get @ [ help m "to int"; Operate Zero_i32 ] @ fails_if why @ turn Whole want
  | Round -> first want
  | Abs ->
      let code, (n : named) = keep around Types.Int Whole (first Whole) in
      let test = n.get @ [ Number 0L; Operate Less_i64 ] in
      let minus = (Number 0L :: n.get) @ [ help m "subtract" ] in
      into want Whole (code @ test @ [ If ([ I64 ], minus, n.get) ])
  | Code ->
      let code, (n : named) = keep around Types.Int Whole (first Words @ Wasm_text.first_sign) in
      let why () = [ Text "an empty text has no first sign" ] in
      code @ n.get @ [ Number 0L; Operate Less_i64 ] @ fails_if why @ into want Whole n.get
  | Char ->
      let code, (n : named) = keep around Types.Int Whole (first Whole) in
      let why () = (Text "no sign has the number " :: n.get) @ [ help m "show"; Wasm_text.join ] in
      let is_large = n.get @ [ Number 0x10ffffL; Operate Greater_i64 ] in
      let is_negative = n.get @ [ Number 0L; Operate Less_i64; Operate Add_i32 ] in
      (* Halves of a sign, which only UTF-16 has. *)
      let is_half = n.get @ [ Number (-0xd800L); Operate Add_i64; Number 0x800L; Operate Less_unsigned_i64 ] in
      let test = is_large @ is_negative @ is_half @ (Operate Add_i32 :: fails_if why) in
      code @ test @ into want Words (n.get @ [ Operate To_i32; Wasm_text.of_sign ])
  | Byte ->
      let code, (n : named) = keep around Types.Int Whole (first Whole) in
      let why () = [ Text "a byte is a whole number from 0 to 255" ] in
      let test = n.get @ [ Number 256L; Operate Less_unsigned_i64; Operate Zero_i32 ] @ fails_if why in
      code @ test @ into want Anything (n.get @ [ Operate To_i32; On_octets One_octet ])
  | To_bytes -> into want Anything (first Words @ [ help m "to bytes" ])
  | Bytes_len -> into want Whole (first Anything @ [ As Octets; On_octets How_many_octets; Operate To_i64 ])
  | Bytes_add -> into want Anything (first Anything @ sent @ [ help m "add bytes" ])
  | To_text ->
      let code, (text : named) = keep around Types.Text Words (first Anything @ [ help m "to text" ]) in
      let why () = [ Text "these bytes are no text" ] in
      code @ text.get @ (Wasm_text.is_missing :: fails_if why) @ into want Words text.get
  | To_number -> refuse name.at "`%s`" name.name

(** The values under the labels of what is sent to something that isn't written in the language. *)
and labelled m (sent : Syntax.expr) names =
  let part = function Field_is ([ (name : name) ], value) -> Some (name.name, value) | _ -> None in
  let all = match sent.it with Record all -> List.filter_map part all | _ -> [] in
  let values = List.filter_map (fun name -> List.assoc_opt name all) names in
  if List.compare_lengths names values <> 0 then refuse sent.place "labels that aren't written in the call"
  else if List.map fst all <> names && not (List.for_all (is_plain m) values) then
    refuse sent.place "labels in another order than the function has them"
  else values

(** Asks for an effect. If nothing in the program answers it, whoever runs the program does. *)
and reach m around want (effect_ : Program.effect_ Program.named) args =
  let signature = effect_.is.signature in
  let is_answered = Hashtbl.mem m.answered effect_.at && not m.is_for_maps in
  let takes, args =
    match (signature.takes, args) with
    | [ { is = Product (_ :: _ as labels); _ } ], [ sent ] when not is_answered ->
        (List.map (fun (l : label) -> l.ty) labels, labelled m sent (List.map (fun (l : label) -> l.name.name) labels))
    | [ { is = Product []; _ } ], [ _ ] when not is_answered -> ([], [])
    | _ -> (signature.takes, args)
  in
  let types = List.map (in_effect m effect_) takes in
  let forms = List.map (form_of m) types in
  if m.is_for_maps then
    into want Whole (List.concat (List.map2 (expr m around) forms args) @ [ Call "order"; Operate To_i64_signed ])
  else if is_answered then
    let sent = List.concat (List.map2 (expr m around) forms args) in
    let form = form_of m (in_effect m effect_ signature.gives) in
    let code = sent @ [ Suspend (tag_of m effect_) ] in
    if want = Anything then code else code @ if want = Nothing then [ Drop ] else into want form (turn Anything form)
  else
    let sent =
      List.map2
        (fun (form, type_) (e : Syntax.expr) ->
          match (form, form_at m e) with
          | Anything, ((Whole | Words) as better) when Program.memory_effect m.program effect_ = None ->
              (better, type_, expr m around better e)
          | _ -> (form, type_, expr m around form e))
        (List.combine forms types) args
    in
    outside m want effect_ sent

(** Does what the program doesn't answer itself. A place is a part of the program, and for all others it calls something
    that whoever runs it gives to it. *)
and outside m want (effect_ : Program.effect_ Program.named) sent =
  let codes = List.concat_map (fun (_, _, code) -> code) sent in
  match (Program.memory_effect m.program effect_, sent) with
  | Some New, _ -> into want Anything (codes @ [ Make Cell ])
  | Some Load, _ -> into want Anything (codes @ [ As Cell; Wasm.Take (Cell, 0) ])
  | Some Save, [ (_, _, place); (_, _, value) ] -> place @ (As Cell :: value) @ (Change_cell :: into want Nothing [])
  | _ ->
      let signature = effect_.is.signature in
      let one (form, type_, code) =
        if form <> Anything then (form, false, code)
        else if is_bytes m type_ then (
          m.gives_bytes <- true;
          (Anything, true, code))
        else (Words, false, code @ shown m Anything)
      in
      let sent = List.map one sent in
      let gives = form_of m (in_effect m effect_ signature.gives) in
      if gives = Anything then refuse effect_.at "an effect that gives data";
      let file = (Program.file m.program effect_.at).name in
      let letter (form, is_bytes, _) =
        match form with Whole -> "n" | Words -> "t" | Anything when is_bytes -> "b" | Nothing | Anything -> ""
      in
      let name = Printf.sprintf "%s.%s %s" file effect_.called (String.concat "" (List.map letter sent)) in
      let takes = List.concat_map (fun (form, _, _) -> types_of form) sent in
      use_import m { name; from = (file, effect_.called); takes; gives = types_of gives };
      if signature.fails <> None then m.outside_fails <- true;
      into want gives (List.concat_map (fun (_, _, code) -> code) sent @ [ Call name ])

(* --- functions *)

and inputs_of (e : Syntax.expr) = match e.it with Function { takes; _ } -> List.length takes | _ -> 0

and input_type m id at =
  let one (key : State.key) = List.nth_opt key.takes at in
  joined m (List.filter_map one (Option.value (Hashtbl.find_opt m.known.keys id) ~default:[]))

(** The forms of what a function takes and gives, from all calls of it. *)
and signature_of m (e : Syntax.expr) =
  let keys = Option.value (Hashtbl.find_opt m.known.keys e.id) ~default:[] in
  let gives = List.filter_map (fun key -> Hashtbl.find_opt m.checker.table key) keys in
  let gives = joined m (List.map (fun (one : Types.outcome) -> one.gives) gives) in
  (List.init (inputs_of e) (fun at -> form_of m (input_type m e.id at)), form_of m gives)

(** The function in the module for one with a name. *)
and function_named m (e : Syntax.expr) =
  let name = Printf.sprintf "f %d%s" e.id m.scope in
  let forms, form = signature_of m e in
  add_function m name ~takes:(List.concat_map types_of forms) ~gives:(types_of form) (fun making ->
      let input (all, place) at form =
        let type_ = input_type m e.id at in
        if form = Nothing then ({ get = []; form; type_ } :: all, place)
        else ({ get = [ Get place ]; form; type_ } :: all, place + 1)
      in
      let all, _ =
        List.fold_left (fun found (at, form) -> input found at form) ([], 0) (List.mapi (fun at f -> (at, f)) forms)
      in
      body m (start_of making ~names:Names.empty ~last:(Some form)) form (List.rev all) e);
  name

and body m around want values (e : Syntax.expr) =
  match e.it with
  | Function { takes; body } -> arms m around want values [ only_arm e takes body ] None
  | _ -> refuse e.place "this"

(** A function as a value, with what it uses from around it. *)
and closure m around (e : Syntax.expr) types =
  let count = List.length types in
  let code = code_of count in
  let used = Option.value (Hashtbl.find_opt m.program.used e.id) ~default:Program.Name_set.empty in
  let used =
    List.filter_map
      (fun name -> Option.map (fun (one : named) -> (name, one)) (Names.find_opt name around.names))
      (Program.Name_set.elements used)
  in
  let nowhere, used = List.partition (fun (_, (one : named)) -> one.form = Nothing) used in
  let holds = List.concat_map (fun (_, (one : named)) -> types_of one.form) used in
  let shape = Closure { code; holds } in
  let name = Printf.sprintf "value %d%s" e.id m.scope in
  add_function m name
    ~takes:(Any :: List.map (fun _ -> Any) types)
    ~gives:[ Any ]
    (fun making ->
      let around = start_of making ~names:(Names.of_list nowhere) ~last:(Some Anything) in
      let take (code, names) (at, (name, (one : named))) =
        let first, kept = keep around one.type_ one.form [ Get 0; As shape; Take (shape, at + 1) ] in
        (code @ first, Names.add name kept names)
      in
      let code, names = List.fold_left take ([], around.names) (List.mapi (fun at one -> (at, one)) used) in
      let input at type_ =
        let form = form_of m type_ in
        if form = Nothing then ([], { get = []; form; type_ })
        else keep around type_ form (into form Anything [ Get (at + 1) ])
      in
      let first, values = List.split (List.mapi input types) in
      if Hashtbl.mem m.known.keys e.id then code @ List.concat first @ body m { around with names } Anything values e
      else [ Unreachable ]);
  (Function_value name :: List.concat_map (fun (_, (one : named)) -> one.get) used) @ [ Make shape ]

(** Something at the top of a file. *)
and top m place want : Program.meaning option -> instruction list = function
  | Some (Value { is = { it = Number _ | Text ([] | [ Plain _ ]) | Make (_, None); _ } as e; _ }) ->
      expr m (start_of (new_making 0) ~names:Names.empty ~last:None) want e
  | Some (Value { is = { it = Function _; _ } as e; _ }) ->
      let types = List.init (inputs_of e) (input_type m e.id) in
      into want Anything (closure m (start_of (new_making 0) ~names:Names.empty ~last:None) e types)
  | Some (Value { is; _ }) ->
      let name = Printf.sprintf "top %d" is.id in
      let form = form_at m is in
      if not (List.exists (fun (other, _, _) -> other = name) m.globals) then m.globals <- (name, is, form) :: m.globals;
      if form = Nothing || want = Nothing then into want Nothing [] else into want form [ Get_global name ]
  | Some (Effect _) -> refuse place "an effect that is used as a function"
  | _ -> refuse place "this name"

(* --- the whole program *)

(** Which effects have an arm in something that can run. *)
let look_for_answers m =
  let look (e : expr) =
    match e.it with
    | Match { effects; _ } ->
        List.iter
          (fun (one : effect_arm) ->
            Option.iter
              (fun (found : Program.effect_ Program.named) -> Hashtbl.replace m.answered found.at ())
              (Program.effect_of m.program one.effect_))
          effects
    | _ -> ()
  in
  Hashtbl.iter (fun id _ -> Syntax.iter look (Checker.code m.checker id).value) m.known.keys

let module_of m (main : expr) main_key =
  let start = function_named m main in
  let reaches =
    Option.fold (Hashtbl.find_opt m.checker.table main_key) ~none:[] ~some:(fun (o : Types.outcome) ->
        Types.Reaches.elements o.reaches)
  in
  (* What the program answers in one place can still be asked in another, where only the world outside can answer. *)
  let left =
    List.filter_map
      (function
        | Types.Known { at; _ } when Hashtbl.mem m.answered at -> Hashtbl.find_opt m.checker.effects at | _ -> None)
      reaches
  in
  let is_simple = left = [] && m.globals = [] in
  let name = if is_simple then start else "main" in
  if not is_simple then
    add_function m name ~takes:[] ~gives:[] (fun making ->
        let around = start_of making ~names:Names.empty ~last:None in
        let set (name, e, form) = expr m around form e @ if form = Nothing then [] else [ Set_global name ] in
        (* Working out one value can lead to another one, which then has to come first. *)
        let rec all done_ =
          match List.filter (fun (name, _, _) -> not (List.mem_assoc name done_)) m.globals with
          | [] -> done_
          | ((name, _, _) as one) :: _ -> all ((name, set one) :: done_)
        in
        let made = all [] in
        let in_order =
          List.sort (fun (_, (a : expr), _) (_, (b : expr), _) -> compare a.id b.id) m.globals
          |> List.concat_map (fun (name, _, _) -> Option.value (List.assoc_opt name made) ~default:[])
        in
        let _, form = signature_of m main in
        if left = [] then in_order @ into Nothing form [ Call start ]
        else
          let ask = "ask main" in
          add_function m ask ~takes:[ Any ] ~gives:[] (fun _ -> into Nothing form [ Call start ]);
          let answer (effect_ : Program.effect_ Program.named) =
            let takes = List.map (in_effect m effect_) effect_.is.signature.takes in
            let code _ (values : named list) =
              outside m Anything effect_ (List.map (fun (one : named) -> (one.form, one.type_, one.get)) values)
            in
            (effect_, takes, false, code)
          in
          if List.exists (fun (one : Program.effect_ Program.named) -> one.is.signature.fails <> None) left then
            refuse main.place "an effect that can fail, and is answered in some places only";
          in_order @ handle m around Nothing ~name:ask ~takes:[] ~captured:[] (List.map answer left));
  let read_bytes = if m.gives_bytes then [ "bytes.len"; "bytes.at" ] else [] in
  List.iter (add_helper m) read_bytes;
  if m.has_order then (
    let order = order_of ~as_text:Wasm_text.as_text ~order_of_texts:Wasm_text.order m.ordered in
    Hashtbl.replace m.functions order.name (Some order);
    m.order <- order.name :: m.order;
    add_calls_of m order);
  let functions =
    List.rev_map
      (fun name -> Must.some (Option.join (Hashtbl.find_opt m.functions name)) ~why:"every function is finished")
      m.order
  in
  let globals =
    List.filter_map (fun (name, _, form) -> Option.map (fun t -> (name, t)) (List.nth_opt (types_of form) 0)) m.globals
  in
  {
    imports = List.map snd (List.sort compare (List.of_seq (Hashtbl.to_seq m.imports)));
    functions;
    globals;
    exported = ("main", name) :: List.map (fun name -> (name, name)) read_bytes;
    exported_tag = (if m.outside_fails then Some failure else None);
  }

let start_with (c : State.checker) starts ~for_maps ~is_for_maps ~first_choice =
  let known = known_from c starts ~is_left_out:(fun _ -> false) in
  let m =
    {
      checker = c;
      program = c.program;
      everything = known;
      known;
      scope = "";
      scopes = Hashtbl.create 8;
      answered = Hashtbl.create 8;
      choices = numbers_of c.program ~first:first_choice;
      functions = Hashtbl.create 64;
      order = [];
      imports = Hashtbl.create 8;
      globals = [];
      outside_fails = false;
      gives_bytes = false;
      ordered = [];
      has_order = false;
      for_maps;
      is_for_maps;
    }
  in
  look_for_answers m;
  m

let starts_of (c : State.checker) (value : expr) =
  Hashtbl.fold (fun (key : State.key) _ all -> if key.code.id = value.id then key :: all else all) c.finished []

(** The functions for maps. They are written in the language, in [in_wasm/map.semla]. *)
let for_maps =
  lazy
    (let read _ = Ok Library.map_in_wasm in
     let program =
       match Program.read ~read "map.semla" with
       | _, Ok program -> program
       | _, Error _ -> Must.broken "the file for maps has mistakes"
     in
     let checker, _ = Checker.everything program in
     let top = (Program.main_file program).top in
     let functions =
       List.filter_map
         (function name, Program.Value { is = { it = Function _; _ } as value; _ } -> Some (name, value) | _ -> None)
         (Names.bindings top)
     in
     let main = Must.some (List.assoc_opt "main" functions) ~why:"the file for maps has a `main`" in
     let m = start_with checker (starts_of checker main) ~for_maps:(lazy []) ~is_for_maps:true ~first_choice:0 in
     (* An empty map is [()], which is the choice 0. *)
     (match Names.find_opt "Empty" top with
     | Some (Choice { is = { of_type; number; _ }; _ }) when number_of m of_type number = 0 -> ()
     | _ -> Must.broken "an empty map isn't the first choice");
     let functions = List.filter (fun (name, _) -> name <> "main" && name <> "uses") functions in
     let names = List.map (fun (name, value) -> (function_named m value, name)) functions in
     (* What the compiler calls with the values one after another gets a function of its own that puts them together. *)
     let labels (value : expr) =
       match value.it with
       | Function { takes = [ { takes = Map_is { slots; _ }; _ } ]; _ } ->
           List.filter_map (function At_field name, _ -> Some name.name | _ -> None) slots
       | _ -> []
     in
     let inner name = "labelled " ^ name in
     let names =
       let own name =
         if labels (Must.some (List.assoc_opt name functions) ~why:"it is one of them") = [] then name else inner name
       in
       List.map (fun (made, name) -> (made, own name)) names
     in
     let named name = Option.value (List.assoc_opt name names) ~default:name in
     let from_outside (name, value) =
       match labels value with
       | [] -> None
       | labels ->
           let sorted = List.sort compare labels in
           let get label = Get (Must.some (List.find_index (String.equal label) labels) ~why:"it is one of them") in
           let body = List.map get sorted @ [ Make (record sorted); Call_last (inner name) ] in
           Some { name; takes = List.map (fun _ -> Any) labels; gives = [ Any ]; locals = []; body }
     in
     let rename = function
       | Call name -> [ Call (named name) ]
       | Call_last name -> [ Call_last (named name) ]
       | one -> [ one ]
     in
     let one (made, name) =
       let one = Must.some (Option.join (Hashtbl.find_opt m.functions made)) ~why:"every function is finished" in
       { one with name; body = Wasm.change rename one.body }
     in
     List.map one names @ List.filter_map from_outside functions)

let program (c : State.checker) =
  let main = Program.main_file c.program in
  match Names.find_opt "main" main.top with
  | Some (Value { is = { it = Function _; _ } as value; _ }) -> (
      let starts = starts_of c value in
      (* The first two choices are a map without rows and one with rows. *)
      let m = start_with c starts ~for_maps ~is_for_maps:false ~first_choice:2 in
      try Ok (module_of m value (Must.first starts ~why:"the checker has worked out `main`"))
      with Diagnostic.Error error -> Error error)
  | Some (Value { at; _ }) ->
      Error (Diagnostic.make at "wasm needs `main` written as a function" ~help:"write `main = () -> ..`")
  | _ ->
      let place : place = { file = Must.last c.program.order ~why:"a program has a file"; start = 0; stop = 0 } in
      Error (Diagnostic.make place "this file has no `main`" ~help:"a program starts with `export main = () -> [ .. ]`")
