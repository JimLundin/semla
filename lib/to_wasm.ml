open Syntax
open Wasm
module Names = Program.Names

(* --- how values are held *)

(** What a value is while the program runs. The types say which one it is, so nothing has to ask. *)
type form =
  | Nothing  (** it takes no place at all *)
  | Whole  (** an [i64] *)
  | Words  (** a text, which belongs to the engine *)
  | Anything  (** the one that all others can become *)

let types_of = function Nothing -> [] | Whole -> [ I64 ] | Words -> [ Extern ] | Anything -> [ Any ]

(** A whole number where anything can stand. *)
let boxed = Struct [ I64 ]

(** A choice that holds something: its number, and what it holds. One that holds nothing is only a small number. *)
let choice = Struct [ I32; Any ]

let record labels = Struct (List.map (fun _ -> Any) labels)

(** A function value gets itself first, for what it uses from around it. *)
let code_of count =
  let inputs = List.init count (fun _ -> Any) in
  Function (Any :: inputs, [ Any ])

let nothing = [ Number_i32 0; Make_small ]
let failure = { takes = [ Any ]; gives = []; called = "fail" }

(* --- what the module needs besides the program *)

(** Functions that wasm has no instruction for. Only those that are used get into the module. *)
let helpers : func list =
  let whole name body = { name; takes = [ I64; I64 ]; gives = [ I64 ]; locals = [ I64 ]; body } in
  [
    (* Whole numbers are exact, so the program stops where 64 bits are not enough. *)
    whole "add"
      [
        Get 0;
        Get 1;
        Operate Add_i64;
        Tee 2;
        Get 0;
        Operate Xor_i64;
        Get 2;
        Get 1;
        Operate Xor_i64;
        Operate And_i64;
        Number 0L;
        Operate Less_i64;
        If ([], [ Unreachable ], []);
        Get 2;
      ];
    whole "subtract"
      [
        Get 0;
        Get 1;
        Operate Subtract_i64;
        Tee 2;
        Get 0;
        Operate Xor_i64;
        Get 0;
        Get 1;
        Operate Xor_i64;
        Operate And_i64;
        Number 0L;
        Operate Less_i64;
        If ([], [ Unreachable ], []);
        Get 2;
      ];
    whole "multiply"
      [
        Get 0;
        Get 1;
        Operate Multiply_i64;
        Set 2;
        Get 0;
        Operate Zero_i64;
        Operate Zero_i32;
        If ([], [ Get 2; Get 0; Operate Divide_i64; Get 1; Operate Unequal_i64; If ([], [ Unreachable ], []) ], []);
        Get 2;
      ];
    (* What is left after dividing has the sign of the second number, as in the language. *)
    whole "remainder"
      [
        Get 0;
        Get 1;
        Operate Remainder_i64;
        Tee 2;
        Get 1;
        Operate Xor_i64;
        Number 0L;
        Operate Less_i64;
        Get 2;
        Operate Zero_i64;
        Operate Zero_i32;
        Operate And_i32;
        If ([ I64 ], [ Get 2; Get 1; Operate Add_i64 ], [ Get 2 ]);
      ];
    {
      name = "digits";
      takes = [ I64 ];
      gives = [ Extern ];
      locals = [];
      body =
        [
          Get 0;
          Number 10L;
          Operate Less_unsigned_i64;
          If ([ Extern ], [ Text "" ], [ Get 0; Number 10L; Operate Divide_unsigned_i64; Call "digits" ]);
          Get 0;
          Number 10L;
          Operate Remainder_unsigned_i64;
          Operate To_i32;
          Number_i32 48;
          Operate Add_i32;
          Call "sign";
          Call "concat";
        ];
    };
    {
      name = "show";
      takes = [ I64 ];
      gives = [ Extern ];
      locals = [];
      body =
        [
          Get 0;
          Number 0L;
          Operate Less_i64;
          If
            ( [ Extern ],
              [ Text "-"; Number 0L; Get 0; Operate Subtract_i64; Call "digits"; Call "concat" ],
              [ Get 0; Call "digits" ] );
        ];
    };
    (* Which choice something is, or -1 if it is none. *)
    {
      name = "which";
      takes = [ Any ];
      gives = [ I32 ];
      locals = [];
      body =
        [
          Get 0;
          Is_small;
          If
            ( [ I32 ],
              [ Get 0; As_small ],
              [ Get 0; Is choice; If ([ I32 ], [ Get 0; As choice; Take (choice, 0) ], [ Number_i32 (-1) ]) ] );
        ];
    };
  ]

(** What every engine with JavaScript has for texts. *)
let text_functions : import list =
  let one name outside takes gives = { name; from = ("wasm:js-string", outside); takes; gives } in
  [
    one "concat" "concat" [ Extern; Extern ] [ Extern_there ];
    one "same" "equals" [ Extern; Extern ] [ I32 ];
    one "order" "compare" [ Extern; Extern ] [ I32 ];
    one "is_text" "test" [ Extern ] [ I32 ];
    one "sign" "fromCharCode" [ I32 ] [ Extern_there ];
  ]

(* --- what is known while the module is made *)

type t = {
  checker : State.checker;
  program : Program.t;
  seen : (int, Types.t list) Hashtbl.t;  (** the types of every expression, in all calls that lead from [main] *)
  calls : (int, State.key list) Hashtbl.t;  (** what every call can be a call of *)
  keys : (int, State.key list) Hashtbl.t;  (** the types that every function is called with *)
  answered : (place, unit) Hashtbl.t;  (** the effects that have an arm somewhere *)
  choices : (int * int, int) Hashtbl.t;  (** the number of every choice, by its type and its place there *)
  functions : (string, func option) Hashtbl.t;  (** [None] for one that is being made *)
  mutable order : string list;  (** the last one comes first *)
  imports : (string, import) Hashtbl.t;
  mutable globals : (string * expr * form) list;  (** values at the top of a file, the last one first *)
  mutable outside_fails : bool;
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
let type_of m (e : expr) = joined m (Option.value (Hashtbl.find_opt m.seen e.id) ~default:[])
let form_at m e = form_of m (type_of m e)

(** The labels of a product in the order that it is held in, with their types. *)
let labels_of m place t =
  let all t =
    match Fit.rows_of m.checker t with Some { labels; keys = []; others = None } -> labels | _ -> refuse place "a map"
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

(** Every choice in the whole program has its own number, so failures of several types can be told apart. *)
let number_of m of_type number =
  match Hashtbl.find_opt m.choices (of_type, number) with
  | Some found -> found
  | None ->
      let next = Hashtbl.length m.choices + 1 in
      Hashtbl.replace m.choices (of_type, number) next;
      next

(* --- from one form to another *)

let turn from into =
  match (from, into) with
  | Nothing, Nothing | Whole, Whole | Words, Words | Anything, Anything -> []
  | (Whole | Words | Anything), Nothing -> [ Drop ]
  | Nothing, Anything -> nothing
  (* Only what never gives a value is in this form where another one is wanted. *)
  | Nothing, (Whole | Words) | Whole, Words | Words, Whole -> [ Unreachable ]
  | Whole, Anything -> [ Make boxed ]
  | Words, Anything -> [ Text_to_any ]
  | Anything, Whole -> [ As boxed; Take (boxed, 0) ]
  | Anything, Words -> [ Any_to_text ]

let into want from code = if ends code then code else code @ turn from want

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
  match List.find_opt (fun (one : import) -> one.name = name) text_functions with
  | Some one -> use_import m one
  | None -> (
      match List.find_opt (fun (one : func) -> one.name = name) helpers with
      | Some one when not (Hashtbl.mem m.functions name) ->
          Hashtbl.replace m.functions name (Some one);
          m.order <- name :: m.order;
          let rec look = function Call name -> add_helper m name | If (_, a, b) -> List.iter look (a @ b) | _ -> () in
          List.iter look one.body
      | _ -> ())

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

(* --- failures *)

let fail goal reason =
  match goal with
  | Out -> reason @ [ Throw failure ]
  | To { label; reason = true } -> reason @ [ Break label ]
  | To { label; reason = false } -> (
      (* Working out the reason can still do something. *)
      match reason with
      | [ Number_i32 _; Make_small ] | [ Text _; Text_to_any ] | [ Get _ ] -> [ Break label ]
      | _ -> reason @ [ Drop; Break label ])

(** Where a [?] goes from here. *)
let leaving around =
  match around.leaves with
  | Out when around.caught ->
      around.making.has_way_out <- true;
      To { label = around.making.way_out; reason = true }
  | goal -> goal

(** Whether calling something can fail. *)
let call_fails m (e : expr) =
  match e.it with
  | Call { f; args; _ } -> (
      match (Program.meaning m.program f, f.it, args) with
      | Some (Effect effect_), _, _ -> effect_.is.fails <> None
      | Some Assert, _, _ -> false
      | None, Access (_, { name = "remainder"; _ }), [ { it = Number n; _ } ] when Hashtbl.find_opt m.calls e.id = None
        ->
          Q.sign n = 0
      | _ -> (
          match Hashtbl.find_opt m.calls e.id with
          | None | Some [] -> true
          | Some keys ->
              let fails key =
                Option.fold (Hashtbl.find_opt m.checker.table key) ~none:true ~some:(fun (o : Types.outcome) ->
                    not (Types.Reasons.is_empty o.fails))
              in
              List.exists fails keys))
  | _ -> false

let takes_every_failure (arms : arm list) =
  let every (arm : arm) = (arm.rest && arm.choices = []) || List.exists (List.for_all takes_all) arm.choices in
  List.exists every arms

(** Whether something can fail where it stands. With [~thrown] only as an exception, which is what a call does. *)
let rec can_fail m ~thrown (e : expr) =
  let can_fail = can_fail m ~thrown in
  match e.it with
  | Call _ -> call_fails m e || List.exists can_fail (inside e)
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
let rec is_plain (e : expr) =
  match e.it with
  | Number _ | Name _ | Function _ | Make (_, None) -> true
  | Text pieces -> List.for_all (function Plain _ -> true | Hole _ -> false) pieces
  | Access (e, _) -> is_plain e
  | _ -> false

(** Works out an expression, and leaves its value in the form [want]. *)
let rec expr m around want (e : expr) : instruction list =
  let value ?(around = { around with last = None }) = expr m around in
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
          let labels = labels_of m e.place t in
          let at = place_of_label name.at labels name.name in
          into want Anything (value Anything inside @ [ As (record labels); Take (record labels, at) ])
      | meaning -> top m e.place want meaning)
  | Make (path, inside) ->
      let form, code = make m { around with last = None } e path inside in
      into want form code
  | Record [] -> into want Nothing []
  | Record all -> into want Anything (product m { around with last = None } e.place (type_of m e) [] all)
  | Negate { it = Number n; _ } -> into want Whole [ Number (whole e.place (Q.neg n)) ]
  | Negate a -> into want Whole ((Number 0L :: value Whole a) @ [ help m "subtract" ])
  | Calculate (operator, a, b) ->
      let a = value Whole a in
      let b = value Whole b in
      let name =
        match operator with
        | Add -> "add"
        | Subtract -> "subtract"
        | Multiply -> "multiply"
        | Divide -> refuse e.place "`/`"
      in
      let code =
        match (operator, b) with
        | Subtract, [ Number n ] when n <> Int64.min_int -> a @ [ Number (Int64.neg n); help m "add" ]
        | _ -> a @ b @ [ help m name ]
      in
      into want Whole code
  | Compare (comparison, a, b) when want = Nothing -> (
      match around.fails with
      | To { label; reason = false } -> compare_ m around (negated comparison) a b @ [ Break_if label ]
      | goal -> compare_ m around (negated comparison) a b @ [ If ([], fail goal nothing, []) ])
  | Compare (comparison, a, b) ->
      let form = form_at m a in
      let code, kept = keep around (type_of m a) form (value form a) in
      let test = compare_with m around (negated comparison) kept.get form a b in
      code @ test @ [ If ([], fail around.fails nothing, []) ] @ into want form kept.get
  | Up_to _ -> refuse e.place "a range"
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
  | Pass ({ it = Call _ | Match _; _ } as inside) when pass_on.last <> None && around.leaves = Out && not around.caught
    ->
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
  match (form, other) with
  | Whole, Whole -> first @ second Whole @ [ Operate (compare_whole comparison) ]
  | Words, Words -> (
      match comparison with
      | Equal -> first @ second Words @ [ help m "same" ]
      | Not_equal -> first @ second Words @ [ help m "same"; Operate Zero_i32 ]
      | _ -> first @ second Words @ [ help m "order"; Number_i32 0; Operate (compare_order comparison) ])
  | Anything, Anything -> (
      let holds_nothing t =
        match Fit.base m.checker t with
        | Types.Named id ->
            let all = Program.choices_of (Dynarray.get m.program.types id).is.definition in
            all <> [] && List.for_all (fun (one : Syntax.choice) -> one.holds = None) all
        | _ -> false
      in
      let small t = List.for_all holds_nothing (Fit.parts m.checker t) in
      match comparison with
      | (Equal | Not_equal) when small (type_of m a) && small (type_of m b) ->
          let how = if comparison = Equal then Equal_i32 else Unequal_i32 in
          first @ (As_small :: second Anything) @ [ As_small; Operate how ]
      | _ -> refuse a.place "comparing data")
  | _ -> refuse a.place "comparing values of several types"

and text m around pieces =
  let piece = function
    | Plain text -> [ Text text ]
    | Hole { as_data = true; value } -> refuse value.place "`:?`"
    | Hole { as_data = false; value } -> words m around value
  in
  match List.map piece pieces with
  | [] -> [ Text "" ]
  | first :: rest -> first @ List.concat_map (fun one -> one @ [ help m "concat" ]) rest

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
  add_function m name ~takes:[ Any ] ~gives:[ Extern ] (fun _ ->
      [ Get 0; Is boxed; If ([ Extern ], [ Get 0; As boxed; Take (boxed, 0); help m "show" ], [ Get 0; Any_to_text ]) ]);
  Call name

(* --- making values *)

and make m around (e : expr) (path : path) inside =
  match (Program.meaning m.program e, inside) with
  | Some (Choice { is = { of_type; number; holds }; _ }), _ -> (
      let number = number_of m of_type number in
      match (inside, holds) with
      | Some inside, Some holds ->
          (Anything, (Number_i32 number :: made_of m around holds Anything inside) @ [ Make choice ])
      | _ -> (Anything, [ Number_i32 number; Make_small ]))
  | Some (Type { is = { definition; _ }; _ }), Some inside ->
      let form = form_of m (Fit.held m.checker definition) in
      (form, made_of m around definition form inside)
  | _ -> refuse path.name.at "this"

(** What is written out gets the labels that were left out. *)
and made_of m around (definition : ty) want (inside : expr) =
  match (definition.is, inside.it) with
  | Product labels, Record all when labels <> [] ->
      let t = Fit.held m.checker definition in
      into want Anything (product m around inside.place t labels all)
  | (Rows _ | Function _), _ -> refuse inside.place "a map"
  | _ -> expr m around want inside

and product m around place t (declared : label list) all =
  let labels = labels_of m place t in
  let fields =
    List.filter_map
      (function
        | Field_is ([ name ], value) -> Some (name.name, value)
        | Field_is (_, value) -> refuse value.place "a label of something deeper"
        | Key_is (key, _) -> refuse key.place "a map"
        | Spread _ -> None)
      all
  in
  (* What is written is worked out in the order that it is written in. *)
  let in_order = List.map fst labels = List.map fst fields || List.for_all (fun (_, e) -> is_plain e) fields in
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
        let code, kept = keep around t Anything (expr m around Anything e) in
        Some (code, (kept, labels_of m e.place t))
    | _ -> None
  in
  let before, spreads = List.split (List.filter_map spread all) in
  let field (name, _) =
    let from_spread ((kept : named), others) =
      let at = List.find_index (fun (other, _) -> other = name) others in
      Option.map (fun at -> kept.get @ [ As (record others); Take (record others, at) ]) at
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
  let is_a (t : ty) =
    let wanted = form_of m (Fit.held m.checker t) in
    if sure || (wanted = value.form && value.form <> Anything) then []
    else
      match (wanted, value.form, t.is) with
      | Whole, Anything, _ -> value.get @ [ Is boxed; Operate Zero_i32; Break_if missed ]
      | Words, Anything, _ -> value.get @ [ Any_to_text; help m "is_text"; Operate Zero_i32; Break_if missed ]
      | Anything, Anything, Named _ when Fit.fits m.checker value.type_ (Fit.held m.checker t) -> []
      | _ -> refuse p.from "asking for this type"
  in
  match p.takes with
  | Any t -> (Option.fold t ~none:[] ~some:is_a, around.names)
  | Named_as (name, t) ->
      let test = Option.fold t ~none:[] ~some:is_a in
      let form = Option.fold t ~none:value.form ~some:(fun t -> form_of m (Fit.held m.checker t)) in
      if form = value.form then (test, Names.add name.name value around.names)
      else
        let type_ = Option.fold t ~none:value.type_ ~some:(fun t -> Fit.held m.checker t) in
        let code, kept = keep around type_ form (into form value.form value.get) in
        (test @ code, Names.add name.name kept around.names)
  | Is_number n ->
      let kind = if value.form = Anything then miss_if (value.get @ [ Is boxed; Operate Zero_i32 ]) else [] in
      let n = whole p.from n in
      (kind @ miss_if (into Whole value.form value.get @ [ Number n; Operate Unequal_i64 ]), around.names)
  | Is_text text ->
      let kind =
        if value.form = Anything then miss_if (value.get @ [ Any_to_text; help m "is_text"; Operate Zero_i32 ]) else []
      in
      ( (kind
        @ if sure then [] else miss_if (into Words value.form value.get @ [ Text text; help m "same"; Operate Zero_i32 ])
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
          | Some inside, Some holds when not (takes_all inside && match inside.takes with Any _ -> true | _ -> false) ->
              let type_ = Fit.held m.checker holds in
              let form = form_of m type_ in
              let get = value.get @ (As choice :: Take (choice, 1) :: turn Anything form) in
              let get = if form = Nothing then [] else get in
              let code, kept = keep around type_ form get in
              let deeper, names = pattern m around ~missed ~sure kept inside in
              (test @ code @ deeper, names)
          | _ -> (test, around.names))
      | Some (Type _), Some inside -> pattern m around ~missed ~sure value inside
      | Some (Type { called; _ }), None -> refuse p.from "asking for `%s`" called
      | _ -> refuse p.from "this pattern")
  | Map_is { slots = []; others = None_left } ->
      if value.form = Nothing || sure then ([], around.names)
      else (miss_if (value.get @ [ help m "which" ]), around.names)
  | Map_is { others = Kept name; _ } -> refuse name.at "what is left of a product"
  | Map_is { slots; _ } ->
      let labels = labels_of m p.from value.type_ in
      let slot (code, names) (key, (inside : Syntax.pattern)) =
        match (key, inside.takes) with
        | At_field _, Any None -> (code, names)
        | At_field name, _ ->
            let at = place_of_label name.at labels name.name in
            let type_ = snd (Must.at labels at ~why:"the label is there") in
            let form = form_of m type_ in
            let get = value.get @ (As (record labels) :: Take (record labels, at) :: turn Anything form) in
            let first, kept = keep around type_ form (if form = Nothing then [] else get) in
            let more, names = pattern m { around with names } ~missed ~sure kept inside in
            (code @ first @ more, names)
        | (At_number _ | At_text _ | First), _ -> refuse p.from "a pattern for a map"
      in
      List.fold_left slot ([], around.names) slots

(** The arms for these values, each in the form [want]. [otherwise] is what happens if none takes them, and [None] if the
    checker has found that one always does. *)
and arms m around want (values : named list) (all : arm list) otherwise =
  let rest, others = List.partition (fun (arm : arm) -> arm.rest) all in
  let done_ = new_label () in
  let one ~sure (arm : arm) =
    let fits missed ~sure patterns names =
      List.fold_left2
        (fun (code, names) value p ->
          let more, names = pattern m { around with names } ~missed ~sure value p in
          (code @ more, names))
        ([], names) values patterns
    in
    let missed = new_label () in
    let test, names =
      match arm.choices with
      | [] -> ([], around.names)
      | [ patterns ] -> fits missed ~sure patterns around.names
      | several when sure && List.for_all (List.for_all (fun p -> not (has_names p))) several -> ([], around.names)
      | several ->
          let hit = new_label () in
          let alternative patterns =
            if List.exists has_names patterns then refuse arm.at "names in an arm with `|`";
            let next = new_label () in
            let code, _ = fits next ~sure:false patterns around.names in
            Block (next, [], code @ [ Break hit ])
          in
          ( [ Block (hit, [], List.map alternative several @ if sure then [ Unreachable ] else [ Break missed ]) ],
            around.names )
    in
    let body = expr m { around with names } want arm.body in
    (missed, test, body)
  in
  let rec go = function
    | [] -> Option.value otherwise ~default:[ Unreachable ]
    | [ last ] when otherwise = None ->
        let _, test, body = one ~sure:true last in
        test @ body
    | first :: rest ->
        let missed, test, body = one ~sure:false first in
        let after = go rest in
        if test = [] then body
        else Block (missed, [], (test @ body) @ if ends body then [] else [ Break done_ ]) :: after
  in
  match go (others @ rest) with Block _ :: _ as code -> [ Block (done_, types_of want, code) ] | code -> code

and has_names (p : Syntax.pattern) =
  match p.takes with
  | Named_as _ -> true
  | Choice_is (_, inside) -> Option.fold inside ~none:false ~some:has_names
  | Map_is { slots; others = None_left | Ignored } -> List.exists (fun (_, p) -> has_names p) slots
  | Map_is { others = Kept _; _ } -> true
  | Any _ | Is_number _ | Is_text _ -> false

(* --- match *)

and match_ m around pass_on want ask answers failures effects =
  let form = if answers = [] then want else form_at m ask in
  let type_ = type_of m ask in
  let asked around =
    if effects = [] then expr m { around with last = None } form ask else answering m around form ask effects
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
    let why = { get = []; form = Anything; type_ = Types.Any } in
    let set, why =
      keep around why.type_ Anything [ Block (failed, [ Any ], first @ if ends first then [] else [ Break done_ ]) ]
    in
    let otherwise = if takes_every_failure failures then None else Some (fail around.fails why.get) in
    [ Block (done_, types_of want, set @ arms m pass_on want [ why ] failures otherwise) ]

(** Whether a call anywhere in it can fail. *)
and can_throw m e =
  let found = ref false in
  Syntax.iter
    (fun e -> match e.it with Call _ when call_fails m e -> found := true | Fail _ -> found := true | _ -> ())
    e;
  !found

(** Works out [ask] on a stack of its own, so that it can wait there for the answers. *)
and answering m around form (ask : Syntax.expr) effects =
  (* A [?] in there would only leave the new stack. *)
  let rec leaves (e : Syntax.expr) =
    match e.it with
    | Function _ -> ()
    | Pass _ | Fail _ -> refuse e.place "a `?` in a match that answers effects"
    | _ -> List.iter leaves (Syntax.inside e)
  in
  leaves ask;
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
  let name = Printf.sprintf "ask %d" ask.id in
  let nowhere = Names.filter (fun _ (one : named) -> one.form = Nothing) around.names in
  let names, _ =
    List.fold_left
      (fun (names, at) (name, (one : named)) -> (Names.add name { one with get = [ Get at ] } names, at + 1))
      (nowhere, 0) used
  in
  add_function m name ~takes:(takes @ [ Any ]) ~gives:(types_of form) (fun making ->
      expr m (start_of making ~names ~last:(Some form)) form ask);
  let arm (effect_, (all : arm list)) =
    let signature : signature = effect_.Program.is in
    let takes = List.map (fun t -> Fit.held m.checker t) signature.takes in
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

and tag_of m (effect_ : signature Program.named) =
  let input t = types_of (form_of m (Fit.held m.checker t)) in
  let file = (Program.file m.program effect_.at).name in
  { takes = List.concat_map input effect_.is.takes; gives = [ Any ]; called = file ^ "." ^ effect_.called }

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
    let forms, form = signature_of m written in
    let sent = List.concat (List.map2 value forms args) in
    let name = function_named m written in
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
  | None, Access (first, name) -> (
      let whole = type_of m first in
      if has_label m whole name.name then call_value m inner is_last want f args
      else
        match method_of m name whole with
        | { body = Written written; _ } -> direct written (first :: args)
        | { body = Built_in Remainder; _ } -> remainder m inner want first args
        | _ -> refuse name.at "`%s`" name.name)
  | _ -> call_value m inner is_last want f args

and has_label m t name =
  match Fit.parts m.checker t with
  | [] -> false
  | first :: _ -> (
      match Fit.rows_of m.checker first with Some { labels; _ } -> List.mem_assoc name labels | None -> false)

and call_value m around is_last want (f : Syntax.expr) args =
  let is_function t = match Fit.base m.checker t with Types.Function _ -> true | _ -> false in
  if not (List.for_all is_function (Fit.parts m.checker (type_of m f))) then refuse f.place "asking a map";
  let code = code_of (List.length args) in
  let shape = Closure { code; holds = [] } in
  let first, kept = keep around (type_of m f) Anything (expr m around Anything f) in
  let sent = List.concat_map (expr m around Anything) args in
  let all = first @ kept.get @ sent @ kept.get @ [ As shape; Take (shape, 0) ] in
  if want = Anything && is_last Anything then all @ [ Call_value_last code ]
  else into want Anything (all @ [ Call_value code ])

(** Only a remainder of 0 fails. *)
and remainder m around want (a : expr) args =
  match args with
  | [ ({ it = Number n; _ } as b) ] when Q.sign n <> 0 ->
      into want Whole (expr m around Whole a @ expr m around Whole b @ [ help m "remainder" ])
  | [ b ] ->
      let first, a = keep around Types.Int Whole (expr m around Whole a) in
      let second, b = keep around Types.Int Whole (expr m around Whole b) in
      let why = [ Text "divided by zero"; Text_to_any ] in
      let test = b.get @ [ Operate Zero_i64; If ([], fail around.fails why, []) ] in
      into want Whole (first @ second @ test @ a.get @ b.get @ [ help m "remainder" ])
  | _ -> refuse a.place "this"

(** Asks for an effect. If nothing in the program answers it, whoever runs the program does. *)
and reach m around want (effect_ : signature Program.named) args =
  let forms = List.map (fun t -> form_of m (Fit.held m.checker t)) effect_.is.takes in
  if Hashtbl.mem m.answered effect_.at then
    let sent = List.concat (List.map2 (expr m around) forms args) in
    let form = form_of m (Fit.held m.checker effect_.is.gives) in
    let code = sent @ [ Suspend (tag_of m effect_) ] in
    if want = Anything then code else code @ if want = Nothing then [ Drop ] else into want form (turn Anything form)
  else
    let sent =
      List.map2
        (fun form (e : Syntax.expr) ->
          match (form, form_at m e) with
          | Anything, ((Whole | Words) as better) -> (better, expr m around better e)
          | _ -> (form, expr m around form e))
        forms args
    in
    outside m want effect_ sent

(** Calls something that whoever runs the program gives to it. *)
and outside m want (effect_ : signature Program.named) sent =
  let sent =
    List.map (fun (form, code) -> if form = Anything then (Words, code @ shown m Anything) else (form, code)) sent
  in
  let gives = form_of m (Fit.held m.checker effect_.is.gives) in
  if gives = Anything then refuse effect_.at "an effect that gives data";
  let file = (Program.file m.program effect_.at).name in
  let letter = function Whole -> "n" | Words -> "t" | Nothing | Anything -> "" in
  let forms = List.map fst sent in
  let name = Printf.sprintf "%s.%s %s" file effect_.called (String.concat "" (List.map letter forms)) in
  use_import m { name; from = (file, effect_.called); takes = List.concat_map types_of forms; gives = types_of gives };
  if effect_.is.fails <> None then m.outside_fails <- true;
  into want gives (List.concat_map snd sent @ [ Call name ])

(* --- functions *)

and inputs_of (e : Syntax.expr) =
  match e.it with
  | Function ({ choices = patterns :: _; _ } :: _) -> List.length patterns
  | Function (_ :: _) -> 1
  | _ -> 0

and input_type m id at =
  let one (key : State.key) = List.nth_opt key.takes at in
  joined m (List.filter_map one (Option.value (Hashtbl.find_opt m.keys id) ~default:[]))

(** The forms of what a function takes and gives, from all calls of it. *)
and signature_of m (e : Syntax.expr) =
  let keys = Option.value (Hashtbl.find_opt m.keys e.id) ~default:[] in
  let gives = List.filter_map (fun key -> Hashtbl.find_opt m.checker.table key) keys in
  let gives = joined m (List.map (fun (one : Types.outcome) -> one.gives) gives) in
  (List.init (inputs_of e) (fun at -> form_of m (input_type m e.id at)), form_of m gives)

(** The function in the module for one with a name. *)
and function_named m (e : Syntax.expr) =
  let name = Printf.sprintf "f %d" e.id in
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
  match e.it with Function all -> arms m around want values all None | _ -> refuse e.place "this"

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
  let name = Printf.sprintf "value %d" e.id in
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
      code @ List.concat first @ body m { around with names } Anything values e);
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

(** The method that a value of this type has. *)
and method_of m (name : name) t : Program.method_ =
  let pick owner = Program.pick m.program ~here:name.at.file owner name.name in
  let rec one steps (t : Types.t) =
    let next owner =
      match (pick owner, t) with
      | Picked found, _ -> found.is
      | _, Types.Named id when steps > 0 -> one (steps - 1) (Fit.made_of m.checker id)
      | _ -> refuse name.at "the method `%s` here" name.name
    in
    match t with
    | Named id -> next (A id)
    | Int | Number | Some_number -> next Numbers
    | Text -> next Texts
    | Map _ | Total _ | Record _ | Mixed _ | Written_map _ -> next Maps
    | _ -> refuse name.at "the method `%s` here" name.name
  in
  match List.map (fun t -> one 20 (State.settled m.checker t)) (Fit.parts m.checker t) with
  | [] -> refuse name.at "the method `%s` here" name.name
  | first :: rest ->
      let id (one : Program.method_) = match one.body with Written e -> e.id | Built_in _ -> -1 in
      if List.exists (fun other -> id other <> id first) rest then refuse name.at "a method of several types";
      first

(* --- the whole program *)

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
            go (List.map fst work.calls @ rest))
  in
  go start;
  found

let add_to table at one =
  let before = Option.value (Hashtbl.find_opt table at) ~default:[] in
  if not (List.mem one before) then Hashtbl.replace table at (one :: before)

(** Which effects have an arm in something that can run. *)
let look_for_answers m =
  let look (e : expr) =
    match e.it with
    | Match { effects; _ } ->
        List.iter
          (fun (one : effect_arm) ->
            Option.iter
              (fun (found : signature Program.named) -> Hashtbl.replace m.answered found.at ())
              (Program.effect_of m.program one.effect_))
          effects
    | _ -> ()
  in
  Hashtbl.iter (fun id _ -> Syntax.iter look (Checker.code m.checker id).value) m.keys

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
          let answer (effect_ : signature Program.named) =
            let takes = List.map (fun t -> Fit.held m.checker t) effect_.is.takes in
            let code _ (values : named list) =
              outside m Anything effect_ (List.map (fun (one : named) -> (one.form, one.get)) values)
            in
            (effect_, takes, false, code)
          in
          if List.exists (fun (one : signature Program.named) -> one.is.fails <> None) left then
            refuse main.place "an effect that can fail, and is answered in some places only";
          in_order @ handle m around Nothing ~name:ask ~takes:[] ~captured:[] (List.map answer left));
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
    exported = [ ("main", name) ];
    exported_tag = (if m.outside_fails then Some failure else None);
  }

let program (c : State.checker) =
  let main = Program.main_file c.program in
  match Names.find_opt "main" main.top with
  | Some (Value { is = { it = Function _; _ } as value; _ }) -> (
      let starts =
        Hashtbl.fold (fun (key : State.key) _ all -> if key.code.id = value.id then key :: all else all) c.finished []
      in
      let m =
        {
          checker = c;
          program = c.program;
          seen = Hashtbl.create 256;
          calls = Hashtbl.create 64;
          keys = Hashtbl.create 64;
          answered = Hashtbl.create 8;
          choices = Hashtbl.create 16;
          functions = Hashtbl.create 64;
          order = [];
          imports = Hashtbl.create 8;
          globals = [];
          outside_fails = false;
        }
      in
      let add (key : State.key) (work : State.work) =
        add_to m.keys key.code.id key;
        Hashtbl.iter (add_to m.seen) work.seen;
        List.iter (fun (called, (e : expr)) -> add_to m.calls e.id called) work.calls
      in
      Hashtbl.iter add (reachable c starts);
      look_for_answers m;
      try Ok (module_of m value (Must.first starts ~why:"the checker has worked out `main`"))
      with Diagnostic.Error error -> Error error)
  | _ ->
      let place : place = { file = Must.last c.program.order ~why:"a program has a file"; start = 0; stop = 0 } in
      Error (Diagnostic.make place "this file has no `main`" ~help:"a program starts with `export main = () => { .. }`")
