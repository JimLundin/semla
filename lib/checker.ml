open Syntax
open Types
open State
open Fit
module Names = Program.Names

(** How many different types a function may call itself with, one inside the other. *)
let different_calls = 10

(** The same when the types aren't known. After these, what it gives is open. *)
let different_open_calls = 4

(** How many maps and records can be inside each other in what a function gives. *)
let deepest_result = 10

(** How often all of the work is repeated at most. *)
let rounds = 30

(** How many types a loop with [from] may go through, before what it has so far stays the same. *)
let rounds_of_loop = 8

let good t = (t, Reasons.empty)
let union_all = List.fold_left Reasons.union Reasons.empty

let rec last_of (body : expr) =
  match body.it with
  | Block steps -> ( match Must.last steps ~why:"a block has a step" with Do e | Let (_, e) -> last_of e)
  | _ -> body

(** Whether it is written to leave the function if something fails, so that its value doesn't matter. *)
let is_attempt (e : expr) =
  let leaves (e : expr) = match e.it with Pass _ | Fail _ -> true | _ -> false in
  match e.it with
  | Pass _ | Fail _ -> true
  | Or (_, second) -> leaves second
  | When { branches = { then_ = None; else_ = Some (Gives e); _ }; _ } -> leaves e
  | When { branches = { then_ = None; else_ = Some (Arms all); _ }; _ } ->
      List.for_all (fun arm -> leaves (last_of arm.body)) all
  | _ -> false

(* --- what is wanted, and what takes care of failures *)

let want c (e : expr) t wanted what =
  let fits = fits ~settling:true c t wanted in
  (if not fits then
     let wrong =
       List.filter (fun part -> not (Fit.fits c part wanted)) (match settled c t with Joined all -> all | t -> [ t ])
     in
     fault c e.place
       ~about:(e, if wrong = [] then t else joined wrong)
       (fun show -> Printf.sprintf "%s has to be %s, but this is %s" what (show (Is wanted)) (show (Is t))));
  fits

let must c e t wanted what =
  let (_ : bool) = want c e t wanted what in
  ()

(** Nothing takes care of these failures any more. *)
let answered c place fails =
  let left = Reasons.filter (function Open _ -> false | _ -> true) fails in
  if not (Reasons.is_empty left) then
    fault c place
      (fun show -> "nothing takes care of " ^ show (Fails left))
      ~help:"pass it on with `?`, give another value with `or`, or take care of it with `when` and `else`"

(** Something takes care of all these failures, whatever the reason. *)
let caught c fails = Reasons.iter (function Open (Some u) -> Hashtbl.replace c.can_fail u () | _ -> ()) fails

(** The type of what [else] gets. *)
let reason_type c fails =
  let one = function Plain -> nothing | Because t -> t | Open (Some u) -> Unknown (Reason_of u) | Open None -> Any in
  join c (List.map one (Reasons.elements fails))

let has_function c t =
  let is_function t = match settled c t with Function _ -> true | _ -> false in
  List.exists is_function (match settled c t with Joined all -> all | t -> [ t ])

let is_data c (e : expr) t = if has_function c t then fault_ c e.place "a function can't be stored"

let printed c (e : expr) t =
  let one part =
    match base c part with
    | Text | Int | Number | Some_number | Any | Never -> ()
    | Unknown u -> ask c u Printed
    | _ ->
        fault c e.place ~about:(e, part)
          (fun show -> "only text and numbers can stand in a text, and this is " ^ show (Is part))
          ~help:"`\"{x:?}\"` writes any data as text"
  in
  List.iter one (parts c t)

(** [Int] if all of these are, and otherwise [Number]. A value that never comes can be both. *)
let number_of c types =
  let bases = List.map (base c) types in
  if List.mem Number bases then Number
  else if List.for_all (fun t -> t = Int || t = Never) bases then Int
  else Some_number

(** The value that a branch, a loop or a function ends with is shown, unless it is plain to see. *)
let hint_end c (e : expr) t =
  match e.it with
  | Record (_ :: _) | Make _ | Calculate _ -> hint c e.place t
  | Row { value = { it = Record (_ :: _) | Make _ | Calculate _; _ } as value; _ } -> (
      match settled c t with Rows (_, t) -> hint c value.place t | _ -> ())
  | _ -> ()

(* --- calls *)

let values = function 1 -> "1 value" | count -> string_of_int count ^ " values"

let right_count c wanted given =
  if wanted <> given then
    fault_ c (frame c).at.place "this function takes %s, but gets %s" (values wanted) (values given);
  wanted = given

(** The expression that was sent as the value with this number. *)
let sent_as c at = Option.value (List.nth_opt (frame c).sent at) ~default:(frame c).at

(** What a written type of a function says about a call. *)
let promised c ?this ({ gives; fails; reaches = _; _ } : signature) =
  let reason t = match written c ?this t with Map (Never, Never) -> Plain | t -> Because t in
  {
    gives = written c ?this gives;
    fails = Reasons.of_list (List.map reason (Option.to_list fails));
    reaches = Reaches.empty;
  }

let known_effect c (effect_ : signature Program.named) =
  Known { shown = Program.effect_name c.program effect_; at = effect_.at }

(** The effects that the words after [!] in a written type stand for. *)
let effects_of c (signature : signature) =
  let of_word word =
    Hashtbl.fold (fun _ e all -> if Program.covers c.program word e then known_effect c e :: all else all) c.effects []
  in
  Reaches.of_list (List.concat_map of_word signature.reaches)

let built_in c (f : Program.built_in) args =
  let takes = match f with Len | Chars | To_int | To_number | Round | Abs -> 1 | _ -> 2 in
  let is wanted =
    let one at t =
      let what =
        match (takes, at) with
        | 1, _ -> "what this function takes"
        | _, 0 -> "the first value"
        | _ -> "the second value"
      in
      must c (sent_as c at) t (Must.at wanted at ~why:"the count is right") what
    in
    List.iteri one args
  in
  let sure wanted gives =
    is wanted;
    { not_yet with gives }
  in
  let or_ reason wanted gives =
    is wanted;
    { not_yet with gives; fails = Reasons.singleton reason }
  in
  if not (right_count c takes (List.length args)) then broken
  else
    match f with
    | Len -> sure [ Text ] Int
    | Split -> sure [ Text; Text ] (Map (Int, Text))
    | Chars -> sure [ Text ] (Map (Int, Text))
    | Contains -> or_ Plain [ Text; Text ] nothing
    | To_int -> or_ (Because Text) [ Text ] Int
    | To_number -> or_ (Because Text) [ Text ] Number
    | Divide -> or_ (Because Text) [ Number; Number ] Number
    | Remainder -> or_ (Because Text) [ Number; Number ] (number_of c args)
    | Round -> sure [ Number ] Int
    | Abs -> sure [ Number ] (number_of c args)

(** What comes of something that isn't known. *)
let open_ u =
  match step_from u with
  | Unknown u as gives ->
      { gives; fails = Reasons.singleton (Open (Some u)); reaches = Reaches.singleton (Passed (Some u)) }
  | gives -> { broken with gives }

let arms_of (e : expr) = match e.it with Function arms -> Some arms | _ -> None

(** How many values a function takes. *)
let count_of arms =
  match List.find_map (fun arm -> List.nth_opt arm.choices 0) arms with Some all -> List.length all | None -> 1

let code c id = Must.find c.codes id ~why:"every function is kept"
let file_of c id = (code c id).value.place.file

(** The type that a method gets first. *)
let type_of_owner : Program.owner -> Types.t = function
  | Maps -> Map (Any, Any)
  | Texts -> Text
  | Numbers -> Number
  | A id -> Named id

(** What a function gets when it is worked out by itself. *)
let own_arguments c id =
  match arms_of (code c id).value with
  | None -> []
  | Some arms ->
      let is_this (m : Program.method_ Program.named) =
        match m.is.body with Written e -> e.id = id | Built_in _ -> false
      in
      let owner =
        Option.map (fun (m : _ Program.named) -> m.Program.is.Program.owner) (List.find_opt is_this c.program.methods)
      in
      List.init (count_of arms) (fun at ->
          match owner with Some owner when at = 0 -> type_of_owner owner | _ -> Unknown (Parameter (id, at)))

(** Unknown types that have been settled since stand in the table as what they are. *)
let settled_key c key = { key with takes = List.map (settled c) key.takes }

let new_work () =
  { faults = []; notes = []; calls = []; made = []; hints = Hashtbl.create 16; seen = Hashtbl.create 64 }

(** Works out a function for these types, or a value. *)
let rec work_out c code_ takes =
  let key = { code = code_; takes = List.map (deep c) takes } in
  (match c.stack with frame :: _ -> frame.work.calls <- (key, frame.at) :: frame.work.calls | [] -> ());
  let known = Hashtbl.find_opt c.table key in
  if Hashtbl.mem c.finished key || List.exists (fun frame -> frame.key = key) c.stack then
    Option.value known ~default:not_yet
  else
    let same = List.filter (fun frame -> frame.key.code.id = code_.id) c.stack in
    let same = List.length (List.sort_uniq compare (List.map (fun frame -> frame.key) same)) in
    let is_open = List.exists (has_unknown c) (key.takes @ List.map (fun (_, slot) -> slot.ty) code_.around) in
    (* A few rounds show that what starts as an empty map or an [Int] becomes something else. What an unknown
       function gives stays unknown, however often it is called. *)
    let from_unknown = List.exists (function Unknown (Called _) -> true | _ -> false) key.takes in
    if is_open && same >= if from_unknown then 2 else different_open_calls then { broken with gives = Any }
    else if same >= different_calls then (
      fault_ c (frame c).at.place "%s calls itself with a new type every time" (code c code_.id).title;
      broken)
    else work_through c key known

and work_through c key known =
  let { value; _ } = code c key.code.id in
  let frame =
    {
      key;
      file = value.place.file;
      at = value;
      sent = [];
      leaves = Reasons.empty;
      reaches = Reaches.empty;
      so_far = [];
      given = [];
      work = new_work ();
    }
  in
  c.stack <- frame :: c.stack;
  let env = Names.of_list key.code.around in
  let gives =
    match arms_of value with
    | Some all -> fst (arms c (place_of c key.code.id) all ~whole:true env key.takes)
    | None -> sure c env value
  in
  let gives = deep c gives in
  if depth gives > deepest_result then Hashtbl.replace c.endless key ();
  let gives =
    if Hashtbl.mem c.endless key then (
      fault_ c (place_of c key.code.id) "the type of what this gives never ends";
      Never)
    else gives
  in
  c.stack <- List.drop 1 c.stack;
  let outcome = { gives; fails = frame.leaves; reaches = frame.reaches } in
  Hashtbl.replace c.finished key frame.work;
  if known <> Some outcome then (
    Hashtbl.replace c.table key outcome;
    c.changed <- true);
  outcome

(** The place that stands for a whole function in an error: its name, if it has one. *)
and place_of c id =
  let { value; home; _ } = code c id in
  let name = if home = id then Hashtbl.find_opt c.names id else None in
  Option.value name ~default:value.place

(** Calls something with these types. *)
and apply c f args =
  let at = (frame c).at in
  let one f =
    let outcome =
      match f with
      | Built_in f -> built_in c f args
      | Written f -> call_written c f args
      | Outside place -> call_effect c (Must.find c.effects place ~why:"every effect is kept") args
      | Signature (place, this) ->
          let signature = Must.find c.signatures place ~why:"every type of a function is kept" in
          if not (right_count c (List.length signature.takes) (List.length args)) then broken
          else (
            List.iter2
              (fun t wanted -> must c at t (written c ?this wanted) "what this function takes")
              args signature.takes;
            { (promised c ?this signature) with reaches = effects_of c signature })
    in
    (frame c).at <- at;
    outcome
  in
  match settled c f with
  | Function codes ->
      let all = List.map one codes in
      {
        gives = join c (List.map (fun o -> o.gives) all);
        fails = union_all (List.map (fun (o : outcome) -> o.fails) all);
        reaches = List.fold_left (fun found (o : outcome) -> Reaches.union found o.reaches) Reaches.empty all;
      }
  | Unknown u ->
      List.iter (try_out c) args;
      let args = List.map (deep c) args in
      ask c u (Called_with args);
      open_ (Called (u, args))
  | Any -> { broken with gives = Any }
  | Never -> broken
  | t ->
      fault c at.place (fun show -> "only a function can be called, and this is " ^ show (Is t));
      broken

and call_effect c (effect_ : signature Program.named) args =
  let takes = effect_.is.takes in
  let reaches = Reaches.singleton (known_effect c effect_) in
  if not (right_count c (List.length takes) (List.length args)) then { broken with reaches }
  else
    let one at t =
      let e = sent_as c at in
      if Program.effect_name c.program effect_ = "terminal.print" then printed c e t
      else must c e t (written c (Must.at takes at ~why:"the count is right")) "what this takes"
    in
    List.iteri one args;
    { (promised c effect_.is) with reaches }

(** A function that is sent to something unknown is worked out as well. *)
and try_out c t =
  match settled c t with
  | Function codes ->
      let one = function
        | Written f when Hashtbl.mem c.codes f.id && (code c f.id).home <> f.id ->
            let (_ : outcome) = work_out c f (own_arguments c f.id) in
            ()
        | _ -> ()
      in
      List.iter one codes
  | _ -> ()

and call_written c f args =
  match arms_of (code c f.id).value with
  (* A value that is a function, such as [add = adder(1)]. *)
  | None -> apply c (work_out c f []).gives args
  | Some arms -> if right_count c (count_of arms) (List.length args) then work_out c f args else broken

(* --- expressions: the type, and the failures that nothing in them has taken care of *)

(** An expression in a place where a failure can't be taken care of any more. *)
and sure c env (e : expr) =
  let t, fails = expr c env e in
  answered c e.place fails;
  t

(** As [sure], for something that is stored or compared as data. *)
and data c env e =
  let t = sure c env e in
  is_data c e t;
  t

and expr c env (e : expr) =
  let t, fails = expr_ c env e in
  Hashtbl.replace (frame c).work.seen e.id t;
  (t, fails)

and expr_ c env (e : expr) : Types.t * Reasons.t =
  let plain t = (t, Reasons.singleton Plain) in
  (frame c).at <- e;
  match e.it with
  | Number n -> good (if Number.is_whole n then Int else Number)
  | Text pieces ->
      let piece : Syntax.piece -> unit = function
        | Plain _ -> ()
        | Hole { value; as_data = true } ->
            let (_ : Types.t) = data c env value in
            ()
        | Hole { value; _ } -> printed c value (sure c env value)
      in
      List.iter piece pieces;
      good Text
  | Name name -> good (name_ c env e name)
  | Make (_, inside) -> good (make c env e inside)
  | Record all -> good (record c env all)
  | Access (value, name) -> (
      match Program.meaning c.program e with
      | Some _ -> good (name_ c env e name.name)
      | None ->
          let t = field c value (sure c env value) name in
          hint c e.place t;
          good t)
  | Call { f; reaches; args } -> call c env e f reaches args
  | Lookup (map, key) ->
      let t = sure c env map in
      let key_type = data c env key in
      let one part =
        match part with
        | Unknown u ->
            ask c u (Looked_up (deep c key_type));
            step_from (Item u)
        | _ ->
            let wanted, item = goes_through c map part in
            (* An unknown key can still turn out to be this one. *)
            if not (wanted = Never || is_open (settled c wanted)) then must c key key_type wanted "the key";
            item
      in
      let t = join c (List.map one (parts c t)) in
      hint c e.place t ~fails:(Reasons.singleton Plain);
      plain t
  | Negate value ->
      let t = sure c env value in
      must c value t Number "what stands after `-`";
      good (number_of c [ t ])
  | Calculate (operator, left, right) ->
      let a = data c env left in
      let b = data c env right in
      let sign =
        match operator with Add -> "+" | Subtract -> "-" | Multiply -> "*" | Divide -> "/" | Remainder -> "%"
      in
      let what = Printf.sprintf "each side of `%s`" sign in
      must c left a Number what;
      must c right b Number what;
      good (if operator = Divide then Number else number_of c [ a; b ])
  | Compare (how, left, right) ->
      let a = data c env left in
      let b = data c env right in
      compared c e how (left, a) (right, b);
      plain a
  | Up_to (first, last) ->
      must c first (data c env first) Int "the start of a range";
      must c last (data c env last) Int "the end of a range";
      good (Map (Int, Int))
  | Not value ->
      let (_ : Types.t * Reasons.t) = test c env value in
      plain nothing
  | And (left, right) ->
      let _, fails = expr c env left in
      let t, more = expr c env right in
      (t, Reasons.union fails more)
  | Or (first, second) ->
      let a, fails = expr c env first in
      needless c first.place (Reasons.is_empty fails) "this never fails, so the `or` is never used";
      caught c fails;
      let b, left = expr c env second in
      (join c [ a; b ], left)
  | Fits (pattern, value) ->
      let t, fails = expr c env value in
      let (_ : Types.t list) = Patterns.look_at c [ pattern ] t `Some in
      (t, Reasons.union fails (Reasons.of_list (Option.to_list (Patterns.misfits c pattern t))))
  | Fail { it = Record []; _ } -> fail c [ Plain ]
  | Fail value ->
      let t = data c env value in
      let reason = function
        | Never -> None
        | Any -> Some (Open None)
        | Unknown (Reason_of u) -> Some (Open (Some u)) (* passed on as it came *)
        | t -> Some (if t = nothing then Plain else Because t)
      in
      fail c (List.filter_map reason (match settled c t with Joined all -> all | t -> [ t ]))
  | Pass value ->
      let t, fails = expr c env value in
      needless c value.place (Reasons.is_empty fails) "this never fails, so it needs no `?`";
      caught c fails;
      let (_ : Types.t * Reasons.t) = fail c (Reasons.elements fails) in
      good t
  | When { ask; branches } -> when_ c env ask branches
  | For { loops; ask; carry; branches } -> for_ c env e loops ask carry branches
  | Row { key; value; so_far } ->
      let name, key =
        match key with With_name name -> (Some name.name, Never) | With_key key -> (None, data c env key)
      in
      let env =
        match so_far with
        | None -> env
        | Some names -> held c env names (Option.value (List.assoc_opt name (frame c).so_far) ~default:Never)
      in
      let t, fails = expr c env value in
      is_data c value t;
      if so_far <> None then (frame c).given <- (name, key, t) :: (frame c).given;
      (Rows (key, t), fails)
  | Function _ ->
      let home = (code c (frame c).key.code.id).home in
      Hashtbl.replace c.codes e.id { value = e; title = "this function"; home };
      let used = Must.find c.program.used e.id ~why:"every function has its names" in
      let around = Names.filter (fun name _ -> Program.Name_set.mem name used) env in
      let around = List.map (fun (name, slot) -> (name, { slot with ty = deep c slot.ty })) (Names.bindings around) in
      let f = { id = e.id; around } in
      (frame c).work.made <- f :: (frame c).work.made;
      good (Function [ Written f ])
  | Block all -> steps c env all

and fail c reasons =
  (frame c).leaves <- Reasons.union (Reasons.of_list reasons) (frame c).leaves;
  good Never

(** A test, whose failures are taken care of. *)
and test c env (e : expr) =
  let t, fails = expr c env e in
  needless c e.place (Reasons.is_empty fails) "this always succeeds, so it is no test";
  caught c fails;
  (t, fails)

and name_ c env (e : expr) name =
  match Program.meaning c.program e with
  | Some (Local _) -> ( match Names.find_opt name env with Some slot -> slot.ty | None -> Never)
  | Some (Value { is; _ }) ->
      if arms_of is <> None then Function [ Written { id = is.id; around = [] } ]
      else (
        (frame c).at <- e;
        (work_out c { id = is.id; around = [] } []).gives)
  | Some (Effect { at; _ }) -> Function [ Outside at ]
  | Some Assert ->
      fault_ c e.place "`assert` is always called with a test";
      Never
  | _ -> Never

(** The key and the value of what a loop goes through. *)
and goes_through c (e : expr) t =
  let wrong part =
    fault c e.place ~about:(e, part) (fun show -> "a map is needed here, but this is " ^ show (Is part))
  in
  Patterns.items c ~wrong t

and field c (value : expr) t (name : name) =
  let one part =
    match part with
    | Any | Never -> part
    | Unknown u ->
        if Hashtbl.mem c.fields name.name then (
          ask c u (Has name.name);
          step_from (Field (u, name.name)))
        else (
          fault_ c name.at "nothing in the program has a field `%s`" name.name;
          Never)
    | _ -> (
        let fields = Option.fold (Cover.record_of c part) ~none:[] ~some:fst in
        match List.assoc_opt name.name fields with
        | Some t ->
            if is_private c part name.name then
              fault c name.at (fun show -> Printf.sprintf "`%s` is private in %s" name.name (show (Is part)));
            t
        | _ ->
            let help =
              if find_method c part name <> Not_there then Some "it has a method with this name, so call it" else None
            in
            fault c name.at ?help ~about:(value, part) (fun show ->
                Printf.sprintf "%s has no field `%s`" (show (Is part)) name.name);
            Never)
  in
  join c (List.map one (parts c t))

and is_private c t name =
  match t with
  | Named id -> (
      let found = type_named c id in
      found.at.file <> here c
      &&
      match found.is.definition.is with
      | Product rows ->
          List.exists (function Syntax.Field f -> f.is_private && f.name.name = name | Keys _ -> false) rows
      | _ -> false)
  | _ -> false

and compared c (e : expr) how (left, a) (right, b) =
  match how with
  | Equal | Not_equal ->
      let learn x y =
        match (settled c x, settled c y) with
        | Unknown (Reason_of _), _ -> ()
        | Unknown u, Text -> settle c u Text
        | Unknown u, (Int | Number | Some_number) -> settle c u Number
        | _ -> ()
      in
      learn a b;
      learn b a;
      if not (meets c a b) then
        fault c e.place (fun show -> Printf.sprintf "%s and %s can never be equal" (show (Is a)) (show (Is b)))
  | _ -> (
      let is_text t = settled c t <> Never && fits c t Text && not (is_open (settled c t)) in
      match (settled c a, settled c b) with
      | Unknown x, Unknown y ->
          ask c x Ordered;
          ask c y Ordered
      | _ ->
          let wanted, other = if is_text a || is_text b then (Text, Number) else (Number, Text) in
          let x = fits c a wanted ~settling:true in
          let y = fits c b wanted ~settling:true in
          if not (x && y) then
            if ((not x) && fits c a other) || ((not y) && fits c b other) then
              fault c e.place (fun show -> Printf.sprintf "%s and %s can't be compared" (show (Is a)) (show (Is b)))
            else
              let (e : expr), t = if x then (right, b) else (left, a) in
              fault c e.place ~about:(e, t) (fun show ->
                  "only numbers and texts have an order, and this is " ^ show (Is t)))

(* --- making values *)

(** [( )] without a type in front. *)
and record c env all =
  let fields = ref [] and rows = ref [] and deeper = ref [] and spreads = ref [] in
  let part = function
    | Field_is ([ name ], value) -> fields := (name.name, data c env value) :: !fields
    | Field_is (path, value) -> deeper := (path, value, data c env value) :: !deeper
    | Key_is (key, value) ->
        let key = data c env key in
        rows := (key, data c env value) :: !rows
    | Spread value | Syntax.Rows value -> spreads := (value, sure c env value) :: !spreads
  in
  List.iter part all;
  let has_names = !fields <> [] || !deeper <> [] in
  (* What is written later wins, and what is written out wins over all. *)
  let rec spread = function
    | [] -> None
    | (value, t) :: rest -> (
        match (settled c t, Cover.record_of c t) with
        | _, Some (more, keys) ->
            fields := !fields @ List.filter (fun (name, _) -> not (List.mem_assoc name !fields)) more;
            rows := Option.to_list keys @ !rows;
            spread rest
        | (Unknown u as t), None when has_names ->
            List.iter (fun (name, _) -> ask c u (Has name)) !fields;
            Some t
        | t, None ->
            rows := goes_through c value t :: !rows;
            spread rest)
  in
  match spread !spreads with
  | Some t -> t
  | None -> (
      let one (path, (value : expr), t) =
        let (first : name) = Must.first path ~why:"a change names a field" in
        match List.assoc_opt first.name !fields with
        | Some whole -> changed_inside c path value whole t
        | None -> fault_ c first.at "there is no `%s` to change" first.name
      in
      List.iter one !deeper;
      let key = join c (List.map fst !rows) and item = join c (List.map snd !rows) in
      match (!fields, key) with
      | [], Never -> nothing
      | [], key -> Map (key, item)
      | fields, key ->
          let fields = List.sort (fun (a, _) (b, _) -> compare a b) fields in
          Record { fields; keys = (if key = Never then None else Some (key, item)) })

(** [customer.address.town -> x], from the type of [customer]. *)
and changed_inside c path value whole t =
  let wanted = List.fold_left (field c value) whole (List.drop 1 path) in
  let (last : name) = Must.last path ~why:"a change names a field" in
  must c value t wanted (Printf.sprintf "`%s`" last.name)

(** [Cash -> 5], a choice or a type by its name. *)
and make c env (e : expr) inside =
  match Program.meaning c.program e with
  | Some (Type { called; is = { id; definition }; _ }) ->
      Option.iter (made_from c env e called (Named id) (made_of c id) definition) inside;
      Named id
  | Some (Choice { called; is = { of_type; holds; _ }; _ }) ->
      let hold inside holds =
        let held = written c holds in
        made_from c env e called held held holds inside
      in
      (match (inside, holds) with Some inside, Some holds -> hold inside holds | _ -> ());
      Named of_type
  | _ -> Never

(** Checks what a type or a choice holds. [whole] is the type with its name, and [made] is what it is made of. *)
and made_from c env (e : expr) name whole made (definition : ty) (inside : expr) =
  let rows = match definition.is with Product rows -> rows | _ -> [] in
  match (made, inside.it) with
  | Record { fields; keys }, Record all -> typed_parts c env e name whole made rows fields keys all
  | Map (key, value), Record all -> typed_parts c env e name whole made rows [] (Some (key, value)) all
  | _ -> must c inside (data c env inside) made (Printf.sprintf "what `%s` holds" name)

and typed_parts c env (e : expr) name whole made rows fields keys all =
  let whole_spread = ref false in
  let wrong_field (field : name) = fault_ c field.at "`%s` has no field `%s`" name field.name in
  let replaced field = List.exists (function Field_is ([ n ], _) -> n.name = field | _ -> false) all in
  let part = function
    | Field_is (path, value) -> (
        let t = data c env value in
        let first = Must.first path ~why:"a change names a field" in
        match (List.assoc_opt first.name fields, path) with
        | None, _ ->
            wrong_field first;
            []
        | Some wanted, [ _ ] ->
            must c value t wanted (Printf.sprintf "`%s`" first.name);
            [ first.name ]
        | Some whole, _ ->
            changed_inside c path value whole t;
            [])
    | Key_is (key, value) ->
        let k = data c env key in
        let v = data c env value in
        (match keys with
        | None -> fault_ c key.place "`%s` has only fields, and no keys" name
        | Some (wanted_key, wanted) ->
            must c key k wanted_key "the key";
            must c value v wanted "the value");
        []
    | Spread value | Syntax.Rows value -> (
        let t = settled c (sure c env value) in
        let same = t = whole || t = made || t = Any || t = Never in
        match (t, Cover.record_of c t, keys) with
        | _ when same ->
            whole_spread := true;
            []
        | Unknown u, _, None ->
            settle c u whole;
            whole_spread := true;
            []
        | _, Some (more, _), _ when fields <> [] ->
            let one (field, t) =
              match List.assoc_opt field fields with
              | None -> fault_ c value.place "`%s` has no field `%s`" name field
              | Some wanted -> if not (replaced field) then must c value t wanted (Printf.sprintf "`%s`" field)
            in
            List.iter one more;
            List.map fst more
        | _, _, Some (wanted_key, wanted) ->
            let k, v = goes_through c value t in
            must c value k wanted_key "the key";
            must c value v wanted "each value";
            []
        | _ ->
            fault c value.place ~about:(value, t) (fun show ->
                Printf.sprintf "only another %s fits here, and this is %s" (show (Is whole)) (show (Is t)));
            whole_spread := true;
            [])
  in
  let found = List.concat_map part all in
  let has_default field =
    List.exists (function Syntax.Field f -> f.name.name = field && f.default <> None | Keys _ -> false) rows
  in
  let missing = List.filter (fun (field, _) -> not (List.mem field found || has_default field)) fields in
  if missing <> [] && not !whole_spread then
    let names = List.map (fun (field, _) -> Printf.sprintf "`%s`" field) missing in
    fault_ c e.place "`%s` needs %s" name (String.concat " and " names)

(* --- calls of functions and methods *)

and call c env (e : expr) (f : expr) marked args =
  match (Program.meaning c.program f, f.it) with
  | Some Assert, _ ->
      (match args with
      | [ one ] ->
          let (_ : Types.t * Reasons.t) = test c env one in
          ()
      | _ -> fault_ c e.place "`assert` takes one test");
      good nothing
  | None, Access (value, name) ->
      let t = sure c env value in
      let types = List.map (sure c env) args in
      called c e marked ~sent:false (value :: args) (fun () -> method_ c name t value types)
  | meaning, _ ->
      let sent =
        match (meaning, f.it) with
        | Some (Local _), Name name -> (
            match Names.find_opt name env with Some (slot : slot) -> slot.sent | None -> false)
        | _ -> false
      in
      let t = sure c env f in
      let types = List.map (sure c env) args in
      called c e marked ~sent args (fun () -> apply c t types)

and called c (e : expr) marked ~sent args go =
  let frame = frame c in
  frame.at <- e;
  frame.sent <- args;
  let { gives; fails; reaches } = go () in
  let known = Reaches.filter (function Known _ -> true | Passed _ -> false) reaches in
  if not sent then (
    if (not marked) && not (Reaches.is_empty known) then
      fault c e.place
        (fun show -> Printf.sprintf "this call has %s, so it needs a `!`" (show (Reaches known)))
        ~help:"write a `!` before the `(`";
    if marked then
      needless c e.place (Reaches.is_empty reaches) "this never reaches outside the program, so it needs no `!`");
  if marked then Reaches.iter (function Passed (Some u) -> Hashtbl.replace c.reaches_out u () | _ -> ()) reaches;
  let is_print = Reaches.exists (function Known { shown = "terminal.print"; _ } -> true | _ -> false) known in
  if not (is_print && gives = nothing) then hint c e.place gives ~fails ~reaches;
  frame.reaches <- Reaches.union frame.reaches reaches;
  (gives, fails)

and method_ c (name : name) t value args =
  let at = (frame c).at in
  let without = ref [] in
  let of_unknown u part =
    match own_trait c name.name with
    | Some signature ->
        ask c u (Keeps name.name);
        { (promised c ~this:part signature) with reaches = effects_of c signature }
    | None -> (
        match known_by_methods c u name.name with
        | Some first -> (
            match find_method c first name with
            | Found (f, own) ->
                (* What is made from a map works the same way, so it stays unknown which of them this is. *)
                let own = match (first, f) with Map _, Written _ -> part | _ -> own in
                apply c (Function [ f ]) (own :: args)
            | _ -> broken)
        | None when Hashtbl.mem c.methods name.name ->
            List.iter (try_out c) args;
            let args = List.map (deep c) args in
            ask c u (Can (name.name, args));
            open_ (Result (u, name.name, args))
        | None ->
            fault_ c name.at "nothing in the program has a method `%s`" name.name;
            broken)
  in
  let of_known part =
    match find_method c part name with
    | Found (f, first) -> apply c (Function [ f ]) (first :: args)
    | Not_there ->
        without := part :: !without;
        broken
    | Hidden file ->
        fault_ c name.at "`%s` is a trait in `%s`, which this file doesn't import" name.name file;
        broken
    | Unclear files ->
        fault_ c name.at "`%s` can mean the methods in `%s`" name.name (String.concat "` and `" files);
        broken
  in
  let one part =
    (frame c).at <- at;
    match part with
    | Never -> broken
    | Any ->
        List.iter (try_out c) args;
        { broken with gives = Any }
    | Unknown u -> of_unknown u part
    | _ -> of_known part
  in
  let all = match settled c t with Named _ as t when find_method c t name <> Not_there -> [ t ] | t -> parts c t in
  let outcomes = List.map one all in
  (if !without <> [] then
     let without = if List.length !without = List.length all then settled c t else joined !without in
     let is_trait = own_trait c name.name <> None in
     fault c name.at ~about:(value, without) (fun show ->
         if is_trait then Printf.sprintf "%s doesn't keep the trait `%s`" (show (Is without)) name.name
         else Printf.sprintf "%s has no method `%s`" (show (Is without)) name.name));
  if outcomes = [] then broken
  else
    {
      gives = join c (List.map (fun o -> o.gives) outcomes);
      fails = union_all (List.map (fun (o : outcome) -> o.fails) outcomes);
      reaches = List.fold_left (fun found (o : outcome) -> Reaches.union found o.reaches) Reaches.empty outcomes;
    }

(** The trait with this name in the file that is worked on. *)
and own_trait c name =
  Option.map (fun (t : signature Program.named) -> t.is) (Names.find_opt name c.program.files.(here c).traits)

(** The method of a type, and the type that it gets first. A [Shelf] can do what its map can. *)
and find_method c t (name : name) : found =
  let pick owner = Program.pick c.program ~here:(here c) owner name.name in
  let found first (m : Program.method_ Program.named) =
    if m.is.is_private && m.is.file <> Some (here c) then
      fault c name.at (fun show -> Printf.sprintf "`%s` is private in %s" name.name (show (Is first)));
    match m.is.body with
    | Written e -> Found (Written { id = e.id; around = [] }, first)
    | Built_in f -> Found (Built_in f, first)
  in
  let of_base t : found =
    let owner : Program.owner option =
      match t with Map _ -> Some Maps | Text -> Some Texts | Int | Number | Some_number -> Some Numbers | _ -> None
    in
    match Option.map pick owner with
    | Some (Picked m) -> found t m
    | Some (Not_imported file) -> Hidden file
    | Some (Several files) -> Unclear files
    | _ -> Not_there
  in
  match t with
  | Named id -> (
      let next () =
        match made_of c id with
        | Named other when other <> id -> find_method c (Named other) name
        | (Map _ | Text | Int | Number) as made -> of_base made
        | _ -> Not_there
      in
      match pick (A id) with
      | Picked m -> found t m
      | Several files -> Unclear files
      | Not_there -> next ()
      | Not_imported file -> ( match next () with Not_there -> Hidden file | found -> found))
  | t -> of_base t

(** What an unknown type is, if only one type in the program has all the methods that are called on it. *)
and known_by_methods c u name =
  let uses =
    match Hashtbl.find_opt c.uses u with
    | Some uses -> uses
    | None ->
        let uses = { methods = []; items = false } in
        Hashtbl.replace c.uses u uses;
        uses
  in
  if not (List.mem name uses.methods) then (
    uses.methods <- name :: uses.methods;
    if List.length uses.methods > 1 || uses.items then c.changed <- true);
  let has owner name =
    List.exists (fun (m : _ Program.named) -> m.Program.called = name && m.is.Program.owner = owner) c.program.methods
  in
  let whole (owner : Program.owner) =
    List.for_all (has owner) uses.methods && ((not uses.items) || owner = Program.Maps)
  in
  let own (t : Program.type_ Program.named) =
    let owner = Program.A t.is.id in
    let from_base name =
      match base c (Named t.is.id) with
      | Map _ -> has Maps name
      | Text -> has Texts name
      | Int | Number -> has Numbers name
      | _ -> false
    in
    (* Without a method of its own, it counts as what it is made from. *)
    List.exists (has owner) uses.methods && List.for_all (fun name -> has owner name || from_base name) uses.methods
  in
  let types = List.filter own (Dynarray.to_list c.program.types) in
  let fitting =
    List.map type_of_owner (List.filter whole [ Program.Maps; Program.Texts; Program.Numbers ])
    @ List.map (fun (t : _ Program.named) -> Named t.Program.is.Program.id) types
  in
  match fitting with
  | [ Map _ ] ->
      ask c u Has_items;
      Some (Map (step_from (Key u), step_from (Item u)))
  | [ only ] ->
      settle c u only;
      Some only
  | _ -> None

(* --- [when] and [for] *)

(** The parts of a question: the value of the last one, all their failures, and the names in them. *)
and question c env (ask : check list) ~is_test =
  let one (env, _, fails) { fits; value } =
    let t, more = expr c env value in
    match fits with
    | None ->
        if is_test || List.length ask > 1 then
          needless c value.place (Reasons.is_empty more) "this always succeeds, so it is no test";
        (env, t, Reasons.union fails more)
    | Some pattern ->
        let env = picked_out c env pattern t ~can_fail:(not (Reasons.is_empty more)) in
        if takes_all pattern then same_as_name c value.place;
        let misfit = Reasons.of_list (Option.to_list (Patterns.misfits c pattern t)) in
        (env, t, Reasons.union (Reasons.union fails more) misfit)
  in
  List.fold_left one (env, Never, Reasons.empty) ask

(** Adds the names of a pattern that picks out what fits. *)
and picked_out c env pattern t ~can_fail =
  let (_ : Types.t list) = Patterns.look_at c [ pattern ] t `Some in
  let env, _ = Patterns.bind c env pattern t in
  if not (takes_all pattern) then
    needless c pattern.from
      ((not can_fail) && Patterns.misfits c pattern t = None)
      "this pattern always fits, so it picks nothing out";
  env

and place_of_question (ask : check list) =
  let why = "a question has a part" in
  Source.upto (Must.first ask ~why).value.place (Must.last ask ~why).value.place

and branch c env place what t = function
  | Gives e ->
      let t, fails = expr c env e in
      hint_end c e t;
      (t, fails)
  | Arms all -> arms c place all ~what env [ t ]

and when_ c env ask { then_; else_; with_ } =
  let place = place_of_question ask in
  let inside, t, fails = with_answers c env with_ (fun () -> question c env ask ~is_test:false) in
  let good_, left =
    match then_ with
    | None -> good t
    | Some then_ ->
        needless c place (t = Never && not (Reasons.is_empty fails)) "this always fails, so its `then` is never used";
        branch c inside place "" t then_
  in
  let other, more = otherwise c env place good_ fails else_ ~has_then:(then_ <> None) in
  let t =
    if then_ <> None && else_ = None && (not (Reasons.is_empty fails)) && gives_nothing c good_ then nothing
    else join c [ good_; other ]
  in
  (t, Reasons.union left more)

(** What [else] gives for these failures, or the error that there is none. *)
and otherwise c env place given fails ~has_then = function
  | Some else_ ->
      needless c place (Reasons.is_empty fails) "this never fails, so its `else` is never used";
      caught c fails;
      if Reasons.is_empty fails then good Never
      else (
        (match else_ with
        | Arms ({ choices = [ [ p ] ]; _ } :: _) when takes_all p ->
            needless c p.from
              (Reasons.equal fails (Reasons.singleton Plain))
              "the reason is always empty here, so there is nothing to take"
        | _ -> ());
        branch c env place "the failure " (reason_type c fails) else_)
  | None ->
      (* A function that was passed in isn't known to fail here. A call that passes one that does is looked at by
         itself. *)
      let known = Reasons.exists (function Open _ -> false | _ -> true) fails in
      if has_then && gives_nothing c given then caught c fails
      else if known then
        fault c place
          (fun show ->
            if has_then then Printf.sprintf "this can fail and gives %s, but there is no `else`" (show (Is given))
            else Printf.sprintf "this has %s, but there is no `else`" (show (Fails fails)))
          ~help:"write `else`, or pass the failure on with `?`";
      good Never

(** Works out something whose effects are answered by the arms after [with]. *)
and with_answers : 'a. checker -> _ -> answer list -> (unit -> 'a) -> 'a =
 fun c env with_ go ->
  if with_ = [] then go ()
  else
    let frame = frame c in
    let outer = frame.reaches in
    frame.reaches <- Reaches.empty;
    let result = go () in
    let used = frame.reaches in
    frame.reaches <- outer;
    let effect_of ({ effect_ = { library; called }; _ } : answer) = Program.effect_of c.program library called in
    let known = List.filter_map (fun a -> Option.map (fun e -> (e, a)) (effect_of a)) with_ in
    let is_first at ((e : signature Program.named), _) =
      Option.equal Int.equal (List.find_index (fun (other, _) -> Program.same_effect e other) known) (Some at)
    in
    let answer_all ((e : signature Program.named), (first : answer)) =
      let own =
        List.filter_map (fun (other, (a : answer)) -> if Program.same_effect e other then Some a.arm else None) known
      in
      answer c env used e first.effect_.called.at own
    in
    List.iter answer_all (List.filteri is_first known);
    let is_answered = function
      | Known { at; _ } -> List.exists (fun ((e : signature Program.named), _) -> e.at = at) known
      | Passed _ -> false
    in
    (* What the arms do themselves is there already. *)
    frame.reaches <- Reaches.union frame.reaches (Reaches.filter (fun e -> not (is_answered e)) used);
    result

(** The arms for one effect. A [?] in them fails the call that they answer. *)
and answer c env used (effect_ : signature Program.named) place arms_ =
  let name = Program.effect_name c.program effect_ in
  let is_used = Reaches.exists (function Known { at; _ } -> at = effect_.at | Passed _ -> true) used in
  needless c place (not is_used) (Printf.sprintf "nothing here has `! %s`, so this arm is never used" name);
  let signature = effect_.is in
  let takes = List.map (fun t -> written c t) signature.takes in
  let counts = List.concat_map (fun arm -> List.map List.length arm.choices) arms_ in
  match List.find_opt (( <> ) (List.length takes)) counts with
  | Some count -> fault_ c place "`%s` sends %s, but this takes %s" name (values (List.length takes)) (values count)
  | None ->
      let frame = frame c in
      let outer = frame.leaves in
      frame.leaves <- Reasons.empty;
      let gives, left = arms c place arms_ env takes in
      let failing = Reasons.union left frame.leaves in
      frame.leaves <- outer;
      answered c place left;
      let e = last_of (Must.first arms_ ~why:"an effect has an arm").body in
      must c e gives (written c signature.gives) (Printf.sprintf "the answer to `%s`" name);
      let allowed = Option.map (fun t -> written c t) signature.fails in
      let more = Reasons.filter (fun reason -> not (may_fail c allowed reason)) (Reasons.diff failing left) in
      if not (Reasons.is_empty more) then
        fault c place (fun show -> Printf.sprintf "this has %s, and `%s` doesn't say so" (show (Fails more)) name)

(** Adds the names after [from]. They have to fit everything that a key can have so far. *)
and held c env names t =
  let others = Patterns.look_at c [ names ] t `Some in
  (match Patterns.misfits c names t with
  | Some Plain when others = [] && not (List.exists is_open (parts c t)) ->
      fault c names.from (fun show -> "this has to fit all that a key can have so far, which is " ^ show (Is t))
  | _ -> ());
  fst (Patterns.bind c env names t)

(** Works out what the rows with these names, and those with a key, have at the end of a loop with [from]. A row goes on from what an earlier one gave, so this
    goes on until no row gives anything new. Only what the last round finds counts. *)
and until_same c place start names one_round =
  let frame = frame c in
  let { faults; notes; calls; made; hints; _ } = frame.work in
  let hints = Hashtbl.copy hints and { leaves; reaches; so_far; given; _ } = frame in
  let again () =
    frame.work.faults <- faults;
    frame.work.notes <- notes;
    frame.work.calls <- calls;
    frame.work.made <- made;
    Hashtbl.reset frame.work.hints;
    Hashtbl.iter (Hashtbl.replace frame.work.hints) hints;
    frame.leaves <- leaves;
    frame.reaches <- reaches
  in
  let round now =
    frame.so_far <- now;
    frame.given <- [];
    let fails = one_round () in
    (frame.given, fails)
  in
  let from_function = function Unknown (Called _) -> true | _ -> false in
  let rec go count now =
    let given, fails = round now in
    let next given (name, before) =
      let own = List.filter_map (fun (other, _, t) -> if other = name then Some t else None) given in
      (name, deep c (join c (before :: own)))
    in
    let after = List.map (next given) now in
    if after = now then (now, given, fails)
    else (
      again ();
      let changed = List.filter (fun row -> not (List.mem row now)) after in
      let is_open (_, t) = has_unknown c t in
      let limit = if List.exists (fun (_, t) -> exists c from_function t) changed then 2 else different_open_calls in
      if List.exists is_open changed && count >= limit then
        (* As for a function that calls itself: what is known, together with something open. *)
        let open_ ((name, _) as row) = if List.mem row changed then (name, join c [ Any; start ]) else row in
        let now = List.map open_ after in
        let given, fails = round now in
        (List.map (next given) now, given, fails)
      else if count >= rounds_of_loop then (
        fault_ c place "what a key has so far gets a new type in every row";
        (List.map (fun (name, _) -> (name, Never)) now, [], Reasons.empty))
      else go (count + 1) after)
  in
  let found = go 1 (List.map (fun name -> (name, deep c start)) names) in
  frame.so_far <- so_far;
  frame.given <- given;
  found

and for_ c env (e : expr) loops ask carry ({ then_; _ } as branches) =
  let place = match then_ with Some (Gives e) -> e.place | _ -> e.place in
  let map_of key value = if key = Never then nothing else Map (key, value) in
  let is_mixed = function Joined all -> List.exists (function Rows _ -> true | _ -> false) all | _ -> false in
  let no_row t help =
    if is_mixed t then fault_ c place "this gives a key and a value for some rows, but not for all of them"
    else fault_ c place "after `then` stands a key and a value, `[key] -> value`" ~help
  in
  match carry with
  | None -> (
      let t, fails = one_row c env e loops ask branches in
      match t with
      | Rows (key, value) -> (map_of key value, fails)
      | t when gives_nothing c t -> (nothing, fails)
      | t ->
          no_row t "without a key, a loop only does something, and gives nothing";
          (Never, fails))
  | Some { names; start } ->
      let round () =
        let t, fails = one_row c env e loops ask branches in
        (match t with Rows _ | Never -> () | t -> no_row t "a single value gets a name, as in `all -> sum + n`");
        fails
      in
      let first = data c env start in
      let first = if has_function c first then Never else first in
      let rows = None :: List.map Option.some (row_names branches) in
      let found, given, fails = until_same c names.from first rows round in
      let fields = List.filter_map (fun (name, t) -> Option.map (fun name -> (name, t)) name) found in
      let key = join c (List.map (fun (_, key, _) -> key) (List.filter (fun (name, _, _) -> name = None) given)) in
      let value = Must.some (List.assoc_opt None found) ~why:"rows with a key are among them" in
      let keys = if key = Never then None else Some (key, value) in
      ((if fields = [] then map_of key value else Record { fields; keys }), fails)

(** What the branches of a loop give for a row. *)
and one_row c env (e : expr) loops ask { then_; else_; with_ } =
  let row env ({ key; item; source } : loop) =
    let t = sure c env source in
    let key_type, item_type = goes_through c source t in
    if key.takes <> Syntax.Any None then
      List.iter (function Unknown u -> State.ask c u Has_keys | _ -> ()) (parts c t);
    let env = picked_out c env key key_type ~can_fail:false in
    let env = picked_out c env item item_type ~can_fail:false in
    let kept =
      match item.takes with
      | Any (Some _) | Named_as (_, Some _) -> fst (Patterns.narrowed c item item_type)
      | _ -> item_type
    in
    (env, Rows (key_type, kept))
  in
  let outer, rows, (inside, t, fails) =
    with_answers c env with_ (fun () ->
        let env, rows = List.fold_left_map row env loops in
        (* With arms after [then], the question can also be there for its value. *)
        let is_test = match then_ with Some (Arms _) -> false | _ -> true in
        (env, rows, if ask = [] then (env, Never, Reasons.empty) else question c env ask ~is_test))
  in
  caught c fails;
  let place = if ask = [] then e.place else place_of_question ask in
  let given, left =
    match (then_, rows) with
    | Some (Arms (first :: _)), _ when ask = [] ->
        fault_ c first.at "without a `when` there is nothing to take here"
          ~help:"`for` already names the key and the value";
        good Never
    | Some then_, _ -> branch c inside place "" t then_
    | None, [ row ] -> good row
    | None, _ ->
        fault_ c e.place "this loop goes through more than one map, so it needs a `then`"
          ~help:"write which key each value gets, `then [(a -> a, b -> b)] -> ..`";
        good Never
  in
  let other, more =
    match else_ with
    | Some _ when ask <> [] -> otherwise c outer place given fails else_ ~has_then:true
    | _ -> good Never
  in
  (join c [ given; other ], Reasons.union left more)

(* --- lines and arms *)

(** The failures are those of the last line. *)
and steps c env = function
  | [] -> good nothing
  | [ (Do last | Let (_, last)) ] ->
      let t, fails = expr c env last in
      hint_end c last t;
      (t, fails)
  | Let (pattern, value) :: rest when takes_all pattern ->
      let t = sure c env value in
      let env, _ = Patterns.bind c env pattern t in
      same_as_name c value.place;
      steps c env rest
  | Let (pattern, value) :: rest ->
      let rec ends_in_fits (e : expr) =
        match e.it with Fits _ -> true | Or (_, last) -> ends_in_fits last | _ -> false
      in
      let t, fails = expr c env value in
      if ends_in_fits value && Reasons.equal fails (Reasons.singleton Plain) then
        fault_ c pattern.from "this pattern may not fit"
          ~help:"say what happens then, as in `or \"wrong\"?`, or pass it on with `?`"
      else answered c value.place fails;
      steps c (fst (Patterns.bind c env pattern t)) rest
  | Do value :: rest ->
      let t = sure c env value in
      if not (is_attempt value || gives_nothing c t || is_open (settled c t)) then
        fault c value.place
          (fun show -> "nothing uses this value, which is " ^ show (Is t))
          ~help:"give it a name, or leave the line out";
      steps c env rest

(** Works out arms for the values that come in. For a [whole] function, a failure in the last line of an arm has
    nothing left to take care of it. *)
and arms c place all ?(what = "") ?(whole = false) env types =
  let lines_of (arm : arm) : Cover.line list =
    if arm.choices = [] then [ List.map (fun _ -> None) types ] else List.map (List.map Option.some) arm.choices
  in
  let lines = List.concat_map lines_of all in
  let takes_rest = List.exists (List.for_all Cover.is_all) lines in
  let learn at t =
    let column = List.filter_map (fun line -> Must.at line at ~why:"every line takes as many") lines in
    let others = Patterns.look_at c column t (if takes_rest then `All_but_rest else `All) ~what in
    joined (List.filter (fun part -> not (List.mem part others)) (parts c t))
  in
  covered c place what (List.map (fun arm -> (arm, lines_of arm)) all) (List.mapi learn types);
  let one (arm : arm) =
    let others = List.concat_map (fun (other : arm) -> if other.at = arm.at then [] else lines_of other) all in
    let bind_all patterns =
      let one (env, fits) (pattern, t) =
        let env, fits' =
          if arm.rest && List.length types = 1 then Patterns.bind c env pattern t ~sent:whole ~others
          else Patterns.bind c env pattern t ~sent:whole
        in
        (env, fits && fits')
      in
      let env, fits = List.fold_left one (env, true) (List.combine patterns types) in
      if fits then Some env else None
    in
    let together (a : Patterns.env) b =
      Names.union
        (fun _ (a : slot) (b : slot) -> Some { a with ty = (if a.ty = b.ty then a.ty else join c [ a.ty; b.ty ]) })
        a b
    in
    let bound = if arm.choices = [] then [ env ] else List.filter_map bind_all arm.choices in
    needless c arm.at (bound = []) "nothing that comes here fits this arm";
    match bound with
    (* No part of the type fits this arm, so it doesn't matter for this call. *)
    | [] -> None
    | first :: rest ->
        let t, fails = expr c (List.fold_left together first rest) arm.body in
        if match arm.body.it with Block _ -> false | _ -> true then hint_end c arm.body t;
        if whole then answered c (last_of arm.body).place fails;
        Some (t, fails)
  in
  let gives, left = List.split (List.filter_map one all) in
  (join c gives, union_all left)

and covered c place what all types =
  let lines = List.concat_map snd all in
  (match Cover.missing c lines types with
  | Some missing -> fault_ c place "no arm takes %s%s" what (String.concat " and " missing)
  | None -> ());
  if not (List.exists (has_any c) types) then
    let is_rest (arm : arm) = arm.rest || arm.choices = [] in
    let one (before, rests) ((arm : arm), own) =
      let overlap line = List.exists (fun other -> Cover.both_take c other line types) in
      let beside = if is_rest arm then rests else before in
      (if List.exists (fun line -> overlap line beside) own then
         fault_ c arm.at "this arm takes a value that another arm takes too"
       else if is_rest arm then
         let others = List.concat_map (fun (other, lines) -> if is_rest other then [] else lines) all in
         needless c arm.at
           (others <> [] && Cover.missing c others types = None)
           "the other arms leave nothing for `...`");
      if is_rest arm then (before, rests @ own) else (before @ own, rests)
    in
    let (_ : Cover.line list * Cover.line list) = List.fold_left one ([], []) all in
    ()

(* --- all of the work *)

(** Default values have to fit their fields, and methods have to keep what their traits promise. *)
let promises c file =
  let rec defaults (t : ty) =
    match t.is with
    | Product rows ->
        let row = function
          | Syntax.Field { name; ty; default; _ } ->
              Option.iter
                (fun e -> must c e (sure c Names.empty e) (written c ty) (Printf.sprintf "`%s`" name.name))
                default;
              defaults ty
          | Keys (_, value) -> defaults value
        in
        List.iter row rows
    | Choices all -> List.iter (fun (choice : choice) -> Option.iter defaults choice.holds) all
    | _ -> ()
  in
  let item (item : item) = match item.item with Type (_, definition) -> defaults definition | _ -> () in
  List.iter item c.program.files.(file).items;
  let keeps (m : Program.method_ Program.named) =
    match (m.is.keeps, m.is.body) with
    | Some trait, Written e when m.is.file = Some file -> (
        match Names.find_opt m.called c.program.files.(trait).traits with
        | None -> ()
        | Some { is = signature; _ } ->
            let this = type_of_owner m.is.owner in
            (frame c).at <- e;
            let f = Function [ Written { id = e.id; around = [] } ] in
            let { gives; fails; reaches } = apply c f (List.map (written c ~this) signature.takes) in
            let last = match arms_of e with Some [ arm ] -> last_of arm.body | _ -> e in
            must c last gives (written c ~this signature.gives) (Printf.sprintf "what the trait `%s` gives" m.called);
            let says_no piece =
              fault c m.at (fun show ->
                  Printf.sprintf "this has %s, and the trait `%s` doesn't say so" (show piece) m.called)
            in
            let allowed = Option.map (written c ~this) signature.fails in
            let more = Reasons.filter (fun reason -> not (may_fail c allowed reason)) fails in
            if not (Reasons.is_empty more) then says_no (Fails more);
            let more = Reaches.filter (fun e -> not (may_reach c signature e)) reaches in
            if not (Reaches.is_empty more) then says_no (Reaches more))
    | _ -> ()
  in
  List.iter keeps c.program.methods

(** The promises of a file are worked out like a function without a name. *)
let promises_key file = { code = { id = -1 - file; around = [] }; takes = [] }

let work_out_promises c file =
  let e = { id = -1 - file; place = { file; start = 0; stop = 0 }; it = Record [] } in
  let work = new_work () in
  c.stack <-
    [
      {
        key = promises_key file;
        file;
        at = e;
        sent = [];
        leaves = Reasons.empty;
        reaches = Reaches.empty;
        so_far = [];
        given = [];
        work;
      };
    ];
  promises c file;
  c.stack <- [];
  Hashtbl.replace c.finished (promises_key file) work

(** Goes through all expressions, to know the names of all fields. *)
let collect c =
  let program = c.program in
  let field name = Hashtbl.replace c.fields name () in
  let rec ty (t : ty) =
    match t.is with
    | Product rows ->
        List.iter
          (function
            | Syntax.Field f ->
                field f.name.name;
                ty f.ty
            | Keys (key, value) ->
                ty key;
                ty value)
          rows
    | Choices all -> List.iter (fun (choice : choice) -> Option.iter ty choice.holds) all
    | Either all -> List.iter ty all
    | Function s -> signature s
    | _ -> ()
  and signature (s : signature) = List.iter ty (s.takes @ (s.gives :: Option.to_list s.fails)) in
  let expr =
    Syntax.iter (fun e ->
        match e.it with
        | Record all -> List.iter (function Field_is ([ name ], _) -> field name.name | _ -> ()) all
        | _ -> ())
  in
  let define (name : name) title (value : expr) =
    Hashtbl.replace c.codes value.id { value; title = "`" ^ title ^ "`"; home = value.id };
    Hashtbl.replace c.names value.id name.at;
    expr value
  in
  let item (item : item) =
    match item.item with
    | Type (_, t) -> ty t
    | Trait (name, s) ->
        Hashtbl.replace c.methods name.name ();
        signature s
    | Effect (name, s) -> (
        signature s;
        match Names.find_opt name.name (Program.file program name.at).top with
        | Some (Effect e) -> Hashtbl.replace c.effects e.at e
        | _ -> ())
    | Value (name, value) -> define name name.name value
    | Method { owner; name; value; _ } ->
        let owner =
          match owner with
          | Every_map -> "[]"
          | Every_text -> "String"
          | Every_number -> "Number"
          | Of path -> path.name.name
        in
        define name (owner ^ "." ^ name.name) value
    | Import _ -> ()
  in
  List.iter (fun file -> List.iter item program.files.(file).items) program.order;
  List.iter (fun (m : _ Program.named) -> Hashtbl.replace c.methods m.Program.called ()) program.methods

let own_keys c file =
  let key (item : item) =
    match item.item with
    | Value (_, value) | Method { value; _ } ->
        Some (settled_key c { code = { id = value.id; around = [] }; takes = own_arguments c value.id }, item)
    | _ -> None
  in
  List.filter_map key c.program.files.(file).items

(** A function inside another one that nothing has called is worked out as well. *)
let unused_functions c =
  let called = Hashtbl.create 64 in
  Hashtbl.iter (fun key _ -> Hashtbl.replace called key.code.id ()) c.finished;
  let made = Hashtbl.fold (fun key work all -> List.map (fun f -> (key, work, f)) work.made @ all) c.finished [] in
  let one (_, work, (f : callee)) =
    if not (Hashtbl.mem called f.id || c.program.files.(file_of c f.id).is_library) then (
      Hashtbl.replace called f.id ();
      let takes = own_arguments c f.id in
      let (_ : outcome) = work_out c f takes in
      let key = settled_key c { code = f; takes = List.map (deep c) takes } in
      work.calls <- (key, (code c f.id).value) :: work.calls)
  in
  List.iter one (List.sort (fun (_, _, (a : callee)) (_, _, b) -> compare a b) made)

let new_checker program =
  {
    program;
    codes = Hashtbl.create 256;
    names = Hashtbl.create 64;
    signatures = Hashtbl.create 16;
    effects = Hashtbl.create 16;
    fields = Hashtbl.create 64;
    methods = Hashtbl.create 64;
    table = Hashtbl.create 256;
    bound = Hashtbl.create 64;
    endless = Hashtbl.create 4;
    uses = Hashtbl.create 64;
    changed = false;
    finished = Hashtbl.create 256;
    asks = Hashtbl.create 64;
    can_fail = Hashtbl.create 16;
    reaches_out = Hashtbl.create 16;
    stack = [];
    deep = 0;
    apply;
  }

let everything (program : Program.t) =
  let c = new_checker program in
  collect c;
  let files = List.filter (fun file -> not program.files.(file).is_library) program.order in
  let keys = List.concat_map (own_keys c) files in
  let is_start (_, (item : item)) = match item.item with Value (name, _) -> Program.is_start name.name | _ -> false in
  let last, first = List.partition is_start keys in
  let first = List.map fst first and last = List.map fst last in
  let rec go round =
    c.changed <- false;
    Hashtbl.reset c.finished;
    Hashtbl.reset c.asks;
    Hashtbl.reset c.can_fail;
    Hashtbl.reset c.reaches_out;
    let work =
      List.iter (fun key ->
          let (_ : outcome) = work_out c key.code key.takes in
          ())
    in
    work first;
    List.iter (work_out_promises c) files;
    work last;
    unused_functions c;
    if c.changed && round < rounds then go (round + 1)
  in
  go 1;
  (c, List.map (settled_key c) first @ List.map promises_key files @ List.map (settled_key c) last)
