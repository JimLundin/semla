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
  | Match { answers = []; failures = _ :: _ as all; _ } -> List.for_all (fun arm -> leaves (last_of arm.body)) all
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
      ~help:"pass it on with a `?` after it, give another value with `or`, or take care of it in a `match`"

(** Something takes care of all these failures, whatever the reason. *)
let caught c fails = Reasons.iter (function Open (Some u) -> Hashtbl.replace c.can_fail u () | _ -> ()) fails

(** The type of what the arms for a failure get. *)
let reason_type c fails =
  let one = function
    | Plain | No_arm _ -> nothing
    | Because t -> t
    | Open (Some u) -> Unknown (Reason_of u)
    | Open None -> Any
  in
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

(** The value that a branch or a function ends with is shown, unless it is plain to see. *)
let hint_end c (e : expr) t = match e.it with Record (_ :: _) | Make _ | Calculate _ -> hint c e.place t | _ -> ()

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
    gives = held c ?this gives;
    fails = Reasons.of_list (List.map reason (Option.to_list fails));
    reaches = Reaches.empty;
  }

let known_effect c (effect_ : signature Program.named) =
  Known { shown = Program.effect_name c.program effect_; at = effect_.at }

(** The effects that the words after [!] in a written type stand for. *)
let effects_of c (signature : signature) =
  let of_path path = Option.map (known_effect c) (Program.effect_of c.program path) in
  Reaches.of_list (List.filter_map of_path signature.reaches)

(** What the functions of a map that are built in give: [take] the first row and the rest, and [put] a new map. *)
let of_map c (f : Program.built_in) whole rest =
  let key, item = Patterns.items c ~wrong:ignore whole in
  let rows = match base c whole with Mixed rows -> Some rows | _ -> None in
  let is_key t = match exact c t with Literal one -> Some one | _ -> None in
  (* It is only known what is done with it. *)
  let has_labels =
    match whole with
    | Unknown u ->
        List.exists (function Has _ -> true | _ -> false) (Option.value (Hashtbl.find_opt c.asks u) ~default:[])
    | _ -> false
  in
  match rest with
  | [ _; _ ] when f = Program.Put && has_labels -> { not_yet with gives = whole }
  | [ _ ] when f = Program.Remove && has_labels -> { not_yet with gives = whole }
  | [ new_key ] when f = Program.Remove -> (
      match rows with
      | None -> { not_yet with gives = Map (key, item) }
      | Some rows ->
          let is_it (key, _) = match is_key new_key with Some one -> one = key | None -> true in
          let gone, keys = List.partition is_it rows.keys in
          let all = List.map (fun (key, t) -> (general key, t)) gone @ Option.to_list rows.others in
          let others =
            if gone = [] then rows.others
            else Some (join_general c (List.map fst all), join_general c (List.map snd all))
          in
          { not_yet with gives = of_rows { rows with keys; others } })
  | [ new_key; new_item ] when f = Program.Put && rows <> None -> (
      List.iteri (fun at t -> is_data c (sent_as c (at + 1)) t) rest;
      let rows = Must.some rows ~why:"that was asked" in
      match is_key new_key with
      | Some one when List.mem_assoc one rows.keys ->
          let row (key, t) = (key, if key = one then join c [ t; new_item ] else t) in
          { not_yet with gives = of_rows { rows with keys = List.map row rows.keys } }
      | _ ->
          let others = Some (join_general c [ key; new_key ], join_general c [ item; new_item ]) in
          { not_yet with gives = of_rows { rows with keys = []; others } })
  | [ new_key; new_item ] when f = Program.Put ->
      List.iteri (fun at t -> is_data c (sent_as c (at + 1)) t) rest;
      let key = join_general c [ key; new_key ] and item = join_general c [ item; new_item ] in
      { not_yet with gives = (match base c whole with Total _ -> Total (key, item) | _ -> Map (key, item)) }
  | _ ->
      let row = Record [ ("key", key); ("rest", Map (key, item)); ("value", item) ] in
      { not_yet with gives = row; fails = Reasons.singleton Plain }

let built_in c (f : Program.built_in) args =
  let takes =
    match f with Put -> 3 | Remove -> 2 | Take | Len | Chars | To_int | To_number | Round | Abs -> 1 | _ -> 2
  in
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
    | Put | Remove | Take -> ( match args with whole :: rest -> of_map c f whole rest | [] -> broken)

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
let settled_key c key = { key with takes = List.map (exact c) key.takes }

let new_work () =
  { faults = []; notes = []; calls = []; made = []; hints = Hashtbl.create 16; seen = Hashtbl.create 64 }

(** Works out a function for these types, or a value. *)
let rec work_out c code_ takes =
  let key = { code = code_; takes = List.map (keep c) takes } in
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
  let gives = if arms_of value = None then keep c gives else keep_maps c gives in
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
  | t when Cover.map_of c t <> None && List.length args = 1 ->
      let gives, fails = asked c at f (sent_as c 0) (Must.first args ~why:"there is one value") in
      { not_yet with gives; fails }
  | t ->
      fault c at.place (fun show -> "only a function can be called, and this is " ^ show (Is t));
      broken

(** Asks a map for a key. *)
and asked c (map : expr) t (key : expr) key_type =
  let wanted = join_general c [ key_type ] in
  let one part =
    match (part, Cover.map_of c part) with
    | _, Some _ when match base c part with Mixed _ -> true | _ -> false ->
        fst (asked_rows c map (Must.some (rows_of c part) ~why:"it has rows") key key_type)
    | Unknown u, _ ->
        ask c u (Looked_up (deep c key_type));
        step_from (Item u)
    | (Any | Never), _ -> part
    | _, Some (own, item) ->
        (* An unknown key can still turn out to be this one. *)
        if not (own = Never || is_open (settled c own)) then must c key wanted own "the key";
        item
    | _, None ->
        fault c map.place ~about:(map, part) (fun show -> "a map is needed here, but this is " ^ show (Is part));
        Never
  in
  match exact c t with
  | Written_map rows -> (asked_written c map rows key key_type, Reasons.empty)
  | t ->
      let all = parts c t in
      let is_total part =
        match (base c part, rows_of c part) with
        | Total _, _ -> true
        | Mixed _, Some rows -> is_sure c rows key_type
        | _ -> false
      in
      let fails = if all <> [] && List.for_all is_total all then Reasons.empty else Reasons.singleton Plain in
      (join c (List.map one all), fails)

(** Whether every key that this can be is always there. *)
and is_sure c (rows : rows) key_type =
  let is_there = function Literal one -> List.mem_assoc one rows.keys | _ -> false in
  rows.others = None || match Patterns.literals c key_type with [] -> false | all -> List.for_all is_there all

(** Asks what has labels too, or keys that are always there. *)
and asked_rows c map (rows : rows) (key : expr) key_type =
  match rows.others with
  | None -> (asked_written c map rows.keys key key_type, Reasons.empty)
  | Some (own, item) ->
      let is_open_key = function Literal one -> not (List.mem_assoc one rows.keys) | _ -> true in
      let all = match Patterns.literals c key_type with [] -> [ key_type ] | all -> all in
      let left = List.filter is_open_key all in
      if left <> [] && not (own = Never || is_open (settled c own)) then
        must c key (join_general c left)
          (join_general c (own :: List.map (fun (key, _) -> general key) rows.keys))
          "the key";
      let of_key = function Literal one -> Option.value (List.assoc_opt one rows.keys) ~default:item | _ -> item in
      (join c (List.map of_key all), if left = [] then Reasons.empty else Reasons.singleton Plain)

(** A map that is written out has a known sum of keys, so asking it for one of them can't fail. *)
and asked_written c (map : expr) rows (key : expr) key_type =
  let all = List.map fst rows in
  let wanted = join_general c (List.map general all) in
  let called = match map.it with Name name -> "`" ^ name ^ "`" | _ -> "this map" in
  let listed =
    let shown = List.map (fun one -> "`" ^ Show.literal c one ^ "`") (List.filteri (fun at _ -> at < 3) all) in
    if List.length all > 3 then Printf.sprintf "%d keys, such as %s" (List.length all) (String.concat ", " shown)
    else String.concat " and " shown
  in
  let item_of keys = join c (List.filter_map (fun one -> List.assoc_opt one rows) keys) in
  match exact c key_type with
  | Unknown u ->
      Hashtbl.replace c.bound u (joined (List.map (fun one -> Literal one) all));
      c.changed <- true;
      item_of all
  | t when is_open t || t = Never || (has_every_key c rows && fits c t wanted) -> item_of all
  | t when not (fits c t wanted) ->
      must c key t wanted "the key";
      item_of all
  | t -> (
      match Patterns.literals c t with
      | [] ->
          fault c key.place
            (fun show -> Printf.sprintf "%s only has %s, but this can be any %s" called listed (show (Is t)))
            ~help:"give the map a type that says that asking may fail, as in `Prices: String => Int ?`";
          item_of all
      | values -> (
          let values = List.filter_map (function Literal one -> Some one | _ -> None) values in
          match List.find_opt (fun one -> not (List.mem one all)) values with
          | Some missing ->
              fault_ c key.place "%s has no `%s`" called (Show.literal c missing) ~help:("it has " ^ listed);
              Never
          | None -> item_of values))

and call_effect c (effect_ : signature Program.named) args =
  let takes = effect_.is.takes in
  let reaches = Reaches.singleton (known_effect c effect_) in
  if not (right_count c (List.length takes) (List.length args)) then { broken with reaches }
  else
    let one at t =
      let e = sent_as c at in
      if is_print c effect_ then printed c e t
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

(** What is printed can be any number or text, and the message says how to write other data. *)
and is_print c (effect_ : signature Program.named) =
  let file = c.program.files.(effect_.at.file) in
  file.is_library && file.name = "terminal"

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
  let t = match literal_of c e with Some one -> Literal one | None -> t in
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
  | Effect_name _ -> (
      match Program.meaning c.program e with
      | Some (Effect { at; _ }) -> good (Function [ Outside at ])
      | _ -> good Never)
  | Record all -> good (record c env all)
  | Access (value, name) -> (
      match Program.meaning c.program e with
      | Some _ -> good (name_ c env e name.name)
      | None ->
          let t = field c value (sure c env value) name in
          hint c e.place t;
          good t)
  | Call { f; reaches; args } -> call c env e f reaches args
  | Negate value ->
      let t = sure c env value in
      must c value t Number "what stands after `-`";
      good (number_of c [ t ])
  | Calculate (operator, left, right) ->
      let a = data c env left in
      let b = data c env right in
      let sign = match operator with Add -> "+" | Subtract -> "-" | Multiply -> "*" | Divide -> "/" in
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
      let all =
        match exact c t with
        | Some_of _ as t -> [ t ]
        | Joined all when List.exists is_some_of all -> all
        | _ -> ( match settled c t with Joined all -> all | t -> [ t ])
      in
      fail c (List.filter_map reason all)
  | Pass value ->
      let t, fails = expr c env value in
      needless c value.place (Reasons.is_empty fails) "this never fails, so it needs no `?`";
      caught c fails;
      let (_ : Types.t * Reasons.t) = fail c (Reasons.elements fails) in
      good t
  | If { test = question; then_; else_ } -> if_ c env question then_ else_
  | Match { ask; answers; failures; effects } -> match_ c env ask answers failures effects
  | Function _ ->
      let home = (code c (frame c).key.code.id).home in
      Hashtbl.replace c.codes e.id { value = e; title = "this function"; home };
      let used = Must.find c.program.used e.id ~why:"every function has its names" in
      let around = Names.filter (fun name _ -> Program.Name_set.mem name used) env in
      let around = List.map (fun (name, slot) -> (name, { slot with ty = keep c slot.ty })) (Names.bindings around) in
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
  | Some Assert ->
      fault_ c e.place "`assert` is always called with a test";
      Never
  | _ -> Never

(** The key and the value of a map. *)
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
          fault_ c name.at "nothing in the program has a label `%s`" name.name;
          Never)
    | _ -> (
        let fields = Option.value (Cover.record_of c part) ~default:[] in
        match List.assoc_opt name.name fields with
        | Some t ->
            if is_private c part name.name then
              fault c name.at (fun show -> Printf.sprintf "`%s` is private in %s" name.name (show (Is part)));
            t
        | _ when made_of_unknown c part <> None && Hashtbl.mem c.fields name.name ->
            let u = Must.some (made_of_unknown c part) ~why:"that was asked" in
            ask c u (Has name.name);
            step_from (Field (u, name.name))
        | _ ->
            let help =
              if find_method c part name <> Not_there then Some "it has a method with this name, so call it" else None
            in
            fault c name.at ?help ~about:(value, part) (fun show ->
                Printf.sprintf "%s has no label `%s`" (show (Is part)) name.name);
            Never)
  in
  join c (List.map one (parts c t))

(** What a map was made from with [put], if nothing is known about that. It may have labels too, which stay. *)
and made_of_unknown c t =
  match settled c t with
  | Map (key, _) -> List.find_map (function Unknown (Key u) -> Some u | _ -> None) (parts c key)
  | _ -> None

and is_private c t name =
  match t with
  | Named id -> (
      let found = type_named c id in
      found.at.file <> here c
      &&
      match found.is.definition.is with
      | _ ->
          List.exists
            (fun (label : label) -> label.is_private && label.name.name = name)
            (labels_of found.is.definition))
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

(** The value that an expression writes out. *)
and literal_of c (e : expr) =
  let number n = Some (A_number { text = Number.show n; is_whole = Number.is_whole n }) in
  match e.it with
  | Number n -> number n
  | Text [] -> Some (A_text "")
  | Text [ Plain text ] -> Some (A_text text)
  | Make (_, None) -> (
      match Program.meaning c.program e with
      | Some (Choice { is = { of_type; holds = None; number }; _ }) -> Some (A_choice { of_type; number })
      | _ -> None)
  | _ -> None

(** [( )] without a type in front. What is written later wins, and what is written out wins over all. *)
and record c env all =
  let fields = ref [] and rows = ref [] and deeper = ref [] and spreads = ref [] in
  let part = function
    | Field_is ([ name ], value) -> fields := (name.name, data c env value) :: !fields
    | Field_is (path, value) -> deeper := (path, value, data c env value) :: !deeper
    | Key_is (key, value) ->
        let own = data c env key in
        rows := (key, own, data c env value) :: !rows
    | Spread value -> spreads := (value, sure c env value) :: !spreads
  in
  List.iter part all;
  let has_names = !fields <> [] || !deeper <> [] in
  let rec spread = function
    | [] -> None
    | (_, t) :: rest -> (
        match (settled c t, Cover.record_of c t) with
        | _, Some more ->
            fields := !fields @ List.filter (fun (name, _) -> not (List.mem_assoc name !fields)) more;
            spread rest
        | (Unknown u as t), None when has_names ->
            List.iter (fun (name, _) -> ask c u (Has name)) !fields;
            Some t
        | _, None -> spread rest)
  in
  match spread !spreads with
  | Some t -> t
  | None when !fields <> [] || !deeper <> [] ->
      let one (path, (value : expr), t) =
        let (first : name) = Must.first path ~why:"a change names a label" in
        match List.assoc_opt first.name !fields with
        | Some whole -> changed_inside c path value whole t
        | None -> fault_ c first.at "there is no `%s` to change" first.name
      in
      List.iter one !deeper;
      mixture c (List.sort (fun (a, _) (b, _) -> compare a b) !fields) !rows !spreads
  | None ->
      let is_mixed (_, t) = match base c t with Mixed _ -> true | _ -> false in
      if List.exists is_mixed !spreads then mixture c [] !rows !spreads else map_from c !rows !spreads

(** The type of labels and keys together. *)
and mixture c labels rows spreads =
  let can_spread ((value : expr), t) =
    let is_wrong part = not (part = Never || is_open part || rows_of c part <> None) in
    let wrong part =
      fault c value.place ~about:(value, part) (fun show ->
          "only a product or a map can stand after `...`, and this is " ^ show (Is part))
    in
    List.iter wrong (List.filter is_wrong (parts c t))
  in
  List.iter can_spread spreads;
  let of_spread (_, t) = Option.map (fun (rows : rows) -> (rows.keys, rows.others)) (rows_of c t) in
  let spread = List.filter_map of_spread spreads in
  let written = List.map (fun (key, _, item) -> (written_key key, item)) rows in
  let others = List.filter_map snd spread in
  (* What a map with any keys holds may take the place of a key from another one. *)
  let more = List.map snd others in
  let from_spread = List.map (fun (key, t) -> (key, join c (t :: more))) (List.concat_map fst spread) in
  let add found (key, item) = if List.mem_assoc key found then found else (key, item) :: found in
  let keys = List.sort compare (List.fold_left add [] (written @ from_spread)) in
  let others =
    if others = [] then None else Some (join_general c (List.map fst others), join_general c (List.map snd others))
  in
  of_rows { labels; keys; others }

(** The type of a map from its rows and the maps after [...]. The first ones win. *)
and map_from c rows spreads =
  let own (key, own, item) =
    Option.map
      (fun one -> (one, item))
      (match literal_of c key with
      | None -> ( match exact c own with Literal one -> Some one | _ -> None)
      | found -> found)
  in
  let of_spread (_, t) =
    match exact c t with Written_map rows -> Some rows | t when t = nothing -> Some [] | _ -> None
  in
  let written = List.map own rows and spread = List.map of_spread spreads in
  if List.mem None written || List.mem None spread then
    let more = List.map (fun (value, t) -> goes_through c value t) spreads in
    let key = join_general c (List.map (fun (_, key, _) -> key) rows @ List.map fst more) in
    let item = join_general c (List.map (fun (_, _, item) -> item) rows @ List.map snd more) in
    let is_total (_, t) = match base c t with Total _ -> true | _ -> false in
    if key = Never then nothing else if List.exists is_total spreads then Total (key, item) else Map (key, item)
  else
    let all = List.filter_map Fun.id written @ List.concat (List.filter_map Fun.id spread) in
    let add found (key, item) = if List.mem_assoc key found then found else (key, item) :: found in
    match List.sort compare (List.fold_left add [] all) with [] -> nothing | rows -> Written_map rows

(** [customer.address.town -> x], from the type of [customer]. *)
and changed_inside c path value whole t =
  let wanted = List.fold_left (field c value) whole (List.drop 1 path) in
  let (last : name) = Must.last path ~why:"a change names a label" in
  must c value t wanted (Printf.sprintf "`%s`" last.name)

(** [Card(5)], a choice or a type by its name. *)
and make c env (e : expr) inside =
  match Program.meaning c.program e with
  | Some (Type { called; is = { id; definition }; _ }) ->
      Option.iter (made_from c env e called (Named id) (made_of c id) definition) inside;
      Named id
  | Some (Choice { called; is = { of_type; holds; _ }; _ }) ->
      let hold inside holds =
        let held = held c holds in
        made_from c env e called held held holds inside
      in
      (match (inside, holds) with Some inside, Some holds -> hold inside holds | _ -> ());
      Named of_type
  | _ -> Never

(** Checks what a type or a choice holds. [whole] is the type with its name, and [made] is what it is made of. *)
and made_from c env (e : expr) name whole made (definition : ty) (inside : expr) =
  let labels = labels_of definition in
  match (made, inside.it) with
  | Record fields, Record all -> typed_parts c env e name whole made labels fields [] None all
  | Mixed { labels = fields; keys; others }, Record all ->
      typed_parts c env e name whole made labels fields keys others all
  | Total (key, value), Record all ->
      typed_parts c env e name whole made [] [] [] (Some (key, value)) all;
      every_key c env inside name key all
  | Map (key, value), Record all -> typed_parts c env e name whole made [] [] [] (Some (key, value)) all
  | _ -> must c inside (data c env inside) made (Printf.sprintf "what `%s` holds" name)

(** A map with a value for every choice names all of them, or takes the rest from another one. *)
and every_key c env (inside : expr) name key all =
  let is_whole = function
    | Spread value -> ( match base c (sure c env value) with Total _ -> true | _ -> false)
    | Field_is _ | Key_is _ -> false
  in
  let given = function
    | Key_is (key, _) -> Option.to_list (literal_of c key)
    | Spread value -> ( match exact c (sure c env value) with Written_map rows -> List.map fst rows | _ -> [])
    | Field_is _ -> []
  in
  let wanted =
    match settled c key with
    | Named of_type ->
        List.mapi
          (fun number _ -> A_choice { of_type; number })
          (Program.choices_of (type_named c of_type).is.definition)
    | _ -> []
  in
  let given = List.concat_map given all in
  let left = List.filter (fun one -> not (List.mem one given)) wanted in
  if left <> [] && not (List.exists is_whole all) then
    let names = List.map (fun one -> "`" ^ Show.literal c one ^ "`") left in
    fault_ c inside.place "`%s` needs %s" name (String.concat " and " names) ~help:"it has a value for every key"

and typed_parts c env (e : expr) name whole made labels fields sure_keys keys all =
  let whole_spread = ref false and found_keys = ref [] in
  let no_key place key =
    if sure_keys = [] then fault_ c place "`%s` has only labels, and no keys" name
    else fault_ c place "`%s` has no key %s" name key
  in
  let row (place : expr) at_value (key, item) =
    match (List.assoc_opt key sure_keys, keys) with
    | Some wanted, _ ->
        found_keys := key :: !found_keys;
        must c at_value item wanted (Printf.sprintf "`%s`" (Show.literal c key))
    | None, Some (wanted_key, wanted) ->
        must c place (Literal key) wanted_key "the key";
        must c at_value item wanted "the value"
    | None, None -> no_key place.place ("`" ^ Show.literal c key ^ "`")
  in
  let wrong_field (field : name) = fault_ c field.at "`%s` has no label `%s`" name field.name in
  let replaced field = List.exists (function Field_is ([ n ], _) -> n.name = field | _ -> false) all in
  let part = function
    | Field_is (path, value) -> (
        let t = data c env value in
        let first = Must.first path ~why:"a change names a label" in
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
        (match (literal_of c key, keys) with
        | Some one, _ -> row key value (one, v)
        | None, Some (wanted_key, wanted) ->
            must c key k wanted_key "the key";
            must c value v wanted "the value"
        | None, None -> no_key key.place "like this one");
        []
    | Spread value -> (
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
        | Unknown _, None, _ when fields <> [] ->
            (* Only a call says what this has. *)
            whole_spread := true;
            []
        | _, Some more, _ when fields <> [] ->
            let rows = Must.some (rows_of c t) ~why:"it has labels" in
            spread_rows c value rows row keys;
            let one (field, t) =
              match List.assoc_opt field fields with
              | None -> fault_ c value.place "`%s` has no label `%s`" name field
              | Some wanted -> if not (replaced field) then must c value t wanted (Printf.sprintf "`%s`" field)
            in
            List.iter one more;
            List.map fst more
        | _, None, _ when (fields <> [] || sure_keys <> []) && Cover.map_of c t <> None ->
            let rows = Must.some (rows_of c (sure c env value)) ~why:"it is a map" in
            spread_rows c value rows row keys;
            []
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
    List.exists (fun (label : label) -> label.name.name = field && label.default <> None) labels
  in
  let missing = List.filter (fun (field, _) -> not (List.mem field found || has_default field)) fields in
  let missing_keys = List.filter (fun (key, _) -> not (List.mem key !found_keys)) sure_keys in
  if (missing <> [] || missing_keys <> []) && not !whole_spread then
    let names =
      List.map (fun (field, _) -> Printf.sprintf "`%s`" field) missing
      @ List.map (fun (key, _) -> "`" ^ Show.literal c key ^ "`") missing_keys
    in
    fault_ c e.place "`%s` needs %s" name (String.concat " and " names)

(* --- calls of functions and methods *)

(** The keys of a value after [...], where a type with keys of its own is made. *)
and spread_rows c (value : expr) (rows : rows) row keys =
  List.iter (row value value) rows.keys;
  match (rows.others, keys) with
  | None, _ -> ()
  | Some (key, item), Some (wanted_key, wanted) ->
      must c value key wanted_key "the key";
      must c value item wanted "each value"
  | Some (key, _), None ->
      if settled c key <> Never then
        fault_ c value.place "this can have any key, and the type only has those that it names"

and call c env (e : expr) (f : expr) marked args =
  match (Program.meaning c.program f, f.it) with
  | Some Assert, _ ->
      (match args with
      | [ one ] ->
          let (_ : Types.t * Reasons.t) = test c env one in
          ()
      | _ -> fault_ c e.place "`assert` takes one test");
      good nothing
  | None, Access (value, name) when not (is_label c (sure c env value) name) ->
      let t = sure c env value in
      let types = List.map (sure c env) args in
      called c e marked ~sent:false (value :: args) (fun () -> method_ c name t value types)
  | meaning, _ -> (
      let sent =
        match (meaning, f.it) with
        | Some (Local _), Name name -> (
            match Names.find_opt name env with Some (slot : slot) -> slot.sent | None -> false)
        | _ -> false
      in
      let t = sure c env f in
      match (Cover.map_of c t, args) with
      | Some _, [ key ] ->
          let t, fails = asked c f t key (data c env key) in
          if marked then needless c e.place true "a map does nothing outside the program, so it needs no `!`";
          hint c e.place t ~fails;
          (t, fails)
      | _ ->
          let types = List.map (sure c env) args in
          called c e marked ~sent args (fun () -> apply c t types))

(** Whether this is a label with a map, which is asked, and not a method. *)
and is_label c t (name : name) =
  match Cover.record_of c t with Some labels -> List.mem_assoc name.name labels | None -> false

and called c (e : expr) marked ~sent args go =
  let frame = frame c in
  frame.at <- e;
  frame.sent <- args;
  let { gives; fails; reaches } = go () in
  Reasons.iter
    (function
      | No_arm missing ->
          let title =
            match e.it with
            | Call { f = { it = Name name; _ }; _ } | Call { f = { it = Access (_, { name; _ }); _ }; _ } ->
                "`" ^ name ^ "`"
            | _ -> "this function"
          in
          fault_ c e.place "%s has no arm for %s" title missing
            ~help:"write an arm for it, or send only what it has arms for"
      | Plain | Because _ | Open _ -> ())
    fails;
  let fails = Reasons.filter (function No_arm _ -> false | _ -> true) fails in
  let known = Reaches.filter (function Known _ -> true | Passed _ -> false) reaches in
  if not sent then (
    if (not marked) && not (Reaches.is_empty known) then
      fault c e.place
        (fun show -> Printf.sprintf "this call has %s, so it needs a `!`" (show (Reaches known)))
        ~help:"write a `!` before the `(`";
    if marked then
      needless c e.place (Reaches.is_empty reaches) "this never reaches outside the program, so it needs no `!`");
  if marked then Reaches.iter (function Passed (Some u) -> Hashtbl.replace c.reaches_out u () | _ -> ()) reaches;
  let is_print =
    let is_it = function
      | Known { at; _ } -> is_print c (Must.find c.effects at ~why:"every effect is kept")
      | Passed _ -> false
    in
    Reaches.exists is_it known
  in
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
                let own = match (first, f) with Map _, (Written _ | Built_in (Put | Remove)) -> part | _ -> own in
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
  let is_named = function Named _ -> true | _ -> false in
  let of_known part =
    match find_method c part name with
    | Found (Built_in Put, first) when is_named part -> put_in c part first args
    | Found (Built_in Remove, first) when is_named part -> remove_in c part first args
    | Found (f, first) -> (
        let found = apply c (Function [ f ]) (first :: args) in
        (* A new value for every key, so none of them is lost. *)
        match (base c first, f, found.gives) with
        | Total (key, _), Written { id; _ }, Map (_, item)
          when name.name = "change" && c.program.files.(file_of c id).is_library ->
            { found with gives = Total (key, item) }
        | _ -> found)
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
     let labels = Option.value (Cover.record_of c without) ~default:[] in
     let is_mixed = match base c without with Mixed _ -> true | _ -> false in
     let is_for_maps =
       List.exists
         (fun (m : _ Program.named) -> m.Program.called = name.name && m.is.Program.owner = Program.Maps)
         c.program.methods
     in
     let help =
       if is_mixed && is_for_maps then
         let named = String.concat ", " (List.map (fun (label, _) -> Printf.sprintf ".%s => %s" label label) labels) in
         if labels = [] then Some "it has keys of several types, and this only works on a map with one"
         else Some (Printf.sprintf "it has labels too, so take the map out first, `(%s, ...rest) = ..`" named)
       else None
     in
     fault c name.at ?help ~about:(value, without) (fun show ->
         if is_trait then Printf.sprintf "%s doesn't keep the trait `%s`" (show (Is without)) name.name
         else Printf.sprintf "%s has no method `%s`" (show (Is without)) name.name));
  if outcomes = [] then broken
  else
    {
      gives = join c (List.map (fun o -> o.gives) outcomes);
      fails = union_all (List.map (fun (o : outcome) -> o.fails) outcomes);
      reaches = List.fold_left (fun found (o : outcome) -> Reaches.union found o.reaches) Reaches.empty outcomes;
    }

(** [put] on a map whose type has a name gives one of the same type, so the key and the value have to fit. *)
and put_in c whole first args =
  (match args with
  | [ new_key; new_item ] ->
      let key, item =
        match (base c first, exact c new_key) with
        | Mixed { keys; _ }, Literal one when List.mem_assoc one keys ->
            (general one, Option.value (List.assoc_opt one keys) ~default:Any)
        | Mixed { others = Some row; _ }, _ -> row
        | Mixed { others = None; _ }, _ ->
            fault_ c (sent_as c 1).place "`%s` only has the keys that its type names"
              (match whole with Named id -> (type_named c id).called | _ -> "this");
            (Any, Any)
        | _ -> Patterns.items c ~wrong:ignore first
      in
      let shown = match whole with Named id -> (type_named c id).called | _ -> "this map" in
      must c (sent_as c 1) new_key key (Printf.sprintf "the key in `%s`" shown);
      must c (sent_as c 2) new_item item (Printf.sprintf "what `%s` holds" shown)
  | _ ->
      let (_ : bool) = right_count c 2 (List.length args) in
      ());
  { not_yet with gives = whole }

(** [remove] too, unless that can take a key that the type says is always there. *)
and remove_in c whole first args =
  match args with
  | [ gone ] ->
      let key, _ = Patterns.items c ~wrong:ignore first in
      if not (key = Never || is_open (settled c key)) then must c (sent_as c 1) (join_general c [ gone ]) key "the key";
      let keys = match rows_of c first with Some rows -> rows.keys | None -> [] in
      let may_go = match literal_of c (sent_as c 1) with Some one -> List.mem_assoc one keys | None -> keys <> [] in
      let is_total = match base c first with Total _ -> true | _ -> false in
      if may_go || is_total then of_map c Program.Remove first args else { not_yet with gives = whole }
  | _ ->
      let (_ : bool) = right_count c 1 (List.length args) in
      broken

(** The trait with this name in the file that is worked on. *)
and own_trait c name =
  Option.map (fun (t : signature Program.named) -> t.is) (Names.find_opt name c.program.files.(here c).traits)

(** Whether this is a map with one type of key, and no labels. *)
and is_one_map c t =
  match rows_of c t with
  | Some { labels = []; keys; others } -> (
      let all = List.map (fun (key, _) -> general key) keys @ List.map fst (Option.to_list others) in
      match join_general c all with Joined _ -> false | _ -> true)
  | _ -> false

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
      match t with
      | Map _ | Total _ -> Some Maps
      | Mixed _ when is_one_map c t -> Some Maps
      (* These are about one key, so the labels don't matter. *)
      | Mixed _ when name.name = "put" || name.name = "remove" -> Some Maps
      | Text -> Some Texts
      | Int | Number | Some_number -> Some Numbers
      | _ -> None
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
        | (Map _ | Total _ | Mixed _ | Text | Int | Number) as made -> of_base made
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
      | Map _ | Total _ -> has Maps name
      | Mixed _ as t when is_one_map c t -> has Maps name
      | Mixed _ -> name = "put" || name = "remove"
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

(* --- [if] and [match] *)

and if_ c env (question : expr) (then_ : expr) else_ =
  let t, fails = test c env question in
  needless c question.place (t = Never && not (Reasons.is_empty fails)) "this always fails, so its `then` is never used";
  let branch e =
    let t, fails = expr c env e in
    hint_end c e t;
    (t, fails)
  in
  let given, left = branch then_ in
  match else_ with
  | Some else_ ->
      let other, more = branch else_ in
      (join c [ given; other ], Reasons.union left more)
  | None ->
      if not (gives_nothing c given || is_open (settled c given)) then
        fault c then_.place
          (fun show -> Printf.sprintf "this gives %s, but there is no `else`" (show (Is given)))
          ~help:"write what it gives otherwise after `else`";
      (nothing, left)

and match_ c env (ask : expr) (answers : arm list) failures effects =
  let t, fails = with_answers c env effects (fun () -> expr c env ask) in
  let good_, left =
    match answers with
    | [] -> good t
    | first :: _ ->
        needless c first.at
          (t = Never && not (Reasons.is_empty fails))
          "this always fails, so the arms for an answer are never used";
        (* A function that takes its input apart in a `match` only takes what this has arms for. *)
        let is_input =
          match ask.it with
          | Name name ->
              Option.fold (Names.find_opt name env) ~none:false ~some:(fun (slot : slot) -> slot.sent)
              && not (List.mem_assoc name (frame c).key.code.around)
          | _ -> false
        in
        arms c ask.place answers env [ t ] ~is_input
  in
  let other, more = otherwise c env ask.place fails failures in
  (join c [ good_; other ], Reasons.union left more)

(** What the arms for these failures give, or the error that there are none. *)
and otherwise c env place fails = function
  | (first : arm) :: _ as all ->
      needless c first.at (Reasons.is_empty fails) "this never fails, so the arms for a failure are never used";
      caught c fails;
      if Reasons.is_empty fails then good Never
      else (
        (match first.choices with
        | [ [ ({ takes = Named_as _; _ } as p) ] ] ->
            needless c p.from
              (Reasons.equal fails (Reasons.singleton Plain))
              "the reason is always empty here, so there is nothing to take"
        | _ -> ());
        let gives, more = arms c place all ~is_failure:true env [ reason_type c fails ] in
        (gives, Reasons.union more (not_taken c all fails)))
  | [] -> (Never, fails)

(** The failures that these arms leave. *)
and not_taken c all fails =
  let lines = List.concat_map (fun (arm : arm) -> List.map (List.map Option.some) arm.choices) all in
  let takes_all =
    List.exists (fun (arm : arm) -> arm.choices = []) all || List.exists (List.for_all Cover.is_all) lines
  in
  let of_reason = function
    | Because t -> (
        match Cover.left c lines t with
        | Never -> []
        | left -> List.map (fun t -> Because t) (match exact c left with Joined all -> all | t -> [ t ]))
    | (Plain | No_arm _ | Open _) as reason -> [ reason ]
  in
  if takes_all then Reasons.empty else Reasons.of_list (List.concat_map of_reason (Reasons.elements fails))

(** Works out something whose effects are answered by these arms. *)
and with_answers : 'a. checker -> _ -> effect_arm list -> (unit -> 'a) -> 'a =
 fun c env effects go ->
  if effects = [] then go ()
  else
    let frame = frame c in
    let outer = frame.reaches in
    frame.reaches <- Reaches.empty;
    let result = go () in
    let used = frame.reaches in
    frame.reaches <- outer;
    let known =
      List.filter_map
        (fun (a : effect_arm) -> Option.map (fun e -> (e, a)) (Program.effect_of c.program a.effect_))
        effects
    in
    let is_first at ((e : signature Program.named), _) =
      Option.equal Int.equal (List.find_index (fun (other, _) -> Program.same_effect e other) known) (Some at)
    in
    let answer_all ((e : signature Program.named), (first : effect_arm)) =
      let own =
        List.filter_map
          (fun (other, (a : effect_arm)) -> if Program.same_effect e other then Some a.arm else None)
          known
      in
      answer c env used e first.effect_.name.at own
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
      must c e gives (held c signature.gives) (Printf.sprintf "the answer to `%s`" name);
      let allowed = Option.map (fun t -> written c t) signature.fails in
      let more = Reasons.filter (fun reason -> not (may_fail c allowed reason)) (Reasons.diff failing left) in
      if not (Reasons.is_empty more) then
        fault c place (fun show -> Printf.sprintf "this has %s, and `%s` doesn't say so" (show (Fails more)) name)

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
and arms c place all ?(is_failure = false) ?(whole = false) ?(is_input = whole) env types =
  let lines_of (arm : arm) : Cover.line list =
    if arm.choices = [] then [ List.map (fun _ -> None) types ] else List.map (List.map Option.some) arm.choices
  in
  let lines = List.concat_map lines_of all in
  let takes_rest = List.exists (List.for_all Cover.is_all) lines in
  (* An input that is only compared with what is written out can't be anything else. *)
  let only_written at t =
    match exact c t with
    | Unknown u when is_input && not takes_rest -> (
        let literal line = Cover.literal c (Must.at line at ~why:"every line takes as many") in
        match List.map literal lines with
        | written when List.for_all Option.is_some written ->
            let all = List.sort_uniq compare (List.filter_map Fun.id written) in
            let is_all = has_every_key c (List.map (fun one -> (one, Never)) all) in
            let one = Must.first all ~why:"there is an arm" in
            Hashtbl.replace c.bound u (if is_all then general one else joined (List.map (fun one -> Literal one) all));
            c.changed <- true
        | _ -> ())
    | _ -> ()
  in
  List.iteri only_written types;
  let learn at t =
    let column = List.filter_map (fun line -> Must.at line at ~why:"every line takes as many") lines in
    let others =
      Patterns.look_at c column t (if takes_rest then `All_but_rest else if is_failure then `Failures else `All)
    in
    if others = [] then t else joined (List.filter (fun part -> not (List.mem part others)) (parts c t))
  in
  covered c place ~is_failure ~is_input (List.map (fun arm -> (arm, lines_of arm)) all) (List.mapi learn types);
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
    (* For failures, {!covered} says it, since it knows which choices of a type are left. *)
    if not is_failure then needless c arm.at (bound = []) "nothing that comes here fits this arm";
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

and covered c place ~is_failure ~is_input all types =
  let lines = List.concat_map snd all in
  (match Cover.missing c lines types with
  | Some missing when is_input ->
      (* A function that doesn't take everything is only wrong where it gets what it doesn't take. *)
      (frame c).leaves <- Reasons.add (No_arm (String.concat " and " missing)) (frame c).leaves
  (* Those go on to what stands after the [match]. *)
  | Some _ when is_failure -> ()
  | Some missing -> fault_ c place "no arm takes %s" (String.concat " and " missing)
  | None -> ());
  if not (List.exists (has_any c) types) then
    let is_rest (arm : arm) = arm.rest || arm.choices = [] in
    let one (before, rests) ((arm : arm), own) =
      let overlap line = List.exists (fun other -> Cover.both_take c other line types) in
      let beside = if is_rest arm then rests else before in
      let takes_some line = Cover.both_take c line line types in
      if is_failure then
        needless c arm.at (own <> [] && not (List.exists takes_some own)) "nothing that comes here fits this arm";
      (if List.exists (fun line -> overlap line beside) own then
         fault_ c arm.at "this arm takes a value that another arm takes too"
       else if is_rest arm then
         let others = List.concat_map (fun (other, lines) -> if is_rest other then [] else lines) all in
         needless c arm.at
           (others <> [] && Cover.missing c others types = None)
           (if not is_failure then "the other arms leave nothing for `...`" else "the other arms leave nothing for `?`"));
      if is_rest arm then (before, rests @ own) else (before @ own, rests)
    in
    let (_ : Cover.line list * Cover.line list) = List.fold_left one ([], []) all in
    ()

(* --- all of the work *)

(** Default values have to fit their labels, what a value holds has to be data, and methods have to keep what their traits promise. *)
let promises c file =
  (* A function can't be stored, so a type with an arrow is that of a map. *)
  let rec is_held (t : ty) =
    match (t.is, held c t) with
    | Function signature, Function _ ->
        let help =
          match signature with
          | { fails = None; reaches = []; takes = [ _ ]; _ } -> "write a `?` last if it only has some of the keys"
          | { reaches = []; takes = [ _ ]; _ } ->
              "a map gives no reason when a key is missing, so nothing stands after `?`"
          | _ -> "give the function to a function instead"
        in
        fault_ c t.place "this is a function, and can't be stored" ~help
    | Function { gives; _ }, _ -> is_held gives
    | (Product _ | Rows _), _ -> (
        List.iter label (labels_of t);
        match t.is with Rows { written; open_; _ } -> rows_held t written open_ | _ -> ())
    | _ -> ()
  and rows_held t written open_ =
    List.iter (fun (_, t) -> is_held t) written;
    Option.iter is_held open_;
    (match held c t with
    | Mixed { keys; others = Some (key, item); _ } ->
        let one (at, (written : ty)) =
          let own = List.assoc_opt (written_key at) keys in
          if fits c (general (written_key at)) key && own <> Some item then
            fault c written.place (fun show ->
                Printf.sprintf "any other key like this one has %s, so this has to have that too" (show (Is item)))
        in
        List.iter one written
    | _ -> ());
    let is_taken ({ name; _ } : label) =
      if name.name = "put" || name.name = "remove" then
        fault_ c name.at "`%s` changes a key here, so it can't be a label too" name.name
    in
    List.iter is_taken (labels_of t)
  and label ({ name; ty; default; _ } : label) =
    Option.iter (fun e -> must c e (sure c Names.empty e) (held c ty) (Printf.sprintf "`%s`" name.name)) default;
    is_held ty
  in
  let item (item : item) =
    match item.item with
    | Type (_, { is = Choices all; _ }, _) -> List.iter (fun (choice : choice) -> Option.iter is_held choice.holds) all
    | Type (_, definition, _) -> is_held definition
    | _ -> ()
  in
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
            must c last gives (held c ~this signature.gives) (Printf.sprintf "what the trait `%s` gives" m.called);
            let says_no piece =
              fault c m.at (fun show ->
                  Printf.sprintf "this has %s, and the trait `%s` doesn't say so" (show piece) m.called)
            in
            let gap = function
              | No_arm missing -> fault_ c m.at "`%s` has no arm for %s" m.called missing
              | Plain | Because _ | Open _ -> ()
            in
            Reasons.iter gap fails;
            let fails = Reasons.filter (function No_arm _ -> false | _ -> true) fails in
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
    [ { key = promises_key file; file; at = e; sent = []; leaves = Reasons.empty; reaches = Reaches.empty; work } ];
  promises c file;
  c.stack <- [];
  Hashtbl.replace c.finished (promises_key file) work

(** Goes through all expressions, to know the names of all fields. *)
let collect c =
  let program = c.program in
  let field name = Hashtbl.replace c.fields name () in
  (* What [take] gives. *)
  List.iter field [ "key"; "rest"; "value" ];
  let rec ty (t : ty) =
    match t.is with
    | Product _ | Rows _ -> (
        List.iter
          (fun (label : label) ->
            field label.name.name;
            ty label.ty)
          (labels_of t);
        match t.is with
        | Rows { written; open_; _ } ->
            List.iter (fun (_, t) -> ty t) written;
            Option.iter ty open_
        | _ -> ())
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
  let methods owner = List.iter (fun (m : method_) -> define m.name (owner ^ "." ^ m.name.name) m.value) in
  let item (item : item) =
    match item.item with
    | Type (name, t, all) ->
        ty t;
        methods name.name all
    | More (owner, all) ->
        let owner =
          match owner with
          | Every_map -> "Map"
          | Every_text -> "String"
          | Every_number -> "Number"
          | Of path -> path.name.name
        in
        methods owner all
    | Trait (name, s) ->
        Hashtbl.replace c.methods name.name ();
        signature s
    | Effect (name, s) -> (
        signature s;
        match Names.find_opt name.name (Program.file program name.at).top with
        | Some (Effect e) -> Hashtbl.replace c.effects e.at e
        | _ -> ())
    | Value (name, value) -> define name name.name value
    | Import _ | Import_from _ -> ()
  in
  List.iter (fun file -> List.iter item program.files.(file).items) program.order;
  List.iter (fun (m : _ Program.named) -> Hashtbl.replace c.methods m.Program.called ()) program.methods

let own_keys c file =
  let key (value : expr) = settled_key c { code = { id = value.id; around = [] }; takes = own_arguments c value.id } in
  let keys (item : item) =
    match item.item with
    | Value (_, value) -> [ (key value, item) ]
    | Type (_, _, all) | More (_, all) -> List.map (fun (m : method_) -> (key m.value, item)) all
    | _ -> []
  in
  List.concat_map keys c.program.files.(file).items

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
    widen;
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
