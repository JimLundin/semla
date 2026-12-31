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

(** The types of what a value is made with. *)
type given = Parts of part_given list | Whole_given of Types.t

and part_given =
  | Label_given of name list * expr * Types.t
  | Key_given of expr * Types.t * expr * Types.t
  | Spread_given of expr * Types.t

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
      ~help:"pass it on with a `?` after it, give another value with `or`, or handle it with a failure arm"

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

(** What nothing is known about, since any type can stand for it. *)
let any_type c t =
  let found = ref None in
  let look = function
    | Rigid (name, _) ->
        found := Some name;
        true
    | _ -> false
  in
  if exists c look t then !found else None

let has_place c = exists c (function Place _ -> true | _ -> false)

(** Data that is compared or shown can't have a place in it, or something that can be anything. *)
let is_seen c (e : expr) t ~what =
  match any_type c t with
  | Some name -> fault_ c e.place "`%s` stands for any type here, so it can't be %s" name what
  | None ->
      if has_place c t then
        fault_ c e.place "a place can't be %s" what ~help:"read what is in it first, with `Load!(place)`";
      if exists c (function Function _ -> true | _ -> false) t then fault_ c e.place "a function can't be %s" what

let has_function c t =
  let is_function t = match settled c t with Function _ -> true | _ -> false in
  List.exists is_function (match settled c t with Joined all -> all | t -> [ t ])

let is_data c (e : expr) t = if has_function c t then fault_ c e.place "a function can't be stored"

let printed c (e : expr) t =
  let one part =
    match base c part with
    | Text | Int | Number | Some_number | Any | Never -> ()
    | Unknown u -> ask c u Printed
    | Rigid _ | Place _ -> is_seen c e part ~what:"shown"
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
let promised c ~inputs ({ gives; fails; reaches = _; _ } : Syntax.signature) =
  let reason t = match written c ~inputs t with Map (Never, Never) -> Plain | t -> Because t in
  {
    gives = held c ~inputs gives;
    fails = Reasons.of_list (List.map reason (Option.to_list fails));
    reaches = Reaches.empty;
  }

let known_effect c ?on (effect_ : Program.effect_ Program.named) =
  Known { shown = Program.effect_name c.program effect_; at = effect_.at; on }

(** The effects that the words after [!] in a written type stand for. *)
let effects_of c (signature : Syntax.signature) =
  let of_path path = Option.map (known_effect c ?on:None) (Program.effect_of c.program path) in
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

(** How many values a function that is built in takes, besides the one before the dot. *)
let takes_more : Program.built_in -> int = function
  | Put -> 2
  | Remove | Split | Contains | Bytes_add -> 1
  | Take | Map_len | Len | Chars | To_int | To_number | Code | To_bytes | Round | Abs | Char | Byte | Bytes_len
  | To_text ->
      0

(** [args] starts with what stands before the dot. *)
let rec built_in c (f : Program.built_in) args =
  let takes = takes_more f in
  let is wanted =
    let one at t =
      if at > 0 then
        must c (sent_as c at) t
          (Must.at wanted (at - 1) ~why:"the count is right")
          (if takes = 1 then "what this function takes" else "the second value")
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
  if not (right_count c takes (List.length args - 1)) then broken
  else
    match f with
    | Len -> sure [] Int
    | Split -> sure [ Text ] (Map (Int, Text))
    | Chars -> sure [] (Map (Int, Text))
    | Contains -> or_ Plain [ Text ] nothing
    | To_int -> or_ (Because Text) [] Int
    | To_number -> or_ (Because Text) [] Number
    | Code -> or_ (Because Text) [] Int
    | To_bytes -> sure [] Bytes
    | Round -> sure [] Int
    | Abs -> sure [] (number_of c args)
    | Char -> or_ (Because Text) [] Text
    | Byte -> or_ (Because Text) [] Bytes
    | Bytes_len -> sure [] Int
    | Map_len ->
        let (_ : outcome) = built_in c Take args in
        sure [] Int
    | Bytes_add -> sure [ Bytes ] Bytes
    | To_text -> or_ (Because Text) [] Text
    | Put | Remove | Take -> ( match args with whole :: rest -> of_map c f whole rest | [] -> broken)

(** What comes of something that isn't known. *)
let open_ u =
  match step_from u with
  | Unknown u as gives ->
      { gives; fails = Reasons.singleton (Open (Some u)); reaches = Reaches.singleton (Passed (Some u)) }
  | gives -> { broken with gives }

let arms_of (e : expr) = match e.it with Function { takes; body } -> Some [ only_arm e takes body ] | _ -> None

(** Whether the function is written as [() -> ..]. *)
let takes_unit arms = List.for_all (fun arm -> List.for_all (List.for_all takes_nothing) arm.choices) arms

let code c id = Must.find c.codes id ~why:"every function is kept"
let file_of c id = (code c id).value.place.file

(** The type of what a label is about, for the expression that fills it in. *)
let type_of_owner c id : Program.owner -> Types.t = function
  | Maps -> Map (Any, Any)
  | Texts -> Text
  | Numbers -> Number
  | All_bytes -> Bytes
  | A of_type ->
      let input at _ = Unknown (Parameter (id, at + 1)) in
      Named (of_type, List.mapi input (type_named c of_type).is.inputs)

(** What a function gets when it is worked out by itself. *)
let own_arguments c id =
  match arms_of (code c id).value with
  | None -> []
  | Some arms -> (
      match Hashtbl.find_opt c.owners id with
      | Some owner -> [ type_of_owner c id owner ]
      | None -> [ (if takes_unit arms then nothing else Unknown (Parameter (id, 0))) ])

(** Unknown types that have been settled since stand in the table as what they are. *)
let settled_key c key = { key with takes = List.map (exact c) key.takes }

let new_work () =
  {
    faults = [];
    notes = [];
    calls = [];
    made = [];
    hints = Hashtbl.create 16;
    seen = Hashtbl.create 64;
    reasons = Hashtbl.create 4;
  }

(** Dots cannot occur in a local name. A path in this environment records a refinement, never a runtime
    binding. A computed label or a call may give another answer on its next evaluation. *)
let rec local_path (e : expr) =
  match e.it with
  | Name name -> Some name
  | Access (parent, name) -> Option.map (fun path -> path ^ "." ^ name.name) (local_path parent)
  | _ -> None

let root_name path = match String.index_opt path '.' with Some at -> String.sub path 0 at | None -> path

let refined (env : Patterns.env) e t =
  match Option.bind (local_path e) (fun path -> Names.find_opt path env) with Some slot -> slot.ty | None -> t

let stored c t name =
  let all = parts c t in
  (* An open parameter can stand for a product here. Calls with concrete inputs
     check the path again, including whether the label is computed. *)
  let field = function
    | Unknown u -> Some (step_from (Field (u, name)))
    | part -> Option.bind (Cover.record_of c part) (List.assoc_opt name)
  in
  let found = List.filter_map field all in
  if found <> [] && List.compare_lengths all found = 0 then Some (join c found) else None

(** What is sent under these labels to something built in, with the expressions if they are written there. *)
let parts_sent c names t =
  let e = sent_as c 0 in
  let fits =
    match base c t with
    | Record all -> List.sort compare (List.map fst all) = List.sort compare names
    | Unknown _ | Any -> true
    | _ -> false
  in
  let part name =
    let is_it = function Field_is ([ (own : name) ], value) when own.name = name -> Some value | _ -> None in
    let written = match e.it with Record all -> List.find_map is_it all | _ -> None in
    (match settled c t with Unknown u -> ask c u (Has name) | _ -> ());
    (Option.value written ~default:e, Option.value (stored c t name) ~default:Any)
  in
  if fits then Some (List.map part names)
  else (
    fault c (frame c).at.place (fun show ->
        Printf.sprintf "this takes `(%s)`, but gets %s"
          (String.concat ", " (List.map (fun name -> "." ^ name ^ " = ..") names))
          (show (Is t)));
    None)

let rec subject c (env : Patterns.env) (e : expr) =
  match e.it with
  | Name name -> Option.map (fun slot -> (name, slot)) (Names.find_opt name env)
  | Access (parent, name) ->
      Option.bind (subject c env parent) (fun (path, slot) ->
          Option.map
            (fun t -> (path ^ "." ^ name.name, { ty = refined env e t; sent = false }))
            (stored c slot.ty name.name))
  | _ -> None

(** Only follow the product's own fields. A choice's payload has its own scope. *)
let rec refine_pattern c (env : Patterns.env) path t (p : pattern) =
  let ty = Cover.narrow c p t in
  let sent = match Names.find_opt path env with Some slot -> slot.sent | None -> false in
  let env = Names.add path { ty; sent } env in
  let fields (p : pattern) = match p.takes with Map_is { slots; _ } -> slots | _ -> [] in
  let slots =
    match p.takes with
    | Choice_is (name, Some inside) -> (
        match (Program.find c.program name, settled c ty) with
        | Some (Type { is = { id; _ }; _ }), Named (whole, _) when id = whole -> fields inside
        | _ -> [])
    | _ -> fields p
  in
  let one env = function
    | At_field name, inside when name.name <> core && not (takes_all inside) -> (
        match stored c ty name.name with
        | None -> env
        | Some held -> refine_pattern c env (path ^ "." ^ name.name) held inside)
    | _ -> env
  in
  List.fold_left one env slots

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
    let rec is_answer = function
      | Unknown (Called _) -> true
      | Record labels -> List.exists (fun (_, t) -> is_answer t) labels
      | _ -> false
    in
    let from_unknown = List.exists is_answer key.takes in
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
  let reaches =
    if arms_of value <> None then still_there c key gives frame
    else (
      (* Every function can use what stands at the top of a file. *)
      Sites.iter (loosen c) (sites c [ gives ]);
      frame.reaches)
  in
  let outcome = { gives; fails = frame.leaves; reaches } in
  Hashtbl.replace c.finished key frame.work;
  if known <> Some outcome then (
    Hashtbl.replace c.table key outcome;
    c.changed <- true);
  outcome

(** What a function does with places that nobody can reach any more after it, nobody can see. *)
and still_there c key gives frame =
  let is_about_place = function Known { on = Some _; _ } -> true | _ -> false in
  if not (Reaches.exists is_about_place frame.reaches) then frame.reaches
  else
    let reasons = List.filter_map (function Because t -> Some t | _ -> None) (Reasons.elements frame.leaves) in
    let sent = function Passed (Some u) -> Some (Unknown u) | _ -> None in
    let sent = List.filter_map sent (Reaches.elements frame.reaches) in
    let around = List.map (fun (_, slot) -> slot.ty) key.code.around in
    let reached = sites c ((gives :: reasons) @ sent @ around @ key.takes) in
    let stays = function
      | Known { on = Some site; _ } -> Sites.mem site reached || Hashtbl.mem c.loose site
      | _ -> true
    in
    Reaches.filter stays frame.reaches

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
      | Built_in (f, whole) ->
          let sent = (frame c).sent in
          let found =
            match (f, args) with
            | Put, [ one ] -> (
                match parts_sent c [ "key"; "value" ] one with
                | Some parts ->
                    (frame c).sent <- at :: List.map fst parts;
                    for_type c f whole (List.map snd parts)
                | None -> { not_yet with gives = whole })
            | _ ->
                (frame c).sent <- at :: sent;
                for_type c f whole args
          in
          (frame c).sent <- sent;
          found
      | Written f -> on_total c f (call_written c f args)
      | Outside place -> call_effect c (Must.find c.effects place ~why:"every effect is kept") args
      | Signature (place, inputs) ->
          let signature = signature_of c place in
          if not (right_count c (List.length signature.takes) (List.length args)) then broken
          else (
            List.iter2
              (fun t wanted -> must c at t (written c ~inputs wanted) "what this function takes")
              args signature.takes;
            { (promised c ~inputs signature) with reaches = effects_of c signature })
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
  | t when is_asked c t && List.length args = 1 ->
      let gives, fails = asked c at f (sent_as c 0) (Must.first args ~why:"there is one value") in
      { not_yet with gives; fails }
  | t ->
      (match at.it with
      | Call { f = { it = Access (_, name); _ }; args = [ { it = Record []; _ } ]; _ } ->
          fault_ c at.place "`%s` takes no input, so it is asked without `()`" name.name
      | _ -> fault c at.place (fun show -> "only a function can be called, and this is " ^ show (Is t)));
      broken

(** Whether it gives something for a key, as a map does. *)
and is_asked c t = Cover.map_of c t <> None || match base c t with Bytes -> true | _ -> false

(** What is built in works on the map of a [Shelf], and [put] gives a [Shelf] again. *)
and for_type c (f : Program.built_in) whole args =
  let first = base c whole in
  match (whole, f) with
  | Named _, Put -> put_in c whole first args
  | Named _, Remove -> remove_in c whole first args
  | _ -> built_in c f (first :: args)

(** [change] gives a new value for every key, so a map with all of them still has them. *)
and on_total c (f : callee) found =
  let is_change () =
    Hashtbl.mem c.owners (code c f.id).home && (code c f.id).title = "`Map.change`"
    && c.program.files.(file_of c f.id).is_library
  in
  match (List.assoc_opt "this" f.around, found.gives) with
  | Some { ty; _ }, Map (_, item) when is_change () -> (
      match base c ty with Total (key, _) -> { found with gives = Total (key, item) } | _ -> found)
  | _ -> found

(** Asks a map for a key. *)
and asked c (map : expr) t (key : expr) key_type =
  let wanted = join_general c [ key_type ] in
  let one part =
    match (part, Cover.map_of c part) with
    | _, None when base c part = Bytes ->
        must c key wanted Int "the place of a byte";
        Int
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
            ~help:"give the map a type that says that asking may fail, as in `Prices: String -> Int ?`";
          item_of all
      | values -> (
          let values = List.filter_map (function Literal one -> Some one | _ -> None) values in
          match List.find_opt (fun one -> not (List.mem one all)) values with
          | Some missing ->
              fault_ c key.place "%s has no `%s`" called (Show.literal c missing) ~help:("it has " ^ listed);
              Never
          | None -> item_of values))

and call_effect c (effect_ : Program.effect_ Program.named) args =
  let { inputs; signature } : Program.effect_ = effect_.is in
  let takes = signature.takes in
  let reaches = Reaches.singleton (known_effect c effect_) in
  if not (right_count c (List.length takes) (List.length args)) then { broken with reaches }
  else
    match (Program.memory_effect c.program effect_, args) with
    | Some New, [ start ] ->
        let e = sent_as c 0 in
        is_data c e start;
        let site = ((frame c).at.id, join_general c [ start ]) in
        never_ends c site;
        { not_yet with gives = Place (Kept_at site); reaches = Reaches.singleton (known_effect c effect_ ~on:site) }
    | Some Load, [ place ] ->
        let held, reaches = held_in c effect_ (sent_as c 0) place in
        { not_yet with gives = settled c held; reaches }
    | Some Save, [ sent ] when parts_sent c [ "place"; "value" ] sent = None -> { broken with reaches }
    | Some Save, [ sent ] ->
        let at at =
          Must.at (Option.value (parts_sent c [ "place"; "value" ] sent) ~default:[]) at ~why:"both are there"
        in
        let e, place = at 0 in
        let held, reaches = held_in c effect_ e place in
        let e, t = at 1 in
        is_data c e t;
        write_to c held t;
        List.iter (never_ends c) (List.filter_map (function Kept_at site -> Some site | _ -> None) (inside_of c held));
        if not (is_open (settled c held)) then must c e t (settled c held) "what is written to this place";
        { not_yet with gives = nothing; reaches }
    | _ ->
        (* Whoever answers can keep these places. *)
        Sites.iter (loosen c) (sites c args);
        let inputs = infer c (List.length inputs) (List.combine takes args) in
        let one at t =
          let e = sent_as c at in
          if is_print c effect_ then printed c e t
          else must c e t (written c ~inputs (Must.at takes at ~why:"the count is right")) "what this takes"
        in
        List.iteri one args;
        let promised = promised c ~inputs signature in
        { promised with gives = (match promised.gives with Kept_at _ as t -> settled c t | t -> t); reaches }

and inside_of c t = match exact c t with Joined all -> all | t -> [ t ]

(** What a place holds, and the effect on it. That is about where the place was made, if that is known. *)
and held_in c effect_ (e : expr) t =
  let one part =
    match part with
    | Place held -> Some held
    | Unknown u ->
        let held = step_from (Item u) in
        settle c u (Place held);
        Some held
    | Any -> Some Any
    | Never -> None
    | _ ->
        fault c e.place ~about:(e, part)
          (fun show -> "a place is needed here, but this is " ^ show (Is part))
          ~help:"`New!(1)` makes one";
        None
  in
  let held = join_input c (List.filter_map one (parts c t)) in
  let sites = List.filter_map (function Kept_at site -> Some site | _ -> None) (inside_of c held) in
  let known = List.map (fun site -> known_effect c effect_ ~on:site) sites in
  let others = List.exists (function Kept_at _ -> false | _ -> true) (inside_of c held) in
  (held, Reaches.of_list (if others then known_effect c effect_ :: known else known))

(** A place that keeps what was in it before, inside something new, has no type. *)
and never_ends c site =
  let is_deep t = depth t > deepest_result in
  let is_inside_itself = Sites.mem site (sites c [ State.content c site ]) in
  if is_inside_itself || is_deep (State.content c site) || is_deep (snd site) then (
    fault_ c (frame c).at.place "the type of what this place holds never ends";
    Hashtbl.replace c.contents site Any)

(** What stands for the inputs of a type or an effect, from what is given where they are written. *)
and infer c count (given : (Syntax.ty * Types.t) list) =
  let found = Array.make count [] in
  let is_kept = function Kept_at _ -> true | _ -> false in
  let rec go (declared : Syntax.ty) t =
    match declared.is with
    | Input at -> if at < count then found.(at) <- t :: found.(at)
    | Numbered (id, all) -> of_named id all t
    | Named (path, all) -> (
        match (Program.find c.program path, all) with
        | Some (Type found), [ one ] when Program.is_place c.program found ->
            List.iter
              (function Place held -> go one held | Unknown u -> go one (step_from (Item u)) | _ -> ())
              (parts c t)
        | Some (Type found), _ -> of_named found.is.id all t
        | _ -> ())
    | Product labels -> List.iter (label t) labels
    | Rows { labels; written; open_ } -> (
        List.iter (label t) labels;
        match rows_of c t with
        | Some rows ->
            let own (key, t) = Option.iter (go t) (List.assoc_opt (written_key key) rows.keys) in
            List.iter own written;
            let names = List.map (fun (key, _) -> written_key key) written in
            let keys = List.filter (fun (key, _) -> not (List.mem key names)) rows.keys in
            Option.iter (fun map -> go map (of_rows { labels = []; keys; others = rows.others })) open_
        | None -> ())
    | Either all ->
        let has_input (t : ty) =
          let found = ref false in
          let look (t : ty) =
            (match t.is with Input _ -> found := true | _ -> ());
            None
          in
          let (_ : ty) = replace look t in
          !found
        in
        let open_, known = List.partition has_input all in
        let is_left part = not (List.exists (fun t -> fits c part (written c t)) known) in
        let left = joined (List.filter is_left (parts c t)) in
        List.iter (fun t -> go t left) open_
    | Function { takes = [ key ]; gives; _ } -> (
        match (t, Cover.map_of c t) with
        | Unknown u, _ ->
            go key (step_from (Key u));
            go gives (step_from (Item u))
        | _, Some (own, item) ->
            go key own;
            go gives item
        | _ -> ())
    | _ -> ()
  and label t ({ name; ty; _ } : label) =
    let one part = Option.bind (Cover.record_of c part) (List.assoc_opt name.name) in
    List.iter (go ty) (List.filter_map one (parts c t))
  and of_named id all t =
    let one part =
      match base c part with
      | Named (other, own) when other = id -> List.iter2 go all own
      | _ -> (
          match part with
          | Named (other, own) when other = id -> List.iter2 go all own
          | Unknown u -> List.iteri (fun at t -> go t (step_from (Input (u, at)))) all
          | _ -> ())
    in
    List.iter one (parts c t)
  in
  List.iter (fun (declared, t) -> go declared t) given;
  let one all =
    let all = List.map (exact c) all in
    if List.exists (fun t -> List.exists is_kept (inside_of c t)) all then join_input c all else join_general c all
  in
  Array.to_list (Array.map one found)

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
  | Some _ -> work_out c f args

(* --- expressions: the type, and the failures that nothing in them has taken care of *)

(** What is printed can be any number or text, and the message says how to write other data. *)
and is_print c (effect_ : Program.effect_ Program.named) =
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
        | Hole { value; as_data = true } -> is_seen c value (data c env value) ~what:"shown"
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
          let whole = sure c env value in
          let t, fails = label c e value whole name in
          let t = refined env e t in
          if has_function c t && stored c whole name.name = None then
            fault_ c name.at "`%s` is a function, so it can't stand alone" name.name ~help:(handed_on c value name t);
          hint c e.place t ~fails;
          (t, fails))
  | Call { f; reaches; args } -> call c env e f reaches args
  | Negate value ->
      let t, fails = operand c env value in
      must c value t Number "what stands after `-`";
      (number_of c [ t ], fails)
  | Calculate (operator, left, right) ->
      let a, fails = operand c env left in
      let b, more = operand c env right in
      let what = Printf.sprintf "each side of `%s`" (Program.sign operator) in
      must c left a Number what;
      must c right b Number what;
      let is_written = match right.it with Number _ | Negate { it = Number _; _ } -> true | _ -> false in
      let own =
        match operator with
        | (Divide | Whole | Remainder) when not is_written -> Reasons.singleton Plain
        | _ -> Reasons.empty
      in
      let gives = match operator with Divide -> Number | Whole -> Int | _ -> number_of c [ a; b ] in
      (gives, Reasons.union own (Reasons.union fails more))
  | Compare (how, left, right) ->
      (* Its own failure and that of a division in it are the same. *)
      let a, _ = operand c env left in
      let b, _ = operand c env right in
      is_seen c left a ~what:"compared";
      is_seen c right b ~what:"compared";
      if any_type c a = None && any_type c b = None && not (has_place c a || has_place c b) then
        compared c e how (left, a) (right, b);
      plain a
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
      (match value.it with
      | Access (_, name) when Program.meaning c.program value = None ->
          needless c value.place (Reasons.is_empty fails)
            (Printf.sprintf "`%s` is a label that can't fail, so there is nothing to pass on" name.name)
            ~help:
              (Printf.sprintf "name it first: `why = %s.%s`, then `why?`"
                 (match value.it with Access ({ it = Name name; _ }, _) -> name | _ -> "value")
                 name.name)
      | Calculate _ | Negate _ ->
          needless c value.place (Reasons.is_empty fails) "this can't fail, so there is nothing to pass on"
            ~help:"to fail with this number, name it first"
      | _ -> needless c value.place (Reasons.is_empty fails) "this never fails, so it needs no `?`");
      caught c fails;
      let (_ : Types.t * Reasons.t) = fail c (Reasons.elements fails) in
      good t
  | If { test = question; then_; else_ } -> if_ c env question then_ else_
  | Match { ask; answers; failures; effects } -> match_ c env ask answers failures effects
  | Function _ ->
      let own = code c (frame c).key.code.id in
      let is_whole = match own.value.it with Function { body; _ } -> body.id = e.id | _ -> false in
      let title = if is_whole && Hashtbl.mem c.owners own.value.id then own.title else "this function" in
      Hashtbl.replace c.codes e.id { value = e; title; home = own.home };
      let used = Must.find c.program.used e.id ~why:"every function has its names" in
      let around = Names.filter (fun name _ -> Program.Name_set.mem (root_name name) used) env in
      let around = List.map (fun (name, slot) -> (name, { slot with ty = keep c slot.ty })) (Names.bindings around) in
      let f = { id = e.id; around } in
      (frame c).work.made <- f :: (frame c).work.made;
      good (Function [ Written f ])
  | Block all -> steps c env all

(** A calculation fails as a whole, so what a division in it can't do is passed on. *)
and operand c env (e : expr) = match e.it with Calculate _ | Negate _ -> expr c env e | _ -> good (data c env e)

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

(** What a value has under a label: what is kept there, or what the type fills in. That is worked out each time. *)
and label c (e : expr) (value : expr) t (name : name) =
  let has_it = function
    | Named _ as t ->
        Option.fold (Cover.record_of c t) ~none:false ~some:(List.mem_assoc name.name) || fill_of c t name.name <> None
    | _ -> false
  in
  let whole = settled c t in
  let kept t = { not_yet with gives = t } in
  let field u =
    ask c u (Has name.name);
    let u = Field (u, name.name) in
    match step_from u with
    | Unknown _ as gives -> { not_yet with gives; fails = Reasons.singleton (Open (Some u)) }
    | gives -> { not_yet with gives; fails = Reasons.singleton (Open None) }
  in
  let tell_private part =
    if is_private c part name.name then
      fault c name.at (fun show -> Printf.sprintf "`%s` is private in %s" name.name (show (Is part)))
  in
  let one part =
    (frame c).at <- e;
    (frame c).sent <- [ value ];
    match part with
    | Never -> not_yet
    | Any -> { broken with gives = Any }
    | Unknown u -> (
        match known_by_labels c u name.name with
        | Some first -> (
            match fill_of c first name.name with
            (* What is made from a map works the same way, so it stays unknown which of them this is. *)
            | Some (fill, _) -> filled c fill (match first with Map _ -> part | _ -> first)
            | None -> field u)
        | None when has_label c name.name -> field u
        | None ->
            fault_ c name.at "nothing in the program has a label `%s`" name.name;
            broken)
    | _ -> (
        let kept_there = Option.bind (Cover.record_of c part) (List.assoc_opt name.name) in
        match (kept_there, fill_of c part name.name, made_of_unknown c part) with
        | Some t, _, _ ->
            tell_private part;
            kept t
        | None, _, Some u when has_label c name.name && not (is_for_all c name.name) -> field u
        | None, Some (fill, first), _ ->
            tell_private part;
            let is_whole = match fill.value with Built_in _ -> true | _ -> false in
            filled c fill (if is_whole then part else first)
        | None, None, _ ->
            let help = if is_for_all c name.name then no_map c part else None in
            fault c name.at ?help ~about:(value, part) (fun show ->
                Printf.sprintf "%s has no label `%s`" (show (Is part)) name.name);
            broken)
  in
  let all = if has_it whole then [ whole ] else parts c t in
  let outcomes = List.map one all in
  let fails = union_all (List.map (fun (o : outcome) -> o.fails) outcomes) in
  let missing = function
    | No_arm missing -> fault_ c e.place "`%s` has no arm for %s" name.name missing
    | Plain | Because _ | Open _ -> ()
  in
  Reasons.iter missing fails;
  let fails = Reasons.filter (function No_arm _ -> false | _ -> true) fails in
  let gives = match outcomes with [ one ] -> one.gives | _ -> join c (List.map (fun o -> o.gives) outcomes) in
  (gives, fails)

(** How a function can go somewhere else together with the value it is about. *)
and handed_on c (value : expr) (name : name) t =
  let nothing_sent = function
    | Written f -> Option.fold (arms_of (code c f.id).value) ~none:false ~some:takes_unit
    | Built_in _ | Outside _ | Signature _ -> false
  in
  let takes_nothing = match settled c t with Function (first :: _) -> nothing_sent first | _ -> false in
  let of_ = match value.it with Name name -> name | _ -> "value" in
  Printf.sprintf
    (if takes_nothing then "to hand it on, write `() -> %s.%s()`" else "to hand it on, write `x -> %s.%s(x)`")
    of_ name.name

(** Whether something can have it. A file that is there for others doesn't know what they will send. *)
and has_label c name =
  Hashtbl.mem c.fields name
  ||
  let { items; top; _ } : Program.file = Program.main_file c.program in
  (not (Names.mem "main" top)) && List.exists (fun (item : item) -> item.exported) items

(** Whether every map, text or number has it. *)
and is_for_all c name = List.exists (fun (_, (fill : Program.fill)) -> fill.label = name) c.program.for_all

(** Why something with keys has none of what a map has. *)
and no_map c part =
  match (base c part, Cover.record_of c part) with
  | Mixed _, Some labels ->
      let named = String.concat ", " (List.map (fun (label, _) -> Printf.sprintf ".%s = %s" label label) labels) in
      Some (Printf.sprintf "it has labels too, so take the map out first, `(%s, ...rest) = ..`" named)
  | Mixed _, None -> Some "it has keys of several types, and this only works on a map with one"
  | _ -> None

(** Works out what fills in a label for a value of this type. *)
and filled c (fill : Program.fill) receiver =
  let inputs = function Named (_, inputs) -> inputs | _ -> [] in
  let rec go (fill : Program.fill) ~owner receiver =
    match fill.value with
    | Own e -> apply c (Function [ Written { id = e.id; around = [] } ]) [ receiver ]
    | Built_in f ->
        if takes_more f = 0 then built_in c f [ receiver ]
        else { not_yet with gives = Function [ Built_in (f, receiver) ] }
    | From (id, all) -> (
        let parent = Named (id, List.map (held c ~inputs:(inputs owner)) all) in
        match Program.fill c.program (A id) fill.label with
        | Some fill -> go fill ~owner:parent receiver
        | None -> broken)
  in
  let outcome : outcome = go fill ~owner:receiver receiver in
  (frame c).reaches <- Reaches.union (frame c).reaches outcome.reaches;
  outcome

(** The type of a label that is kept, for a change further in. *)
and field c (value : expr) t (name : name) =
  let one part =
    match (part, Option.bind (Cover.record_of c part) (List.assoc_opt name.name)) with
    | (Any | Never), _ -> part
    | Unknown u, _ ->
        ask c u (Has name.name);
        step_from (Field (u, name.name))
    | _, Some t ->
        if is_private c part name.name then
          fault c name.at (fun show -> Printf.sprintf "`%s` is private in %s" name.name (show (Is part)));
        t
    | _, None ->
        fault c name.at ~about:(value, part) (fun show ->
            Printf.sprintf "%s has no label `%s`" (show (Is part)) name.name);
        Never
  in
  join c (List.map one (parts c t))

(** What a map was made from with [put], if nothing is known about that. It may have labels too, which stay. *)
and made_of_unknown c t =
  match settled c t with
  | Map (key, _) -> List.find_map (function Unknown (Key u) -> Some u | _ -> None) (parts c key)
  | _ -> None

and is_private c t name =
  match t with
  | Named (id, _) ->
      let found = type_named c id in
      let is_far (place : place) = place.file <> here c in
      let is_it (label : label) = label.is_private && label.name.name = name && is_far label.name.at in
      let is_fill (fill : Program.fill) = fill.is_private && fill.label = name && is_far fill.at in
      List.exists is_it (labels_of found.is.definition) || List.exists is_fill found.is.fills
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
      | Some (Choice { is = { of_type; holds = None; number }; _ }) ->
          Some (A_choice { of_type; number; inputs = List.length (type_named c of_type).is.inputs })
      | _ -> None)
  | _ -> None

(** The order of two [...] means nothing, so they can't both have the same label or key. *)
and no_overlap c (spreads : (expr * Types.t) list) =
  let names t =
    match (settled c t, rows_of c t) with
    | (Unknown _ | Any | Never), _ -> []
    | _, None -> [ (core, "a value besides their labels") ]
    | _, Some { labels; keys; _ } ->
        let label (name, _) = (name, if name = core then "a value besides their labels" else "`." ^ name ^ "`") in
        let key (one, _) =
          let text = Show.literal c one in
          ("the key " ^ text, "the key `" ^ text ^ "`")
        in
        List.map label labels @ List.map key keys
  in
  let both (a : expr) (b : expr) =
    match (a.it, b.it) with
    | Name a, Name b -> Printf.sprintf "both `%s` and `%s`" a b
    | _ -> "two values after `...`"
  in
  let rec look before = function
    | [] -> ()
    | ((value : expr), t) :: rest ->
        let own = names t in
        let shared (other, theirs) =
          Option.map (fun (_, text) -> (other, text)) (List.find_opt (fun (name, _) -> List.mem_assoc name own) theirs)
        in
        (match List.find_map shared before with
        | Some (other, text) ->
            fault_ c value.place "%s have %s" (both other value) text
              ~help:"only one of them can have it, and what is written out wins over that one"
        | None -> ());
        look (before @ [ (value, names t) ]) rest
  in
  match spreads with [] | [ _ ] -> () | all -> look [] all

(** [( )] without a type in front. What is written out wins over what stands after [...]. *)
and record c env all =
  let fields = ref [] and rows = ref [] and deeper = ref [] and spreads = ref [] in
  let part = function
    | Field_is ([ name ], value) -> fields := (name.name, sure c env value) :: !fields
    | Field_is (path, value) -> deeper := (path, value, data c env value) :: !deeper
    | Key_is (key, value) ->
        let own = data c env key in
        rows := (key, own, data c env value) :: !rows
    | Spread value -> spreads := (value, sure c env value) :: !spreads
  in
  List.iter part all;
  no_overlap c (List.rev !spreads);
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
  | Some (Type { called; is = { id; definition; unfilled; inputs; _ }; _ }) -> (
      match (unfilled, inside) with
      | first :: _, _ ->
          fault_ c e.place "`%s` can't be made, since nothing fills in `.%s`" called first
            ~help:(Printf.sprintf "a type of your own can, `(...%s, .%s = ..)`" called first);
          Never
      | [], None -> Never
      | [], Some inside ->
          let count = List.length inputs in
          let given = only_own c id count definition (given c env inside) in
          let inputs = infer_from c count definition given in
          let whole = Named (id, inputs) in
          made_from c e called whole (made_of c id inputs) definition inside given;
          whole)
  | Some (Choice { called; is = { of_type; holds; _ }; _ }) -> (
      let count = List.length (type_named c of_type).is.inputs in
      match (inside, holds) with
      | Some inside, Some holds ->
          let given = given c env inside in
          let inputs = infer_from c count holds given in
          let held = held c ~inputs holds in
          made_from c e called held held holds inside given;
          Named (of_type, inputs)
      | _ -> Named (of_type, List.init count (fun _ -> Never)))
  | _ -> Never

(** The types of what stands in the brackets. *)
and given c env (inside : expr) =
  match inside.it with
  | Record all ->
      let part = function
        | Field_is (path, value) -> Label_given (path, value, data c env value)
        | Key_is (key, value) ->
            let own = data c env key in
            Key_given (key, own, value, data c env value)
        | Spread value -> Spread_given (value, sure c env value)
      in
      let parts = List.map part all in
      no_overlap c (List.filter_map (function Spread_given (value, t) -> Some (value, t) | _ -> None) parts);
      Parts parts
  | _ -> Whole_given (data c env inside)

(** In a row that was taken in, [this] may have more than its own type, so [Person(...this, .name = name)] drops the rest.
*)
and only_own c id count definition given =
  let one = function
    | Spread_given (({ it = Name "this"; _ } as value), t) as part -> (
        match settled c t with
        | Named (other, _) when other <> id ->
            let inputs = infer_from c count definition (Parts [ part ]) in
            if converts c t (made_of c id inputs) then Spread_given (value, Named (id, inputs)) else part
        | _ -> part)
    | part -> part
  in
  match given with Parts all -> Parts (List.map one all) | Whole_given _ -> given

(** What stands for the inputs of a type, from what a value of it is made with. *)
and infer_from c count (definition : ty) given =
  if count = 0 then []
  else
    let labels = labels_of definition in
    let label name t =
      Option.map (fun (l : label) -> (l.ty, t)) (List.find_opt (fun (l : label) -> l.name.name = name) labels)
    in
    let map_given key item =
      let map = of_rows { labels = []; keys = []; others = Some (key, item) } in
      match definition.is with
      | Rows { labels; written; open_ } ->
          [ ({ definition with is = Rows { labels = []; written = []; open_ } }, map) ]
          @ if labels = [] && written = [] then [] else []
      | _ -> [ (definition, map) ]
    in
    let replaced parts name =
      List.exists (function Label_given ([ (n : name) ], _, _) -> n.name = name | _ -> false) parts
    in
    let one parts = function
      | Label_given ([ name ], _, t) -> Option.to_list (label name.name t)
      | Label_given _ -> []
      | Key_given (key, own, _, item) -> (
          let is_written ((at : expr), _) = Some (written_key at) = literal_of c key in
          match definition.is with
          | Rows { written; _ } when List.exists is_written written ->
              List.map (fun (_, ty) -> (ty, item)) (List.filter is_written written)
          | _ -> map_given own item)
      | Spread_given (_, t) -> (
          match (rows_of c t, Cover.record_of c t) with
          | Some rows, _ when labels <> [] -> (
              let own (name, t) = if replaced parts name then None else label name t in
              List.filter_map own rows.labels
              @
              match definition.is with
              | Rows _ -> (
                  match (rows.keys, rows.others) with
                  | [], None -> []
                  | keys, others ->
                      [ ({ definition with is = without_labels definition }, of_rows { labels = []; keys; others }) ])
              | _ -> [])
          | Some _, _ -> [ (definition, t) ]
          | None, _ -> Option.to_list (label core t))
    in
    match given with
    | Whole_given t -> infer c count [ (definition, t) ]
    | Parts parts -> infer c count (List.concat_map (one parts) parts)

and without_labels (definition : ty) : ty_is =
  match definition.is with Rows { written; open_; _ } -> Rows { labels = []; written; open_ } | is -> is

(** Checks what a type or a choice holds. [whole] is the type with its name, and [made] is what it is made of. *)
and made_from c (e : expr) name whole made (definition : ty) (inside : expr) given =
  let labels = labels_of definition in
  match (made, given) with
  | Record fields, Parts all -> typed_parts c e name whole made labels fields [] None all
  | Mixed { labels = fields; keys; others }, Parts all -> typed_parts c e name whole made labels fields keys others all
  | Total (key, value), Parts all ->
      typed_parts c e name whole made [] [] [] (Some (key, value)) all;
      every_key c inside name key all
  | Map (key, value), Parts all -> typed_parts c e name whole made [] [] [] (Some (key, value)) all
  | _, Whole_given t when fits c t made && not (is_choice c made) ->
      must c inside t made (Printf.sprintf "what `%s` holds" name)
  | _, Whole_given t when converts c t made -> ()
  | _, Whole_given t when whole <> made || not (is_choice c made) ->
      must c inside t made (Printf.sprintf "what `%s` holds" name)
  | _ when whole <> made || not (is_made_by_name c e) ->
      must c inside
        (match given with Whole_given t -> t | Parts _ -> nothing)
        made (Printf.sprintf "what `%s` holds" name)
  | _ ->
      fault_ c e.place "`%s` is one of its choices, so it can't be made by its name" name
        ~help:"write the choice itself"

and is_choice c t =
  match base c t with Named (id, _) -> Program.choices_of (type_named c id).is.definition <> [] | _ -> false

and is_made_by_name c (e : expr) = match Program.meaning c.program e with Some (Type _) -> true | _ -> false

(** Whether a value with a type has all that another one is made of, so that it can lose the rest: [Person(bo)]. *)
and converts c t made =
  let has labels (name, wanted) =
    match (List.assoc_opt name labels, fill_of c t name) with
    | Some t, _ -> fits c t wanted
    | None, Some (fill, receiver) ->
        let found : outcome = filled c fill receiver in
        Reasons.is_empty found.fails && fits c found.gives wanted
    | None, None -> false
  in
  let rows_fit (given : rows) (wanted : rows) =
    (wanted.keys = [] && wanted.others = None)
    || fits c (of_rows { given with labels = [] }) (of_rows { wanted with labels = [] })
  in
  match (settled c t, rows_of c t, base c made) with
  | Named _, Some given, (Record _ | Mixed _) when given.labels <> [] ->
      let wanted = Must.some (rows_of c made) ~why:"it has rows" in
      List.for_all (has given.labels) wanted.labels && rows_fit given wanted
  | Named _, Some ({ labels = _ :: _; _ } as given), (Map _ | Total _) ->
      fits c (of_rows { given with labels = [] }) made
  | Named _, Some { labels; _ }, _ -> ( match List.assoc_opt core labels with Some t -> fits c t made | None -> false)
  | _ -> false

(** A map with a value for every choice names all of them, or takes the rest from another one. *)
and every_key c (inside : expr) name key all =
  let is_whole = function
    | Spread_given (_, t) -> ( match base c t with Total _ -> true | _ -> false)
    | Label_given _ | Key_given _ -> false
  in
  let given = function
    | Key_given (key, _, _, _) -> Option.to_list (literal_of c key)
    | Spread_given (_, t) -> ( match exact c t with Written_map rows -> List.map fst rows | _ -> [])
    | Label_given _ -> []
  in
  let wanted =
    match settled c key with
    | Named (of_type, inputs) ->
        let inputs = List.length inputs in
        List.mapi
          (fun number _ -> A_choice { of_type; number; inputs })
          (Program.choices_of (type_named c of_type).is.definition)
    | _ -> []
  in
  let given = List.concat_map given all in
  let left = List.filter (fun one -> not (List.mem one given)) wanted in
  if left <> [] && not (List.exists is_whole all) then
    let names = List.map (fun one -> "`" ^ Show.literal c one ^ "`") left in
    fault_ c inside.place "`%s` needs %s" name (String.concat " and " names) ~help:"it has a value for every key"

and typed_parts c (e : expr) name whole made labels fields sure_keys keys all =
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
  let wrong_field (field : name) =
    if fill_of c whole field.name <> None then
      fault_ c field.at "`%s` fills in `.%s` itself, so it can't be given" name field.name
    else fault_ c field.at "`%s` has no label `%s`" name field.name
  in
  let shown field = if field = core then "what stands after `...`" else Printf.sprintf "`%s`" field in
  let replaced field = List.exists (function Label_given ([ (n : name) ], _, _) -> n.name = field | _ -> false) all in
  let part = function
    | Label_given (path, value, t) -> (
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
    | Key_given (key, k, value, v) ->
        (match (literal_of c key, keys) with
        | Some one, _ -> row key value (one, v)
        | None, Some (wanted_key, wanted) ->
            must c key k wanted_key "the key";
            must c value v wanted "the value"
        | None, None -> no_key key.place "like this one");
        []
    | Spread_given (value, given) -> (
        let t = settled c given in
        let is_same = match (t, whole) with Named (a, _), Named (b, _) -> a = b | _ -> false in
        let same = t = whole || is_same || t = made || t = Any || t = Never in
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
              | None when field = core -> fault_ c value.place "`%s` is nothing else than its labels" name
              | None -> fault_ c value.place "`%s` has no label `%s`" name field
              | Some wanted -> if not (replaced field) then must c value t wanted (shown field)
            in
            List.iter one more;
            List.map fst more
        | _, None, _ when (fields <> [] || sure_keys <> []) && Cover.map_of c t <> None ->
            let rows = Must.some (rows_of c given) ~why:"it is a map" in
            spread_rows c value rows row keys;
            []
        | _ when Cover.map_of c t = None && List.mem_assoc core fields ->
            must c value given (Option.value (List.assoc_opt core fields) ~default:Any) (shown core);
            [ core ]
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
      List.map (fun (field, _) -> if field = core then "`...` with what it is" else shown field) missing
      @ List.map (fun (key, _) -> "`" ^ Show.literal c key ^ "`") missing_keys
    in
    fault_ c e.place "`%s` needs %s" name (String.concat " and " names)

(* --- calls of functions *)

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
  | meaning, _ -> (
      let sent =
        match (meaning, f.it) with
        | Some (Local _), Name name -> (
            match Names.find_opt name env with Some (slot : slot) -> slot.sent | None -> false)
        | _ -> false
      in
      let t =
        match (meaning, f.it) with
        | None, Access (value, name) ->
            let t, fails = label c f value (sure c env value) name in
            let t = refined env f t in
            answered c f.place fails;
            Hashtbl.replace (frame c).work.seen f.id t;
            t
        | _ -> sure c env f
      in
      match args with
      | [ key ] when is_asked c t ->
          let t, fails = asked c f t key (data c env key) in
          if marked then needless c e.place true "a map does nothing outside the program, so it needs no `!`";
          hint c e.place t ~fails;
          (t, fails)
      | _ ->
          let types = List.map (sure c env) args in
          called c e marked ~sent args (fun () -> apply c t types))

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
              (match whole with Named (id, _) -> (type_named c id).called | _ -> "this");
            (Any, Any)
        | _ -> Patterns.items c ~wrong:ignore first
      in
      let shown = match whole with Named (id, _) -> (type_named c id).called | _ -> "this map" in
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

(** What an unknown type is, if nothing else has all the labels that it is asked for. *)
and known_by_labels c u name =
  let uses =
    match Hashtbl.find_opt c.uses u with
    | Some uses -> uses
    | None ->
        let uses = { labels = []; items = false } in
        Hashtbl.replace c.uses u uses;
        uses
  in
  if not (List.mem name uses.labels) then (
    uses.labels <- name :: uses.labels;
    if List.length uses.labels > 1 || uses.items then c.changed <- true);
  let whole (owner : Program.owner) =
    List.for_all (fun name -> Program.fill c.program owner name <> None) uses.labels
    && ((not uses.items) || owner = Program.Maps)
  in
  let own (t : Program.type_ Program.named) =
    let whole = type_of_owner c 0 (A t.is.id) in
    let labels = Option.value (Cover.record_of c whole) ~default:[] in
    let is_its name =
      List.mem_assoc name labels || List.exists (fun (fill : Program.fill) -> fill.label = name) t.is.fills
    in
    (* Without a label of its own, it counts as what it is made from. *)
    List.exists is_its uses.labels && List.for_all (fun name -> is_its name || fill_of c whole name <> None) uses.labels
  in
  let all : Program.owner list = [ Maps; Texts; Numbers; All_bytes ] in
  let is_loose = List.for_all (Hashtbl.mem c.loose_fields) uses.labels in
  let owners : Program.owner list = List.filter whole all in
  match owners with
  | [ only ] when not (is_loose || Seq.exists own (Dynarray.to_seq c.program.types)) -> (
      match only with
      | Maps ->
          ask c u Has_items;
          Some (Map (step_from (Key u), step_from (Item u)))
      | only ->
          let t = type_of_owner c 0 only in
          settle c u t;
          Some t)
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
        (* Missing cases on a parameter restrict the calls the function accepts. *)
        let subject, is_input =
          match subject c env ask with
          | Some (name, slot) ->
              (Some name, slot.sent && not (List.mem_assoc name (frame c).key.code.around || name = "this"))
          | None -> (None, false)
        in
        arms c ask.place answers env [ t ] ?subject ~is_input
  in
  if failures <> [] then Hashtbl.replace (frame c).work.reasons ask.id (reason_type c fails);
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
    let is_first at ((e : Program.effect_ Program.named), _) =
      Option.equal Int.equal (List.find_index (fun (other, _) -> Program.same_effect e other) known) (Some at)
    in
    let answer_all ((e : Program.effect_ Program.named), (first : effect_arm)) =
      let own =
        List.filter_map
          (fun (other, (a : effect_arm)) -> if Program.same_effect e other then Some a.arm else None)
          known
      in
      answer c env used e first.effect_.name.at own
    in
    List.iter answer_all (List.filteri is_first known);
    let is_answered = function
      | Known { at; _ } -> List.exists (fun ((e : Program.effect_ Program.named), _) -> e.at = at) known
      | Passed _ -> false
    in
    (* What the arms do themselves is there already. *)
    frame.reaches <- Reaches.union frame.reaches (Reaches.filter (fun e -> not (is_answered e)) used);
    result

(** The arms for one effect. A [?] in them fails the call that they answer. *)
and answer c env used (effect_ : Program.effect_ Program.named) place arms_ =
  let name = Program.effect_name c.program effect_ in
  let is_used = Reaches.exists (function Known { at; _ } -> at = effect_.at | Passed _ -> true) used in
  needless c place (not is_used) (Printf.sprintf "nothing here has `! %s`, so this arm is never used" name);
  let signature = effect_.is.signature in
  let inputs = List.map (fun name -> Rigid (name, effect_.at)) effect_.is.inputs in
  let takes = List.map (written c ~inputs) signature.takes in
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
      must c e gives (held c ~inputs signature.gives) (Printf.sprintf "the answer to `%s`" name);
      let allowed = Option.map (written c ~inputs) signature.fails in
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
and arms c place all ?subject ?(is_failure = false) ?(whole = false) ?(is_input = whole) env types =
  let lines_of (arm : arm) : Cover.line list =
    if arm.choices = [] then [ List.map (fun _ -> None) types ] else List.map (List.map Option.some) arm.choices
  in
  let with_lines = List.map (fun arm -> (arm, lines_of arm)) all in
  let lines = List.concat_map snd with_lines in
  let ordinary = lazy (List.concat_map (fun (arm, lines) -> if arm.is_rest then [] else lines) with_lines) in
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
  let look =
    if is_failure then `Failures else if List.exists (fun arm -> arm.is_rest) all then `All_but_rest else `All
  in
  let learn at t =
    let column = List.filter_map (fun line -> Must.at line at ~why:"every line takes as many") lines in
    let others = Patterns.look_at c column t look in
    if others = [] then t else joined (List.filter (fun part -> not (List.mem part others)) (parts c t))
  in
  covered c place ~is_failure ~is_input with_lines ordinary (List.mapi learn types);
  let one (arm : arm) =
    let refine env types patterns =
      match (subject, types) with
      | Some name, [ t ] -> (
          match patterns with
          | [ p ] -> refine_pattern c env name t p
          | _ ->
              let sent = match Names.find_opt name env with Some (slot : slot) -> slot.sent | None -> false in
              Names.add name { ty = t; sent } env)
      | _ -> env
    in
    let bind_all types patterns =
      let env = refine env types patterns in
      let one (env, fits) (pattern, t) =
        let env, fits' = Patterns.bind c env pattern t ~sent:whole in
        (env, fits && fits')
      in
      let env, fits = List.fold_left one (env, true) (List.combine patterns types) in
      if fits then Some env else None
    in
    let together (a : Patterns.env) b =
      (* A fact must hold on every path to a shared body. *)
      Names.merge
        (fun _ left right ->
          match (left, right) with
          | Some (a : slot), Some (b : slot) ->
              Some { a with ty = (if a.ty = b.ty then a.ty else join c [ a.ty; b.ty ]) }
          | _ -> None)
        a b
    in
    let bound =
      match (arm.choices, types) with
      | choices, [ t ] when arm.is_rest && (choices <> [] || subject <> None) -> (
          match Cover.left c (Lazy.force ordinary) t with
          | left when choices = [] -> [ refine env [ left ] [] ]
          | Never -> []
          | left -> List.filter_map (bind_all [ left ]) choices)
      | [], _ -> [ env ]
      | choices, _ -> List.filter_map (bind_all types) choices
    in
    (* For failures and remainders, {!covered} knows which choices are left. *)
    if (not is_failure) && not arm.is_rest then needless c arm.at (bound = []) "nothing that comes here fits this arm";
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

and covered c place ~is_failure ~is_input all ordinary types =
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
    let one before ((arm : arm), own) =
      let rec overlap seen = function
        | [] -> false
        | line :: rest ->
            List.exists (fun other -> Cover.both_take c other line types) seen || overlap (line :: seen) rest
      in
      let takes_some line = Cover.both_take c line line types in
      if is_failure then
        needless c arm.at (own <> [] && not (List.exists takes_some own)) "nothing that comes here fits this arm";
      if not arm.is_rest then (
        if overlap [] own then fault_ c arm.at "two alternatives in this arm take the same value"
        else if overlap before own then fault_ c arm.at "this arm takes a value that another arm takes too";
        before @ own)
      else
        let others = Lazy.force ordinary in
        let is_second = List.exists (fun ((other : arm), _) -> other.is_rest && other.at.start < arm.at.start) all in
        if is_second then fault_ c arm.at "this arm takes a value that another arm takes too";
        needless c arm.at
          (others <> [] && Cover.missing c others types = None)
          (if not is_failure then "the other arms leave nothing for `...`" else "the other arms leave nothing for `?`");
        before
    in
    let (_ : Cover.line list) = List.fold_left one [] all in
    ()

(* --- all of the work *)

(** Whether what a type fills in is what a type that it takes in says. *)
let keeps c (t : Program.type_ Program.named) (promise : Program.promise) =
  let is_it (fill : Program.fill) = fill.label = promise.label in
  match List.find_opt is_it t.is.fills with
  | Some ({ value = Own e; _ } as fill) ->
      let inputs = List.map (fun name -> Rigid (name, t.at)) t.is.inputs in
      let place = fill.at in
      (frame c).at <- e;
      (frame c).sent <- [];
      let fits_in what gives (wanted : ty) =
        let wanted = held c ~inputs wanted in
        if not (fits c gives wanted) then
          fault c place (fun show ->
              Printf.sprintf "%s has to be %s, but this is %s" what (show (Is wanted)) (show (Is gives)))
      in
      let says_all what ({ fails; reaches; _ } : outcome) (says : Syntax.signature option) =
        let says_no piece =
          fault c place (fun show ->
              Printf.sprintf "%s can have %s, and what `%s` takes in doesn't say so" what (show piece) t.called)
        in
        let gap = function
          | No_arm missing -> fault_ c place "%s has no arm for %s" what missing
          | Plain | Because _ | Open _ -> ()
        in
        Reasons.iter gap fails;
        let fails = Reasons.filter (function No_arm _ -> false | _ -> true) fails in
        let allowed = Option.bind says (fun (s : Syntax.signature) -> Option.map (written c ~inputs) s.fails) in
        let more = Reasons.filter (fun reason -> not (may_fail c allowed reason)) fails in
        if not (Reasons.is_empty more) then
          if says = None then fault_ c place "%s can fail, and what `%s` takes in doesn't say so" what t.called
          else says_no (Fails more);
        let is_allowed reach = Option.fold says ~none:false ~some:(fun s -> may_reach c s reach) in
        let more = Reaches.filter (fun reach -> not (is_allowed reach)) reaches in
        if not (Reaches.is_empty more) then says_no (Reaches more)
      in
      let what = Printf.sprintf "`.%s`" promise.label in
      let found = filled c fill (Named (t.is.id, inputs)) in
      says_all what { found with reaches = Reaches.empty } None;
      let rec go (gives : Types.t) (says : ty) =
        match (says.is, settled c gives) with
        | Function s, (Function _ as f) ->
            let found = apply c f (List.map (written c ~inputs) s.takes) in
            says_all what found (Some s);
            go found.gives s.gives
        | _ -> fits_in what gives says
      in
      go found.gives promise.says
  | _ -> ()

(** A row that was taken in works with the rows of this type, which can be others than where it was written. *)
let taken_in c (t : Program.type_ Program.named) =
  let whole = Named (t.is.id, List.map (fun name -> Rigid (name, t.at)) t.is.inputs) in
  let one (fill : Program.fill) =
    match fill.value with
    | From _ -> (
        (frame c).at <- { (frame c).at with place = t.at };
        (frame c).sent <- [];
        match (filled c fill whole).gives with
        | Function [ Written f ] ->
            let (_ : outcome) = work_out c f (own_arguments c f.id) in
            ()
        | _ -> ())
    | Own _ | Built_in _ -> ()
  in
  if t.is.unfilled = [] then List.iter one t.is.fills

(** Default values have to fit their labels, what a value holds has to be data, and what is filled in has to be what
    a type that was taken in says. *)
let promises c file =
  let here (place : Source.place) = place.file = file in
  let of_type (t : Program.type_ Program.named) =
    let inputs = List.map (fun name -> Rigid (name, t.at)) t.is.inputs in
    let held = held c ~inputs in
    (* A function can't be stored, so a type with an arrow is that of a map. *)
    let rec is_held (t : ty) =
      match (t.is, held t) with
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
    and rows_held (t : ty) written open_ =
      List.iter (fun (_, t) -> is_held t) written;
      Option.iter is_held open_;
      (match held t with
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
        if here name.at && (name.name = "put" || name.name = "remove") then
          fault_ c name.at "`%s` changes a key here, so it can't be a label too" name.name
      in
      List.iter is_taken (labels_of t)
    and label ({ name; ty; default; _ } : label) =
      if here name.at then (
        let start (e : expr) =
          (frame c).reaches <- Reaches.empty;
          must c e (sure c Names.empty e) (held ty) (Printf.sprintf "`%s`" name.name);
          if not (Reaches.is_empty (frame c).reaches) then
            fault_ c e.place "what a label has from the start can't have an effect"
              ~help:"write `.name = ..` for something that is worked out each time"
        in
        Option.iter start default;
        is_held ty)
    in
    let is_filled_later (l : label) = List.mem l.name.name t.is.unfilled in
    (match Program.choices_of t.is.definition with
    | [] ->
        let without (all : label list) = List.filter (fun l -> not (is_filled_later l)) all in
        let definition = t.is.definition in
        let is =
          match definition.is with
          | Product all -> Product (without all)
          | Rows rows -> Rows { rows with labels = without rows.labels }
          | is -> is
        in
        is_held { definition with is }
    | all -> List.iter (fun (choice : choice) -> if here choice.name.at then Option.iter is_held choice.holds) all);
    List.iter (keeps c t) t.is.promises;
    taken_in c t
  in
  Dynarray.iter (fun (t : Program.type_ Program.named) -> if here t.at then of_type t) c.program.types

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

(** Goes through all expressions, to know the names of all labels. *)
let collect c =
  let program = c.program in
  let field name = Hashtbl.replace c.fields name () in
  (* What [take] gives. *)
  List.iter field [ "key"; "rest"; "value" ];
  (* Maps, texts and [Bytes] all have it. *)
  field "len";
  let loose name =
    field name;
    Hashtbl.replace c.loose_fields name ()
  in
  (* [is_top] are the labels of a type with a name. *)
  let rec ty ~is_top (t : ty) =
    let part = ty ~is_top:false in
    let all =
      List.iter (fun (l : label) ->
          (if is_top then field else loose) l.name.name;
          part l.ty)
    in
    let written = List.iter (fun (_, t) -> part t) in
    match t.is with
    | Product labels -> all labels
    | Rows { labels; written = keys; open_ } | Product_with { labels; written = keys; open_; _ } ->
        all labels;
        written keys;
        Option.iter part open_
    | Choices choices | Choices_with { own = choices; _ } ->
        List.iter (fun (choice : choice) -> Option.iter part choice.holds) choices
    | Either all | Named (_, all) | Numbered (_, all) -> List.iter part all
    | Function s -> signature s
    | Int | Number | String | Bytes | Input _ -> ()
  and signature (s : Syntax.signature) = List.iter (ty ~is_top:false) (s.takes @ (s.gives :: Option.to_list s.fails)) in
  let of_types = Hashtbl.create 16 in
  let expr =
    Syntax.iter (fun e ->
        match e.it with
        | Make (_, Some inside) -> Hashtbl.replace of_types inside.id ()
        | Record all ->
            let add = if Hashtbl.mem of_types e.id then field else loose in
            List.iter (function Field_is ([ name ], _) -> add name.name | _ -> ()) all
        | _ -> ())
  in
  let define (name : name) title (value : expr) =
    Hashtbl.replace c.codes value.id { value; title = "`" ^ title ^ "`"; home = value.id };
    Hashtbl.replace c.names value.id name.at;
    expr value
  in
  let item (item : item) =
    match item.item with
    | Type { name; holds; fills; _ } ->
        ty ~is_top:true holds;
        let one ({ name = label; value; _ } : Syntax.fill) =
          field label.name;
          define label (name.name ^ "." ^ label.name) value
        in
        List.iter one fills
    | Effect { name; signature = s; _ } -> (
        signature s;
        match Names.find_opt name.name (Program.file program name.at).top with
        | Some (Effect e) -> Hashtbl.replace c.effects e.at e
        | _ -> ())
    | Value (name, value) -> define name name.name value
    | Import _ | Import_from _ -> ()
  in
  List.iter (fun file -> List.iter item program.files.(file).items) program.order;
  let own owner (fill : Program.fill) =
    match fill.value with Own e -> Hashtbl.replace c.owners e.id owner | Built_in _ | From _ -> ()
  in
  List.iter (fun (owner, fill) -> own owner fill) program.for_all;
  Dynarray.iter (fun (t : Program.type_ Program.named) -> List.iter (own (Program.A t.is.id)) t.is.fills) program.types

(** The function that a type fills in for a label, as [drink -> ..] in [.sell = drink -> ..]. *)
let inner_function c key =
  match Hashtbl.find_opt c.table key with
  | Some { gives = Function [ Written f ]; _ }
    when Hashtbl.mem c.owners key.code.id && (code c f.id).title = (code c key.code.id).title ->
      Some (settled_key c { code = f; takes = own_arguments c f.id })
  | _ -> None

(** Everything at the top of a file, with the item that it is in. A label comes before the function that it gives. *)
let own_keys c file =
  let key (value : expr) = settled_key c { code = { id = value.id; around = [] }; takes = own_arguments c value.id } in
  let fill item ({ value; _ } : Syntax.fill) =
    let own = key value in
    (own, item) :: List.map (fun inner -> (inner, item)) (Option.to_list (inner_function c own))
  in
  let keys (item : item) =
    match item.item with
    | Value (_, value) -> [ (key value, item) ]
    | Type { fills; _ } -> List.concat_map (fill item) fills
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
    loose_fields = Hashtbl.create 64;
    owners = Hashtbl.create 64;
    table = Hashtbl.create 256;
    bound = Hashtbl.create 64;
    endless = Hashtbl.create 4;
    uses = Hashtbl.create 64;
    contents = Hashtbl.create 16;
    loose = Hashtbl.create 16;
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

let everything ?(only_main = false) (program : Program.t) =
  let c = new_checker program in
  collect c;
  let files = List.filter (fun file -> not program.files.(file).is_library) program.order in
  let keys = List.concat_map (own_keys c) files in
  let is_start (_, (item : item)) = match item.item with Value (name, _) -> Program.is_start name.name | _ -> false in
  let last, first = List.partition is_start keys in
  let first = if only_main then [] else List.map fst first and last = List.map fst last in
  let rec go round =
    c.changed <- false;
    Hashtbl.reset c.finished;
    Hashtbl.reset c.asks;
    Hashtbl.reset c.can_fail;
    Hashtbl.reset c.reaches_out;
    let work =
      List.iter (fun key ->
          let (_ : outcome) = work_out c key.code key.takes in
          let inner key =
            let (_ : outcome) = work_out c key.code key.takes in
            ()
          in
          Option.iter inner (inner_function c key))
    in
    work first;
    if not only_main then List.iter (work_out_promises c) files;
    work last;
    if not only_main then unused_functions c;
    if c.changed && round < rounds then go (round + 1)
  in
  go 1;
  (* What the rest of the program needs isn't known then. *)
  if only_main then Hashtbl.iter (fun _ (work : work) -> work.notes <- []) c.finished;
  let with_inner key = settled_key c key :: Option.to_list (inner_function c (settled_key c key)) in
  ( c,
    List.concat_map with_inner first
    @ (if only_main then [] else List.map promises_key files)
    @ List.map (settled_key c) last )
