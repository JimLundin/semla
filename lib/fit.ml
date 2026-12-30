open Types
open State

(** How deep a type can be before the checker stops following it. *)
let deepest = 40

(** How many steps an unknown type can be away from a parameter. *)
let farthest = 6

(* --- types that are written *)

(** The number of choices of a type, if none of them holds anything. Then all its values are known. *)
let count_of_values c t =
  match t with
  | Named (id, _) -> (
      match (type_named c id).is.definition.is with
      | Choices all when List.for_all (fun (one : Syntax.choice) -> one.holds = None) all -> Some (List.length all)
      | _ -> None)
  | _ -> None

(** The choices of a type, if none of them holds anything. *)
let choices_of_type c t =
  match (t, count_of_values c t) with
  | Named (of_type, all), Some count ->
      List.init count (fun number -> A_choice { of_type; number; inputs = List.length all })
  | _ -> []

(** The key of a row such as [("tea" -> Int)]. *)
let written_key (key : Syntax.expr) =
  match key.it with
  | Number n -> A_number { text = Number.show n; is_whole = Number.is_whole n }
  | Text [ Plain text ] -> A_text text
  | _ -> A_text ""

(** The type of a function that is written here. *)
let signature_at c (place : Source.place) signature =
  let before = Option.value (Hashtbl.find_opt c.signatures place) ~default:[] in
  match List.find_index (fun other -> other = signature) before with
  | Some number -> { written = place; number }
  | None ->
      Hashtbl.replace c.signatures place (before @ [ signature ]);
      { written = place; number = List.length before }

let signature_of c { written; number } =
  Must.at (Must.find c.signatures written ~why:"every type of a function is kept") number ~why:"it was kept there"

let by_name all = List.sort (fun (a, _) (b, _) -> compare a b) all

let rec written c ?(inputs = []) (t : Syntax.ty) =
  let held = held c ~inputs in
  let label ({ name; ty; _ } : Syntax.label) = (name.name, held ty) in
  match t.is with
  | Int -> Int
  | Number -> Number
  | String -> Text
  | Bytes -> Bytes
  | Input at -> Option.value (List.nth_opt inputs at) ~default:Any
  | Numbered (id, all) -> Named (id, List.map held all)
  | Named (path, all) -> (
      match (Program.find c.program path, all) with
      | Some (Type t), [ one ] when Program.is_place c.program t -> Place (held one)
      | Some (Type t), _ -> Named (t.is.id, List.map held all)
      | _ -> Any)
  | Choices _ | Choices_with _ | Product_with _ -> Any
  | Either all -> joined (List.map (written c ~inputs) all)
  | Product [] -> nothing
  | Product labels -> Record (by_name (List.map label labels))
  | Rows { labels; written = rows; open_ } -> (
      let labels = by_name (List.map label labels) in
      let row (key, t) = (written_key key, held t) in
      let keys = List.sort (fun (a, _) (b, _) -> compare a b) (List.map row rows) in
      match Option.map held open_ with
      | Some (Map (key, value)) -> of_rows { labels; keys; others = Some (key, value) }
      | Some (Total (key, value)) ->
          let more = List.map (fun one -> (one, value)) (choices_of_type c key) in
          of_rows { labels; keys = List.sort compare (keys @ more); others = None }
      | _ -> of_rows { labels; keys; others = None })
  | Function signature -> Function [ Signature (signature_at c t.place signature, inputs) ]

and held c ?(inputs = []) (t : Syntax.ty) =
  let map key gives make =
    let key = written c ~inputs key in
    make key (held c ~inputs gives)
  in
  match t.is with
  | Function { takes = [ key ]; gives; fails = Some { is = Product []; _ }; reaches = [] } ->
      map key gives (fun key item -> Map (key, item))
  | Function { takes = [ key ]; gives; fails = None; reaches = [] }
    when count_of_values c (written c ~inputs key) <> None ->
      map key gives (fun key item -> Total (key, item))
  | _ -> written c ~inputs t

let made_of c id inputs =
  match (type_named c id).is.definition with
  | { is = Choices _; _ } -> Named (id, inputs)
  | definition -> held c ~inputs definition

let base c t =
  let rec go steps t =
    match settled c t with
    | Named (id, inputs) as t when steps > 0 -> (
        match made_of c id inputs with
        | (Map _ | Total _ | Int | Number | Text | Bytes | Record _ | Mixed _) as made -> made
        | Named (other, _) as made when other <> id -> go (steps - 1) made
        | _ -> t)
    | t -> t
  in
  go deepest t

let parts c t =
  (* [A -> A | Int] has no end. *)
  let rec go seen t =
    match settled c t with
    | Joined all -> List.concat_map (go seen) all
    | Named (id, inputs) as t when not (List.mem id seen) -> (
        match made_of c id inputs with
        | Joined all -> List.concat_map (go (id :: seen)) all
        | Named (other, _) as made when other <> id -> (
            match go (id :: seen) made with _ :: _ :: _ as several -> several | _ -> [ t ])
        | _ -> [ t ])
    | t -> [ t ]
  in
  go [] t

(** The labels and keys of a product or a map. *)
let rows_of c t =
  match exact c t with
  | Written_map keys -> Some { labels = []; keys; others = None }
  | t -> (
      match base c t with
      | Record labels -> Some { labels; keys = []; others = None }
      | Map (Never, Never) -> Some { labels = []; keys = []; others = None }
      | Map (key, value) -> Some { labels = []; keys = []; others = Some (key, value) }
      | Total (key, value) -> (
          match choices_of_type c (settled c key) with
          | [] -> Some { labels = []; keys = []; others = Some (key, value) }
          | all -> Some { labels = []; keys = List.map (fun one -> (one, value)) all; others = None })
      | Mixed rows -> Some rows
      | _ -> None)

(** The same rows, with something done to each type in them. *)
let map_rows f { labels; keys; others } =
  {
    labels = List.map (fun (name, t) -> (name, f t)) labels;
    keys = List.map (fun (key, t) -> (key, f t)) keys;
    others = Option.map (fun (key, t) -> (f key, f t)) others;
  }

(* --- types that aren't known *)

let rec exists c test t =
  let t = settled c t in
  let exists = exists c test in
  test t
  ||
  match t with
  | Map (key, value) | Total (key, value) -> exists key || exists value
  | Record labels -> List.exists (fun (_, t) -> exists t) labels
  | Mixed { labels; keys; others } ->
      List.exists (fun (_, t) -> exists t) labels
      || List.exists (fun (_, t) -> exists t) keys
      || Option.fold others ~none:false ~some:(fun (key, value) -> exists key || exists value)
  | Joined all | Named (_, all) -> List.exists exists all
  | Place t -> ( match exact c t with Kept_at _ -> false | t -> exists t)
  | Function codes ->
      let around = function Written f -> List.exists (fun (_, slot) -> exists slot.ty) f.around | _ -> false in
      List.exists around codes
  | _ -> false

let has_any c = exists c (( = ) Any)
let has_unknown c = exists c is_open
let step_from u = if distance u > farthest then Any else Unknown u

(* --- what fits where, and what several types give together *)

let rec deep c t =
  let rec go steps t =
    if steps = 0 then Any
    else
      let go = go (steps - 1) in
      match settled c t with
      | Map (key, value) -> Map (go key, go value)
      | Total (key, value) -> Total (go key, go value)
      | Record labels -> Record (List.map (fun (name, t) -> (name, go t)) labels)
      | Mixed rows -> of_rows (map_rows go rows)
      | Joined all -> join c (List.map go all)
      | Named (id, all) -> Named (id, List.map (input (steps - 1)) all)
      | Place t -> Place (input (steps - 1) t)
      | t -> t
  (* What a place holds is only known when all is done. *)
  and input steps t =
    match exact c t with
    | Kept_at _ as t -> t
    | Joined all when List.exists is_kept all -> joined (List.map (input steps) all)
    | t -> go steps t
  in
  go deepest t

and is_kept = function Kept_at _ -> true | _ -> false

and keep c t =
  match exact c t with
  | (Literal _ | Some_of _) as t -> t
  | Joined all as t when List.for_all is_literal all || List.exists is_some_of all -> t
  | Record labels -> Record (List.map (fun (name, t) -> (name, keep c t)) labels)
  | Mixed rows -> of_rows (map_rows (keep c) rows)
  | Written_map rows -> Written_map (List.map (fun (key, t) -> (key, keep c t)) rows)
  | t -> deep c t

and keep_maps c t =
  match exact c t with
  | Written_map _ as t -> keep c t
  | Record labels -> Record (List.map (fun (name, t) -> (name, keep_maps c t)) labels)
  | Mixed rows -> of_rows (map_rows (keep_maps c) rows)
  | t -> deep c t

and settle c u t =
  match deep c t with
  | Any | Unknown _ -> ()
  | t when exists c (( = ) (Unknown u)) t -> ()
  | t ->
      Hashtbl.replace c.bound u (if t = Number then Some_number else t);
      c.changed <- true

(** It was a number of any kind, but an [Int] is needed. *)
and narrow c u =
  match Hashtbl.find_opt c.bound u with
  | Some (Unknown next) -> narrow c next
  | _ ->
      Hashtbl.replace c.bound u Int;
      c.changed <- true

and fits ?(settling = false) c a b =
  c.deep <- c.deep + 1;
  let fits = c.deep > 100 || fits_here ~settling c a b in
  c.deep <- c.deep - 1;
  fits

and fits_here ~settling c given b =
  let fits = fits ~settling c in
  let both (k, v) (k', v') = fits k k' && fits v v' in
  match (settled c given, settled c b) with
  | Some_number, Int when settling ->
      (match given with Unknown u -> narrow c u | _ -> ());
      true
  | a, b when a = b -> true
  | Place a, Place b -> place_fits c ~settling a b
  | (Never | Any), _ | _, Any -> true
  | Unknown u, b ->
      if settling then settle c u b;
      settling
  | Joined all, b -> List.for_all (fun a -> fits a b) all
  | _, Unknown _ -> false
  | Int, (Number | Some_number) | Some_number, (Int | Number) | Number, Some_number -> true
  | a, Joined all -> List.exists (fun b -> fits_quietly c a b) all || (settling && List.exists (fun b -> fits a b) all)
  | Named (x, all), Named (y, wanted) when x = y -> List.for_all2 (input_fits c ~settling) all wanted
  | a, Named (y, wanted) -> (
      let from_name =
        match a with
        | Named (x, all) -> (
            match made_of c x all with
            | Named (same, _) when same = x -> false
            | (Joined _ | Named _) as made -> fits made b
            | _ -> false)
        | _ -> false
      in
      from_name || match made_of c y wanted with Joined _ as wanted -> fits a wanted | _ -> false)
  | Named (x, all), b -> (
      match made_of c x all with
      | Record _ | Function _ -> false
      (* What has labels too is no map, but it can be asked as one. *)
      | Mixed { labels = _ :: _; _ } when match b with Function _ -> false | _ -> true -> false
      | Named (same, _) when same = x -> false
      | made -> fits made b)
  | Map (k, v), Map (k', v') | Total (k, v), (Map (k', v') | Total (k', v')) -> both (k, v) (k', v')
  | Record x, Record y ->
      List.map fst x = List.map fst y && List.for_all Fun.id (List.map2 (fun (_, a) (_, b) -> fits a b) x y)
  | (Map _ | Total _ | Record _ | Mixed _), Mixed _ | Mixed _, (Map _ | Total _ | Record _) -> (
      match (rows_of c given, rows_of c b) with Some given, Some wanted -> rows_fit c fits given wanted | _ -> false)
  | ((Function _ | Map _ | Total _ | Mixed _) as f), Function wanted ->
      List.for_all (function Signature (at, inputs) -> function_fits c ~settling f at inputs | _ -> true) wanted
  | _ -> false

(** What stands for an input of a type. If that holds a place, the places can hold all that is wanted from then on. *)
and input_fits c ~settling a b =
  match (exact c a, exact c b) with
  | a, b when a = b -> true
  | (Kept_at _ as a), Joined all when List.mem a all ->
      if settling then List.iter (fun t -> if not (is_kept t) then write_to c a t) all;
      true
  | (Kept_at site as a), b when not (is_kept b) ->
      let fits = fits ~settling c a b in
      if fits && settling && not (is_open b) then (
        write_to c a b;
        loosen c site);
      fits
  | Kept_at _, _ -> false
  | Joined all, b when List.exists is_kept all -> List.for_all (fun a -> input_fits c ~settling a b) all
  | a, b -> fits ~settling c a b

(** A place can be read and written, so it has to hold just what is wanted. *)
and place_fits c ~settling a b =
  match (exact c a, exact c b) with
  | (Any | Never), _ | _, Any -> true
  | (Kept_at _ | Joined _), _ -> input_fits c ~settling a b
  | a, b -> fits ~settling c a b && fits c b a

(** Something is written to the places that are made somewhere. *)
and write_to c place t =
  match exact c place with
  | Kept_at site ->
      let before = content c site in
      let after = join_general c [ before; t ] in
      if after <> before then (
        Hashtbl.replace c.contents site after;
        c.changed <- true)
  | Joined all -> List.iter (fun one -> if is_kept one then write_to c one t) all
  | _ -> ()

(** No type shows any more who can reach these places. *)
and loosen c site =
  if not (Hashtbl.mem c.loose site) then (
    Hashtbl.replace c.loose site ();
    c.changed <- true)

(** Whether a value with some rows has all that are wanted, and no others. *)
and rows_fit c fits (given : rows) (wanted : rows) =
  let key_fits (key, item) =
    match (List.assoc_opt key wanted.keys, wanted.others) with
    | Some t, _ -> fits item t
    | None, Some (k, v) -> fits (general key) k && fits item v
    | None, None -> false
  in
  List.map fst given.labels = List.map fst wanted.labels
  && List.for_all2 (fun (_, a) (_, b) -> fits a b) given.labels wanted.labels
  && List.for_all (fun (key, _) -> List.mem_assoc key given.keys) wanted.keys
  && List.for_all key_fits given.keys
  &&
  match (given.others, wanted.others) with
  | None, _ -> true
  | Some (k, v), Some (k', v') -> fits k k' && fits v v'
  | Some (k, _), None -> settled c k = Never

and fits_quietly c a b = fits ~settling:false c a b

(** A function fits a written type if it works for what that type takes. *)
and function_fits c ~settling f at inputs =
  let signature = signature_of c at in
  let { gives; fails; reaches } = c.apply c f (List.map (written c ~inputs) signature.takes) in
  fits ~settling c gives (held c ~inputs signature.gives)
  && Reasons.for_all (may_fail c (Option.map (written c ~inputs) signature.fails)) fails
  && Reaches.for_all (may_reach c signature) reaches

and may_fail c allowed reason =
  match (reason, allowed) with
  | Open _, _ -> true
  | _, None -> false
  | (Plain | No_arm _), Some allowed -> allowed = nothing
  | Because t, Some allowed -> fits c t allowed

and may_reach c (signature : Syntax.signature) = function
  | Passed _ -> true
  | Known { at; _ } ->
      let effect_ = Must.find c.effects at ~why:"every effect is kept" in
      let is_it path =
        match Program.effect_of c.program path with Some other -> Program.same_effect other effect_ | None -> false
      in
      List.exists is_it signature.reaches

(* What is written out stays as it is, unless something else comes with it. *)
and join c types =
  match List.sort_uniq compare (List.filter (( <> ) Never) (List.map (exact c) types)) with
  | [ one ] -> one
  | Written_map first :: _ as all when List.for_all (has_keys_of first) all ->
      let item (key, _) = (key, join c (List.map (item_for key) all)) in
      Written_map (List.map item first)
  | _ :: _ as all when List.for_all (function Joined some -> List.for_all is_literal some | t -> is_literal t) all ->
      joined all
  | all ->
      let flat = List.concat_map (function Joined all -> all | t -> [ t ]) all in
      if List.exists is_some_of flat then join_choices c flat else join_general c all

(** Some choices of a type and some more of them are still only those. *)
and join_choices c all =
  let some, rest = List.partition is_some_of all in
  let of_type id =
    let numbers = function
      | Some_of (other, _, numbers) when other = id -> numbers
      | Literal (A_choice { of_type; number; _ }) when of_type = id -> [ number ]
      | _ -> []
    in
    let inputs t = match widest t with Named (other, inputs) when other = id -> Some inputs | _ -> None in
    let is_whole = function Named (other, _) -> other = id | _ -> false in
    let numbers = List.sort_uniq Int.compare (List.concat_map numbers all) in
    let inputs = join_inputs c (List.filter_map inputs all) in
    let count = List.length (Program.choices_of (type_named c id).is.definition) in
    if List.exists is_whole all || List.length numbers = count then Named (id, inputs) else Some_of (id, inputs, numbers)
  in
  let ids = List.sort_uniq Int.compare (List.filter_map (function Some_of (id, _, _) -> Some id | _ -> None) some) in
  let is_in_those = function Named (id, _) | Literal (A_choice { of_type = id; _ }) -> List.mem id ids | _ -> false in
  joined (join c (List.filter (fun t -> not (is_in_those t)) rest) :: List.map of_type ids)

(** What stands for the inputs of a type, for several values of it. *)
and join_inputs c all =
  match all with
  | [] -> []
  | first :: _ -> List.mapi (fun at _ -> join_input c (List.map (fun one -> Must.at one at ~why:"as many") all)) first

and join_input c types =
  let types = List.map (exact c) types in
  let flat = List.concat_map (function Joined all -> all | t -> [ t ]) types in
  let kept, others = List.partition is_kept flat in
  if kept = [] then join_general c types else joined (join_general c others :: kept)

and has_keys_of rows = function Written_map other -> List.map fst other = List.map fst rows | _ -> false
and item_for key = function Written_map rows -> Option.value (List.assoc_opt key rows) ~default:Never | _ -> Never

and join_general c types =
  let flat = List.concat_map (fun t -> match settled c t with Joined all -> all | t -> [ t ]) types in
  let any, known = List.partition (( = ) Any) (List.filter (( <> ) Never) flat) in
  (* What is known besides [Any] still has to be right, so it stays next to it. *)
  let add known t =
    let rec go = function
      | [] -> [ t ]
      | other :: rest -> ( match two c other t with Some both -> both :: rest | None -> other :: go rest)
    in
    go known
  in
  let rec settle all =
    let fewer = List.fold_left add [] all in
    if List.length fewer < List.length all then
      settle (List.concat_map (function Joined all -> all | t -> [ t ]) fewer)
    else fewer
  in
  joined (settle known @ any)

(** One type for both, unless they have to stay next to each other. *)
and two c a b =
  match (a, b) with
  (* Both functions can be called. Keep both bodies even if their signatures fit. *)
  | Function x, Function y -> Some (Function (List.sort_uniq compare (x @ y)))
  (* These two fit each other, but only one of them says that it isn't sure. *)
  | Some_number, Int | Int, Some_number -> Some Some_number
  | (Map _ | Total _ | Record _ | Mixed _), _ when a <> b && fits c a b && fits c b a -> by_parts c a b
  | _ when fits c a b -> Some b
  | _ when fits c b a -> Some a
  | _ -> by_parts c a b

and by_parts c a b =
  let pair (k, v) (k', v') = (join c [ k; k' ], join c [ v; v' ]) in
  match (a, b) with
  | Total (k, v), Total (k', v') when k = k' -> Some (Total (k, join c [ v; v' ]))
  | (Map (k, v) | Total (k, v)), (Map (k', v') | Total (k', v')) ->
      let k, v = pair (k, v) (k', v') in
      Some (Map (k, v))
  | Record x, Record y when List.map fst x = List.map fst y ->
      Some (Record (List.map2 (fun (name, a) (_, b) -> (name, join c [ a; b ])) x y))
  | Named (x, a), Named (y, b) when x = y -> Some (Named (x, join_inputs c [ a; b ]))
  | Place a, Place b -> Some (Place (join_input c [ a; b ]))
  | (Mixed _, _ | _, Mixed _) when is_rows a && is_rows b -> rows_together c (rows_of c a) (rows_of c b)
  | _ -> None

and is_rows = function Map _ | Total _ | Record _ | Mixed _ -> true | _ -> false

(** What one of two values has, if they have the same labels. A key that only one of them has may be missing. *)
and rows_together c (a : rows option) (b : rows option) =
  match (a, b) with
  | Some a, Some b when List.map fst a.labels = List.map fst b.labels ->
      let both = List.filter (fun (key, _) -> List.mem_assoc key b.keys) a.keys in
      let is_one (key, _) = not (List.mem_assoc key both) in
      let keys = List.map (fun (key, t) -> (key, join c [ t; item_for key (Written_map b.keys) ])) both in
      let loose =
        List.map (fun (key, t) -> (general key, t)) (List.filter is_one a.keys @ List.filter is_one b.keys)
        @ Option.to_list a.others @ Option.to_list b.others
      in
      let others = if loose = [] then None else Some (join c (List.map fst loose), join c (List.map snd loose)) in
      let labels = List.map2 (fun (name, x) (_, y) -> (name, join c [ x; y ])) a.labels b.labels in
      Some (of_rows { labels; keys; others })
  | _ -> None

(** Whether these keys are all that there can be. *)
let has_every_key c rows =
  match rows with
  | (A_choice { of_type; _ }, _) :: _ -> count_of_values c (Named (of_type, [])) = Some (List.length rows)
  | _ -> false

let widen c rows =
  let key = join_general c (List.map (fun (key, _) -> general key) rows) in
  let item = join_general c (List.map snd rows) in
  if has_every_key c rows then Total (key, item) else Map (key, item)

let rec meets c a b =
  let one a b =
    is_open a || is_open b || fits c a b || fits c b a
    ||
    match (base c a, base c b) with
    | Named (x, _), Named (y, _) -> x = y
    | (Map _ | Total _), (Map _ | Total _) -> true (* both can be empty *)
    | Record x, Record y -> List.map fst x = List.map fst y && List.for_all2 (fun (_, a) (_, b) -> meets c a b) x y
    | (((Mixed _, _) as both) | ((_, Mixed _) as both)) when is_rows (fst both) && is_rows (snd both) -> (
        match (rows_of c a, rows_of c b) with
        | Some x, Some y ->
            List.map fst x.labels = List.map fst y.labels
            && List.for_all2 (fun (_, a) (_, b) -> meets c a b) x.labels y.labels
        | _ -> false)
    | a, b -> fits c a b || fits c b a
  in
  c.deep <- c.deep + 1;
  let meets = c.deep > 100 || List.exists (fun a -> List.exists (one a) (parts c b)) (parts c a) in
  c.deep <- c.deep - 1;
  meets

let rec gives_nothing c t =
  match settled c t with Never | Any -> true | Map (_, value) | Total (_, value) -> gives_nothing c value | _ -> false

(* --- labels that a type fills in *)

(** Whether this is a map with one type of key, and no labels. *)
let is_one_map c t =
  match rows_of c t with
  | Some { labels = []; keys; others } -> (
      let all = List.map (fun (key, _) -> general key) keys @ List.map fst (Option.to_list others) in
      match join_general c all with Joined _ -> false | _ -> true)
  | _ -> false

(** What fills in a label of this type, and the type of the value that it is about. *)
let rec fill_of c t name =
  let for_all owner t = Option.map (fun fill -> (fill, t)) (Program.fill c.program owner name) in
  match t with
  | Named (id, inputs) -> (
      match (Program.fill c.program (A id) name, made_of c id inputs) with
      | Some fill, _ -> Some (fill, t)
      | None, Named (other, _) when other = id -> None
      | None, made -> fill_of c made name)
  | Map _ | Total _ -> for_all Maps t
  | Mixed _ when is_one_map c t -> for_all Maps t
  (* These are about one key, so the labels don't matter. *)
  | Mixed _ when name = "put" || name = "remove" -> for_all Maps t
  | Text -> for_all Texts t
  | Bytes -> for_all All_bytes t
  | Int | Number | Some_number -> for_all Numbers t
  | _ -> None

(* --- places *)

module Sites = Set.Make (struct
  type t = site

  let compare = compare
end)

(** All places that can be reached from a value, also through others. *)
let sites c types =
  let found = ref Sites.empty in
  let rec go t =
    match exact c t with
    | Kept_at site ->
        if not (Sites.mem site !found) then (
          found := Sites.add site !found;
          go (content c site))
    | Place t -> go t
    | Named (_, all) | Joined all -> List.iter go all
    | Map (key, value) | Total (key, value) ->
        go key;
        go value
    | Record labels -> List.iter (fun (_, t) -> go t) labels
    | Written_map rows -> List.iter (fun (_, t) -> go t) rows
    | Mixed { labels; keys; others } ->
        List.iter (fun (_, t) -> go t) labels;
        List.iter (fun (_, t) -> go t) keys;
        Option.iter (fun (key, value) -> go (Map (key, value))) others
    | Function codes ->
        let code = function
          | Written f -> List.iter (fun (_, slot) -> go slot.ty) f.around
          | Built_in (_, t) -> go t
          | Signature (_, all) -> List.iter go all
          | Outside _ -> ()
        in
        List.iter code codes
    | Unknown u -> unknown u
    | Some_of (_, all, _) -> List.iter go all
    | Never | Int | Number | Some_number | Text | Bytes | Rigid _ | Any | Literal _ -> ()
  and unknown = function
    | Called (u, args) ->
        unknown u;
        List.iter go args
    | Key u | Item u | Field (u, _) | Input (u, _) | Reason_of u -> unknown u
    | Parameter _ -> ()
  in
  List.iter go types;
  !found
