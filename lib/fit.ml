(** Which types fit where, and what several types give together. *)

open Types
open State

(** How deep a type can be before the checker stops following it. *)
let deepest = 40

(** How many steps an unknown type can be away from a parameter. *)
let farthest = 6

(* --- types that are written *)

let rec written c ?this (t : Syntax.ty) =
  let written = written c ?this in
  match t.is with
  | Int -> Int
  | Number -> Number
  | String -> Text
  | Named { from = None; name = { name = "This"; _ } } when this <> None -> Option.get this
  | Named path -> ( match Program.find c.program path with Some (Type t) -> Named t.is.id | _ -> Any)
  | Choices _ -> Option.fold (Hashtbl.find_opt c.program.inner t.place) ~none:Any ~some:(fun id -> Named id)
  | Either all -> joined (List.map written all)
  | Product [] -> nothing
  | Product rows -> (
      let fields = List.filter_map (function Syntax.Field { name; ty; _ } -> Some (name.name, written ty) | Keys _ -> None) rows in
      let keys = List.find_map (function Syntax.Keys (key, value) -> Some (written key, written value) | Field _ -> None) rows in
      match (fields, keys) with
      | [], Some (key, value) -> Map (key, value)
      | _ -> Record { fields = List.sort (fun (a, _) (b, _) -> compare a b) fields; keys })
  | Function signature ->
      Hashtbl.replace c.signatures t.place signature;
      Function [ Signature (t.place, this) ]

(** What a type with a name is made of. One with choices stays as it is. *)
let made_of c id =
  match (type_named c id).is.definition with { is = Choices _; _ } -> Named id | definition -> written c definition

(** What a type is made from in the end, if it has a name. A [Shelf] can do what its map can. *)
let base c t =
  let rec go steps t =
    match settled c t with
    | Named id as t when steps > 0 -> (
        match made_of c id with
        | (Map _ | Int | Number | Text | Record _) as made -> made
        | Named other when other <> id -> go (steps - 1) (Named other)
        | _ -> t)
    | t -> t
  in
  go deepest t

(** Everything that a value of this type can be, one by one. *)
let parts c t =
  (* [A -> A | Int] has no end. *)
  let rec go seen t =
    match settled c t with
    | Joined all -> List.concat_map (go seen) all
    | Named id when not (List.mem id seen) -> (
        match made_of c id with Joined all -> List.concat_map (go (id :: seen)) all | _ -> [ Named id ])
    | t -> [ t ]
  in
  go [] t

(* --- types that aren't known *)

(** Whether it is so for some type inside this one. *)
let rec exists c test t =
  let t = settled c t in
  let exists = exists c test in
  test t
  ||
  match t with
  | Map (key, value) | Rows (key, value) -> exists key || exists value
  | Record { fields; keys } ->
      List.exists (fun (_, t) -> exists t) fields
      || Option.fold keys ~none:false ~some:(fun (key, value) -> exists key || exists value)
  | Joined all -> List.exists exists all
  | Function codes ->
      let around = function Written f -> List.exists (fun (_, slot) -> exists slot.ty) f.around | _ -> false in
      List.exists around codes
  | _ -> false

let has_any c = exists c (( = ) Any)
let has_unknown c = exists c is_open

(** A type that is a step away from another unknown one. *)
let step_from u = if distance u > farthest then Any else Unknown u

(* --- what fits where, and what several types give together *)

(** As [settled], also inside maps, records and so on. *)
let rec deep c t =
  let rec go steps t =
    if steps = 0 then Any
    else
      let go = go (steps - 1) in
      match settled c t with
      | Map (key, value) -> Map (go key, go value)
      | Rows (key, value) -> Rows (go key, go value)
      | Record { fields; keys } ->
          Record { fields = List.map (fun (name, t) -> (name, go t)) fields; keys = Option.map (fun (k, v) -> (go k, go v)) keys }
      | Joined all -> join c (List.map go all)
      | t -> t
  in
  go deepest t

(** Says what an unknown type is from now on. *)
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

(** Whether an [a] can go where a [b] is wanted. With [settling], unknown types in [a] become what is wanted. *)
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
  | (Never | Any), _ | _, Any -> true
  | Unknown u, b ->
      if settling then settle c u b;
      settling
  | Joined all, b -> List.for_all (fun a -> fits a b) all
  | _, Unknown _ -> false
  | Int, (Number | Some_number) | Some_number, (Int | Number) | Number, Some_number -> true
  | a, Joined all ->
      List.exists (fun b -> fits_quietly c a b) all || (settling && List.exists (fun b -> fits a b) all)
  | a, Named y -> (
      let from_name =
        match a with
        | Named x -> ( match made_of c x with Named same when same = x -> false | (Joined _ | Named _) as made -> fits made b | _ -> false)
        | _ -> false
      in
      from_name || match made_of c y with Joined _ as wanted -> fits a wanted | _ -> false)
  | Named x, b -> (
      match made_of c x with
      | Record _ | Function _ -> false
      | Named same when same = x -> false
      | made -> fits made b)
  | Map (k, v), Map (k', v') -> both (k, v) (k', v')
  | Record x, Record y -> (
      List.map fst x.fields = List.map fst y.fields
      && List.for_all Fun.id (List.map2 (fun (_, a) (_, b) -> fits a b) x.fields y.fields)
      && match (x.keys, y.keys) with None, _ -> true | Some _, None -> false | Some x, Some y -> both x y)
  | (Function _ as f), Function wanted ->
      List.for_all (function Signature (place, this) -> function_fits c ~settling f place this | _ -> true) wanted
  | _ -> false

and fits_quietly c a b = fits ~settling:false c a b

(** A function fits a written type if it works for what that type takes. *)
and function_fits c ~settling f place this =
  let signature = Hashtbl.find c.signatures place in
  let { gives; fails; reaches } = c.apply c f (List.map (written c ?this) signature.takes) in
  fits ~settling c gives (written c ?this signature.gives)
  && Reasons.for_all (may_fail c (Option.map (written c ?this) signature.fails)) fails
  && Reaches.for_all (may_reach c signature) reaches

(** Whether a written type allows this failure. *)
and may_fail c allowed reason =
  match (reason, allowed) with
  | Open _, _ -> true
  | _, None -> false
  | Plain, Some allowed -> allowed = nothing
  | Because t, Some allowed -> fits c t allowed

and may_reach c (signature : Syntax.signature) = function
  | Passed _ -> true
  | Known { at; _ } ->
      let effect_ = Hashtbl.find c.effects at in
      List.exists (fun word -> Program.covers c.program word effect_) signature.reaches

(** The type of something that comes from several places. *)
and join c types =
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
  (* These two fit each other, but only one of them says that it isn't sure. *)
  | Some_number, Int | Int, Some_number -> Some Some_number
  | (Map _ | Record _), _ when a <> b && fits c a b && fits c b a -> by_parts c a b
  | _ when fits c a b -> Some b
  | _ when fits c b a -> Some a
  | _ -> by_parts c a b

and by_parts c a b =
  let pair (k, v) (k', v') = (join c [ k; k' ], join c [ v; v' ]) in
  match (a, b) with
  | Rows (k, v), Rows (k', v') ->
      let k, v = pair (k, v) (k', v') in
      Some (Rows (k, v))
  | Map (k, v), Map (k', v') ->
      let k, v = pair (k, v) (k', v') in
      Some (Map (k, v))
  | Record x, Record y
    when List.map fst x.fields = List.map fst y.fields && Option.is_some x.keys = Option.is_some y.keys ->
      let fields = List.map2 (fun (name, a) (_, b) -> (name, join c [ a; b ])) x.fields y.fields in
      let keys = match (x.keys, y.keys) with Some x, Some y -> Some (pair x y) | _ -> None in
      Some (Record { fields; keys })
  | Function x, Function y -> Some (Function (List.sort_uniq compare (x @ y)))
  | _ -> None

(** Whether some value could be both. *)
let rec meets c a b =
  let one a b =
    is_open a || is_open b || fits c a b || fits c b a
    ||
    match (base c a, base c b) with
    | Map _, Map _ -> true (* both can be empty *)
    | Record x, Record y ->
        List.map fst x.fields = List.map fst y.fields
        && List.for_all2 (fun (_, a) (_, b) -> meets c a b) x.fields y.fields
    | a, b -> fits c a b || fits c b a
  in
  c.deep <- c.deep + 1;
  let meets = c.deep > 100 || List.exists (fun a -> List.exists (one a) (parts c b)) (parts c a) in
  c.deep <- c.deep - 1;
  meets

(** Whether this is [()], a map of nothing, or never comes. *)
let rec gives_nothing c t =
  match settled c t with Never | Any -> true | Map (_, value) -> gives_nothing c value | _ -> false
