open Syntax
open Types
open State
open Fit
module Names = Program.Names

type env = slot Names.t

let items c ~wrong t =
  let one part =
    match (base c part, Cover.map_of c part) with
    | Never, _ -> None
    | Any, _ -> Some (Any, Any)
    | Unknown u, _ ->
        ask c u Has_items;
        Some (step_from (Key u), step_from (Item u))
    | _, Some found -> Some found
    | _ ->
        wrong part;
        None
  in
  let keys, values = List.split (List.filter_map one (parts c t)) in
  (join c keys, join c values)

(** Whether an arm with this pattern can be for a part of a type. *)
let is_for c part (p : pattern) =
  match p.takes with
  | Map_is _ when Cover.has_fields p -> Cover.record_of c part <> None
  | Map_is _ -> Cover.map_of c part <> None
  | _ -> (
      match Cover.type_of_pattern c p with
      | None -> true
      | Some wanted -> fits c part wanted || List.mem part (parts c wanted) || (part = Number && wanted = Int))

let look_at ?(what = "") c (patterns : pattern list) t look =
  let typed = List.filter (fun p -> not (takes_all p)) patterns in
  let names_type =
    List.exists (fun (p : pattern) -> match p.takes with Any _ | Named_as _ -> true | _ -> false) typed
  in
  if typed = [] || (names_type && look = `All_but_rest) then []
  else
    let wanted = List.filter_map (Cover.type_of_pattern c) typed in
    (* With [n: Int], the value can be anything else too. *)
    let settles = not (names_type && look = `Some) in
    let learn = function
      | Unknown (Reason_of _) -> ()
      (* The names of its fields are asked for one by one. *)
      | Unknown _ when List.exists Cover.has_fields typed -> ()
      | Unknown u when settles ->
          let is_map = function Map _ -> true | _ -> false in
          if List.for_all is_map wanted then ask c u Has_items else settle c u (join c wanted)
      | _ -> ()
    in
    let all = parts c t in
    List.iter learn all;
    let fits_none part = not (part = Never || is_open part || List.exists (is_for c part) typed) in
    let others = List.filter fits_none (parts c t) in
    if look = `Some && List.length others < List.length all then []
    else
      let message = if what = "" then "no pattern here is for " else "no arm takes " ^ what in
      List.iter
        (fun part ->
          fault c (Must.first typed ~why:"some pattern asks for a type").from (fun show -> message ^ show (Is part)))
        others;
      others

(** The values that a type stands for, if all of them are written out. *)
let literals c t =
  match exact c t with
  | Literal _ as one -> [ one ]
  | Joined all when List.for_all is_literal all -> all
  | _ -> []

let has_literals c t = literals c t <> []

let rec bind c ?(sent = false) ?others (env : env) (p : pattern) t : env * bool =
  match p.takes with
  | Any None -> (env, true)
  | Any (Some _) -> (env, snd (narrowed c p t))
  | Named_as (name, wanted) ->
      let ty, fits =
        match (wanted, others) with
        | Some _, _ -> narrowed c p t
        | None, Some others when has_literals c t ->
            (* Each value that is written out is known, so what the others leave is too. *)
            let left = List.filter (fun part -> Cover.missing c others [ part ] <> None) (literals c t) in
            (joined left, left <> [])
        | None, Some others ->
            let is_left part = has_any c part || Cover.missing c others [ part ] <> None in
            let left = List.filter is_left (parts c t) in
            ((if left = [] || List.length left = List.length (parts c t) then settled c t else join c left), true)
        | None, None -> (exact c t, true)
      in
      if fits then hint c name.at ty;
      (Names.add name.name { ty; sent } env, fits)
  | Is_number _ -> (env, meets c t Number)
  | Is_text _ -> (env, meets c t Text)
  | Choice_is (path, inside) -> (
      match (Program.find c.program path, inside) with
      | Some (Choice { is = { of_type; holds; _ }; _ }), inside -> (
          let fits = meets c t (Named of_type) in
          match (inside, holds) with
          | Some inside, Some holds ->
              let held = held c holds in
              let (_ : Types.t list) = look_at c [ inside ] held `Some in
              (fst (bind c env inside held), fits)
          | _ -> (env, fits))
      | Some (Type { is = { id; _ }; _ }), Some inside ->
          let made = made_of c id in
          let (_ : Types.t list) = look_at c [ inside ] made `Some in
          (fst (bind c env inside made), meets c t (Named id))
      | _ -> (env, true))
  | Map_is { slots; others } ->
      let fits = settled c t = Never || List.exists (fun part -> is_open part || is_for c part p) (parts c t) in
      if Cover.has_fields p then (bind_fields c env p t slots others, fits)
      else
        let mine = List.filter (fun part -> is_open part || is_for c part p) (parts c t) in
        let key, item = items c ~wrong:ignore (joined mine) in
        let slot env (at, inside) =
          let env =
            match at with
            | First -> env
            | At_number _ | At_text _ ->
                let wanted = match at with At_number _ -> Number | _ -> Text in
                if fits && key <> Never && not (meets c key wanted) then
                  fault c p.from (fun show -> "the keys here are " ^ show (Is key));
                env
            | At_field _ -> env
          in
          (if fits then
             let (_ : Types.t list) = look_at c [ inside ] item `Some in
             ());
          fst (bind c env inside item)
        in
        let env = List.fold_left slot env slots in
        let rest part =
          match part with
          | Unknown u when slots = [] -> Unknown u
          | _ when slots = [] && Cover.map_of c part <> None -> part
          | _ -> Map (key, item)
        in
        (keep c env others (join c (List.map rest mine)), fits)

and keep c env others rest =
  match others with
  | Kept name ->
      hint c name.at rest;
      Names.add name.name { ty = rest; sent = false } env
  | None_left | Ignored -> env

(** [(count -> n, price -> p)], for a record. *)
and bind_fields c env p t slots others =
  let field env (at, inside) =
    match at with
    | At_field name ->
        let one part =
          match part with
          | Unknown u ->
              ask c u (Has name.name);
              Some (step_from (Field (u, name.name)))
          | Any -> Some Any
          | _ -> (
              match Cover.record_of c part with
              | Some fields when List.mem_assoc name.name fields -> List.assoc_opt name.name fields
              | Some _ ->
                  fault c name.at (fun show -> Printf.sprintf "%s has no label `%s`" (show (Is part)) name.name);
                  None
              | None -> None)
        in
        let held = join c (List.filter_map one (parts c t)) in
        let (_ : Types.t list) = look_at c [ inside ] held `Some in
        fst (bind c env inside held)
    | _ ->
        fault_ c p.from "labels and keys can't stand in the same pattern";
        fst (bind c env inside Any)
  in
  let env = List.fold_left field env slots in
  let named = List.filter_map (function At_field name, _ -> Some name.name | _ -> None) slots in
  let not_named fields = List.filter (fun name -> not (List.mem name named)) (List.map fst fields) in
  let left = List.map not_named (List.filter_map (Cover.record_of c) (parts c t)) in
  (match left with
  | (name :: _) :: _ when others = None_left && not (List.mem [] left) ->
      fault_ c p.from "this says nothing about `%s`" name ~help:"name every label, or end with `...` for the others"
  | _ -> ());
  let rest part =
    match Cover.record_of c part with
    | Some fields -> (
        match List.filter (fun (name, _) -> not (List.mem name named)) fields with
        | [] -> Some nothing
        | fields -> Some (Record fields))
    | None -> if is_open part then Some Any else None
  in
  keep c env others (join c (List.filter_map rest (parts c t)))

and narrowed c p t =
  let wanted = Must.some (Cover.type_of_pattern c p) ~why:"the pattern says a type" in
  match settled c t with
  | t when is_open t -> (wanted, true)
  | t when fits c t wanted -> (t, true)
  | t ->
      let one part =
        if part = Any then Some wanted
        else if fits c part wanted then Some part
        else if part = Number && List.mem Int (parts c wanted) then Some Int
        else None
      in
      let taken = List.filter_map one (parts c t) in
      (join c taken, taken <> [])

let misfits c p t =
  if takes_all p then None
  else if has_any c t then Some (Open None)
  else if List.exists is_open (parts c t) || not (Cover.always_fits c p t) then Some Plain
  else None
