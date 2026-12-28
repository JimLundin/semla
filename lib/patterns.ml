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

let look_at c (patterns : pattern list) t look =
  let typed = List.filter (fun p -> not (takes_all p)) patterns in
  let names_type =
    List.exists (fun (p : pattern) -> match p.takes with Any _ | Named_as _ -> true | _ -> false) typed
  in
  if typed = [] || (names_type && look = `All_but_rest) then []
  else
    let wanted = List.filter_map (Cover.type_of_pattern c) typed in
    (* With [n: Int], the value can be anything else too. *)
    let settles = not (names_type && (look = `Some || look = `Failures)) in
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
    if look = `Failures || (look = `Some && List.length others < List.length all) then []
    else (
      List.iter
        (fun part ->
          fault c (Must.first typed ~why:"some pattern asks for a type").from (fun show ->
              "no pattern here is for " ^ show (Is part)))
        others;
      others)

(** The values that a type stands for, if all of them are written out. *)
let literals c t =
  match exact c t with Literal _ as one -> [ one ] | Joined all when List.for_all is_literal all -> all | _ -> []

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
            let left = Cover.left c others t in
            ( (if left = Never || (settled c left = settled c t && not (is_some_of (exact c left))) then settled c t
               else left),
              true )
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
      let is_mixed part = match base c part with Mixed _ -> true | _ -> false in
      if Cover.has_fields p || List.exists is_mixed (parts c t) then (bind_fields c env p t slots others, fits)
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

(** [(.count => n, "tea" => tea, ...rest)], for what has labels or keys that are always there. *)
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
    | At_number _ | At_text _ | First ->
        let one part =
          match (part, rows_of c part) with
          | Unknown u, _ ->
              ask c u Has_items;
              Some (step_from (Item u))
          | Any, _ -> Some Any
          | _, None -> None
          | _, Some { labels; keys; others } -> (
              let wanted = match at with At_number _ -> Some Number | At_text _ -> Some Text | _ -> None in
              match (List.find_opt (fun (key, _) -> Cover.is_key key (at, inside)) keys, others, wanted) with
              | Some (_, item), _, _ -> Some item
              | None, Some (key, item), Some wanted when is_open (settled c key) || meets c key wanted -> Some item
              | None, _, None when keys <> [] || others <> None ->
                  Some (join c (List.map snd keys @ List.map snd (Option.to_list others)))
              | _ ->
                  if labels <> [] || keys <> [] then
                    fault c p.from (fun show -> Printf.sprintf "%s has no such key" (show (Is part)));
                  None)
        in
        let held = join c (List.filter_map one (parts c t)) in
        let (_ : Types.t list) = look_at c [ inside ] held `Some in
        fst (bind c env inside held)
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
    match rows_of c part with
    | Some { labels; keys; others } ->
        let labels = List.filter (fun (name, _) -> not (List.mem name named)) labels in
        let is_named key = List.exists (Cover.is_key key) slots in
        let takes_first = List.exists (function First, _ -> true | _ -> false) slots in
        let left = List.filter (fun (key, _) -> not (is_named key)) keys in
        (* The first key may be any of these. *)
        let keys, more = if takes_first then ([], left) else (left, []) in
        let more = List.map (fun (key, t) -> (general key, t)) more @ Option.to_list others in
        let others =
          if more = [] then None else Some (join_general c (List.map fst more), join_general c (List.map snd more))
        in
        if labels = [] && others = None && keys <> [] then Some (Written_map keys)
        else Some (of_rows { labels; keys; others })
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
