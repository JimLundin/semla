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

(** The type of a pattern, for what is not known. *)
let for_unknown u = function
  | Named (id, all) -> Named (id, List.mapi (fun at _ -> step_from (Input (u, at))) all)
  | t -> t

(** What stands for the inputs of a type in the parts of another one that are of that type. *)
let inputs_in c id t =
  let of_part part =
    match (part, base c part) with
    | Unknown u, _ -> Some (List.mapi (fun at _ -> step_from (Input (u, at))) (type_named c id).is.inputs)
    | Named (other, all), _ when other = id -> Some all
    | _, Named (other, all) when other = id -> Some all
    | _ -> None
  in
  match List.filter_map of_part (parts c t) with
  | [] -> List.map (fun _ -> if settled c t = Never then Never else Any) (type_named c id).is.inputs
  | first :: _ as all ->
      List.mapi (fun at _ -> join_input c (List.map (fun one -> Must.at one at ~why:"as many") all)) first

(** Whether an arm with this pattern can be for a part of a type. *)
let is_for c part (p : pattern) =
  let p = Cover.on_core c part p in
  match p.takes with
  | Map_is _ when Cover.has_fields p -> Cover.record_of c part <> None
  | Map_is _ -> Cover.map_of c part <> None
  | _ -> (
      match Cover.type_of_pattern c p with
      | None -> true
      | Some wanted -> fits c part wanted || List.mem part (parts c wanted) || (part = Number && wanted = Int))

let look_at c (patterns : pattern list) t look =
  let typed = List.filter (fun p -> not (takes_all p)) patterns in
  if typed = [] then []
  else
    let wanted = List.filter_map (Cover.type_of_pattern c) typed in
    let learn = function
      | Unknown (Reason_of _) -> ()
      (* The names of its fields are asked for one by one. *)
      | Unknown _ when List.exists Cover.has_fields typed -> ()
      | Unknown u ->
          let is_map = function Map _ -> true | _ -> false in
          if List.for_all is_map wanted then ask c u Has_items
          else settle c u (join c (List.map (for_unknown u) wanted))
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

(** [about] is the type with a name that a pattern is for, as in [Drink(.size = size, ...)]. *)
let rec bind c ?(sent = false) ?others ?about (env : env) (p : pattern) t : env * bool =
  let with_core part = match Cover.on_core c part p with { takes = Map_is _; _ } as p -> Some p | _ -> None in
  let is_map = match p.takes with Map_is _ -> true | _ -> false in
  let on_core = if takes_all p || is_map then None else List.find_map with_core (parts c t) in
  match Option.fold on_core ~none:p.takes ~some:(fun (p : pattern) -> p.takes) with
  | Any -> (env, true)
  | Named_as name ->
      let ty, fits =
        match others with
        | Some others when has_literals c t ->
            (* Each value that is written out is known, so what the others leave is too. *)
            let left = List.filter (fun part -> Cover.missing c others [ part ] <> None) (literals c t) in
            (joined left, left <> [])
        | Some others ->
            let left = Cover.left c others t in
            ( (if left = Never || (settled c left = settled c t && not (is_some_of (exact c left))) then settled c t
               else left),
              true )
        | None -> (exact c t, true)
      in
      if fits && name.name <> "this" then hint c name.at ty;
      (Names.add name.name { ty; sent } env, fits)
  | Is_number _ -> (env, meets c t Number)
  | Is_text _ -> (env, meets c t Text)
  | Choice_is (path, inside) -> (
      match (Program.find c.program path, inside) with
      | Some (Choice { is = { of_type; holds; _ }; _ }), inside -> (
          let fits = meets c t (Cover.any_of c of_type) in
          match (inside, holds) with
          | Some inside, Some holds ->
              let held = held c ~inputs:(inputs_in c of_type t) holds in
              let (_ : Types.t list) = look_at c [ inside ] held `Some in
              (fst (bind c env inside held), fits)
          | _ -> (env, fits))
      | Some (Type { is = { id; _ }; _ }), Some inside ->
          let inputs = inputs_in c id t in
          let made = made_of c id inputs in
          let (_ : Types.t list) = look_at c [ inside ] made `Some in
          (fst (bind c ~about:(Named (id, inputs)) env inside made), meets c t (Cover.any_of c id))
      | _ -> (env, true))
  | Map_is { slots; others } ->
      let fits = settled c t = Never || List.exists (fun part -> is_open part || is_for c part p) (parts c t) in
      let is_mixed part = match base c part with Mixed _ -> true | _ -> false in
      if Cover.has_fields p || List.exists is_mixed (parts c t) then (bind_fields c ?about env p t slots others, fits)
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

(** [(.count = n, "tea" = tea, ...rest)], for what has labels or keys that are always there. *)
and bind_fields c ?about env p t slots others =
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
                  (if name.name = core then
                     fault c p.from (fun show -> Printf.sprintf "%s is nothing else than its labels" (show (Is part)))
                   else
                     let whole = Option.value about ~default:part in
                     let is_filled = fill_of c whole name.name <> None in
                     let help = if is_filled then Some "take the value, and ask it for the label" else None in
                     fault c name.at ?help (fun show ->
                         if is_filled then
                           Printf.sprintf "%s fills in `.%s`, so it is no part of a value" (show (Is whole)) name.name
                         else Printf.sprintf "%s has no label `%s`" (show (Is whole)) name.name));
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
      fault_ c p.from "this says nothing about %s"
        (if name = core then "which one it is" else "`" ^ name ^ "`")
        ~help:"name every label, or end with `...` for the others"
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

let misfits c p t =
  if takes_all p then None
  else if has_any c t then Some (Open None)
  else if List.exists is_open (parts c t) || not (Cover.always_fits c p t) then Some Plain
  else None
