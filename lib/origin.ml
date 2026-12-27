(** Finds where a value was made that turned out to be of the wrong type.

    A mistake often shows far from where it was made: a function gives a text instead of a number, and the error is
    in the line that adds it up. From the line with the error, this goes back through names, calls and branches to
    the expression that made the value. *)

open Syntax
open Types
open State

(** How many steps to go back at most. *)
let farthest = 40

(** Whether a type is [bad], or has it as a part. *)
let rec holds t bad =
  match (t, bad) with
  | _, Joined all -> List.exists (holds t) all
  | Joined all, _ -> List.mem bad all
  | _ -> t = bad

(** Whether [bad] is somewhere inside a type. *)
let rec contains t bad = holds t bad || match t with Map (_, value) -> contains value bad | _ -> false

let type_of c key (e : expr) =
  Option.bind (Hashtbl.find_opt c.finished key) (fun work -> Hashtbl.find_opt work.seen e.id)

(** The only one of these that can have made the value. *)
let only_one c key bad all =
  let could (e : expr) = Option.fold (type_of c key e) ~none:false ~some:(fun t -> holds (settled c t) bad) in
  match List.filter could all with [ one ] -> Some one | _ -> None

let of_arms = List.map (fun arm -> Checker.last_of arm.body)
let of_branch = function Gives e -> [ e ] | Arms all -> of_arms all

(** What the rows of a loop hold, also when a [when] picks the row. *)
let rec of_rows (e : expr) =
  match (Checker.last_of e).it with
  | Row { value; _ } -> [ value ]
  | When { branches = { then_; else_; _ }; _ } ->
      List.concat_map of_rows (List.concat_map of_branch (Option.to_list then_ @ Option.to_list else_))
  | _ -> []

(** One step back from an expression in the work for [key]. *)
let rec step_back c (key, (e : expr)) bad =
  let same = Option.map (fun e -> ((key, e), bad)) in
  let inside all =
    match bad with
    | Map (_, item) -> Option.map (fun e -> ((key, e), item)) (only_one c key item all)
    | _ -> None
  in
  match e.it with
  | Name _ -> ( match Program.meaning c.program e with Some (Local from) -> same from | _ -> None)
  | Pass e | Fits (_, e) -> same (Some e)
  | Block _ -> same (Some (Checker.last_of e))
  | Or (first, second) -> same (only_one c key bad [ first; second ])
  | When { ask; branches = { then_; else_; _ } } ->
      let value = if then_ = None then [ (List.nth ask (List.length ask - 1)).value ] else [] in
      let given = List.concat_map of_branch (Option.to_list then_ @ Option.to_list else_) in
      same (only_one c key bad (value @ given))
  | For { branches = { then_; else_; _ }; _ } ->
      inside (List.concat_map of_rows (List.concat_map of_branch (Option.to_list then_ @ Option.to_list else_)))
  | Record all -> inside (List.filter_map (function Key_is (_, value) -> Some value | _ -> None) all)
  | Access (value, name) -> (
      let rec made steps ((key, (e : expr)) as place) =
        match type_of c key e with
        | Some t when steps > 0 -> ( match step_back c place t with Some (next, _) -> made (steps - 1) next | None -> place)
        | _ -> place
      in
      let key, whole = made farthest (key, value) in
      let named = function With_name n, value when n.name = name.name -> Some value | _ -> None in
      let is_it = function Field_is ([ n ], value) when n.name = name.name -> Some value | _ -> None in
      match whole.it with
      | For { carry = Some { start; _ }; branches; _ } ->
          let made = only_one c key bad (start :: List.filter_map named (rows_of branches)) in
          Option.map (fun e -> ((key, e), bad)) made
      | Record all | Make (_, Some { it = Record all; _ }) ->
          Option.map (fun e -> ((key, e), bad)) (List.find_map is_it all)
      | _ -> None)
  | Call _ -> (
      let gives called = Option.fold (Hashtbl.find_opt c.table called) ~none:false ~some:(fun o -> holds o.gives bad) in
      let calls = match Hashtbl.find_opt c.finished key with Some work -> work.calls | None -> [] in
      let from_here (called, (at : expr)) = if at.id = e.id && gives called then Some called else None in
      match List.sort_uniq compare (List.filter_map from_here calls) with
      | [ called ] when not c.program.files.(Checker.file_of c called.code.id).is_library ->
          let results = Option.fold (Checker.arms_of (Checker.code c called.code.id).value) ~none:[] ~some:of_arms in
          Option.map (fun e -> ((called, e), bad)) (only_one c called bad results)
      | _ -> None)
  | _ -> None

(** Where a value was made, or the part of it that has the type [bad]. *)
let find c key e bad =
  let rec go steps place bad =
    match if steps = 0 then None else step_back c place bad with
    | Some (next, bad) -> go (steps - 1) next bad
    | None -> snd place
  in
  go farthest (key, e) bad

(** Goes back from what a call was sent to where it was made. *)
let find_sent c caller (call : expr) called bad =
  match call.it with
  | Call { f; args; _ } -> (
      let sent = match f.it with Access (value, _) when List.length called.takes > List.length args -> value :: args | _ -> args in
      if List.length sent <> List.length called.takes then None
      else
        match List.filter (fun (_, t) -> contains t bad) (List.combine sent called.takes) with
        | [ (e, t) ] ->
            (* Only a value that goes in as it is, or as an item, can be followed. *)
            let t = if holds t bad then bad else t in
            Some (find c caller e t, t)
        | _ -> None)
  | _ -> None
