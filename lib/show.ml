(** Types as people read them. *)

open Types
open State

(** The names of the unknown types in one piece of text: [A], [B] and so on, [K] for keys and [E] for failures. *)
type letters = {
  mutable types : (unknown * string) list;
  mutable failures : (unknown * string) list;
  mutable shown : unknown list;  (** in the order in which they were first shown *)
  mutable inside : unknown list;  (** those that are being written now, from the inside out *)
  mutable round : unknown list;  (** those that have themselves as a part, so they need a letter as well *)
  mutable keys : int;
  mutable values : int;
}

let letters () = { types = []; failures = []; shown = []; inside = []; round = []; keys = 0; values = 0 }
let numbered letter count = if count = 0 then letter else letter ^ string_of_int (count + 1)
let alphabet = "ABCDFGHIJLMNOPQRSTUVWXY"

let letter l unknown ~is_key =
  match List.assoc_opt unknown l.types with
  | Some letter -> letter
  | None ->
      let letter =
        if is_key then (
          l.keys <- l.keys + 1;
          numbered "K" (l.keys - 1))
        else
          let at = l.values and all = String.length alphabet in
          l.values <- at + 1;
          numbered (String.make 1 alphabet.[at mod all]) (at / all)
      in
      l.types <- (unknown, letter) :: l.types;
      letter

let failure l unknown =
  match List.assoc_opt unknown l.failures with
  | Some letter -> letter
  | None ->
      let letter = numbered "E" (List.length l.failures) in
      l.failures <- (unknown, letter) :: l.failures;
      letter

(** Without the ones that look the same. *)
let distinct texts = List.rev (List.fold_left (fun seen t -> if List.mem t seen then seen else t :: seen) [] texts)

let asks_of c unknown = Option.value (Hashtbl.find_opt c.asks unknown) ~default:[]

let rec show c l t =
  match settled c t with
  | Never -> "never"
  | Int -> "Int"
  | Number | Some_number -> "Number"
  | Text -> "String"
  | Map (Never, Never) -> "()"
  | Map (key, value) | Rows (key, value) -> row c l key value
  | Record { fields; keys } ->
      let field (name, t) = name ^ " -> " ^ show c l t in
      let keys = Option.to_list (Option.map (fun (key, value) -> row c l key value) keys) in
      "(" ^ String.concat ", " (List.map field fields @ keys) ^ ")"
  | Named id -> (type_named c id).called
  | Joined all ->
      let one t =
        match settled c t with
        | Any -> ".."
        | Map (Never, Never) -> "()"
        | Map _ | Function _ -> "(" ^ show c l t ^ ")"
        | t -> show c l t
      in
      String.concat " | " (distinct (List.map one all))
  | Function (Signature (place, _) :: _) ->
      Source.slice c.program.sources.(place.file).text place
  | Function _ -> "a function"
  | Unknown u when List.mem u l.inside ->
      if not (List.mem u l.round) then l.round <- u :: l.round;
      letter l u ~is_key:false
  | Unknown u ->
      l.inside <- u :: l.inside;
      let text = show_unknown c l u in
      l.inside <- List.tl l.inside;
      text
  | Any -> "anything"

and row c l key value =
  let key = show c l key in
  Printf.sprintf "[%s] -> %s" key (show c l value)

and show_unknown c l = function
  | Reason_of u -> failure l u
  | u -> (
      let asks = asks_of c u in
      if not (List.mem u l.shown) then l.shown <- l.shown @ [ u ];
      (* How it is used says that it is a map or a function. *)
      let looked_up = List.find_map (function Looked_up key -> Some key | _ -> None) asks in
      let is_map = List.exists (function Has_items | Has_keys | Looked_up _ -> true | _ -> false) asks in
      let calls = List.filter_map (function Called_with args -> Some args | _ -> None) asks in
      match calls with
      | _ when is_map ->
          let key = settled c (Option.value looked_up ~default:(Unknown (Key u))) in
          let key =
            match key with
            | Unknown key when asks_of c key = [] -> letter l key ~is_key:true
            | key -> show c l key
          in
          Printf.sprintf "[%s] -> %s" key (show c l (Unknown (Item u)))
      | [ args ] -> call_of c l args (Called (u, args))
      | _ ->
          let is_key = match u with Key _ -> true | _ -> is_looked_up c u in
          letter l u ~is_key)

(** Whether something is looked up with it. *)
and is_looked_up c u =
  Hashtbl.fold (fun _ asks found -> found || List.mem (Looked_up (Unknown u)) asks) c.asks false

(** [(A, Int) => B ? E], for a function that isn't known. *)
and call_of c l takes result =
  function_ c l takes
    { gives = Unknown result;
      fails = Reasons.singleton (Open (Some result));
      reaches = Reaches.singleton (Passed (Some result)) }

and function_ c l takes { gives; fails; reaches } =
  let takes =
    match takes with
    | [ one ] when (match settled c one with Joined _ | Function _ -> false | _ -> true) -> (
        match settled c one with
        | Unknown u when List.exists (function Called_with _ -> true | _ -> false) (asks_of c u) ->
            "(" ^ show c l one ^ ")"
        | _ -> show c l one)
    | all -> "(" ^ String.concat ", " (List.map (show c l) all) ^ ")"
  in
  let gives = show c l gives in
  let fails = match show_fails c l fails with "" -> "" | text -> " ? " ^ text in
  let reaches = match show_reaches c reaches with "" -> "" | text -> " ! " ^ text in
  Printf.sprintf "%s => %s%s%s" takes gives fails reaches

(** The reasons of failures, as after the [?] in a type. Nothing if there are none. *)
and show_fails c l fails =
  let one = function
    | Plain -> Some "()"
    | Because t -> Some (show c l t)
    | Open (Some u) when Hashtbl.mem c.can_fail u -> Some (failure l u)
    | Open _ -> None
  in
  String.concat " | " (distinct (List.filter_map one (Reasons.elements fails)))

(** The effects, as after the [!] in a type. *)
and show_reaches c reaches =
  let one = function
    | Known { shown; _ } -> Some shown
    (* Only for a function that was sent in. That a method might do it too is just confusing. *)
    | Passed (Some (Called _ as u)) when Hashtbl.mem c.reaches_out u -> Some ".."
    | Passed _ -> None
  in
  String.concat " & " (distinct (List.filter_map one (Reaches.elements reaches)))

let quoted c l t =
  match settled c t with
  | Function _ -> "a function"
  | Never -> "nothing"
  | t -> "`" ^ show c l t ^ "`"

let piece c l = function
  | Is t -> quoted c l t
  | Fails fails -> "`? " ^ show_fails c l fails ^ "`"
  | Reaches reaches -> "`! " ^ show_reaches c reaches ^ "`"
