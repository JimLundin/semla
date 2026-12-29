open Types
open State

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

let distinct texts = List.rev (List.fold_left (fun seen t -> if List.mem t seen then seen else t :: seen) [] texts)
let asks_of c unknown = Option.value (Hashtbl.find_opt c.asks unknown) ~default:[]

(** Of more keys or values than this, the others are left out. *)
let most_shown = 3

let literal c = function
  | A_number { text; _ } -> text
  | A_text text -> Value.quoted text
  | A_choice { of_type; number; _ } ->
      let choices = Program.choices_of (type_named c of_type).is.definition in
      (Must.at choices number ~why:"a choice is one of its type").name.name

(** Some of the choices of a type, as they are written there. *)
let choices c id numbers =
  let choice number =
    let ({ name; holds } : Syntax.choice) =
      Must.at (Program.choices_of (type_named c id).is.definition) number ~why:"a choice is one of its type"
    in
    let inside (t : Syntax.ty) =
      let text = Source.slice c.program.sources.(t.place.file).text t.place in
      if String.length text > 30 || String.contains text '\n' then "(..)"
      else if String.starts_with text ~prefix:"(" then text
      else "(" ^ text ^ ")"
    in
    name.name ^ Option.fold holds ~none:"" ~some:inside
  in
  List.map choice numbers

let one_of all = "{ " ^ String.concat ", " all ^ " }"

let literals c all =
  let first = List.filteri (fun at _ -> at < most_shown) all in
  one_of (List.map (literal c) first @ if List.length all > most_shown then [ ".." ] else [])

(** Whether the type has an arrow that isn't inside brackets, so that it needs some where another arrow stands. *)
let rec has_arrow c t =
  match exact c t with
  | Written_map rows -> rows <> []
  | t -> (
      match settled c t with
      | Map (Never, Never) -> false
      | Map _ | Total _ | Function _ -> true
      | Unknown u -> is_map c u || List.exists (function Called_with _ -> true | _ -> false) (asks_of c u)
      | _ -> false)

(** How it is used says that it is a map. *)
and is_map c u = List.exists (function Has_items | Looked_up _ -> true | _ -> false) (asks_of c u)

let rec show c l t =
  match exact c t with
  | Literal one -> literal c one
  | Some_of (id, _, numbers) -> ( match choices c id numbers with [ only ] -> only | several -> one_of several)
  | Joined all when List.for_all is_literal all && List.length all <= most_shown ->
      literals c (List.filter_map (function Literal one -> Some one | _ -> None) all)
  | Written_map (_ :: _ as rows) ->
      let keys = List.map fst rows in
      let item = Fit.join_general c (List.map snd rows) in
      let first = Must.first keys ~why:"the map has a key" in
      row c l (if Fit.has_every_key c rows then show c l (general first) else literals c keys) item
  | t -> show_general c l t

and show_general c l t =
  match settled c t with
  | Never -> "never"
  | Int -> "Int"
  | Number | Some_number -> "Number"
  | Text -> "String"
  | Bytes -> "Bytes"
  | Map (Never, Never) -> "()"
  | Map (key, value) -> row c l (show_simple c l key) value ^ " ?"
  | Total (key, value) -> row c l (show_simple c l key) value
  | Record labels -> "(" ^ String.concat ", " (List.map (label c l) labels) ^ ")"
  | Mixed { labels; keys; others } ->
      let key (key, t) = Printf.sprintf "%s -> %s" (literal c key) (show c l t) in
      let other (key, value) = Printf.sprintf "...%s ?" (row c l (show_simple c l key) value) in
      let all = List.map (label c l) labels @ List.map key keys @ List.map other (Option.to_list others) in
      "(" ^ String.concat ", " all ^ ")"
  | Named (id, _) when (type_named c id).is.is_hidden -> (
      match Program.choices_of (type_named c id).is.definition with
      | [] -> one_of (parts_shown c l t)
      | all -> one_of (choices c id (List.mapi (fun at _ -> at) all)))
  | Named (id, []) -> (type_named c id).called
  | Named (id, inputs) -> (type_named c id).called ^ in_brackets c l inputs
  | Place t -> "Place" ^ in_brackets c l [ t ]
  | Rigid (name, _) -> name
  | Joined all -> (
      let one t = match settled c t with Any -> ".." | t -> show c l t in
      (* Every [Int] is a [Number] too. *)
      let has_number = List.mem Number all in
      let one t =
        match t with Named (id, _) when (type_named c id).is.is_hidden -> parts_shown c l t | t -> [ one t ]
      in
      match distinct (List.concat_map one (List.filter (fun t -> not (has_number && t = Int)) all)) with
      | [ only ] -> only
      | several -> one_of several)
  | Function (Signature ({ written; _ }, _) :: _) -> Source.slice c.program.sources.(written.file).text written
  | Function _ -> "a function"
  | Unknown u when List.mem u l.inside ->
      if not (List.mem u l.round) then l.round <- u :: l.round;
      letter l u ~is_key:false
  | Unknown u ->
      l.inside <- u :: l.inside;
      let text = show_unknown c l u in
      l.inside <- List.drop 1 l.inside;
      text
  | Any | Literal _ | Some_of _ | Written_map _ | Kept_at _ -> "anything"

(** [.name -> String], or [...Payment] for what a product is too. *)
and label c l (name, t) = if name = Syntax.core then "..." ^ show_simple c l t else "." ^ name ^ " -> " ^ show c l t

and in_brackets c l inputs = "(" ^ String.concat ", " (List.map (show c l) inputs) ^ ")"

(** The choices that are written inside another type, one by one. *)
and parts_shown c l t =
  let one = function
    | Named (id, _) when (type_named c id).is.is_hidden ->
        choices c id (List.mapi (fun at _ -> at) (Program.choices_of (type_named c id).is.definition))
    | t -> [ show c l t ]
  in
  List.concat_map one (Fit.parts c t)

(** With brackets around an arrow. *)
and show_simple c l t =
  let text = show c l t in
  if has_arrow c t && not (match settled c t with Unknown u -> List.mem u l.inside | _ -> false) then "(" ^ text ^ ")"
  else text

and row c l key value = Printf.sprintf "%s -> %s" key (show c l value)

and show_unknown c l = function
  | Reason_of u -> failure l u
  | u -> (
      let asks = asks_of c u in
      if not (List.mem u l.shown) then l.shown <- l.shown @ [ u ];
      (* How it is used says that it is a map or a function. *)
      let looked_up = List.find_map (function Looked_up key -> Some key | _ -> None) asks in
      let calls = List.filter_map (function Called_with args -> Some args | _ -> None) asks in
      match calls with
      | _ when is_map c u ->
          let key = settled c (Option.value looked_up ~default:(Unknown (Key u))) in
          let key =
            match key with
            | Unknown key when asks_of c key = [] -> letter l key ~is_key:true
            | key -> show_simple c l key
          in
          row c l key (Unknown (Item u)) ^ " ?"
      | [ args ] -> call_of c l args (Called (u, args))
      | _ ->
          let is_key = match u with Key _ -> true | _ -> is_looked_up c u in
          letter l u ~is_key)

(** Whether something is looked up with it. *)
and is_looked_up c u = Hashtbl.fold (fun _ asks found -> found || List.mem (Looked_up (Unknown u)) asks) c.asks false

and call_of c l takes result =
  function_ c l takes
    {
      gives = Unknown result;
      fails = Reasons.singleton (Open (Some result));
      reaches = Reaches.singleton (Passed (Some result));
    }

and function_ c l takes { gives; fails; reaches } =
  let takes =
    match takes with [ one ] -> show_simple c l one | all -> "(" ^ String.concat ", " (List.map (show c l) all) ^ ")"
  in
  let gives = show c l gives in
  let fails = match show_fails c l fails with "" -> "" | text -> " " ^ text in
  let reaches = match show_reaches c reaches with "" -> "" | text -> " ! " ^ text in
  Printf.sprintf "%s -> %s%s%s" takes gives fails reaches

and show_fails c l fails =
  (* What is left of a type in one place, and in another one, is shown once. *)
  let is_part = function Because t -> is_some_of (exact c t) | _ -> false in
  let fails =
    if not (Reasons.exists is_part fails) then fails
    else
      let known, others = Reasons.partition (function Because _ -> true | _ -> false) fails in
      let all = List.filter_map (function Because t -> Some t | _ -> None) (Reasons.elements known) in
      Reasons.add (Because (Fit.join c all)) others
  in
  let one = function
    | Plain | No_arm _ -> [ "()" ]
    | Because t -> (
        let one t =
          match exact c t with Some_of (id, _, numbers) -> choices c id numbers | t -> [ show_simple c l t ]
        in
        let all = match exact c t with Joined all when List.exists is_some_of all -> all | _ -> [] in
        if all <> [] then List.concat_map one all
        else
          match settled c t with Joined all when not (is_some_of (exact c t)) -> List.map (show c l) all | _ -> one t)
    | Open (Some u) when Hashtbl.mem c.can_fail u -> [ failure l u ]
    | Open _ -> []
  in
  match distinct (List.concat_map one (Reasons.elements fails)) with
  | [] -> ""
  | [ "()" ] -> "?"
  | [ only ] -> "? " ^ only
  | several -> "? " ^ one_of several

and show_reaches c reaches =
  let one = function
    | Known { shown; _ } -> Some shown
    (* Only for a function that was sent in. That a label might do it too is just confusing. *)
    | Passed (Some (Called _ as u)) when Hashtbl.mem c.reaches_out u -> Some ".."
    | Passed _ -> None
  in
  String.concat " & " (distinct (List.filter_map one (Reaches.elements reaches)))

let quoted c l t =
  match settled c t with Function _ -> "a function" | Never -> "nothing" | t -> "`" ^ show c l t ^ "`"

let piece c l = function
  | Is t -> quoted c l t
  | Fails fails -> "`" ^ show_fails c l fails ^ "`"
  | Reaches reaches -> "`! " ^ show_reaches c reaches ^ "`"
