open Types
open State

type insert = { at : int; text : string; from : int; own_line : bool }

(** What the unknown types in a text must have, one line for each. *)
let asked c (l : Show.letters) =
  let line u =
    let asks = Show.asks_of c u in
    let is_called = List.length (List.filter (function Called_with _ -> true | _ -> false) asks) in
    let has = function
      | Has name ->
          let fails = if Hashtbl.mem c.can_fail (Field (u, name)) then " ?" else "" in
          Some (Printf.sprintf ".%s -> %s%s" name (Show.show c l (Unknown (Field (u, name)))) fails)
      | _ -> None
    in
    let can = function
      | Called_with takes when is_called > 1 -> Some ("is a function " ^ Show.call_of c l takes (Called (u, takes)))
      | Ordered -> Some "has an order"
      | Printed -> Some "can stand in a text"
      | _ -> None
    in
    let has = List.filter_map has asks and can = List.filter_map can asks in
    let shown = Show.show c l (Unknown u) in
    let is_round = List.mem u l.round in
    let subject = if is_round then Show.letter l u ~is_key:false else shown in
    let says =
      (if has = [] then [] else [ "has " ^ String.concat " and " has ])
      @ (if is_round then [ "is " ^ shown ] else [])
      @ can
    in
    if says = [] then None else Some (subject ^ " " ^ String.concat ", and " says)
  in
  (* Each line can show more of them. *)
  let rec go at =
    match List.nth_opt l.shown at with
    | None -> []
    | Some u ->
        let this = match settled c (Unknown u) with Unknown _ -> line u | _ -> None in
        Option.to_list this @ go (at + 1)
  in
  go 0

(** [cheap: (K -> A ?) -> K -> A ?], and under it what [A] must have. It gets its letters before what is inside. *)
let describe c l key =
  let outcome = Must.find c.table key ~why:"it was worked out" in
  let { value; title; _ } = Must.find c.codes key.code.id ~why:"it was worked out" in
  let name = String.sub title 1 (String.length title - 2) in
  let is_label = Hashtbl.mem c.owners key.code.id in
  let is_function = Checker.arms_of value <> None in
  (* What a label is about stands in front of the dot already. *)
  let whole =
    if is_label then
      let after mark text = if text = "" then "" else mark ^ text in
      Show.show_simple c l outcome.gives
      ^ after " " (Show.show_fails c l outcome.fails)
      ^ after " ! " (Show.show_reaches c outcome.reaches)
    else if is_function then Show.function_ c l key.takes outcome
    else Show.show c l outcome.gives
  in
  let asked = List.mapi (fun at line -> (if at = 0 then "  where " else "        ") ^ line) (asked c l) in
  String.concat "\n" ((name ^ ": " ^ whole) :: asked)

(** The hints of a function, also those in the functions that are written inside it. *)
let hints_in c own =
  let hints = Hashtbl.create 32 and seen = Hashtbl.create 32 in
  let add at (hint : hint) =
    let all =
      match Hashtbl.find_opt hints at with
      | None -> hint
      | Some (all : hint) ->
          {
            types = all.types @ hint.types;
            fails = Reasons.union all.fails hint.fails;
            reaches = Reaches.union all.reaches hint.reaches;
            known = all.known;
          }
    in
    Hashtbl.replace hints at all
  in
  let home = (Checker.code c own.code.id).home in
  let rec go key =
    match Hashtbl.find_opt c.finished key with
    | Some work when not (Hashtbl.mem seen key) ->
        Hashtbl.replace seen key ();
        let is_inside =
          key = own
          || key.code.id <> own.code.id
             && match Hashtbl.find_opt c.codes key.code.id with Some code -> code.home = home | None -> false
        in
        if is_inside then Hashtbl.iter add work.hints;
        List.iter (fun (called, _) -> go called) (List.rev work.calls)
    | _ -> ()
  in
  go own;
  hints

let of_hint c l (hint : hint) =
  (* The failures that other arms left are shown one by one. The value of a literal isn't. *)
  let known t =
    match exact c t with Some_of _ as t -> t | Joined all as t when List.exists is_some_of all -> t | _ -> settled c t
  in
  let types = List.filter (( <> ) Never) (List.map known hint.types) in
  (* A function that is written here says all that there is to say. *)
  let is_there = function
    | Function codes -> List.exists (function Signature _ -> false | _ -> true) codes
    | _ -> false
  in
  let show =
    let is_alone = Reasons.is_empty hint.fails && Reaches.is_empty hint.reaches in
    if is_alone then Show.show c l else Show.show_simple c l
  in
  let shown = Show.distinct (List.map show (List.filter (fun t -> not (is_there t)) types)) in
  let shown =
    match shown with
    | _ :: _ :: _ ->
        let has_number = List.mem "Number" shown in
        List.filter (fun t -> t <> "()" && not (has_number && t = "Int")) shown
    | _ -> shown
  in
  let type_ =
    match shown with
    | [] -> if types = [] then "never" else ""
    | [ one ] -> one
    | several -> "{ " ^ String.concat ", " several ^ " }"
  in
  let after mark text = if text = "" then "" else mark ^ text in
  let rest = after " " (Show.show_fails c l hint.fails) ^ after " ! " (Show.show_reaches c hint.reaches) in
  if rest = "" && (hint.known || type_ = "") then None
  else Some (": " ^ (if type_ = "" then "a function" else type_) ^ rest)

let inserts c file =
  let of_item (key, (item : Syntax.item)) =
    if not (Hashtbl.mem c.table key) then []
    else
      let l = Show.letters () in
      let { start = from; stop; _ } : Source.place = item.place in
      let text = describe c l key in
      let hints = List.sort (fun (a, _) (b, _) -> Int.compare a b) (List.of_seq (Hashtbl.to_seq (hints_in c key))) in
      let one (at, hint) = Option.map (fun text -> { at; text; from; own_line = false }) (of_hint c l hint) in
      let whole = if Checker.inner_function c key = None then [ { at = stop; text; from; own_line = true } ] else [] in
      List.filter_map one hints @ whole
  in
  let inserts = List.concat_map of_item (Checker.own_keys c file) in
  List.stable_sort (fun a b -> compare (a.at, a.own_line) (b.at, b.own_line)) inserts

let write ~mark ~(paint : Diagnostic.paint) (file : Source.t) number inserts =
  let out = Buffer.create (2 * String.length file.text) in
  let copy start stop = Buffer.add_string out (paint file { file = number; start; stop }) in
  let end_of_line from = Option.value (String.index_from_opt file.text from '\n') ~default:(String.length file.text) in
  let write_below insert =
    let line = Source.line_at file.text insert.from in
    let margin = String.length line - String.length (Source.without_margin line) in
    let one line = Buffer.add_string out ("\n" ^ String.make margin ' ' ^ mark line) in
    List.iter one (String.split_on_char '\n' insert.text)
  in
  let rec go from below = function
    | insert :: rest when below = [] || insert.at <= end_of_line from ->
        copy from insert.at;
        if insert.own_line then go insert.at (below @ [ insert ]) rest
        else (
          Buffer.add_string out (mark insert.text);
          go insert.at below rest)
    | rest when below <> [] ->
        let stop = end_of_line from in
        copy from stop;
        List.iter write_below below;
        go stop [] rest
    | _ -> copy from (String.length file.text)
  in
  go 0 [] inserts;
  Buffer.contents out
