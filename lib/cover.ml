open Syntax
open Types
open State
open Fit

type line = pattern option list

(** What makes one kind of value different from the others of its type, as far as the patterns can tell. *)
type test =
  | Choice_number of int
  | Length of { count : int; more : bool; others : bool }
      (** a map with this many keys, or more. [others]: some keys are written out, and these are any others *)
  | Fields of { several : bool }
      (** a product. [several]: other products come here too, so a pattern without all labels may be for one of those;
          otherwise it is a mistake that has been told already *)
  | Rows of literal list  (** a map with exactly these keys, in their order *)
  | Mixture of { labels : string list; keys : literal list; count : int; more : bool; several : bool }
      (** labels, keys that are always there, and this many other keys, or more *)
  | Written_out of string
  | Whole  (** any other [Int] *)
  | Other of bool  (** everything else, and whether something of the type is written out *)

type kind = { part : t;  (** the part of the type that it belongs to *) test : test; holds : t list }

let is_all = Option.fold ~none:true ~some:takes_all

let map_of c t =
  match base c t with
  | Map (key, value) | Total (key, value) -> Some (key, value)
  | Mixed { keys; others; _ } when keys <> [] || others <> None ->
      let all = List.map (fun (key, t) -> (general key, t)) keys @ Option.to_list others in
      Some (join_general c (List.map fst all), join_general c (List.map snd all))
  | _ -> None

(** The keys of a map that was written out, and what it holds, such as [("tea" = 20, "pie" = 30)]. *)
let written_rows c t =
  match exact c t with
  | Written_map rows -> Some rows
  | Total (key, value) -> (
      let one = function Literal one -> Some one | _ -> None in
      match exact c key with
      | Literal one -> Some [ (one, value) ]
      | Joined all when all <> [] && List.for_all is_literal all ->
          Some (List.map (fun key -> (key, value)) (List.filter_map one all))
      | _ -> None)
  | _ -> None

(** The labels of a product, if it is one. What else it is has the label {!Syntax.core}. *)
let record_of c t =
  match base c t with Record labels | Mixed { labels = _ :: _ as labels; _ } -> Some labels | _ -> None

(** The type in front of a pattern such as [Drink(.size -> Small, ...)], and what stands in its brackets. *)
let of_type c (p : pattern) =
  match p.takes with
  | Choice_is (path, inside) -> (
      match Program.find c.program path with
      | Some (Type found) -> Some (found.is.id, Option.value inside ~default:{ p with takes = Any })
      | _ -> None)
  | _ -> None

(** [Card(n)] asks an [Order] only which payment it is, so for that it means [(...Card(n), ...)]. *)
let on_core c part (p : pattern) =
  let is_whole id = match part with Named (other, _) -> other = id | _ -> false in
  let is_about_core =
    match p.takes with
    | Any | Named_as _ | Map_is _ -> false
    | Choice_is (path, _) -> (
        match Program.find c.program path with Some (Type { is = { id; _ }; _ }) -> not (is_whole id) | _ -> true)
    | Is_number _ | Is_text _ -> true
  in
  match record_of c part with
  | Some labels when is_about_core && List.mem_assoc core labels ->
      { p with takes = Map_is { slots = [ (At_field { name = core; at = p.from }, p) ]; others = Ignored } }
  | _ -> p

let literal c (p : pattern option) =
  match Option.map (fun (p : pattern) -> p.takes) p with
  | Some (Is_number n) -> Some (A_number { text = Number.show n; is_whole = Number.is_whole n })
  | Some (Is_text text) -> Some (A_text text)
  | Some (Choice_is (path, None)) -> (
      match Program.find c.program path with
      | Some (Choice { is = { of_type; number; holds = None }; _ }) ->
          let inputs = List.length (type_named c of_type).is.inputs in
          Some (A_choice { of_type; number; inputs })
      | _ -> None)
  | _ -> None

let has_fields (p : pattern) =
  match p.takes with
  | Map_is { slots; _ } -> List.exists (function At_field _, _ -> true | _ -> false) slots
  | _ -> false

let is_written = function (At_number _ | At_text _), _ -> true | _ -> false

(** Whether a part of a pattern is for this key. *)
let is_key key = function
  | At_text text, _ -> key = A_text text
  | At_number n, _ -> key = A_number { text = Number.show n; is_whole = Number.is_whole n }
  | _ -> false

(** A type for which nothing is said about its inputs. *)
let any_of c id = Named (id, List.map (fun _ -> Any) (type_named c id).is.inputs)

let type_of_pattern c (p : pattern) =
  match p.takes with
  | Any | Named_as _ -> None
  | Is_number _ -> Some Number
  | Is_text _ -> Some Text
  | Map_is _ -> Some (Map (Any, Any))
  | Choice_is (path, _) -> (
      match Program.find c.program path with
      | Some (Choice found) -> Some (any_of c found.is.of_type)
      | Some (Type found) -> Some (any_of c found.is.id)
      | _ -> Some Never)

(** An unknown type is a map, if only patterns for maps look at it. *)
let as_map c (patterns : line) t =
  let is_map (p : pattern) = match p.takes with Map_is _ -> not (has_fields p) | _ -> false in
  match (settled c t, List.filter (fun p -> not (is_all p)) patterns) with
  | Unknown u, (_ :: _ as looks) when List.for_all (Option.fold ~none:false ~some:is_map) looks ->
      Map (step_from (Key u), step_from (Item u))
  | _ -> t

(** The kinds of value of a type, as far as these patterns can tell them apart. *)
let kinds c (patterns : line) t =
  let t = as_map c patterns t in
  let without_type p = Option.fold (of_type c p) ~none:p ~some:snd in
  let patterns = List.map without_type (List.filter_map Fun.id patterns) in
  let has_written (p : pattern) =
    match p.takes with Map_is { slots; _ } -> List.exists is_written slots | _ -> false
  in
  let writes_keys = List.exists has_written patterns in
  let several = List.length (List.filter (fun part -> record_of c part <> None) (parts c t)) > 1 in
  let of_part part =
    let patterns = List.map (on_core c part) patterns in
    let written pick = List.sort_uniq compare (List.filter_map (fun (p : pattern) -> pick p.takes) patterns) in
    let longest =
      let slots (p : pattern) = match p.takes with Map_is { slots; _ } -> Some (List.length slots) | _ -> None in
      match List.filter_map slots patterns with [] -> None | all -> Some (List.fold_left max 0 all)
    in
    let kind ?(holds = []) test = { part; test; holds } in
    let written_out pick = List.map (fun text -> kind (Written_out text)) (written pick) in
    let of_other () =
      match base c part with
      | Never -> []
      | Text ->
          let texts = written_out (function Is_text text -> Some text | _ -> None) in
          texts @ [ kind (Other (texts <> [])) ]
      | (Int | Number | Some_number) as t ->
          let numbers = written_out (function Is_number n -> Some (Number.show n) | _ -> None) in
          numbers @ (if t = Int then [] else [ kind Whole ]) @ [ kind (Other (numbers <> [])) ]
      | Named (id, inputs) when Program.choices_of (type_named c id).is.definition <> [] ->
          let choice number (choice : choice) =
            kind (Choice_number number) ~holds:(Option.to_list (Option.map (Fit.held c ~inputs) choice.holds))
          in
          List.mapi choice (Program.choices_of (type_named c id).is.definition)
      | _ -> [ kind (Other false) ]
    in
    match (record_of c part, longest, map_of c part) with
    | _, Some longest, _ when match base c part with Mixed _ -> true | _ -> false -> (
        let { labels; keys; others } = Must.some (rows_of c part) ~why:"it has rows" in
        let of_count (key, value) count =
          let more = count > longest in
          let test = Mixture { labels = List.map fst labels; keys = List.map fst keys; count; more; several } in
          let others = List.concat (List.init count (fun _ -> [ key; value ])) in
          kind test ~holds:(List.map snd labels @ List.map snd keys @ others)
        in
        match others with
        | Some others -> List.init (longest + 2) (of_count others)
        | None -> [ of_count (Never, Never) 0 ])
    | Some labels, _, _ when longest <> None && List.exists has_fields patterns ->
        [ kind (Fields { several }) ~holds:(List.map snd labels) ]
    | _, Some _, Some _ when writes_keys && written_rows c part <> None ->
        let rows = Option.value (written_rows c part) ~default:[] in
        [ kind (Rows (List.map fst rows)) ~holds:(List.map snd rows) ]
    | _, Some longest, Some (key, value) ->
        List.init (longest + 2) (fun length ->
            let test = Length { count = length; more = length > longest; others = writes_keys } in
            kind test ~holds:(List.concat (List.init length (fun _ -> [ key; value ]))))
    | _ -> of_other ()
  in
  let of_literal part test = { part; test; holds = [] } in
  let literal = function
    | A_text text -> of_literal Text (Written_out text)
    | A_number { text; is_whole } -> of_literal (if is_whole then Int else Number) (Written_out text)
    | A_choice { number; _ } as one -> of_literal (general one) (Choice_number number)
  in
  let rec of_type t =
    match exact c t with
    | Some_of (_, _, numbers) ->
        let is_there kind = match kind.test with Choice_number number -> List.mem number numbers | _ -> false in
        List.filter is_there (of_part (settled c t))
    | Joined all when List.exists is_some_of all -> List.concat_map of_type all
    | _ -> List.concat_map of_part (parts c t)
  in
  match exact c t with
  | Literal one -> [ literal one ]
  | Written_map (_ :: _) when writes_keys -> of_part t
  | Joined all when all <> [] && List.for_all is_literal all ->
      List.filter_map (function Literal one -> Some (literal one) | _ -> None) all
  | _ -> of_type t

(** The patterns for what is inside, if the pattern takes this kind of value. *)
let rec inside c (pattern : pattern option) kind : line option =
  let all = List.map (fun _ -> None) kind.holds in
  let when_ fits = if fits then Some all else None in
  let is_type id = function Named (other, _) -> other = id | _ -> false in
  match pattern with
  | None -> Some all
  | Some p when takes_all p -> Some all
  | Some p when of_type c p <> None -> (
      match of_type c p with
      | Some (id, pattern) when match settled c kind.part with Named (other, _) -> other = id | _ -> false ->
          inside c (Some pattern) kind
      | _ -> ( match on_core c kind.part p with { takes = Map_is _; _ } as p -> inside c (Some p) kind | _ -> None))
  | Some p -> (
      let p = on_core c kind.part p in
      match p.takes with
      | Any | Named_as _ -> Some all
      | _ when is_open kind.part -> None
      | Is_number n -> when_ (base c kind.part <> Text && kind.test = Written_out (Number.show n))
      | Is_text text -> when_ (base c kind.part = Text && kind.test = Written_out text)
      | Choice_is (path, inside) -> (
          match Program.find c.program path with
          | Some (Choice { is; _ }) when kind.test = Choice_number is.number && is_type is.of_type (base c kind.part) ->
              Some (if kind.holds = [] then [] else [ inside ])
          | _ -> None)
      | Map_is { slots; others } -> (
          let count = List.length slots in
          match kind.test with
          | Fields { several } ->
              let fields = Option.value (record_of c kind.part) ~default:[] in
              let is_there = function At_field name, _ -> List.mem_assoc name.name fields | _ -> false in
              let of_field (field, _) =
                List.find_map (function At_field name, p when name.name = field -> Some p | _ -> None) slots
              in
              if List.for_all is_there slots && ((not several) || others <> None_left || count = List.length fields)
              then Some (List.map of_field fields)
              else None
          | Mixture { labels; keys; count = more; several; _ } ->
              let fields, rows = List.partition (function At_field _, _ -> true | _ -> false) slots in
              let find is_it = Option.map snd (List.find_opt is_it slots) in
              let field name = find (function At_field other, _ -> other.name = name | _ -> false) in
              let left = List.length keys - List.length rows + more in
              let is_there = function
                | At_field name, _ -> List.mem name.name labels
                (* If any other key that is written out is there, is never sure. *)
                | slot -> List.exists (fun key -> is_key key slot) keys
              in
              let is_whole = left = 0 && (List.length fields = List.length labels || not several) in
              if List.for_all is_there slots && left >= 0 && (others <> None_left || is_whole) then
                Some
                  (List.map field labels
                  @ List.map (fun key -> find (is_key key)) keys
                  @ List.init (2 * more) (fun _ -> None))
              else None
          | Rows keys ->
              let is_there slot = List.exists (fun key -> is_key key slot) keys in
              if List.for_all is_there slots && (others <> None_left || count = List.length keys) then
                Some (List.map (fun key -> Option.map snd (List.find_opt (is_key key) slots)) keys)
              else None
          (* If a key that is written out is there, is never sure. *)
          | Length { count = length; _ } when slots = [] && (length = 0 || others <> None_left) ->
              Some (List.init (2 * length) (fun _ -> None))
          | _ -> None))

let rec split count = function
  | x :: rest when count > 0 ->
      let a, b = split (count - 1) rest in
      (x :: a, b)
  | rest -> ([], rest)

let show_kind c kind held =
  let quoted t = Show.quoted c (Show.letters ()) t in
  let with_fields whole names held =
    let field at name =
      match List.nth_opt held at with
      | None | Some "_" -> None
      | Some text -> Some (if name = core then text else Printf.sprintf "%s in `%s`" text name)
    in
    match List.filter_map Fun.id (List.mapi field names) with
    | [] -> whole
    | fields -> Printf.sprintf "%s with %s" whole (String.concat " and " fields)
  in
  match (kind.test, base c kind.part) with
  | Choice_number number, Named (id, _) -> (
      let choice =
        Must.at (Program.choices_of (type_named c id).is.definition) number ~why:"a choice is one of its type"
      in
      let name = choice.name.name in
      match held with
      | [] | [ "_" ] -> Printf.sprintf "`%s`" name
      | held -> Printf.sprintf "`%s` with %s in it" name (String.concat " and " held))
  | Length { count = 0; _ }, _ -> "an empty map"
  | Length { count = 1; more = false; others }, _ -> if others then "a map with another key" else "a map with 1 key"
  | Length { count; more; others }, _ ->
      Printf.sprintf "a map with %d%s%s keys" count (if more then " or more" else "") (if others then " other" else "")
  | Mixture { labels; count = 0; _ }, _ -> with_fields (quoted kind.part) labels held
  | Mixture { count; more; _ }, _ ->
      Printf.sprintf "%s with %d%s other %s" (quoted kind.part) count
        (if more then " or more" else "")
        (if count = 1 then "key" else "keys")
  | Fields _, _ -> with_fields (quoted kind.part) (List.map fst (Option.value (record_of c kind.part) ~default:[])) held
  | Rows keys, _ ->
      "a map with only " ^ String.concat " and " (List.map (fun key -> "`" ^ Show.literal c key ^ "`") keys)
  | Written_out text, Text -> Printf.sprintf "`\"%s\"`" text
  | Written_out text, _ -> Printf.sprintf "`%s`" text
  | Whole, _ -> "an `Int`"
  | Other _, (Number | Some_number) -> "a number that isn't whole"
  | Other true, _ -> "any other " ^ quoted kind.part
  | _, (Unknown _ | Any) -> "every value"
  | _ -> quoted kind.part

let first_of (line : line) = Must.first line ~why:"every line has a pattern for each value"

let rec missing c (lines : line list) types =
  match types with
  | [] -> if lines = [] then Some [] else None
  | first :: rest when List.for_all (fun line -> is_all (first_of line)) lines -> (
      (* Nothing looks at this value. Looking into it may never end, if a type holds itself. *)
      match kinds c [] first with
      | [] -> None
      | kind :: _ ->
          let shown = show_kind c kind (List.map (fun _ -> "_") kind.holds) in
          Option.map (List.cons shown) (missing c (List.map (List.drop 1) lines) rest))
  | first :: rest ->
      let column = List.map first_of lines in
      let of_kind kind =
        (* Which patterns take an unknown value is only known in a call. *)
        if is_open kind.part then None
        else
          let left =
            List.filter_map
              (fun line -> Option.map (fun all -> all @ List.drop 1 line) (inside c (first_of line) kind))
              lines
          in
          let count = List.length kind.holds in
          let show missing =
            let held, after = split count missing in
            let looks_inside line = List.exists (fun p -> not (is_all p)) (fst (split count line)) in
            let held = if List.exists looks_inside left then held else List.map (fun _ -> "_") held in
            show_kind c kind held :: after
          in
          Option.map show (missing c left (kind.holds @ rest))
      in
      List.find_map of_kind (kinds c column first)

let rec both_take c (a : line) (b : line) types =
  match (a, b, types) with
  | p :: a, q :: b, t :: rest when is_all p && is_all q -> kinds c [] t <> [] && both_take c a b rest
  | (Some { takes = Map_is x; _ } as p) :: a, (Some { takes = Map_is y; _ } as q) :: b, t :: rest
    when List.exists is_written (x.slots @ y.slots) ->
      let overlap part =
        let fields, _ = List.partition (function At_field _, _ -> true | _ -> false) x.slots in
        let same = function
          | At_field name, p -> (
              let is_it = function At_field other, _ -> other.name = name.name | _ -> false in
              match (List.find_opt is_it y.slots, record_of c part) with
              | Some (_, q), Some labels ->
                  let held = Option.value (List.assoc_opt name.name labels) ~default:Any in
                  both_take c [ Some p ] [ Some q ] [ held ]
              | _ -> true)
          | _ -> true
        in
        let only_keys = List.filter (function At_field _, _ -> false | _ -> true) in
        match map_of c part with
        | None -> false
        | Some (key, item) ->
            List.for_all same fields
            && maps_overlap c (only_keys x.slots, x.others) (only_keys y.slots, y.others) key item
      in
      List.exists overlap (parts c (as_map c [ p; q ] t)) && both_take c a b rest
  | p :: a, q :: b, t :: rest ->
      let of_kind kind =
        match (inside c p kind, inside c q kind) with
        | Some x, Some y -> both_take c (x @ a) (y @ b) (kind.holds @ rest)
        | _ -> false
      in
      List.exists of_kind (kinds c [ p; q ] t)
  | _ -> true

(** Whether some map has all the keys that both patterns want. *)
and maps_overlap c (xs, x_others) (ys, y_others) key item =
  let same (key, p) =
    Option.map (fun (_, q) -> (p, q)) (List.find_opt (fun (other, _) -> Program.same_key key other) ys)
  in
  let shared = List.filter_map same (List.filter is_written xs) in
  let count = List.length in
  (* A pattern without [...] has a place for only so many keys that the other one names. *)
  let has_room mine others theirs =
    let own = List.filter is_written mine in
    let more =
      List.filter
        (fun (key, _) -> not (List.exists (fun (k, _) -> Program.same_key k key) own))
        (List.filter is_written theirs)
    in
    others <> None_left || (count theirs <= count mine && count more <= count mine - count own)
  in
  let both_fit (k, p) (k', q) = both_take c [ Some k; Some p ] [ Some k'; Some q ] [ key; item ] in
  let rec in_order = function x :: xs, y :: ys -> both_fit x y && in_order (xs, ys) | _ -> true in
  let same_places =
    match (from_first xs x_others, from_first ys y_others) with Some xs, Some ys -> in_order (xs, ys) | _ -> true
  in
  same_places
  && List.for_all (fun (p, q) -> both_take c [ Some p ] [ Some q ] [ item ]) shared
  && has_room xs x_others ys && has_room ys y_others xs

(** The patterns for all keys and values in the order of the keys, if the pattern leaves out none. *)
and from_first slots others =
  let pattern takes = { from = { file = 0; start = 0; stop = 0 }; takes } in
  let slot = function
    | At_number n, p -> (pattern (Is_number n), p)
    | At_text text, p -> (pattern (Is_text text), p)
    | At_field name, p -> (pattern (Is_text name.name), p)
  in
  let in_order (a, _) (b, _) =
    match (a, b) with
    | At_number a, At_number b -> Q.compare a b
    | At_text a, At_text b -> compare a b
    | At_number _, _ -> -1
    | _ -> 1
  in
  if others = None_left && List.for_all is_written slots then Some (List.map slot (List.sort in_order slots)) else None

(** Keep the whole value in scope. Coverage already distinguishes nominal types, choice numbers and literals.
    A pattern on the core of a product must leave the enclosing product intact. *)
let narrow c (p : pattern) t =
  let one kind =
    if is_open kind.part then Some kind.part
    else
      match inside c (Some p) kind with
      | None -> None
      | Some _ -> (
          match (kind.test, kind.part) with
          | Choice_number number, Named (id, inputs) when Program.choices_of (type_named c id).is.definition <> [] ->
              Some (Some_of (id, inputs, [ number ]))
          | Written_out _, (Number | Some_number | Int | Text) ->
              Some (Option.fold (literal c (Some p)) ~none:kind.part ~some:(fun value -> Literal value))
          | _ -> Some kind.part)
  in
  match p.takes with
  | Any | Named_as _ | Map_is _ -> t
  | Choice_is _ | Is_number _ | Is_text _ -> join c (List.filter_map one (kinds c [ Some p ] t))

let left c lines t =
  let is_left t = missing c lines [ t ] <> None in
  let of_type id inputs numbers =
    match List.filter (fun number -> is_left (Some_of (id, inputs, [ number ]))) numbers with
    | [] -> Never
    | numbers -> Some_of (id, inputs, numbers)
  in
  let of_part = function
    | t when is_open t -> t
    | Named (id, inputs) as t -> (
        match Program.choices_of (type_named c id).is.definition with
        | [] when is_left t -> t
        | [] -> Never
        | all -> (
            match of_type id inputs (List.mapi (fun number _ -> number) all) with
            | Some_of (_, _, left) when List.compare_lengths left all = 0 -> t
            | left -> left))
    | t when is_left t -> t
    | _ -> Never
  in
  let rec go t =
    match exact c t with
    | Some_of (id, inputs, numbers) -> [ of_type id inputs numbers ]
    | Literal _ | Written_map _ -> [ of_part t ]
    | Joined all when List.exists is_some_of all || List.for_all is_literal all -> List.concat_map go all
    | t -> List.map of_part (parts c t)
  in
  if lines = [] then t else if List.exists (List.for_all is_all) lines then Never else join c (go t)

let always_fits c p t = missing c [ [ Some p ] ] [ t ] = None
