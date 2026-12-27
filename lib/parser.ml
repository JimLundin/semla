(** Builds the tree of a file. Each function reads one rule of the grammar in the design document. *)

open Syntax
open Layout

(* --- what only the parser knows about the tokens, and the formatter needs *)

type body_is =
  | Arms_body
  | Held_body  (** the parts of a value, after [->] *)
  | Other_body

(** What stands after a token such as [=>] or [then], up to but not including the token [stop]. *)
type body = { opener : int; stop : int; kind : body_is }

(** A [when] or a [for], as places in the list of tokens. *)
type head = {
  start : int;
  parts : int list;  (** the [from] and the [when] of a [for] *)
  ands : int list;
  words : int list;  (** its [then], [else] and [with], as they were written *)
  stop : int;  (** the first token after it *)
}

type marks = {
  tight_before : bool array;  (** no space before this token, such as the [(] of a call *)
  tight_after : bool array;
  mutable heads : head list;
  mutable bodies : body list;
  mutable maps : body list;  (** the same for the [(] of a map *)
  mutable steps : int list;  (** the tokens that start a line in a body or in the file *)
}

type parsed = { items : item list; lexed : Lexer.t; layout : Layout.t; marks : marks }

(* --- the parser *)

(** What is allowed depends on where something stands. *)
type context = {
  after_word : bool;  (** on the same line as a [then], [else] or [with], where another [when] can't stand *)
  in_section : bool;  (** there, one of these words that starts a line belongs to the outer [when] *)
  row : row_rule;  (** the last thing that a loop does, so it can be [[key] -> value] *)
}

and row_rule =
  | No_row
  | Row_here of pattern option  (** and what stands after the [from] of the loop *)

let afresh = { after_word = false; in_section = false; row = No_row }

type t = {
  file : int;
  text : string;
  ids : int ref;
  tokens : Lexer.token array;
  layout : Layout.t;
  marks : marks;
  ending : string;  (** what is said when more was expected at the end *)
  mutable at : int;
  mutable last : int;  (** the token that was read last *)
  mutable depth : int;
  mutable context : context;
  mutable asked : int;  (** the place after the last [?], where an expression has to end *)
}

let deepest = 200

(* --- moving through the pieces *)

let piece p = p.layout.pieces.(p.at)

(** The shape of a piece further on. After the end there are only ends. *)
let ahead p steps =
  let at = p.at + steps in
  if at < Array.length p.layout.pieces then p.layout.pieces.(at).shape else End

let is p kind = ahead p 0 = Token kind
let here p = (piece p).place

let advance p =
  let piece = piece p in
  if piece.shape <> End then p.at <- p.at + 1;
  (match piece.shape with Token _ -> p.last <- piece.token | _ -> ());
  piece

let skip p = ignore (advance p)

let eat p shape =
  let found = ahead p 0 = shape in
  if found then skip p;
  found

(** From [start] to the end of the token that was read last. *)
let since p start = Source.upto start p.tokens.(p.last).place

let is_new_line piece = piece.shape = Next && piece.place.start = piece.place.stop
let is_name p steps = match ahead p steps with Token (Name _) -> true | _ -> false
let is_capital p steps = match ahead p steps with Token (Capital _) -> true | _ -> false
let is_literal p steps = match ahead p steps with Token (Number _ | Text | Raw_text _) -> true | _ -> false

(** The shape after the bracket that closes the one that is [steps] further on. *)
let after_partner p steps =
  let partner = p.layout.partner.(p.layout.pieces.(p.at + steps).token) in
  let rec find steps =
    match p.layout.pieces.(p.at + steps) with
    | { shape = Token kind; token; _ } when token = partner && Lexer.closes kind -> ahead p (steps + 1)
    | _ -> find (steps + 1)
  in
  find (steps + 1)

let unexpected p wanted =
  let piece = piece p in
  let found =
    match piece.shape with
    | Next when is_new_line piece -> "the line ends"
    | Outdent -> "the line ends"
    | Indent -> "a new line starts"
    | End -> p.ending
    | Next -> "there is a comma"
    | Token _ -> "there is `" ^ Source.slice p.text piece.place ^ "`"
  in
  let following = if piece.shape = Next then ahead p 1 else piece.shape in
  let help =
    match following with
    | Token In -> Some "`in` only stands in a `for`; `names.contains(name)` asks if a value is there"
    | Token From -> Some "`from` only stands in a `for`, after all of its loops"
    | Token And when piece.shape = Next -> Some "a line that starts with `and` stands four spaces further in"
    | Token _ when p.asked = p.at && piece.shape <> Next ->
        Some "`?` ends an expression; give the value a name first, or put it in `( )`"
    | Token Is -> Some "only a name at the start of a step gets a value; `==` compares two values"
    | _ when p.at > 0 && p.layout.pieces.(p.at - 1).shape = Token (Name "if") ->
        Some "there is no `if`; a question is written `when count > 0 then .. else ..`"
    | Token (Then | Else | With) -> Some "a question starts with `when`, as in `when count > 0 then .. else ..`"
    | _ -> None
  in
  Diagnostic.error ?help piece.place (Printf.sprintf "expected %s, but %s" wanted found)

let expect p shape wanted = if ahead p 0 = shape then advance p else unexpected p wanted
let need p kind wanted = ignore (expect p (Token kind) wanted)

(** Reads something with other rules around it, and then goes back to the ones before. *)
let within p context read =
  let outer = p.context in
  p.context <- context;
  Fun.protect ~finally:(fun () -> p.context <- outer) read

let deeper p read =
  if p.depth >= deepest then
    Diagnostic.error (here p) "this is nested too deeply" ~help:"give a part of it a name";
  p.depth <- p.depth + 1;
  Fun.protect ~finally:(fun () -> p.depth <- p.depth - 1) read

(** Items with a new line between them, in a body. *)
let on_lines p item =
  skip p;
  let rec go items = if eat p Next then go (item () :: items) else List.rev items in
  let items = go [ item () ] in
  ignore (expect p Outdent "the end of the line");
  items

(** Items between brackets, with a comma or a new line between them. *)
let bracketed p close item =
  skip p;
  let sign = if close = Lexer.Close_round then "`)`" else if close = Close_square then "`]`" else "`>`" in
  let rec go items =
    if eat p (Token close) then List.rev items
    else if items = [] then go [ item () ]
    else
      let comma = expect p Next ("a comma, a new line or " ^ sign) in
      if is p close then
        Diagnostic.error comma.place "nothing stands after this comma" ~help:"leave it out";
      go (item () :: items)
  in
  within p afresh (fun () -> go [])

let tight_before p (piece : Layout.piece) = p.marks.tight_before.(piece.token) <- true
let tight_after p (piece : Layout.piece) = p.marks.tight_after.(piece.token) <- true

(** Remembers what stands after an opener such as [=>], from where [read] starts to where it ends. *)
let body_after p opener kind read =
  let result = read () in
  p.marks.bodies <- { opener; stop = p.last + 1; kind } :: p.marks.bodies;
  result

let name p wanted : name =
  match ahead p 0 with
  | Token (Name name) -> { name; at = (advance p).place }
  | _ -> unexpected p wanted

let capital p wanted : name =
  match ahead p 0 with
  | Token (Capital name) -> { name; at = (advance p).place }
  | _ -> unexpected p wanted

(** [Drink], or [stock.Item]. *)
let path p wanted =
  if is_name p 0 && ahead p 1 = Token Dot then (
    let file = name p wanted in
    skip p;
    { from = Some file; name = capital p "a name that starts with a capital" })
  else { from = None; name = capital p wanted }

(* --- looking ahead *)

(** Whether an arm or a function starts here. *)
let at_arm p = match ahead p 0 with Token _ -> arm_ahead p.tokens (piece p).token | _ -> false

(** Whether one of the first is found on this line, outside of brackets, before one of the others. *)
let finds p first others =
  let rec go at depth =
    match p.layout.pieces.(at).shape with
    | Next | Indent | Outdent | End when depth = 0 -> false
    | End -> false
    | Token kind when depth = 0 && kind = first -> true
    | Token kind when depth = 0 && List.mem kind others -> false
    | Token kind when Lexer.opens kind -> go (at + 1) (depth + 1)
    | Token kind when Lexer.closes kind -> depth > 0 && go (at + 1) (depth - 1)
    | _ -> go (at + 1) depth
  in
  go p.at 0

(** Whether this gives a value a name, or takes it apart: [pattern = ..]. *)
let at_binding p = finds p Is [ Gives; When; For; Then; Else; With; And; Or; In; From ]

let at_loop p = finds p In [ Gives; When; For; Then; Else; With; And; Or; Is; From ]

(** Whether [[key] ->] comes, [steps] further on. *)
let at_key p steps = ahead p steps = Token Open_square && after_partner p steps = Token Holds

(** Whether [name ->] or [style.fill ->] comes. *)
let rec at_field p steps =
  is_name p steps
  && (ahead p (steps + 1) = Token Holds || (ahead p (steps + 1) = Token Dot && at_field p (steps + 2)))

(** Whether [[key] -> value] or ["tea" -> value] comes. *)
let at_row p steps =
  at_key p steps
  || (is_literal p steps && ahead p (steps + 1) = Token Holds)
  || (ahead p steps = Token Minus && is_literal p (steps + 1) && ahead p (steps + 2) = Token Holds)

let at_part p steps =
  at_row p steps || at_field p steps || List.mem (ahead p steps) [ Token Rest; Token For ]

(** Whether [Cash ->] or [stock.Item ->] comes. *)
let at_made p =
  (is_capital p 0 && ahead p 1 = Token Holds)
  || (is_name p 0 && ahead p 1 = Token Dot && is_capital p 2 && ahead p 3 = Token Holds)

(** Whether [( )] holds the keys of a map, and not several values. *)
let at_map p = ahead p 1 = Token Rest || at_row p 1 || at_field p 1

(* --- texts *)

(** Where the signs of a text start and stop, without its quotes. *)
let inside (kind : Lexer.kind) (place : place) =
  match kind with
  | Raw_text hashes -> (place.start + hashes + 2, place.stop - hashes - 1)
  | _ -> (place.start + 1, place.stop - 1)

let sign_at p at : place = { file = p.file; start = at; stop = at + 1 }

let escaped p at =
  match p.text.[at + 1] with
  | 'n' -> '\n'
  | 't' -> '\t'
  | ('"' | '\\') as c -> c
  | _ ->
      Diagnostic.error
        { file = p.file; start = at; stop = at + 2 }
        "this sign has no meaning after `\\`" ~help:"`\\n`, `\\t`, `\\\"` and `\\\\` have; `\\\\` writes a single `\\`"

(** Where the value ends that starts at [at], and whether it is written as data. *)
let hole_end p at stop =
  let rec go here =
    if here >= stop then
      Diagnostic.error (sign_at p (at - 1)) "this `{` is never closed" ~help:"a brace in a text is written twice, `{{`"
    else
      match p.text.[here] with
      | '}' -> (here, here)
      | ':' when here + 2 < stop && String.sub p.text here 3 = ":?}" -> (here, here + 2)
      | ('?' | '!' | '"' | '{') as c ->
          Diagnostic.error (sign_at p here)
            (Printf.sprintf "`%c` can't stand in the braces of a text" c)
            ~help:"give the value a name first"
      | _ -> go (here + 1)
  in
  go at

(* --- types *)

let rec ty p : ty =
  deeper p @@ fun () ->
  let start = here p in
  if is p Open_round && after_partner p 0 = Token Gives && not (at_map p) then (
    let takes = bracketed p Close_round (fun () -> ty p) in
    (match takes with
    | [ { is = Function _; _ } ] | [] | _ :: _ :: _ -> ()
    | [ _ ] ->
        Diagnostic.error (since p start) "one parameter needs no brackets" ~help:"write it as `This => Number`");
    signature p start takes)
  else
    let whole = map_type p in
    if is p Gives then signature p start [ whole ] else whole

and signature p start takes : ty =
  need p Gives "`=>`";
  let gives = ty p in
  let fails = if eat p (Token Question) then Some (ty p) else None in
  let effect_ () = name p "an effect, such as `file`" in
  let rec more found = if eat p (Token Ampersand) then more (effect_ () :: found) else List.rev found in
  let reaches = if eat p (Token Bang) then more [ effect_ () ] else [] in
  { place = since p start; is = Function { takes; gives; fails; reaches } }

(** [[String] -> Int]. A type of a pattern is read with this one, because [=>] ends it. *)
and map_type p : ty =
  let start = here p in
  if at_key p 0 then
    let key = key_type p in
    { place = since p start; is = Product [ Keys (key, map_type p) ] }
  else
    let whole = either p in
    if is p Holds then bare_key p whole.place else whole

and bare_key : 'a. t -> place -> 'a =
 fun p place ->
  let key = Source.slice p.text place in
  Diagnostic.error place "a type that is the key of a map stands in `[ ]`" ~help:(Printf.sprintf "write `[%s] -> ..`" key)

and key_type p =
  skip p;
  let key = within p afresh (fun () -> ty p) in
  need p Close_square "`]`";
  need p Holds "`->`";
  key

and either p : ty =
  let start = here p in
  let first = simple p in
  if is p Bar then (
    let rec more found = if eat p (Token Bar) then more (simple p :: found) else List.rev found in
    let all = more [ first ] in
    { place = since p start; is = Either all })
  else first

and simple p : ty =
  let start = here p in
  let named is : ty = { place = since p start; is } in
  match ahead p 0 with
  | Token Open_round when ahead p 1 = Token Close_round || at_map p || ahead p 1 = Token Private ->
      named (Product (bracketed p Close_round (fun () -> row p)))
  | Token Open_round ->
      skip p;
      let inside = within p afresh (fun () -> ty p) in
      (match inside.is with
      | Function _ -> ()
      | _ -> Diagnostic.error inside.place "a type stands in `( )` only if it is that of a function");
      need p Close_round "`)`";
      { inside with place = since p start }
  | _ -> (
      let path = path p "a type" in
      if is p Less then
        Diagnostic.error (here p) "types with open types, such as `Pair<T>`, aren't built yet";
      if is p Ampersand then Diagnostic.error (here p) "`&` between types isn't built yet";
      match path with
      | { from = None; name = { name = "Int"; _ } } -> named Int
      | { from = None; name = { name = "Number"; _ } } -> named Number
      | { from = None; name = { name = "String"; _ } } -> named String
      | _ -> named (Named path))

(** What a name is bound to: [-> ..] is what it holds, and [<-] stands before its choices. *)
and holds p whole : ty =
  let start = here p in
  match ahead p 0 with
  | Token Holds when ahead p 1 = Indent ->
      let opener = (advance p).token in
      let rows = body_after p opener Other_body (fun () -> on_lines p (fun () -> row p ~of_:whole)) in
      { place = since p start; is = Product rows }
  | Token Holds ->
      skip p;
      ty p
  | Token One_of ->
      let opener = (advance p).token in
      if ahead p 0 <> Indent then
        Diagnostic.error (here p) "after `<-` stand choices, each on a line of its own"
          ~help:(Printf.sprintf "write `%s -> ..` for what it holds" whole);
      let choices = body_after p opener Other_body (fun () -> on_lines p (fun () -> choice_of p whole)) in
      { place = since p start; is = Choices choices }
  | Token Colon ->
      Diagnostic.error (here p) "`:` only says what type something has"
        ~help:(Printf.sprintf "write `%s ->` for what it holds, or `%s <-` and its choices on the lines below" whole whole)
  | _ -> unexpected p (Printf.sprintf "`->` or `<-` after `%s`" whole)

and row ?of_ p : row =
  let is_private = eat p (Token Private) in
  if at_key p 0 then
    let key = key_type p in
    Keys (key, ty p)
  else
    match (ahead p 0, of_) with
    | Token (Name _), _ ->
        let name = name p "a field" in
        let ty = holds p name.name in
        let default = if eat p (Token Is) then Some (expression p) else None in
        Field { name; ty; default; is_private }
    | Token (Capital _), Some whole ->
        Diagnostic.error (here p)
          (Printf.sprintf "after `%s ->` stand fields and keys, and this is neither" whole)
          ~help:(Printf.sprintf "write `%s <-` if it is one of these lines; a field starts with a small letter" whole)
    | _ -> unexpected p "a field, such as `count -> Int`"

and choice_of p whole : choice =
  match ahead p 0 with
  | Token (Name _ | Open_square | Private) when at_key p 0 || ahead p 1 <> Token Is ->
      Diagnostic.error (here p)
        (Printf.sprintf "after `%s <-` stand choices, and this is a field or a key" whole)
        ~help:(Printf.sprintf "write `%s ->` if it has all of these lines; a choice starts with a capital" whole)
  | Token (Capital ("Int" | "Number" | "String")) ->
      Diagnostic.error (here p) "a choice is a new name, and this is a type" ~help:"write `Text -> String`, for example"
  | _ ->
      let name = capital p "a choice, which starts with a capital" in
      let has_more = match ahead p 0 with Next | Outdent -> false | _ -> true in
      { name; holds = (if has_more then Some (holds p name.name) else None) }

(* --- patterns *)

and pattern p : pattern =
  deeper p @@ fun () ->
  let start = here p in
  let made takes = { from = since p start; takes } in
  match ahead p 0 with
  | Token (Name word) when ahead p 1 <> Token Dot ->
      let name = name p "a name" in
      let ty = if eat p (Token Colon) then Some (map_type p) else None in
      made (if word = "_" then Any ty else Named_as (name, ty))
  | Token (Name _ | Capital _) ->
      let path = path p "a choice" in
      made (Choice_is (path, if eat p (Token Holds) then Some (pattern p) else None))
  | Token Open_round -> made (map_pattern p)
  | Token Open_square ->
      Diagnostic.error start "`[ ]` only stands around a key"
        ~help:"a map is taken apart as it is written, `([key] -> item, ...rest)`"
  | _ -> made (match literal p "a pattern" with At_number n -> Is_number n | At_text s -> Is_text s | _ -> Any None)

(** A number or a text that is written out. *)
and literal p wanted : key_pattern =
  match ahead p 0 with
  | Token (Number n) ->
      skip p;
      At_number (Q.of_string n)
  | Token Minus -> (
      let minus = advance p in
      tight_after p minus;
      match ahead p 0 with
      | Token (Number n) ->
          skip p;
          At_number (Q.neg (Q.of_string n))
      | _ -> unexpected p "a number")
  | Token ((Text | Raw_text _) as kind) -> (
      let place = (advance p).place in
      match text_pieces p kind place with
      | [] -> At_text ""
      | [ Plain text ] -> At_text text
      | _ ->
          Diagnostic.error place "a pattern can't have values in a text" ~help:"a real brace is written twice, `{{`")
  | _ -> unexpected p wanted

and map_pattern p =
  let others = ref None_left in
  let slot () =
    if !others <> None_left then
      Diagnostic.error (here p) "nothing can stand after `...` in a pattern" ~help:"put the rest last";
    if eat p (Token Rest) then (
      others := if is_name p 0 then Kept (name p "a name") else Ignored;
      None)
    else
      let key =
        match ahead p 0 with
        | Token (Name _) when ahead p 1 = Token Holds -> At_field (name p "a field")
        | Token Open_square ->
            skip p;
            let key = within p afresh (fun () -> pattern p) in
            need p Close_square "`]`";
            First key
        | Token (Name _ | Capital _ | Open_round) ->
            Diagnostic.error (here p) "every part of a map has a key"
              ~help:"write `(before -> a)` for a field, and `([key] -> item, ...)` for the first of the keys"
        | _ -> literal p "a key"
      in
      need p Holds "`->`";
      Some (key, pattern p)
  in
  let slots = List.filter_map Fun.id (bracketed p Close_round slot) in
  Map_is { slots; others = !others }

(* --- making expressions *)

and make p start it =
  let id = !(p.ids) in
  incr p.ids;
  { id; place = since p start; it }

and text_pieces p kind place =
  let start, stop = inside kind place in
  match kind with
  | Raw_text _ -> [ Plain (String.sub p.text start (stop - start)) ]
  | _ ->
      let plain = Buffer.create 16 in
      let flush pieces =
        let text = Buffer.contents plain in
        Buffer.clear plain;
        if text = "" then pieces else Plain text :: pieces
      in
      let rec go at pieces =
        let is_double c = at + 1 < stop && p.text.[at + 1] = c in
        let add c by =
          Buffer.add_char plain c;
          go (at + by) pieces
        in
        if at >= stop then List.rev (flush pieces)
        else
          match p.text.[at] with
          | '\\' -> add (escaped p at) 2
          | ('{' | '}') as c when is_double c -> add c 2
          | '}' ->
              Diagnostic.error (sign_at p at) "this `}` closes nothing" ~help:"a brace in a text is written twice, `}}`"
          | '{' ->
              let last, brace = hole_end p (at + 1) stop in
              let value = hole p (at + 1) last in
              go (brace + 1) (Hole { value; as_data = brace > last } :: flush pieces)
          | c -> add c 1
      in
      go start []

(** The value in the braces of a text. *)
and hole p start stop =
  let lexed = Lexer.read_part ~file:p.file p.text start stop in
  if lexed.tokens = [||] then
    Diagnostic.error { file = p.file; start = start - 1; stop = stop + 1 } "nothing stands in these braces"
      ~help:"a brace in a text is written twice, `{{`";
  let inner = start_of ~file:p.file ~ids:p.ids ~ending:"there is `}`" p.text lexed ~stop in
  let value = expression inner in
  if ahead inner 0 <> End then unexpected inner "`}`" else value

and start_of ~file ~ids ~ending text (lexed : Lexer.t) ~stop =
  let count = Array.length lexed.tokens in
  let marks =
    { tight_before = Array.make count false; tight_after = Array.make count false; heads = []; bodies = []; maps = []; steps = [] }
  in
  let layout = Layout.arrange text ~stop lexed.tokens in
  { file; text; ids; tokens = lexed.tokens; layout; marks; ending; at = 0; last = 0; depth = 0; context = afresh; asked = -1 }

(* --- expressions *)

and expression p =
  deeper p @@ fun () ->
  match ahead p 0 with
  | Token When -> when_ p
  | Token For -> for_ p
  | _ when at_arm p -> function_ p
  | _ -> steps p

(** Tests with [and] between them. *)
and steps p =
  let start = here p in
  let rec go left = if is p And then (skip p; go (make p start (And (left, test p)))) else left in
  go (test p)

(** Nothing can follow a [?], also when it stands deeper in, as in [a - b\[c\] or None?]. *)
and has_ended p = p.asked = p.at

and test p =
  let start = here p in
  let asked value = if is p Question && not (has_ended p) then question p value else value in
  let rec go left =
    if is p Or && not (has_ended p) then (
      skip p;
      go (make p start (Or (left, asked (maybe p)))))
    else left
  in
  go (asked (maybe p))

(** Reads the [?] after a value. Data becomes the reason of a failure, and anything else passes its own on. *)
and question p value =
  let rec is_data value =
    match value.it with
    | Number _ | Text _ | Name _ | Make _ | Record _ | Access _ | Negate _ | Function _ | Calculate _ | Up_to _ -> true
    | Block _ -> is_data value
    | _ -> false
  in
  let mark = advance p in
  tight_before p mark;
  p.asked <- p.at;
  make p value.place (if is_data value then Fail value else Pass value)

and maybe p =
  let start = here p in
  if eat p (Token Not) then
    let value = compare_ p in
    make p start (Not value)
  else compare_ p

and compare_ p =
  let start = here p in
  let left = side p in
  let sign () =
    match ahead p 0 with
    | _ when has_ended p -> None
    | Token Equal -> Some Equal
    | Token Not_equal -> Some Not_equal
    | Token Less -> Some Less
    | Token Greater -> Some Greater
    | Token Less_or_equal -> Some Less_or_equal
    | Token Greater_or_equal -> Some Greater_or_equal
    | Token One_of ->
        Diagnostic.error (here p) "`<-` only stands after the name of a type with choices"
          ~help:"a comparison with a number below 0 is written `a < -1`"
    | _ -> None
  in
  match sign () with
  | None -> left
  | Some sign_ ->
      skip p;
      let right = side p in
      if sign () <> None then
        Diagnostic.error (here p) "a comparison has two sides" ~help:"write `a < b and b < c`";
      make p start (Compare (sign_, left, right))

and side p =
  let start = here p in
  if at_made p then made p
  else
    let left = sum p in
    if is p Up_to && not (has_ended p) then (
      skip p;
      let right = sum p in
      make p start (Up_to (left, right)))
    else left

(** [Cash -> 5], or with fields and keys, in [( )] or on lines further in. *)
and made p =
  let start = here p in
  let path = path p "a type or a choice" in
  let opener = (piece p).token in
  need p Holds "`->`";
  let value =
    match ahead p 0 with
    | Indent -> held_lines p opener
    | Token (When | For) -> held_here p opener (fun () -> expression p)
    | _ -> held_here p opener (fun () -> if at_made p then made p else sum p)
  in
  make p start (Make (path, Some value))

(** What a name holds, on the same line. The formatter may put it on lines further in, where a loop is a part. *)
and held_here p opener read =
  body_after p opener (if ahead p 0 = Token For then Held_body else Other_body) read

(** What a name holds, on lines further in: fields and keys, or one value. *)
and held_lines p opener =
  let start = p.tokens.((piece p).token).place in
  if at_part p 1 then
    match body_after p opener Held_body (fun () -> within p afresh (fun () -> on_lines p (fun () -> part p))) with
    | [ Rows loop ] -> loop
    | parts -> make p start (Record parts)
  else
    body_after p opener Other_body @@ fun () ->
    skip p;
    let value = within p afresh (fun () -> expression p) in
    if ahead p 0 = Next then
      Diagnostic.error p.tokens.((piece p).token).place "a `->` has one value, or fields and keys";
    ignore (expect p Outdent "the end of the line");
    value

(** The value of a field or a key. *)
and held p =
  let opener = (piece p).token in
  need p Holds "`->`";
  if ahead p 0 = Indent then held_lines p opener else held_here p opener (fun () -> expression p)

and sum p =
  let start = here p in
  let rec go left =
    match ahead p 0 with
    | Token ((Plus | Minus) as sign) when not (has_ended p) ->
        skip p;
        let right = product p in
        go (make p start (Calculate ((if sign = Plus then Add else Subtract), left, right)))
    | _ -> left
  in
  go (product p)

and product p =
  let start = here p in
  let rec go left =
    let operator =
      match ahead p 0 with
      | Token Star -> Some Multiply
      | Token Slash -> Some Divide
      | Token Percent -> Some Remainder
      | _ -> None
    in
    match operator with
    | Some operator when not (has_ended p) ->
        skip p;
        let right = factor p in
        go (make p start (Calculate (operator, left, right)))
    | _ -> left
  in
  go (factor p)

(** A call, and what stands in for it after an [or]. That belongs to the call or the lookup right before it. *)
and factor p =
  let start = here p in
  if is p Minus then (
    tight_after p (advance p);
    match factor p with
    | { it = Number n; _ } -> make p start (Number (Q.neg n))
    | value -> make p start (Negate value))
  else
    let rec go left =
      if is p Or && not (has_ended p) then (
        skip p;
        let right = if at_made p then made p else if is p Minus then factor p else call p in
        let right = if is p Question && not (has_ended p) then question p right else right in
        go (make p start (Or (left, right))))
      else left
    in
    match call p with ({ it = Call _ | Lookup _; _ } as first) when not (is_grouped p first) -> go first | first -> first

(** Whether brackets stand around this value and nothing else. *)
and is_grouped p value =
  let last = p.tokens.(p.last) in
  last.kind = Close_round && p.tokens.(p.layout.partner.(p.last)).place.start = value.place.start

and call p =
  let start = here p in
  let rec go value =
    let next = piece p in
    match next.shape with
    | Token Dot ->
        skip p;
        let name = name p "a name after the dot" in
        go (make p start (Access (value, name)))
    | Token (Open_round | Bang) ->
        (match value.it with
        | Make (path, None) ->
            Diagnostic.error next.place
              (Printf.sprintf "`%s` is no function" path.name.name)
              ~help:(Printf.sprintf "write `%s -> ..` to make a value" path.name.name)
        | _ -> ());
        tight_before p next;
        let reaches = eat p (Token Bang) in
        if not (is p Open_round) then unexpected p "`(` after `!`";
        tight_before p (piece p);
        let args = bracketed p Close_round (fun () -> argument p) in
        go (make p start (Call { f = value; reaches; args }))
    | Token Open_square ->
        tight_before p next;
        skip p;
        let key = within p afresh (fun () -> expression p) in
        need p Close_square "`]`";
        go (make p start (Lookup (value, key)))
    | _ -> value
  in
  go (value_of p)

and argument p =
  if at_field p 0 || at_row p 0 then
    Diagnostic.error (here p) "a function takes its values in order, without names"
      ~help:"put a map in `( )` of its own, `f((name -> 5))`";
  if is p Rest then Diagnostic.error (here p) "`...` stands in a map, and not in a call";
  expression p

and value_of p =
  let start = here p in
  let here_is it =
    skip p;
    make p start it
  in
  match ahead p 0 with
  | Token (Number n) -> here_is (Number (Q.of_string n))
  | Token ((Text | Raw_text _) as kind) ->
      let place = (advance p).place in
      make p start (Text (text_pieces p kind place))
  | Token (Name "_") ->
      Diagnostic.error start "`_` has no value"
        ~help:"it only stands in a pattern, and takes any value without naming it"
  | Token (Name _) when ahead p 1 = Token Dot && is_capital p 2 -> choice_value p start
  | Token (Name name) -> here_is (Name name)
  | Token (Capital _) -> choice_value p start
  | Token Open_round -> round p
  | Token Open_square ->
      Diagnostic.error start "`[ ]` only stands around a key" ~help:"write a map as `(\"tea\" -> 5, [name] -> 3)`"
  | Token Open_curly ->
      Diagnostic.error start "braces only stand in a text" ~help:"write arms on lines further in, and a map in `( )`"
  | Token When ->
      Diagnostic.error start "a `when` can't stand here" ~help:"put it in `( )`, or give it a name first"
  | Token For -> Diagnostic.error start "a `for` can't stand here" ~help:"give it a name first"
  | _ -> unexpected p "a value"

and choice_value p start =
  let path = path p "a choice" in
  if is p Holds then
    Diagnostic.error (since p start)
      (Printf.sprintf "`%s -> ..` stands in `( )` here" path.name.name)
      ~help:"what it holds goes on to the end, so nothing can stand before or after it";
  make p start (Make (path, None))

(** [(a + b)], or a map such as [(name -> "nut", count -> 3)]. *)
and round p =
  let start = here p in
  if ahead p 1 = Token Close_round || at_part p 1 then (
    let opener = (piece p).token in
    let parts = bracketed p Close_round (fun () -> part p) in
    p.marks.maps <- { opener; stop = p.last; kind = Held_body } :: p.marks.maps;
    match parts with
    | [ Rows loop ] -> loop
    | parts -> make p start (Record parts))
  else (
    skip p;
    let value = within p afresh (fun () -> expression p) in
    if ahead p 0 = Next then
      Diagnostic.error value.place "every part in `( )` needs a name or a key"
        ~help:"write `(x -> 1, y -> 2)`, or `(\"tea\" -> 1, \"nut\" -> 2)`";
    need p Close_round "`)`";
    (* With the brackets, so that an error about it shows all of it. *)
    { value with place = since p start })

and part p : part =
  match ahead p 0 with
  | Token Rest ->
      skip p;
      Spread (expression p)
  | Token For -> Rows (expression p)
  | _ when at_field p 0 ->
      let rec names found =
        let found = name p "a field" :: found in
        if eat p (Token Dot) then names found else List.rev found
      in
      let names = names [] in
      Field_is (names, held p)
  | _ when at_row p 0 ->
      let key, value = key_and_value p in
      Key_is (key, value)
  | _ ->
      let value = expression p in
      Diagnostic.error value.place "every part in `( )` needs a name or a key"
        ~help:"write `(x -> 1, y -> 2)`, or `(\"tea\" -> 1, \"nut\" -> 2)`"

(** [[key] -> value], or with a key that is written out. *)
and key_and_value p =
  let start = here p in
  let key =
    if is p Open_square then (
      skip p;
      let key = within p afresh (fun () -> expression p) in
      need p Close_square "`]`";
      key)
    else
      match literal p "a key" with
      | At_number n -> make p start (Number n)
      | At_text text -> make p start (Text [ Plain text ])
      | _ -> unexpected p "a key"
  in
  (key, held p)

(** What stands after [from] in the loop that a row is for. *)
and so_far_here p = match p.context.row with Row_here names -> names | No_row -> None

(** An expression, or a row where a loop gives one. *)
and result p =
  let start = here p in
  if at_row p 0 then (
    if p.context.row = No_row then
      Diagnostic.error start "a key and a value only stand in `( )`, or after `then` and `else` in a loop"
        ~help:"put a map in `( )`";
    let key, value = key_and_value p in
    make p start (Row { key = With_key key; value; so_far = so_far_here p }))
  else if p.context.row <> No_row && at_field p 0 && ahead p 1 = Token Holds && ahead p 0 <> Token (Name "_") then (
    let name = name p "a name" in
    make p start (Row { key = With_name name; value = held p; so_far = so_far_here p }))
  else (
    (if p.context.row <> No_row then
       match (ahead p 0, ahead p 1) with
       | Token (Name "_"), Token Holds ->
           Diagnostic.error start "the key is always written out here"
             ~help:"name the key, `for [name] -> .. then [name] -> ..`"
       | _ -> ());
    expression p)

(* --- when and for *)

(** One part of a question: a test, or [pattern = test]. *)
and check p : check =
  if at_binding p then (
    let fits = pattern p in
    need p Is "`=`";
    { fits = Some fits; value = test p })
  else { fits = None; value = test p }

(** Checks with [and] between them, and the tokens of each [and]. *)
and question_parts p =
  let rec go checks ands =
    if is p And then
      let word = (advance p).token in
      go (check p :: checks) (word :: ands)
    else (List.rev checks, List.rev ands)
  in
  go [ check p ] []

and when_ p =
  let start = here p in
  let head = (advance p).token in
  if p.context.after_word then second_when p start head
  else
    let ask, ands = question_parts p in
    let branches, words = branches p head ~row:p.context.row in
    if words = [] then unexpected p "`then`, `else` or `with`";
    p.marks.heads <- { start = head; parts = []; ands; words; stop = p.last + 1 } :: p.marks.heads;
    make p start (When { ask; branches })

(** After a [then] on the same line stands only [when x then], with its arms on lines further in. *)
and second_when p start head =
  let refuse () =
    Diagnostic.error start "a second `when` can't stand on the same line"
      ~help:"start a new line further in, or put it in `( )`"
  in
  let ask, ands = question_parts p in
  let word = (piece p).token in
  if not (is p Then && ahead p 1 = Indent) then refuse ();
  skip p;
  let then_ = branch p word { afresh with row = p.context.row } in
  (match then_ with Gives _ -> refuse () | Arms _ -> ());
  p.marks.heads <- { start = head; parts = []; ands; words = [ word ]; stop = p.last + 1 } :: p.marks.heads;
  make p start (When { ask; branches = { then_ = Some then_; else_ = None; with_ = [] } })

(** The words [then], [else] and [with] that belong to the [when] or [for] at the token [head]. *)
and branches p head ~row =
  let is_ours () =
    let piece = piece p in
    let first = p.tokens.(piece.token).first in
    (not first) || ((not p.context.in_section) && ((not piece.level) || p.tokens.(head).first))
  in
  let context = { afresh with row } in
  let rec go (found : branches) words =
    let word = piece p in
    let again word_ =
      Diagnostic.error word.place (Printf.sprintf "there already is `%s` in this `%s`" word_ (Source.slice p.text p.tokens.(head).place))
    in
    let next = (word.token) :: words in
    match word.shape with
    | Token Then when is_ours () ->
        if found.then_ <> None then again "then";
        skip p;
        go { found with then_ = Some (branch p word.token context) } next
    | Token Else when is_ours () ->
        if found.else_ <> None then again "else";
        skip p;
        go { found with else_ = Some (branch p word.token context) } next
    | Token With when is_ours () ->
        if found.with_ <> [] then again "with";
        skip p;
        go { found with with_ = answers p word.token } next
    | _ -> (found, List.rev words)
  in
  go { then_ = None; else_ = None; with_ = [] } []

(** Reads what stands after a word, on the same line or further in. *)
and section : 'a. t -> context -> on_lines:(unit -> 'a) -> on_line:(unit -> 'a) -> 'a =
 fun p context ~on_lines ~on_line ->
  if ahead p 0 = Indent then within p context on_lines
  else within p { context with after_word = true; in_section = true } on_line

and branch p opener context : branch =
  let arms_ahead = if ahead p 0 = Indent then arm_ahead p.tokens (piece p).token else at_arm p in
  let single arm = match arm.choices with
    | [] -> arm
    | choices when List.for_all (fun choice -> List.length choice = 1) choices -> arm
    | _ -> Diagnostic.error arm.at "there is only one value to take here" ~help:"write one pattern without brackets"
  in
  let one () = single (arm p) in
  if arms_ahead then
    Arms
      (body_after p opener Arms_body (fun () ->
           section p context ~on_lines:(fun () -> on_lines p one) ~on_line:(fun () -> [ one () ])))
  else
    Gives
      (body_after p opener Other_body (fun () ->
           section p context
             ~on_lines:(fun () ->
               skip p;
               let value = result p in
               if ahead p 0 = Next then
                 Diagnostic.error p.tokens.((piece p).token).place
                   "only one expression can stand after `then` or `else`"
                   ~help:"for several steps, call a function or use arms";
               ignore (expect p Outdent "the end of the line");
               value)
             ~on_line:(fun () -> result p)))

and answers p opener =
  let one () = answer p in
  body_after p opener Arms_body (fun () ->
      section p afresh ~on_lines:(fun () -> on_lines p one) ~on_line:(fun () -> [ one () ]))

(** [file.read!(name) => ..]: what an effect gets for an answer. *)
and answer p : answer =
  let start = here p in
  let rest = eat p (Token Rest) in
  let first = name p "an effect, such as `file.read!(name) => ..`" in
  let effect_ =
    if eat p (Token Dot) then { library = Some first; called = name p "the name of an effect" }
    else { library = None; called = first }
  in
  tight_before p (piece p);
  need p Bang "`!` after the effect";
  if not (is p Open_round) then unexpected p "`(` after `!`";
  tight_before p (piece p);
  let takes = bracketed p Close_round (fun () -> pattern p) in
  let body = body p in
  { effect_; arm = { at = since p start; rest; choices = [ takes ]; body } }

and for_ p =
  let start = here p in
  let head = (advance p).token in
  let rec loops_ found ands =
    let found = loop p :: found in
    if is p And then
      let word = advance p in
      if is p For then
        Diagnostic.error (here p) "one `for` is enough" ~help:"write `and [i] -> item in items` for another loop"
      else if at_loop p then loops_ found (word.token :: ands)
      else Diagnostic.error word.place "a test in a loop starts with `when`"
    else (List.rev found, ands)
  in
  let loops, loop_ands = loops_ [] [] in
  (* These words may also stand on a line that starts where the loop does. *)
  let eat_word kind =
    let on_next_line = is_new_line (piece p) && ahead p 1 = Token kind in
    if on_next_line && p.tokens.(head).first && not p.context.in_section then skip p;
    if is p kind then [ (advance p).token ] else []
  in
  let ask_at = eat_word When in
  let ask, ands = if ask_at = [] then ([], []) else question_parts p in
  let from_at = eat_word From in
  let from_place = p.tokens.(p.last).place in
  let carry = if from_at = [] then None else Some (carry p) in
  if eat_word When <> [] then
    if ask_at = [] then Diagnostic.error from_place "`from` stands after the `when`, right above `then`"
    else Diagnostic.error p.tokens.(p.last).place "a loop has one `when`" ~help:"write `and` before the next test";
  if eat_word From <> [] then
    Diagnostic.error p.tokens.(p.last).place "a loop has one `from`"
      ~help:"to keep several values, use a map, `from (count -> count, sum -> sum) = ..`";
  let branches, words = branches p head ~row:(Row_here (Option.map (fun carry -> carry.names) carry)) in
  if eat_word From <> [] then
    Diagnostic.error p.tokens.(p.last).place "`from` stands above `then`, `else` and `with`";
  let is_else word = p.tokens.(word).kind = Else in
  (if ask = [] then
     let refuse word = Diagnostic.error p.tokens.(word).place "this loop has no `when`, so its `else` is never used" in
     Option.iter refuse (List.find_opt is_else words));
  if branches.then_ = None && (carry <> None || List.length loops > 1) then unexpected p "`then`";
  p.marks.heads <-
    { start = head; parts = ask_at @ from_at; ands = List.rev_append loop_ands ands; words; stop = p.last + 1 } :: p.marks.heads;
  make p start (For { loops; ask; carry; branches })

(** [total = 0], after [from]. *)
and carry p : carry =
  let names = pattern p in
  need p Is "`=`";
  let start = test p in
  (if is p And then
     let word = advance p in
     if at_loop p then Diagnostic.error word.place "a loop can't stand after `from`" ~help:"put all loops first"
     else Diagnostic.error word.place "a test stands before `from`, after `when`");
  { names; start }

and loop p =
  let key =
    let start = here p in
    match ahead p 0 with
    | Token Open_square ->
        skip p;
        let key = within p afresh (fun () -> pattern p) in
        need p Close_square "`]`";
        key
    | Token (Name "_") when ahead p 1 = Token Holds ->
        skip p;
        { from = start; takes = Any None }
    | Token (Name _ | Capital _ | Open_round) ->
        let written = pattern p in
        let text = Source.slice p.text written.from in
        if is p Holds then
          Diagnostic.error start "the key of a loop stands in `[ ]`"
            ~help:(Printf.sprintf "write `for [%s] -> ..`, as you look it up with `shelf[%s]`" text text)
        else if is p In then
          Diagnostic.error start "a loop names a key and a value"
            ~help:(Printf.sprintf "write `for _ -> %s in ..` if the key isn't needed" text)
        else unexpected p "`in`"
    | _ -> (
        match literal p "a key, such as `[name] -> count`" with
        | At_number n -> { from = since p start; takes = Is_number n }
        | At_text text -> { from = since p start; takes = Is_text text }
        | _ -> unexpected p "a key")
  in
  need p Holds "`->`";
  let item = pattern p in
  need p In "`in`";
  { key; item; source = test p }

(* --- functions *)

(** What one arm takes: a pattern, or several in [( )]. Before the [=>] of a function, [()] takes nothing. *)
and choice p ~is_function =
  let start = here p in
  let is_empty = is p Open_round && ahead p 1 = Token Close_round in
  if is p Open_round && (if is_empty then is_function else not (at_map p)) then
    match bracketed p Close_round (fun () -> pattern p) with
    | [ _ ] -> Diagnostic.error (since p start) "one parameter needs no brackets" ~help:"write it as `item => ..`"
    | takes -> takes
  else [ pattern p ]

and function_ p =
  let start = here p in
  if is p Rest then Diagnostic.error start "`...` stands before an arm, on a line further in";
  let takes = choice p ~is_function:true in
  let body = body p in
  make p start (Function [ { at = since p start; rest = false; choices = [ takes ]; body } ])

and arm p =
  let start = here p in
  let rest = eat p (Token Rest) in
  let is_effect =
    is_name p 0 && (ahead p 1 = Token Bang || (ahead p 1 = Token Dot && is_name p 2 && ahead p 3 = Token Bang))
  in
  if is_effect then Diagnostic.error (here p) "an effect is only answered after `with`";
  let rec more found =
    let found = choice p ~is_function:false :: found in
    if eat p (Token Bar) then more found else List.rev found
  in
  let choices = if rest && is p Gives then [] else more [] in
  let body = body p in
  { at = since p start; rest; choices; body }

(** Arms on lines further in, after a [=]. They are a function. *)
and arms p opener =
  let start = p.tokens.((piece p).token).place in
  let arms =
    body_after p opener Arms_body (fun () -> within p afresh (fun () -> on_lines p (fun () -> arm p)))
  in
  let counts = List.concat_map (fun arm -> List.map (fun choice -> (List.length choice, arm)) arm.choices) arms in
  (match counts with
  | (count, _) :: others ->
      let other = List.find_opt (fun (n, _) -> n <> count) others in
      Option.iter (fun (n, (arm : arm)) ->
          Diagnostic.error arm.at (Printf.sprintf "this arm takes %d, and the first one takes %d" n count)) other
  | [] -> ());
  make p start (Function arms)

(** What stands after [=>]: steps on lines further in, or one expression. *)
and body p =
  let opener = (piece p).token in
  need p Gives "`=>`";
  body_after p opener Other_body @@ fun () ->
  if ahead p 0 = Indent then (
    let context = { afresh with row = p.context.row } in
    let start = p.tokens.((piece p).token).place in
    match within p context (fun () -> on_lines p (fun () -> step p)) with
    | [ Do value ] -> value
    | steps ->
        let rec check = function
          | Do { it = Row _; place; _ } :: _ :: _ -> Diagnostic.error place "only the last line can give a row"
          | _ :: rest -> check rest
          | [] -> ()
        in
        check steps;
        make p start (Block steps))
  else if at_binding p then
    Diagnostic.error (here p) "a step with a name can't stand on the same line as `=>`"
      ~help:"put the steps on lines further in"
  else result p

and step p =
  p.marks.steps <- (piece p).token :: p.marks.steps;
  if at_binding p then (
    let pattern = pattern p in
    let opener = (piece p).token in
    need p Is "`=`";
    let value = within p afresh (fun () -> value_after_is p opener) in
    Let (pattern, if takes_all pattern then value else fitting p pattern value))
  else Do (result p)

and value_after_is p opener = if ahead p 0 = Indent then arms p opener else expression p

(** In [pattern = a or b?], each attempt gives a value that may not fit. Then the next one is tried. *)
and fitting p pattern value =
  let again it = { value with it } in
  match value.it with
  | Or (first, second) -> again (Or (fitting p pattern first, fitting p pattern second))
  | And (first, second) -> again (And (first, fitting p pattern second))
  | Pass inside -> again (Pass (fitting p pattern inside))
  | Fail _ -> value
  | _ -> make p value.place (Fits (pattern, value))

(* --- the file *)

let owner p =
  let start = here p in
  if eat p (Token Open_square) then (
    need p Close_square "`]`";
    Every_map)
  else
    match path p "a type" with
    | { from = None; name = { name = "String"; _ } } -> Every_text
    | { from = None; name = { name = "Number"; _ } } -> Every_number
    | { from = None; name = { name = "Int"; _ } } ->
        Diagnostic.error start "an `Int` has the methods of `Number`" ~help:"write `Number` here"
    | path -> Of path

(** [Type.name = ..], or [Type.priced.price = ..] to keep a trait from another file. *)
let method_ p =
  let is_private = eat p (Token Private) in
  let owner = owner p in
  tight_before p (piece p);
  need p Dot "`.`";
  let first = name p "the name of the method" in
  let trait, name = if eat p (Token Dot) then (Some first, name p "the name of a trait") else (None, first) in
  let opener = (piece p).token in
  need p Is "`=` after the name of the method";
  Method { owner; trait; name; value = value_after_is p opener; is_private }

let item p =
  let start = here p in
  p.marks.steps <- (piece p).token :: p.marks.steps;
  let made exported item = { place = since p start; exported; item } in
  let at_method steps =
    match (ahead p steps, ahead p (steps + 1), ahead p (steps + 2)) with
    | Token (Capital _), Token Dot, _ | Token Open_square, Token Close_square, Token Dot -> true
    | Token (Name _), Token Dot, _ -> true
    | _ -> false
  in
  if eat p (Token Import) then
    let name = name p "the name of a file" in
    made false (Import name)
  else if at_method 0 || is p Private then made false (method_ p)
  else
    let exported = is p Export in
    if exported && at_method 1 then
      Diagnostic.error start "a method is exported together with its type" ~help:"leave out `export`";
    if exported then skip p;
    match (ahead p 0, ahead p 1) with
    | Token (Capital _), Token Is ->
        Diagnostic.error (here p) "only a type starts with a capital"
          ~help:"write `->` or `<-` after the name of a type, or start the name with a small letter"
    | Token (Capital _), _ ->
        let name = capital p "a type" in
        if is p Less then
          Diagnostic.error (here p) "types with open types, such as `Pair<T>`, aren't built yet";
        let ty = holds p name.name in
        made exported (Type (name, ty))
    | Token (Name _), Token (Colon | Bang) -> (
        let name = name p "a name" in
        if is p Bang then tight_before p (piece p);
        let is_effect = eat p (Token Bang) in
        need p Colon "`:`";
        let ty = ty p in
        match ty.is with
        | Function signature -> made exported (if is_effect then Effect (name, signature) else Trait (name, signature))
        | _ ->
            Diagnostic.error ty.place "a trait needs the type of a function"
              ~help:"write it as `price: This => Number`; a value gets `=`, and its type is worked out")
    | Token (Name _), _ ->
        let name = name p "a name" in
        let opener = (piece p).token in
        need p Is "`=` after the name";
        let value = value_after_is p opener in
        made exported (Value (name, value))
    | _ -> unexpected p "a type, a value or an import"

(** Reads a file, or gives one error for each part of it that has one. *)
let read ~file ~ids text : (parsed, Diagnostic.t list) result =
  match
    let lexed = Lexer.read ~file text in
    (lexed, start_of ~file ~ids ~ending:"the file ends" text lexed ~stop:(String.length text))
  with
  | exception Diagnostic.Error error -> Error [ error ]
  | lexed, p ->
      let rec skip_to_next_item () =
        let next = piece p in
        let is_item = is_new_line next && p.tokens.(next.token).column = 0 in
        if not (next.shape = End || is_item) then (
          p.at <- p.at + 1;
          skip_to_next_item ())
      in
      let rec go items errors =
        if ahead p 0 = End then (List.rev items, List.rev errors)
        else
          match
            let item = item p in
            if ahead p 0 <> Next && ahead p 0 <> End then unexpected p "a new line";
            item
          with
          | item ->
              ignore (eat p Next);
              go (item :: items) errors
          | exception Diagnostic.Error error ->
              p.context <- afresh;
              skip_to_next_item ();
              ignore (eat p Next);
              go items (error :: errors)
      in
      let items, errors = go [] [] in
      if errors = [] then Ok { items; lexed; layout = p.layout; marks = p.marks } else Error errors
