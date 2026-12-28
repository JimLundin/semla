open Syntax
open Layout

(* --- what only the parser knows about the tokens, and the formatter needs *)

type body = { opener : int; stop : int }

type question = {
  start : int;
  words : int list;  (** its [then] and [else] *)
  stop : int;  (** the first token after it *)
}

type marks = {
  tight_before : bool array;  (** no space before this token, such as the [(] of a call *)
  tight_after : bool array;
  spare : bool array;  (** brackets that say nothing, as in [(line) => ..] *)
  mutable questions : question list;
  mutable bodies : body list;
}

type parsed = { items : item list; lexed : Lexer.t; layout : Layout.t; marks : marks }

(* --- the parser *)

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
  (match piece.shape with Token _ -> p.last <- piece.token | Next | End -> ());
  piece

let skip p =
  let (_ : Layout.piece) = advance p in
  ()

let eat p shape =
  let found = ahead p 0 = shape in
  if found then skip p;
  found

(** From [start] to the end of the token that was read last. *)
let since p start = Source.upto start p.tokens.(p.last).place

let is_new_line piece = piece.shape = Next && piece.place.start = piece.place.stop
let is_name p steps = match ahead p steps with Token (Name _) -> true | _ -> false
let is_capital p steps = match ahead p steps with Token (Capital _) -> true | _ -> false

(** How far it is to the bracket that closes the one that is [steps] further on. *)
let partner p steps =
  let partner = p.layout.partner.(p.layout.pieces.(p.at + steps).token) in
  let rec find steps =
    let piece = p.layout.pieces.(p.at + steps) in
    if piece.token = partner && piece.shape <> Next then steps else find (steps + 1)
  in
  find (steps + 1)

(** Whether this kind of token comes from [steps] on, outside of brackets and before the part ends. *)
let comes p kind steps =
  let rec go steps =
    match ahead p steps with
    | Next | End -> false
    | Token found when found = kind -> true
    | Token found when Lexer.opens found -> go (partner p steps + 1)
    | Token found when Lexer.closes found -> false
    | Token _ -> go (steps + 1)
  in
  go steps

(* --- errors *)

(** What to write instead of a word from the older forms of the language, or from another one. *)
let instead = function
  | "when" -> Some "a test is written `if a > b then .. else ..`, and a value is taken apart with `match x { .. }`"
  | "for" | "while" | "loop" -> Some "a map has `each`, `change`, `pick` and `fold` to go through it"
  | "in" -> Some "`names.contains(name)` asks if a value is there"
  | "impl" -> Some "methods stand after a type, as in `Shelf: .. with { shelf.sell(drink) => .. }`"
  | "let" | "var" | "const" -> Some "a name gets its value with `price = 5`"
  | "with" -> Some "the answer to an effect is an arm, as in `match price!() { n => n, Ask!(name) => 3 }`"
  | "fn" | "def" -> Some "write `double = n => n * 2`"
  | "return" -> Some "a function gives the value on its last line"
  | _ -> None

(** Two marks that are one in the older forms. *)
let old_mark p at =
  let kind at = if at >= 0 && at < Array.length p.tokens then Some p.tokens.(at).kind else None in
  match (kind at, kind (at + 1)) with
  | Some Minus, Some Greater -> Some "there is one arrow, `=>`"
  | Some Less, Some Minus -> Some "the choices of a type stand in `{ }`, as in `Size: { Small, Large }`"
  | Some Bar, Some Greater -> Some "a function is called with `double(n)`, and a method with `shelf.sell(drink)`"
  | _ -> None

let unexpected p wanted =
  let piece = piece p in
  let found =
    match piece.shape with
    | Next when is_new_line piece -> "the line ends"
    | End -> p.ending
    | Next -> "there is a comma"
    | Token _ -> "there is `" ^ Source.slice p.text piece.place ^ "`"
  in
  let word at = if at >= 0 && at < Array.length p.tokens then Source.slice p.text p.tokens.(at).place else "" in
  let last = if p.last >= 0 && p.last < Array.length p.tokens then Some p.tokens.(p.last).kind else None in
  let after_type = match last with Some (Capital _) -> true | _ -> false in
  let after_name = match last with Some (Name _) -> true | _ -> false in
  let is_token = match piece.shape with Token _ -> true | _ -> false in
  let help =
    match (instead (word p.last), old_mark p piece.token) with
    | (Some _ as help), _ -> help
    | None, (Some _ as help) when is_token -> help
    | _ when is_token && instead (word piece.token) <> None -> instead (word piece.token)
    | _ -> (
        match piece.shape with
        | Token _ when p.asked = p.at -> Some "`?` ends an expression; give the value a name first, or put it in `( )`"
        | Token Is -> Some "only a name at the start of a step gets a value; `==` compares two values"
        | Token (Then | Else) -> Some "a test starts with `if`, as in `if count > 0 then .. else ..`"
        | Token (Capital _) when after_type ->
            Some "the choices of a type stand in `{ }`, as in `Size: { Small, Large }`"
        | Token Gives -> Some "arms stand in `{ }`, as in `match n { 0 => \"none\", ... => \"some\" }`"
        | Token Bang when after_name -> Some "an effect starts with a capital, as in `Print!`"
        | Token Colon when after_name ->
            Some "a type can only stand after a name that a function takes, as in `(n: Number) => ..`"
        | Token Bar -> Some "one of several types is written `{ Number, String }`"
        | Token Percent -> Some "`a.remainder(b)` gives what is left"
        | _ -> None)
  in
  Diagnostic.error ?help piece.place (Printf.sprintf "expected %s, but %s" wanted found)

let expect p shape wanted = if ahead p 0 = shape then advance p else unexpected p wanted

let need p kind wanted =
  let (_ : Layout.piece) = expect p (Token kind) wanted in
  ()

(* --- small parts *)

let deeper p read =
  if p.depth >= deepest then Diagnostic.error (here p) "this is nested too deeply" ~help:"give a part of it a name";
  p.depth <- p.depth + 1;
  Fun.protect ~finally:(fun () -> p.depth <- p.depth - 1) read

(** Items between brackets, with a comma or a new line between them. *)
let bracketed p close item =
  skip p;
  let sign = if close = Lexer.Close_round then "`)`" else "`}`" in
  let rec go items =
    if eat p (Token close) then List.rev items
    else if items = [] then go [ item () ]
    else
      let comma = expect p Next ("a comma, a new line or " ^ sign) in
      if is p close then Diagnostic.error comma.place "nothing stands after this comma" ~help:"leave it out";
      go (item () :: items)
  in
  go []

let tight_before p (piece : Layout.piece) = p.marks.tight_before.(piece.token) <- true

(** A [?] belongs to what it stands right after. With a space between, it would be one of its own. *)
let question_mark p =
  let mark = advance p in
  if mark.token > 0 && p.tokens.(mark.token - 1).place.stop < mark.place.start then
    Diagnostic.error mark.place "a `?` stands right after what it belongs to" ~help:"write `f(n)?`, without a space";
  tight_before p mark

let tight_after p (piece : Layout.piece) = p.marks.tight_after.(piece.token) <- true

(** Reads what stands after the opener [=] or [=>] that was read last. *)
let body_after p read =
  let opener = p.last in
  let result = read () in
  p.marks.bodies <- { opener; stop = p.last + 1 } :: p.marks.bodies;
  result

let name p wanted : name =
  match ahead p 0 with Token (Name name) -> { name; at = (advance p).place } | _ -> unexpected p wanted

let capital p wanted : name =
  match ahead p 0 with Token (Capital name) -> { name; at = (advance p).place } | _ -> unexpected p wanted

(** Whether [Drink] or [stock.Item] comes, and how many pieces it has. *)
let path_length p steps =
  if is_capital p steps then 1
  else if is_name p steps && ahead p (steps + 1) = Token Dot && is_capital p (steps + 2) then 3
  else 0

(** [Drink], or [stock.Item]. *)
let path p wanted =
  if is_name p 0 && ahead p 1 = Token Dot then (
    let file = name p wanted in
    skip p;
    { from = Some file; name = capital p "a name that starts with a capital" })
  else { from = None; name = capital p wanted }

(** The dot and the name of a label. *)
let label_name p =
  let dot = expect p (Token Dot) "a label, such as `.count`" in
  tight_after p dot;
  name p "the name of a label"

let bang p after =
  tight_before p (piece p);
  need p Bang ("`!` after " ^ after)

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
      Diagnostic.error
        (sign_at p (at - 1))
        "this `{` is never closed"
        ~help:
          "no text in quotes can stand inside `{ }`, so give the value a name first; a brace that is only a sign is \
           written twice, `{{`"
    else
      match p.text.[here] with
      | '}' -> (here, here)
      | ':' when here + 2 < stop && String.sub p.text here 3 = ":?}" -> (here, here + 2)
      | ('"' | '{') as c ->
          Diagnostic.error (sign_at p here)
            (Printf.sprintf "`%c` can't stand in the braces of a text" c)
            ~help:"give the value a name first"
      | _ -> go (here + 1)
  in
  go at

(* --- types *)

(** What stands between the brackets of a type. *)
type inner = Label of label | Written_row of expr * ty | Open_row of ty | Type_of of ty

(** One arm of a match, by what it takes. *)
type match_arm = Answer of arm | Failure of arm | Asked of effect_arm

let rec ty p : ty =
  deeper p @@ fun () ->
  let start = here p in
  if not (is p Open_round) then
    let first = simple p in
    if is p Gives then signature p start [ first ] else first
  else
    let all = bracketed p Close_round (fun () -> inner p) in
    match all with
    | [] when is p Gives -> signature p start []
    | _ :: _ :: _ when is p Gives && List.exists (function Type_of _ -> true | _ -> false) all ->
        let type_of = function
          | Type_of t -> t
          | Label { name = { at; _ }; _ } | Written_row ({ place = at; _ }, _) | Open_row { place = at; _ } ->
              Diagnostic.error at "a function takes either types or one product"
                ~help:"put the product in `( )` of its own, `((.x => Int), String) => Int`"
        in
        signature p start (List.map type_of all)
    | _ ->
        let whole = in_brackets p start all in
        if is p Gives then signature p start [ whole ] else whole

(** A product, or one type with brackets around it. *)
and in_brackets p start all : ty =
  let place = since p start in
  match all with
  | [ Type_of inside ] -> { inside with place }
  | _ -> (
      let pick f = List.filter_map f all in
      List.iter (function Type_of t -> refuse_type t | Label _ | Written_row _ | Open_row _ -> ()) all;
      let labels = pick (function Label label -> Some label | _ -> None) in
      match
        ( pick (function Written_row (key, t) -> Some (key, t) | _ -> None),
          pick (function Open_row t -> Some t | _ -> None) )
      with
      | [], [] -> { place; is = Product labels }
      | written, [] -> { place; is = Rows { labels; written; open_ = None } }
      | written, [ open_ ] -> { place; is = Rows { labels; written; open_ = Some open_ } }
      | _, _ :: (second : ty) :: _ -> Diagnostic.error second.place "a type has one `...` at most")

and refuse_type : 'a. ty -> 'a =
 fun (t : ty) ->
  match t.is with
  | Function _ ->
      Diagnostic.error t.place "a row for any other key starts with `...`"
        ~help:"write `...(String => Int ?)`, for example"
  | _ -> Diagnostic.error t.place "every part of a product has a label" ~help:"write `.name => String`, for example"

and inner p =
  let start = here p in
  if is p Dot || is p Private then Label (label p)
  else if at_key p then
    let key, gives = written_row p in
    Written_row (key, gives)
  else if eat p (Token Rest) then (
    let refuse () =
      Diagnostic.error (since p start) "after `...` stands the type of a map, in `( )`"
        ~help:"write `...(String => Int ?)`, for example"
    in
    if not (is p Open_round) then refuse ();
    let t = without_arrow p in
    match t.is with Function { takes = [ _ ]; _ } -> Open_row t | _ -> refuse ())
  else Type_of (ty p)

(** Whether a key that is written out comes, as in [("tea" => Int)]. *)
and at_key p = match ahead p 0 with Token (Number _ | Text | Raw_text _ | Minus) -> true | _ -> false

and written_row p =
  let key = written_key p in
  need p Gives "`=>`";
  let gives = without_arrow p in
  if is p Question then
    Diagnostic.error (here p) "a key that is written out is always there, so asking for it can't fail"
      ~help:"leave the `?` out, or the whole row if the key may be missing";
  if is p Bang || is p Gives then unexpected p "the next row";
  (key, gives)

(** A number or a text in front of [=>]. *)
and written_key p =
  let start = here p in
  match literal p "a key" with
  | At_number n -> make p start (Number n)
  | At_text "" -> make p start (Text [])
  | At_text text -> make p start (Text [ Plain text ])
  | At_field _ | First -> unexpected p "a key"

and label p : label =
  let is_private = eat p (Token Private) in
  let name = label_name p in
  need p Gives "`=>` after the label";
  let ty = ty p in
  let default = if eat p (Token Is) then Some (body_after p (fun () -> expression p)) else None in
  { name; ty; default; is_private }

(** A type without an arrow of its own. *)
and simple p : ty =
  let start = here p in
  let made is : ty = { place = since p start; is } in
  match ahead p 0 with
  | Token Open_round -> without_arrow p
  | Token Open_curly -> (
      let types = bracketed p Close_curly (fun () -> ty p) in
      match types with
      | [] -> Diagnostic.error (since p start) "these braces say no type"
      | [ one ] -> { one with place = since p start }
      | types -> made (Either types))
  | _ -> (
      match path p "a type" with
      | { from = None; name = { name = "Int"; _ } } -> made Int
      | { from = None; name = { name = "Number"; _ } } -> made Number
      | { from = None; name = { name = "String"; _ } } -> made String
      | path ->
          if is p Less && ahead p 1 <> Token Minus then
            Diagnostic.error (here p) "types that work for any type, such as `Pair<T>`, aren't built";
          made (Named path))

(** A type that stands for itself, where an arrow after it means something else. *)
and without_arrow p : ty =
  let start = here p in
  if not (is p Open_round) then simple p
  else
    let all = bracketed p Close_round (fun () -> inner p) in
    in_brackets p start all

and signature p start takes : ty =
  need p Gives "`=>`";
  let gives = without_arrow p in
  if is p Gives then
    Diagnostic.error (here p) "a type has one arrow outside of brackets"
      ~help:"put what it gives in `( )`, as in `Int => (String => Int ?)`";
  let has_reason () = is p Open_round || is p Open_curly || path_length p 0 > 0 in
  let fails =
    if not (is p Question) then None
    else
      let mark = advance p in
      Some (if has_reason () then without_arrow p else { place = mark.place; is = Product [] })
  in
  let effect_ () = path p "an effect, such as `Read`" in
  let rec more found = if eat p (Token Ampersand) then more (effect_ () :: found) else List.rev found in
  let reaches = if eat p (Token Bang) then more [ effect_ () ] else [] in
  { place = since p start; is = Function { takes; gives; fails; reaches } }

(* --- patterns *)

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
      | _ -> Diagnostic.error place "a pattern can't have values in a text" ~help:"a real brace is written twice, `{{`")
  | _ -> unexpected p wanted

and pattern p : pattern =
  deeper p @@ fun () ->
  let start = here p in
  let made takes = { from = since p start; takes } in
  match ahead p 0 with
  | Token (Name word) when path_length p 0 = 0 ->
      let name = name p "a name" in
      made (if word = "_" then Any None else Named_as (name, None))
  | Token (Name _ | Capital _) -> made_of p
  | Token Open_round -> made (slots p)
  | _ -> (
      match literal p "a pattern" with
      | At_number n -> made (Is_number n)
      | At_text text -> made (Is_text text)
      | At_field _ | First -> unexpected p "a pattern")

(** [Card(n)], or [Drink(.size => Small, ...)]. Which of them is a type and which a choice is found out later. *)
and made_of p : pattern =
  let start = here p in
  let path = path p "a type or a choice" in
  let inside =
    if not (is p Open_round) then None
    else (
      tight_before p (piece p);
      if at_slot p 1 || ahead p 1 = Token Close_round then
        let start = here p in
        let takes = slots p in
        Some { from = since p start; takes }
      else
        match bracketed p Close_round (fun () -> pattern p) with
        | [ inside ] -> Some inside
        | _ ->
            Diagnostic.error (since p start) "a choice holds one value"
              ~help:"several values have labels, as in `Point(.x => x, .y => y)`")
  in
  { from = since p start; takes = Choice_is (path, inside) }

(** Whether a part of a pattern for a product or a map comes. *)
and at_slot p steps =
  match ahead p steps with
  | Token (Rest | Dot) -> true
  | Token Minus -> ahead p (steps + 2) = Token Gives
  | Token (Number _ | Text | Raw_text _ | Name _ | Capital _) -> ahead p (steps + 1) = Token Gives
  | _ -> false

and slots p =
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
        | Token Dot -> At_field (label_name p)
        | Token (Name "_") ->
            skip p;
            First
        | Token (Name word) when ahead p 1 = Token Gives ->
            Diagnostic.error (here p) "a pattern can't give a key a name"
              ~help:
                (Printf.sprintf "write `.%s => ..` for a label, or `_ => ..` for the first row; `take()` gives its key"
                   word)
        | Token (Name _ | Capital _ | Open_round) ->
            Diagnostic.error (here p) "every part of a map has a key"
              ~help:"write `(.before => a)` for a label, and `(0 => first, ...)` for a key"
        | _ -> literal p "a key"
      in
      need p Gives "`=>`";
      Some (key, pattern p)
  in
  let slots = List.filter_map Fun.id (bracketed p Close_round slot) in
  Map_is { slots; others = !others }

(** What a function takes in its brackets. *)
and inputs p =
  let input () =
    if at_slot p 0 then
      Diagnostic.error (here p) "a function takes values without keys"
        ~help:"to take a product or a map apart, write `((.x => x, .y => y)) => ..`";
    if is_name p 0 && ahead p 1 = Token Colon then (
      let name = name p "a name" in
      skip p;
      let ty = simple p in
      (match ty.is with
      | Int | Number | String | Named _ -> ()
      | _ ->
          Diagnostic.error ty.place "only the name of a type can stand here"
            ~help:"give the type a name first, as in `Shelf: String => Int ?`");
      let takes = if name.name = "_" then Any (Some ty) else Named_as (name, Some ty) in
      { from = since p name.at; takes })
    else pattern p
  in
  bracketed p Close_round input

(* --- making expressions *)

and make p start it =
  let id = !(p.ids) in
  incr p.ids;
  { id; place = since p start; it }

and text_pieces p (kind : Lexer.kind) place =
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
    Diagnostic.error
      { file = p.file; start = start - 1; stop = stop + 1 }
      "nothing stands in these braces" ~help:"a brace in a text is written twice, `{{`";
  let inner = start_of ~file:p.file ~ids:p.ids ~ending:"there is `}`" p.text lexed ~stop in
  let value = expression inner in
  if ahead inner 0 <> End then unexpected inner "`}`" else value

and start_of ~file ~ids ~ending text (lexed : Lexer.t) ~stop =
  let count = Array.length lexed.tokens in
  let none () = Array.make count false in
  let marks = { tight_before = none (); tight_after = none (); spare = none (); questions = []; bodies = [] } in
  let layout = Layout.arrange text ~stop lexed.tokens in
  { file; text; ids; tokens = lexed.tokens; layout; marks; ending; at = 0; last = 0; depth = 0; asked = -1 }

(* --- expressions *)

and expression p =
  deeper p @@ fun () ->
  match ahead p 0 with
  | Token Match -> match_ p
  | Token If -> if_ p
  | _ when at_function p -> function_ p
  | _ -> steps p

and at_function p =
  match ahead p 0 with
  | Token (Name _) -> ahead p 1 = Token Gives
  | Token Open_round -> ahead p (partner p 0 + 1) = Token Gives
  | _ -> false

(** Tests with [and] between them. *)
and steps p =
  let start = here p in
  let rec go left =
    if is p And then (
      skip p;
      go (make p start (And (left, test p))))
    else left
  in
  go (test p)

(** Nothing can follow a [?], also when it stands deeper in, as in [a - b(c) or None?]. *)
and has_ended p = p.asked = p.at

and test p =
  let start = here p in
  let one () =
    if is p Question then fails_alone p
    else
      let value = maybe p in
      if is p Question && not (has_ended p) then question p value else value
  in
  let rec go left =
    if is p Or && not (has_ended p) then (
      skip p;
      go (make p start (Or (left, one ()))))
    else left
  in
  go (one ())

(** A [?] with nothing before it fails without a reason. *)
and fails_alone p =
  let start = here p in
  skip p;
  p.asked <- p.at;
  make p start (Fail (make p start (Record [])))

(** Reads the [?] after a value. Data becomes the reason of a failure, and anything else passes its own on. *)
and question p (value : expr) =
  let is_data (value : expr) =
    match value.it with
    | Number _ | Text _ | Name _ | Make _ | Record _ | Access _ | Negate _ | Function _ | Calculate _ | Up_to _ -> true
    | _ -> false
  in
  question_mark p;
  if value.it = Record [] then
    Diagnostic.error (since p value.place) "a `?` alone fails without a reason" ~help:"write `?` without the `()`";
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
    | _ -> None
  in
  match sign () with
  | None -> left
  | Some sign_ ->
      skip p;
      let right = side p in
      if sign () <> None then Diagnostic.error (here p) "a comparison has two sides" ~help:"write `a < b and b < c`";
      make p start (Compare (sign_, left, right))

and side p =
  let start = here p in
  let left = sum p in
  if is p Up_to && not (has_ended p) then (
    skip p;
    let right = sum p in
    make p start (Up_to (left, right)))
  else left

and sum p =
  let start = here p in
  let rec go left =
    match ahead p 0 with
    | Token ((Plus | Minus) as sign) when (not (has_ended p)) && old_mark p (piece p).token = None ->
        skip p;
        let right = product p in
        go (make p start (Calculate ((if sign = Lexer.Plus then Add else Subtract), left, right)))
    | _ -> left
  in
  go (product p)

and product p =
  let start = here p in
  let rec go left =
    match ahead p 0 with
    | Token ((Star | Slash) as sign) when not (has_ended p) ->
        skip p;
        let right = factor p in
        go (make p start (Calculate ((if sign = Lexer.Star then Multiply else Divide), left, right)))
    | _ -> left
  in
  go (factor p)

(** A call, and what stands in for it after an [or]. That belongs to the call right before it. *)
and factor p =
  let start = here p in
  if is p Minus then (
    tight_after p (advance p);
    match factor p with { it = Number n; _ } -> make p start (Number (Q.neg n)) | value -> make p start (Negate value))
  else
    let rec go left =
      if is p Or && not (has_ended p) then (
        skip p;
        let one () =
          let right = if is p Minus then factor p else call p in
          if is p Question && not (has_ended p) then question p right else right
        in
        let right = if is p Question then fails_alone p else one () in
        go (make p start (Or (left, right))))
      else left
    in
    match call p with { it = Call _; _ } as first when not (is_grouped p first) -> go first | first -> first

(** Whether brackets stand around this value and nothing else. *)
and is_grouped p (value : expr) =
  let last = p.tokens.(p.last) in
  last.kind = Lexer.Close_round && p.tokens.(p.layout.partner.(p.last)).place.start = value.place.start

and call p =
  let start = here p in
  let rec go value =
    let next = piece p in
    match next.shape with
    | _ when has_ended p -> value
    | Token Dot when is_capital p 1 ->
        (* `file.Read!`, or a type from another file. *)
        Diagnostic.error (here p) "only the name of a file can stand before a name with a capital"
    | Token Dot ->
        skip p;
        let name = name p "a name after the dot" in
        go (make p start (Access (value, name)))
    | Token (Open_round | Bang) ->
        tight_before p next;
        let reaches = eat p (Token Bang) in
        if not (is p Open_round) then unexpected p "`(` after `!`";
        tight_before p (piece p);
        let args = bracketed p Close_round (fun () -> argument p) in
        go (make p start (Call { f = value; reaches; args }))
    | _ -> value
  in
  go (plain p)

and argument p =
  if at_part p 0 then
    Diagnostic.error (here p) "a function takes its values in order, without names"
      ~help:"put a product or a map in `( )` of its own, `f((.name => 5))`";
  expression p

and plain p =
  let start = here p in
  let here_is it =
    skip p;
    make p start it
  in
  let alone word =
    Diagnostic.error start (Printf.sprintf "%s can't stand here" word) ~help:"put it in `( )`, or give it a name first"
  in
  match ahead p 0 with
  | Token (Number n) -> here_is (Number (Q.of_string n))
  | Token ((Text | Raw_text _) as kind) ->
      let place = (advance p).place in
      make p start (Text (text_pieces p kind place))
  | Token (Name "_") ->
      Diagnostic.error start "`_` has no value"
        ~help:"it only stands in a pattern, and takes any value without naming it"
  | Token (Name _ | Capital _) when path_length p 0 > 0 ->
      let path = path p "a type, a choice or an effect" in
      if is p Bang then (
        let value : expr = make p start (Effect_name path) in
        if ahead p 1 <> Token Open_round then
          Diagnostic.error value.place "an effect is always asked"
            ~help:(Printf.sprintf "to send it to a function, write `x => %s!(x)`" path.name.name);
        value)
      else make p start (Make (path, if is p Open_round then Some (held p) else None))
  | Token (Name name) -> here_is (Name name)
  | Token Open_round -> round p
  | Token Open_curly ->
      Diagnostic.error start "braces hold the arms of a match, or the lines of a function"
        ~help:"write `x => match x { .. }`, or put a map in `( )`"
  | Token Match -> alone "a `match`"
  | Token If -> alone "an `if`"
  | _ -> unexpected p "a value"

(** Whether a part of a product or a map comes: a label, a key that is known, or [...]. *)
and at_part p steps =
  match ahead p steps with
  | Token (Rest | Dot) -> true
  | Token (Number _ | Text | Raw_text _) -> ahead p (steps + 1) = Token Gives
  | Token Minus -> ahead p (steps + 2) = Token Gives
  | _ ->
      let length = path_length p steps in
      length > 0 && ahead p (steps + length) = Token Gives

(** What a type or a choice is made with, in its brackets. *)
and held p =
  tight_before p (piece p);
  let start = here p in
  if at_part p 1 || ahead p 1 = Token Close_round then
    let parts = bracketed p Close_round (fun () -> part p) in
    make p start (Record parts)
  else
    match bracketed p Close_round (fun () -> expression p) with
    | [ (value : expr) ] -> value
    | _ ->
        Diagnostic.error (since p start) "a type or a choice holds one value"
          ~help:"several values have labels, as in `Point(.x => 1, .y => 2)`"

(** [(a + b)], or a product such as [(.name => "nut", .count => 3)]. *)
and round p =
  let start = here p in
  if ahead p 1 = Token Close_round || at_part p 1 then
    let parts = bracketed p Close_round (fun () -> part p) in
    make p start (Record parts)
  else
    match bracketed p Close_round (fun () -> expression p) with
    (* With the brackets, so that an error about it shows all of it. *)
    | [ (value : expr) ] -> { value with place = since p start }
    | _ -> refuse_part (since p start)

and refuse_part : 'a. place -> 'a =
 fun place ->
  Diagnostic.error place "every part in `( )` needs a label or a key"
    ~help:
      "write `(.x => 1, .y => 2)`, or `(\"tea\" => 1, \"nut\" => 2)`. A key that isn't written out goes in with `put`"

and part p : part =
  let value () =
    need p Gives "`=>`";
    body_after p (fun () -> expression p)
  in
  let start = here p in
  match ahead p 0 with
  | Token Rest ->
      skip p;
      Spread (steps p)
  | Token Dot ->
      let first = label_name p in
      let rec names found =
        if is p Dot then (
          skip p;
          names (name p "a label" :: found))
        else List.rev found
      in
      let names = names [ first ] in
      Field_is (names, value ())
  | _ when not (at_part p 0) ->
      let (value : expr) = expression p in
      refuse_part value.place
  | Token (Name _ | Capital _) ->
      let key = make p start (Make (path p "a choice", None)) in
      Key_is (key, value ())
  | _ ->
      let key = written_key p in
      Key_is (key, value ())

(* --- if and match *)

and if_ p =
  let start = here p in
  let head = (advance p).token in
  let test = steps p in
  let word kind wanted =
    let word = expect p (Token kind) wanted in
    word.token
  in
  let then_at = word Then "`then`" in
  let then_ = branch p "then" in
  let words, else_ =
    if is p Else then
      let else_at = word Else "`else`" in
      ([ then_at; else_at ], Some (branch p "else"))
    else ([ then_at ], None)
  in
  p.marks.questions <- { start = head; words; stop = p.last + 1 } :: p.marks.questions;
  make p start (If { test; then_; else_ })

and branch p word =
  match ahead p 0 with
  | Token Match -> match_ p
  | Token If ->
      Diagnostic.error (here p)
        (Printf.sprintf "an `if` can't stand right after `%s`" word)
        ~help:"put it in `( )`, or use a `match`"
  | Token Open_curly ->
      Diagnostic.error (here p)
        (Printf.sprintf "one expression stands after `%s`, without braces" word)
        ~help:"for several steps, call a function"
  | _ -> steps p

and match_ p =
  let start = here p in
  skip p;
  let ask = steps p in
  if not (is p Open_curly) then unexpected p "`{` and the arms";
  let arms = bracketed p Close_curly (fun () -> match_arm p) in
  if arms = [] then Diagnostic.error (since p start) "this `match` has no arms";
  let answers = List.filter_map (function Answer arm -> Some arm | Failure _ | Asked _ -> None) arms in
  let failures = List.filter_map (function Failure arm -> Some arm | Answer _ | Asked _ -> None) arms in
  let effects = List.filter_map (function Asked arm -> Some arm | Answer _ | Failure _ -> None) arms in
  let value = make p start (Match { ask; answers; failures; effects }) in
  if is p Question then question p value else value

(** One arm: what it takes, with [|] between several patterns, and what it gives. *)
and match_arm p =
  let start = here p in
  let head () =
    let first = here p in
    let rest = eat p (Token Rest) in
    let library = is_name p 0 && ahead p 1 = Token Dot in
    if is p Question then (
      skip p;
      if rest then all_failures p first;
      (true, `Failure []))
    else if rest && is p Gives then (rest, `Answer [])
    else if (library && is_capital p 2 && ahead p 3 = Token Bang) || (is_capital p 0 && ahead p 1 = Token Bang) then (
      let path = path p "an effect" in
      bang p "the effect";
      if not (is p Open_round) then unexpected p "`(` after `!`";
      tight_before p (piece p);
      (rest, `Asked (path, bracketed p Close_round (fun () -> pattern p))))
    else
      let pattern = pattern p in
      ( rest,
        if is p Question then (
          question_mark p;
          (match pattern.takes with
          | Any None | Map_is { slots = []; others = None_left } -> all_failures p first
          | _ -> ());
          `Failure [ [ pattern ] ])
        else `Answer [ [ pattern ] ] )
  in
  let rec more found = if eat p (Token Bar) then more (head () :: found) else List.rev found in
  let heads = more [ head () ] in
  let is_all = function _, `Failure [] -> true | _ -> false in
  if List.length heads > 1 && List.exists is_all heads then
    Diagnostic.error (since p start) "a `?` that takes every failure stands alone in its arm"
      ~help:"leave the other patterns out, since `?` takes those failures too";
  let rest = List.exists fst heads in
  let body = body p in
  (match (heads, body.it) with
  | [ (_, `Failure []) ], Fail { it = Record []; _ } -> only_passes_on p start
  | [ (_, `Failure [ [ { takes = Named_as (name, None); _ } ] ]) ], Fail { it = Name again; _ } when again = name.name
    ->
      only_passes_on p start
  | _ -> ());
  let arm choices = { at = since p start; rest; choices; body } in
  let mixed () =
    Diagnostic.error (since p start) "an arm takes answers, failures or one effect, and not several of these"
      ~help:"each pattern for a failure has its own `?`, as in `NoPage? | Missing(_)? => ..`"
  in
  match snd (Must.first heads ~why:"an arm starts with a pattern") with
  | `Answer _ ->
      Answer (arm (List.concat_map (function _, `Answer all -> all | _, (`Failure _ | `Asked _) -> mixed ()) heads))
  | `Failure _ ->
      Failure (arm (List.concat_map (function _, `Failure all -> all | _, (`Answer _ | `Asked _) -> mixed ()) heads))
  | `Asked (effect_, _) ->
      let takes = function
        | _, `Asked (other, takes) when other = effect_ || List.length heads = 1 -> takes
        | _ -> mixed ()
      in
      Asked { effect_; arm = arm (List.map takes heads) }

and only_passes_on p start =
  Diagnostic.error (since p start) "this arm only passes the failure on"
    ~help:"leave it out, and write `?` after the `match`, as in `match f(n) { No? => 0 }?`"

and all_failures p start = Diagnostic.error (since p start) "a `?` alone takes every failure" ~help:"write `? => ..`"

(* --- functions *)

and function_ p =
  let start = here p in
  let takes =
    if is p Open_round then (
      let opener = (piece p).token in
      let takes = inputs p in
      (match takes with
      | [ { takes = Any None | Named_as (_, None); _ } ] ->
          p.marks.spare.(opener) <- true;
          p.marks.spare.(p.last) <- true
      | _ -> ());
      takes)
    else [ pattern p ]
  in
  let body = body p in
  make p start (Function [ { at = since p start; rest = false; choices = [ takes ]; body } ])

(** What stands after [=>]: one expression, or lines in braces. *)
and body p =
  need p Gives "`=>`";
  body_after p @@ fun () ->
  let start = here p in
  if not (is p Open_curly) then expression p
  else
    match bracketed p Close_curly (fun () -> step p) with
    | [] -> Diagnostic.error (since p start) "a function has to give something" ~help:"write `()` for nothing"
    | [ Do value ] -> value
    | steps -> make p start (Block steps)

and step p =
  if comes p Is 0 && not (at_function p) then (
    let pattern = pattern p in
    need p Is "`=`";
    let value = body_after p (fun () -> expression p) in
    Let (pattern, if takes_all pattern then value else fitting p pattern value))
  else Do (expression p)

(** In [pattern = a or b?], each attempt gives a value that may not fit. Then the next one is tried. *)
and fitting p pattern (value : expr) =
  let again it = { value with it } in
  match value.it with
  | Or (first, second) -> again (Or (fitting p pattern first, fitting p pattern second))
  | And (first, second) -> again (And (first, fitting p pattern second))
  | Pass inside -> again (Pass (fitting p pattern inside))
  | Fail _ -> value
  | _ -> make p value.place (Fits (pattern, value))

(* --- the file *)

(** [shelf.sell(drink) => ..], one arm of a method. *)
let method_arm p =
  let is_private = eat p (Token Private) in
  let start = here p in
  let rest = eat p (Token Rest) in
  let front =
    if is_name p 0 && path_length p 0 = 0 then pattern p
    else if path_length p 0 > 0 then made_of p
    else unexpected p "a value and a method, such as `shelf.sell(drink) => ..`"
  in
  need p Dot "`.` and the name of a method";
  let name = name p "the name of a method" in
  if not (is p Open_round) then unexpected p "`(` and what the method takes";
  tight_before p (piece p);
  let takes = inputs p in
  if is p Bang then
    Diagnostic.error (here p) "a `!` only stands where a method is called" ~help:"leave it out; its type shows it";
  let body = body p in
  (name, is_private, { at = since p start; rest; choices = [ front :: takes ]; body })

(** The arms in braces, put together as methods. *)
let methods p =
  if is p Open_round then
    Diagnostic.error (here p) "braces stand after `with`, and methods in them"
      ~help:"write `with { shelf.sell(drink) => .. }`";
  if not (is p Open_curly) then unexpected p "`{` and the methods";
  let arms = bracketed p Close_curly (fun () -> method_arm p) in
  let count (arm : arm) = List.length (List.concat arm.choices) - 1 in
  let finish (name, is_private, arms) : method_ =
    let arms = List.rev arms in
    let why = "a method has an arm" in
    let first : arm = Must.first arms ~why and last : arm = Must.last arms ~why in
    { name; is_private; value = { (make p first.at (Function arms)) with place = Source.upto first.at last.at } }
  in
  let add done_ ((name : name), is_private, (arm : arm)) =
    match done_ with
    | ((before : name), first_private, arms) :: others when before.name = name.name ->
        let first : arm = Must.last arms ~why:"a method has an arm" in
        if count first <> count arm then
          Diagnostic.error arm.at
            (Printf.sprintf "this arm takes %d, and the first one takes %d" (count arm) (count first));
        (before, first_private || is_private, arm :: arms) :: others
    | _ ->
        if List.exists (fun ((other : name), _, _) -> other.name = name.name) done_ then
          Diagnostic.error name.at (Printf.sprintf "the arms of `%s` stand together" name.name);
        (name, is_private, [ arm ]) :: done_
  in
  List.rev_map finish (List.fold_left add [] arms)

let choice_of p : choice =
  match ahead p 0 with
  | Token (Capital (("Int" | "Number" | "String") as word)) ->
      Diagnostic.error (here p) "a choice is a new name, and this is a type"
        ~help:(Printf.sprintf "give it a name, as in `Text(%s)`" word)
  | _ ->
      let name = capital p "a choice, which starts with a capital" in
      if not (is p Open_round) then { name; holds = None }
      else (
        tight_before p (piece p);
        let holds = without_arrow p in
        if holds.is = Product [] then Diagnostic.error holds.place "a choice that holds nothing has no brackets";
        { name; holds = Some holds })

(** What a type is declared as. *)
let holds p : ty =
  let start = here p in
  if is p Open_curly && ahead p (partner p 0 + 1) <> Token Gives then (
    let choices = bracketed p Close_curly (fun () -> choice_of p) in
    let whole = { place = since p start; is = Choices choices } in
    if choices = [] then Diagnostic.error whole.place "a type needs a choice";
    whole)
  else ty p

let owner_of : path -> owner = function
  | { from = None; name = { name = "Map"; _ } } -> Every_map
  | { from = None; name = { name = "String"; _ } } -> Every_text
  | { from = None; name = { name = "Number"; _ } } -> Every_number
  | { from = None; name = { name = "Int"; at } } ->
      Diagnostic.error at "an `Int` has the methods of `Number`" ~help:"write `Number` here"
  | path -> Of path

let imported p =
  match ahead p 0 with
  | Token (Capital _) ->
      let name = capital p "a name" in
      let is_effect = is p Bang in
      if is_effect then bang p "the effect";
      { name; is_effect }
  | _ -> { name = name p "a name from the file"; is_effect = false }

let import_from p =
  skip p;
  let file = name p "the name of a file" in
  need p Import "`import`";
  let rec more found =
    if ahead p 0 = Next && not (is_new_line (piece p)) then (
      skip p;
      more (imported p :: found))
    else List.rev found
  in
  Import_from (file, more [ imported p ])

let refuse_old_method p start =
  let whole = path_length p 0 in
  if whole > 0 && ahead p whole = Token Dot && comes p Is whole then
    Diagnostic.error start "methods stand after their type, in `with { }`"
      ~help:"write `Shelf: String => Int ? with { shelf.sell(drink) => .. }`"

let item p =
  let start = here p in
  let made exported item = { place = since p start; exported; item } in
  let signature_of (ty : ty) what =
    match ty.is with
    | Function signature -> signature
    | _ -> Diagnostic.error ty.place (what ^ " needs the type of a function") ~help:"write it as `This => Number`"
  in
  refuse_old_method p start;
  if is p Private then
    Diagnostic.error start "`private` stands before a label or a method" ~help:"without `export`, a name stays here";
  let exported = eat p (Token Export) in
  let refuse_with () = if is p With then Diagnostic.error (here p) "only a type has methods" in
  match (ahead p 0, ahead p 1) with
  | Token Import, _ ->
      if exported then Diagnostic.error start "an import can't be exported";
      skip p;
      let name = name p "the name of a file" in
      if is p Dot || is p Bang then
        Diagnostic.error (here p) "`import` takes a whole file"
          ~help:(Printf.sprintf "write `from %s import ..` for a name in it" name.name);
      made false (Import name)
  | Token From, _ ->
      if exported then Diagnostic.error start "an import can't be exported";
      made false (import_from p)
  | _ when path_length p 0 > 0 && ahead p (path_length p 0) = Token With ->
      if exported then Diagnostic.error start "`export` stands before a type, and not before its methods";
      let owner = owner_of (path p "a type") in
      skip p;
      made false (More (owner, methods p))
  | Token (Capital _), Token Bang ->
      let name = capital p "an effect" in
      bang p "the effect";
      need p Colon "`:`";
      let signature = signature_of (ty p) "an effect" in
      refuse_with ();
      made exported (Effect (name, signature))
  | Token (Capital _), Token Is ->
      Diagnostic.error start "only a type or an effect starts with a capital"
        ~help:"write `:` after the name of a type, or start the name with a small letter"
  | Token (Capital _), _ ->
      let name = capital p "a type" in
      if is p Less && ahead p 1 <> Token Minus then
        Diagnostic.error (here p) "types that work for any type, such as `Pair<T>`, aren't built";
      need p Colon (Printf.sprintf "`:` after `%s`" name.name);
      let ty = holds p in
      let methods = if eat p (Token With) then methods p else [] in
      made exported (Type (name, ty, methods))
  | Token (Name _), Token Bang ->
      Diagnostic.error start "an effect starts with a capital" ~help:"a function gets no `!` where it is written"
  | Token (Name _), Token Colon ->
      let name = name p "a name" in
      skip p;
      let signature = signature_of (ty p) "a trait" in
      refuse_with ();
      made exported (Trait (name, signature))
  | Token (Name _), _ ->
      let name = name p "a name" in
      need p Is "`=` after the name";
      if is p Open_curly then
        Diagnostic.error (here p) "a value has no braces"
          ~help:"write `name = x => { .. }` for a function, and a map in `( )`";
      made exported (Value (name, body_after p (fun () -> expression p)))
  | _ -> unexpected p "a type, a value or an import"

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
            if ahead p 0 = Next && not (is_new_line (piece p)) then
              Diagnostic.error (here p) "a comma can only stand inside brackets" ~help:"start a new line instead";
            if ahead p 0 <> Next && ahead p 0 <> End then unexpected p "a new line";
            item
          with
          | item ->
              let (_ : bool) = eat p Next in
              go (item :: items) errors
          | exception Diagnostic.Error error ->
              skip_to_next_item ();
              let (_ : bool) = eat p Next in
              go items (error :: errors)
      in
      let items, errors = go [] [] in
      if errors = [] then Ok { items; lexed; layout = p.layout; marks = p.marks } else Error errors
