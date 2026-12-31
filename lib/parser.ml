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
  spare : bool array;  (** tokens that can be omitted, as in [(line) -> ..] *)
  narrowing : bool array;  (** write [->] for a field type test *)
  mutable questions : question list;
  mutable bodies : body list;
  mutable fills : int list;  (** where the rows start that a type fills in *)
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

(** Bound expansion before allocating rows for independent unions in a single product or effect. *)
let check_combinations at choices rows =
  if List.length choices * List.length rows > 4096 then
    Diagnostic.error at "too many combinations of patterns" ~help:"split the arm into smaller groups"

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
  | "match" -> Some "put the arms right after the value, as in `x |> { Small -> 20, Large -> 27 }`"
  | "when" -> Some "a test is written `if a > b then .. else ..`, and a value is taken apart with `x |> { .. }`"
  | "for" | "while" | "loop" -> Some "a map has `each`, `change`, `pick` and `fold` to go through it"
  | "in" -> Some "`names.contains(name)` asks if a value is there"
  | "impl" | "trait" -> Some "a type fills in its labels itself, as in `Drink: (.name -> String, .price = 20)`"
  | "let" | "var" | "const" -> Some "a name gets its value with `price = 5`"
  | "with" -> Some "what a type fills in stands in its own `( )`, as in `Drink: (.name -> String, .price = 20)`"
  | "fn" | "def" -> Some "write `double = n -> n * 2`"
  | "return" -> Some "a function gives the value on its last line"
  | _ -> None

(** Two marks that are one in the older forms. *)
let old_mark p at =
  let kind at = if at >= 0 && at < Array.length p.tokens then Some p.tokens.(at).kind else None in
  match (kind at, kind (at + 1)) with
  | Some Old_arrow, _ ->
      Some "an arrow is written `->`, and a label or a key in a value has `=`, as in `(.name = \"tea\")`"
  | Some Less, Some Minus -> Some "the choices of a type stand in `{ }`, as in `Size: { Small, Large }`"
  | Some Bar, Some Greater -> Some "a function is called with `double(n)`, and a label with `shelf.sell(drink)`"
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
        | Token Gives -> Some "arms stand in `{ }`, as in `n |> { 0 -> \"none\", ... -> \"some\" }`"
        | Token Bang when after_name -> Some "an effect starts with a capital, as in `Print!`"
        | Token Colon when after_name -> Some "an input has no type, and a value gets its name with `=`"
        | Token Bar -> Some "one of several types is written `{ Number, String }`"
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
  let sign = match close with Lexer.Close_round -> "`)`" | Lexer.Close_square -> "`]`" | _ -> "`}`" in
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

(** Reads what stands after the opener [=] or [->] that was read last. *)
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
    tight_before p (advance p);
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
let inside (place : place) = (place.start + 1, place.stop - 1)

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
type inner =
  | Label of label
  | Written_row of expr * ty
  | Open_row of ty
  | Put_in of ty  (** [...Person] *)
  | Filled of fill
  | Type_of of ty

(** One arm, by what it takes. *)
type match_arm = Answer of arm | Failure of arm | Asked of effect_arm

let refuse_brackets p (t : ty) =
  match t.is with
  | Function _ ->
      let inside = { t.place with start = t.place.start + 1; stop = t.place.stop - 1 } in
      Diagnostic.error t.place "a map or a function needs no brackets here"
        ~help:(Printf.sprintf "write `%s`" (Source.slice p.text inside))
  | _ -> ()

(** For a type that was just read: only those around all of it are too many. *)
let no_brackets p (t : ty) =
  let last = p.tokens.(p.last) in
  if last.kind = Lexer.Close_round && p.tokens.(p.layout.partner.(p.last)).place.start = t.place.start then
    refuse_brackets p t

let rec ty p : ty =
  deeper p @@ fun () ->
  let start = here p in
  if is p Open_round && ahead p (partner p 0 + 1) = Token Gives then chain p start (inputs_of_type p)
  else
    let first = simple p in
    if is p Gives then chain p start [ first ]
    else (
      (if is p Question then
         match (first.is, ahead p 1) with
         | _, Token Gives ->
             Diagnostic.error (here p) "no arrow stands before this `?`"
               ~help:"a `?` stands after what an arrow gives, as in `Int -> String ? -> Int`"
         | _ -> ());
      first)

(** What stands in brackets before an arrow. *)
and inputs_of_type p =
  let start = here p in
  let all = bracketed p Close_round (fun () -> inner p) in
  if List.length all > 1 && List.exists (function Type_of _ -> true | _ -> false) all then
    one_input (since p start) ~help:"several values have labels, as in `(.x -> Int, .y -> Int) -> Int`"
  else [ in_brackets p start all ]

and one_input : 'a. place -> help:string -> 'a =
 fun place ~help -> Diagnostic.error place "a function takes one input" ~help

(** A product, or one type with brackets around it. *)
and in_brackets p start all : ty =
  match in_all p start all with
  | whole, [] -> whole
  | _, (fill : fill) :: _ ->
      Diagnostic.error fill.name.at "only a type with a name can fill in a label"
        ~help:"write it right after `Name:`, at the top of a file"

(** The same, with what the type fills in. *)
and in_all p start all : ty * fill list =
  let place = since p start in
  let pick f = List.filter_map f all in
  let fills = pick (function Filled fill -> Some fill | _ -> None) in
  match all with
  | [ Type_of inside ] -> ({ inside with place }, [])
  | _ -> (
      List.iter
        (function Type_of t -> refuse_type t | Label _ | Written_row _ | Open_row _ | Put_in _ | Filled _ -> ())
        all;
      let labels = pick (function Label label -> Some label | _ -> None) in
      let written = pick (function Written_row (key, t) -> Some (key, t) | _ -> None) in
      let puts_in = pick (function Put_in t -> Some t | _ -> None) in
      match (written, pick (function Open_row t -> Some t | _ -> None), puts_in) with
      | _, _ :: (second : ty) :: _, _ ->
          Diagnostic.error second.place "a type has one row for any other key at most" ~help:"more of them aren't built"
      | [], [], [] -> ({ place; is = Product labels }, fills)
      | _, open_, [] -> ({ place; is = Rows { labels; written; open_ = List.nth_opt open_ 0 } }, fills)
      | _, open_, _ -> ({ place; is = Product_with { labels; written; open_ = List.nth_opt open_ 0; puts_in } }, fills))

and refuse_type : 'a. ty -> 'a =
 fun (t : ty) ->
  match t.is with
  | Function _ ->
      Diagnostic.error t.place "a row for any other key starts with `...`"
        ~help:"write `...String -> Int ?`, for example"
  | _ -> Diagnostic.error t.place "every part of a product has a label" ~help:"write `.name -> String`, for example"

and inner p =
  let start = here p in
  if is p Dot || is p Private then labelled p
  else if at_key p then
    let key, gives = written_row p in
    Written_row (key, gives)
  else if eat p (Token Rest) then after_rest p start
  else (
    (match (ahead p 0, ahead p 1) with
    | Token (Name name), (Token (Is | Gives | Colon | Open_round) | Next) ->
        Diagnostic.error start "a label starts with a dot" ~help:(Printf.sprintf "write `.%s`" name)
    | Token (Name _), Token Dot when not (is_capital p 2) ->
        Diagnostic.error start "nothing stands in front of the dot here"
          ~help:"write `.sell = drink -> ..`, where `.name` and `this` are about the value itself"
    | _ -> ());
    Type_of (ty p))

(** What stands after [...] in a type: a row for any other key, or a type whose rows it takes in. *)
and after_rest p start =
  if is_name p 0 && ahead p 1 = Token Colon then
    Diagnostic.error (since p start) "a row for any other key has no name in a type"
      ~help:"write `...String -> Int ?`, for example";
  if is p Open_round then
    let first = here p in
    let ends = partner p 0 + 1 in
    let takes = if ahead p ends = Token Gives then inputs_of_type p else [ simple p ] in
    if is p Gives then Open_row (chain p first takes)
    else
      match takes with
      | [ ({ is = Function _; _ } as t) ] ->
          refuse_brackets p t;
          Open_row t
      | _ ->
          Diagnostic.error (since p start) "a type with a name stands after `...`"
            ~help:"or a row, `...String -> Int ?`"
  else if is p Open_curly && ahead p (partner p 0 + 1) <> Token Gives then Put_in (choices p)
  else
    let first = here p in
    let t = simple p in
    if is p Gives then Open_row (chain p first [ t ]) else Put_in t

(** Whether a key that is written out comes, as in [("tea" -> Int)]. *)
and at_key p = match ahead p 0 with Token (Number _ | Text | Minus) -> true | _ -> false

and written_row p =
  let key = written_key p in
  gives_in_type p;
  let gives = ty p in
  no_brackets p gives;
  if is p Question then
    Diagnostic.error (here p) "a key that is written out is always there, so asking for it can't fail"
      ~help:"leave the `?` out, or the whole row if the key may be missing";
  if is p Bang then unexpected p "the next row";
  (key, gives)

and gives_in_type p =
  if is p Is then
    Diagnostic.error (here p) "a type has `->` after a key" ~help:"write `\"tea\" -> Int`; `=` stands in a value";
  need p Gives "`->`"

(** A number or a text in front of [->] or [=]. *)
and written_key p =
  let start = here p in
  match literal p "a key" with
  | At_number n -> make p start (Number n)
  | At_text "" -> make p start (Text [])
  | At_text text -> make p start (Text [ Plain text ])
  | At_field _ -> unexpected p "a key"

(** [.size -> Size = Small], or [.price = ..], which the type fills in. *)
and labelled p =
  let start = (piece p).token in
  let is_private = eat p (Token Private) in
  let name = label_name p in
  let old () =
    Diagnostic.error (here p) "a label that the type fills in has only `=` after its name"
      ~help:(Printf.sprintf "write `.%s = ..`, or `.%s = n -> ..` if it takes something" name.name name.name)
  in
  match ahead p 0 with
  | Token Is ->
      p.marks.fills <- start :: p.marks.fills;
      Filled { name; is_private; value = filled p name }
  | Token Gives ->
      skip p;
      let ty = ty p in
      no_brackets p ty;
      if is p Question then
        Diagnostic.error (here p) "a label is always there, so asking for it can't fail"
          ~help:"for a label that may hold nothing, make a type with that as a choice";
      let default = if eat p (Token Is) then Some (body_after p (fun () -> expression p)) else None in
      Label { name; ty; default; is_private }
  | Token (Open_round | Bang) -> old ()
  | Token Colon -> Diagnostic.error (here p) "a label has `->` before its type" ~help:"write `.size -> Size`"
  | _ -> unexpected p "`->` and a type, or `=` and a value"

(** The value of [.price = ..], as a function that gets [this]. *)
and filled p (name : name) =
  let at = here p in
  skip p;
  let body = body_after p (fun () -> braces_or_expression p) in
  let this = { from = name.at; takes = Named_as { name = "this"; at = name.at } } in
  make p at (Function { takes = [ this ]; body })

(** A type without an arrow of its own. *)
and simple p : ty =
  let start = here p in
  let made is : ty = { place = since p start; is } in
  match ahead p 0 with
  | Token Open_round ->
      let all = bracketed p Close_round (fun () -> inner p) in
      in_brackets p start all
  | Token Open_curly -> (
      let one () =
        if is p Rest then
          Diagnostic.error (here p) "`...` stands only where a type with a name is written"
            ~help:"write it right after `Name:`";
        ty p
      in
      let types = bracketed p Close_curly one in
      match types with
      | [] -> made (Either [])
      | [ one ] -> { one with place = since p start }
      | types -> made (Either types))
  | _ -> (
      let path = path p "a type" in
      let inputs =
        if not (is p Open_round) then []
        else (
          tight_before p (piece p);
          bracketed p Close_round (fun () -> ty p))
      in
      if is p Less && ahead p 1 <> Token Minus then
        Diagnostic.error (here p) "what a type is for stands in `( )`" ~help:"write `Change(Item)`";
      let plain is =
        if inputs <> [] then Diagnostic.error (since p start) (Printf.sprintf "`%s` takes no types" path.name.name);
        made is
      in
      match path with
      | { from = None; name = { name = "Int"; _ } } -> plain Int
      | { from = None; name = { name = "Number"; _ } } -> plain Number
      | { from = None; name = { name = "String"; _ } } -> plain String
      | { from = None; name = { name = "Bytes"; _ } } -> plain Bytes
      | path -> made (Named (path, inputs)))

(** What comes after the inputs of a function: each arrow has what it gives, and then its own [?] and [!]. *)
and chain p start takes : ty =
  gives_in_type p;
  let first = here p in
  let next =
    if is p Open_round && ahead p (partner p 0 + 1) = Token Gives then inputs_of_type p
    else if not (is p Open_round) then [ simple p ]
    else
      let all = bracketed p Close_round (fun () -> inner p) in
      if List.length all > 1 && List.for_all (function Type_of _ -> true | _ -> false) all then
        List.filter_map (function Type_of t -> Some t | _ -> None) all
      else [ in_brackets p first all ]
  in
  let has_reason () = is p Open_round || is p Open_curly || path_length p 0 > 0 in
  let fails =
    if not (is p Question) then None
    else
      let mark = advance p in
      if not (has_reason ()) then Some { place = mark.place; is = Product [] }
      else
        let reason = simple p in
        if is p Question then
          Diagnostic.error (here p) "this arrow has its `?` already"
            ~help:"several reasons are one type, `? { No, Late }`";
        Some reason
  in
  let effect_ () = path p "an effect, such as `Read`" in
  let rec more found = if eat p (Token Ampersand) then more (effect_ () :: found) else List.rev found in
  let reaches = if eat p (Token Bang) then more [ effect_ () ] else [] in
  if reaches <> [] && is p Question then
    Diagnostic.error (here p) "the `?` stands before the `!`" ~help:"write `Int -> String ? No ! Ask`";
  let gives =
    if is p Gives then chain p first next
    else
      match next with
      | [ one ] ->
          refuse_brackets p one;
          one
      | _ ->
          Diagnostic.error (since p first) "an arrow gives one value"
            ~help:"several have labels, `(.x -> Int, .y -> Int)`"
  in
  { place = since p start; is = Function { takes; gives; fails; reaches } }

and choice_of p : [ `Own of choice | `From of ty ] =
  let start = here p in
  if eat p (Token Rest) then (
    let t = simple p in
    (match t.is with
    | Named _ -> ()
    | Either _ -> Diagnostic.error (since p start) "these choices need no `...` and braces" ~help:"write them out"
    | _ -> Diagnostic.error (since p start) "only a type with choices can stand after `...` here");
    `From t)
  else
    match ahead p 0 with
    | Token (Capital (("Int" | "Number" | "String" | "Bytes") as word)) ->
        Diagnostic.error (here p) "a choice is a new name, and this is a type"
          ~help:(Printf.sprintf "give it a name, as in `Text(%s)`" word)
    | Token Open_round ->
        Diagnostic.error (here p) "a choice is a new name" ~help:"write `Name(.x -> Int)`, for example"
    | _ ->
        let name = capital p "a choice, which starts with a capital" in
        if not (is p Open_round) then `Own { name; holds = None }
        else (
          tight_before p (piece p);
          let first = here p in
          let holds =
            match bracketed p Close_round (fun () -> inner p) with
            | [ Type_of inside ] -> { inside with place = since p first }
            | all -> in_brackets p first all
          in
          if holds.is = Product [] then Diagnostic.error holds.place "a choice that holds nothing has no brackets";
          `Own { name; holds = Some holds })

(** [{ Small, Large }], the choices of a new type. *)
and choices p : ty =
  let start = here p in
  let all = bracketed p Close_curly (fun () -> choice_of p) in
  let place = since p start in
  let own = List.filter_map (function `Own choice -> Some choice | `From _ -> None) all in
  let puts_in = List.filter_map (function `From t -> Some t | `Own _ -> None) all in
  { place; is = (if puts_in = [] then Choices own else Choices_with { own; puts_in }) }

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
  | Token Text -> (
      let place = (advance p).place in
      match text_pieces p place with
      | [] -> At_text ""
      | [ Plain text ] -> At_text text
      | _ -> Diagnostic.error place "a pattern can't have values in a text" ~help:"a real brace is written twice, `{{`")
  | _ -> unexpected p wanted

and pattern p : pattern =
  let start = here p in
  match alternatives p with
  | [ one ] -> one
  | _ -> Diagnostic.error (since p start) "a union of patterns belongs in an arm"

(** Braces take one of their members. A product takes one pattern for every slot. *)
and alternatives p : pattern list =
  deeper p @@ fun () ->
  let start = here p in
  let made takes = { from = since p start; takes } in
  match ahead p 0 with
  | Token Open_curly -> (
      let member () =
        if is p Rest then Diagnostic.error (here p) "a `...` that takes what is left stands alone in its arm";
        if is p Question then Diagnostic.error (here p) "a `?` that takes every failure stands alone in its arm";
        alternatives p
      in
      match bracketed p Close_curly member with
      | [] -> Diagnostic.error (since p start) "a union of patterns needs a member"
      | members -> List.concat members)
  | Token (Name word) when path_length p 0 = 0 ->
      let name = name p "a name" in
      [ made (if word = "_" then Any else Named_as name) ]
  | Token (Name _ | Capital _) -> made_of p
  | Token Open_round -> List.map made (slots p)
  | _ -> (
      match literal p "a pattern" with
      | At_number n -> [ made (Is_number n) ]
      | At_text text -> [ made (Is_text text) ]
      | At_field _ -> unexpected p "a pattern")

and made_of p =
  let start = here p in
  let path = path p "a type or a choice" in
  let inside =
    if not (is p Open_round) then [ None ]
    else (
      tight_before p (piece p);
      if at_slot p 1 || ahead p 1 = Token Close_round then
        let start = here p in
        let all = slots p in
        List.map (fun takes -> Some { from = since p start; takes }) all
      else
        let opener = (piece p).token in
        match bracketed p Close_round (fun () -> alternatives p) with
        | [ [ { takes = Any; _ } ] ] ->
            for at = opener to p.last do
              p.marks.spare.(at) <- true
            done;
            [ None ]
        | [ all ] -> List.map Option.some all
        | _ ->
            Diagnostic.error (since p start) "a choice holds one value"
              ~help:"several values have labels, as in `Point(.x = x, .y = y)`")
  in
  List.map (fun one -> { from = since p start; takes = Choice_is (path, one) }) inside

(** Whether a part of a pattern for a product or a map comes. *)
and at_slot p steps =
  let sign at = match ahead p at with Token (Is | Gives) -> true | _ -> false in
  match ahead p steps with
  | Token (Rest | Dot) -> true
  | Token Minus -> sign (steps + 2)
  | Token (Number _ | Text | Name _ | Capital _) -> sign (steps + 1)
  | _ -> false

and slots p =
  let start = here p in
  let others = ref None_left in
  let after_rest at =
    let unbuilt () =
      Diagnostic.error at "a type after `...` in a pattern isn't built" ~help:"`...rest` takes all that is left"
    in
    let core pattern =
      if is p Gives || is p Is then unbuilt ();
      Some (At_field { name = core; at }, pattern)
    in
    match ahead p 0 with
    | Token (Name _) when path_length p 0 = 0 ->
        if ahead p 1 = Token Colon then unbuilt ();
        others := Kept (name p "a name");
        None
    | Token (Name _ | Capital _) -> core (made_of p)
    | Token (Number _ | Text | Minus) -> core (alternatives p)
    | Token (Open_round | Open_curly) -> unbuilt ()
    | _ ->
        others := Ignored;
        None
  in
  let slot () =
    if !others <> None_left then
      Diagnostic.error (here p) "nothing can stand after `...` in a pattern" ~help:"put the rest last";
    let start = here p in
    if eat p (Token Rest) then after_rest start
    else
      let key =
        match ahead p 0 with
        | Token Dot -> At_field (label_name p)
        | Token (Name "_") ->
            Diagnostic.error (here p) "patterns for the first row of a map are on pause"
              ~help:"write `map.take |> { row -> .. }`, with `row.key`, `row.value` and `row.rest`"
        | Token (Name word) when ahead p 1 = Token Is ->
            Diagnostic.error (here p) "a pattern can't give a key a name"
              ~help:
                (Printf.sprintf "write `.%s = ..` for a label, and ask `map.take` for the first row and its key" word)
        | Token (Name _ | Capital _ | Open_round) ->
            Diagnostic.error (here p) "every part of a map has a key"
              ~help:"write `(.before = a)` for a label, and `(0 = first, ...)` for a key"
        | _ -> literal p "a key"
      in
      let sign = (piece p).token in
      let narrows = eat p (Token Gives) in
      if not narrows then need p Is "`=`";
      let all = alternatives p in
      let names_type (one : pattern) = match one.takes with Choice_is _ -> true | _ -> false in
      (match key with At_field _ when List.for_all names_type all -> p.marks.narrowing.(sign) <- true | _ -> ());
      if narrows then
        List.iter
          (fun (one : pattern) ->
            match one.takes with
            | Choice_is _ -> ()
            | _ ->
                Diagnostic.error one.from "a narrowing arrow needs a type or choice"
                  ~help:"write `.value -> Price` to test a type or `.value = v` to bind a name")
          all;
      Some (key, all)
  in
  let slots = List.filter_map Fun.id (bracketed p Close_round slot) in
  let add (key, patterns) rest =
    check_combinations start patterns rest;
    List.concat_map (fun one -> List.map (fun slots -> (key, one) :: slots) rest) patterns
  in
  List.map (fun slots -> Map_is { slots; others = !others }) (List.fold_right add slots [ [] ])

(** What stands in the brackets of a function. *)
and untyped p =
  if is_name p 0 && ahead p 1 = Token Colon then
    Diagnostic.error (here p) "an input has no type" ~help:"write only its name; the type is worked out";
  pattern p

(* --- making expressions *)

and make p start it =
  let id = !(p.ids) in
  incr p.ids;
  { id; place = since p start; it }

and text_pieces p place =
  let start, stop = inside place in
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
  let marks =
    {
      tight_before = none ();
      tight_after = none ();
      spare = none ();
      narrowing = none ();
      questions = [];
      bodies = [];
      fills = [];
    }
  in
  let layout = Layout.arrange text ~stop lexed.tokens in
  { file; text; ids; tokens = lexed.tokens; layout; marks; ending; at = 0; last = 0; depth = 0; asked = -1 }

(* --- expressions *)

and expression p =
  deeper p @@ fun () ->
  match ahead p 0 with Token If -> if_ p | _ when at_function p -> function_ p | _ -> applied_arms p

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
    match value.it with Number _ | Text _ | Name _ | Make _ | Record _ | Function _ -> true | _ -> false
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
  let left = sum p in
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
      let right = sum p in
      if sign () <> None then Diagnostic.error (here p) "a comparison has two sides" ~help:"write `a < b and b < c`";
      make p start (Compare (sign_, left, right))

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
    | _ when has_ended p -> left
    | Token Star -> after Multiply left
    | Token Slash -> after Divide left
    | Token Double_slash -> after Whole left
    | Token Percent -> after Remainder left
    | _ -> left
  and after operator left =
    skip p;
    let right = factor p ~divides:(operator <> Multiply) in
    go (make p start (Calculate (operator, left, right)))
  in
  go (factor p)

(** A call or a label, and what stands in for it after an [or]. That belongs to the call or label right before it. If
    something is divided by that, the [or] is for all of the calculation: [total / prices.len or 0]. *)
and factor ?(divides = false) p =
  let start = here p in
  if is p Minus then (
    tight_after p (advance p);
    match factor ~divides p with
    | { it = Number n; _ } -> make p start (Number (Q.neg n))
    | value -> make p start (Negate value))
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
    match call p with
    | { it = Call _ | Access _; _ } as first when not (divides || is_grouped p first) -> go first
    | first -> first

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
    | Token Dot when (not p.tokens.(next.token).first) && p.tokens.(next.token - 1).place.stop < next.place.start ->
        Diagnostic.error (here p) "a dot stands right after what it belongs to"
          ~help:"`.name` with a space before it is a value of its own"
    | Token Dot when is_capital p 1 ->
        (* `file.Read!`, or a type from another file. *)
        Diagnostic.error (here p) "only the name of a file can stand before a name with a capital"
    | Token Dot ->
        tight_before p next;
        let name = label_name p in
        go (make p start (Access (value, name)))
    | Token (Open_round | Bang) ->
        tight_before p next;
        let reaches = eat p (Token Bang) in
        if not (is p Open_round) then unexpected p "`(` after `!`";
        tight_before p (piece p);
        let input =
          if at_part p 1 || ahead p 1 = Token Close_round then parts p
          else
            let opener = here p and token = next_token p in
            match bracketed p Close_round (fun () -> expression p) with
            | [ one ] ->
                (match one.it with
                | Record (_ :: _) when is_grouped_until p one (p.last - 1) -> spare_brackets p token
                | _ -> ());
                one
            | _ -> one_input (since p opener) ~help:"several values have labels, as in `f(.x = 1, .y = 2)`"
        in
        go (make p start (Call { f = value; reaches; args = [ input ] }))
    | _ -> value
  in
  go (plain p)

and next_token p = (piece p).token

(** Brackets that say nothing, from this one to the token that was read last. *)
and spare_brackets p opener =
  p.marks.spare.(opener) <- true;
  p.marks.spare.(p.last) <- true

(** Whether brackets stand around this value and nothing else, where the last one is this token. *)
and is_grouped_until p (value : expr) last =
  p.tokens.(last).kind = Lexer.Close_round && p.tokens.(p.layout.partner.(last)).place.start = value.place.start

and parts p =
  let start = here p in
  let parts = bracketed p Close_round (fun () -> part p) in
  make p start (Record parts)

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
  | Token Text ->
      let place = (advance p).place in
      make p start (Text (text_pieces p place))
  | Token (Name "_") ->
      Diagnostic.error start "`_` has no value"
        ~help:"it only stands in a pattern, and takes any value without naming it"
  | Token (Name _ | Capital _) when path_length p 0 > 0 ->
      let path = path p "a type, a choice or an effect" in
      if is p Bang then (
        let value : expr = make p start (Effect_name path) in
        if ahead p 1 <> Token Open_round then
          Diagnostic.error value.place "an effect is always asked"
            ~help:(Printf.sprintf "to send it to a function, write `x -> %s!(x)`" path.name.name);
        value)
      else make p start (Make (path, if is p Open_round then Some (held p) else None))
  | Token (Name name) -> here_is (Name name)
  | Token This -> here_is (Name "this")
  | Token Dot ->
      let name = label_name p in
      make p start (Access ({ (make p start (Name "this")) with place = { start with stop = start.start } }, name))
  | Token Open_round -> round p
  | Token Open_curly -> arm_function p
  | Token Open_square -> lines p Lexer.Close_square
  | Token If -> alone "an `if`"
  | _ -> unexpected p "a value"

(** Whether a part of a product or a map comes: a label, a key that is known, or [...]. *)
and at_part p steps =
  let sign at = match ahead p at with Token (Is | Gives) -> true | _ -> false in
  match ahead p steps with
  | Token Rest -> true
  | Token Dot ->
      let rec after at = if ahead p at = Token Dot && is_name p (at + 1) then after (at + 2) else at in
      let after = after steps in
      after > steps && sign after
  | Token (Number _ | Text) -> sign (steps + 1)
  | Token Minus -> sign (steps + 2)
  | _ ->
      let length = path_length p steps in
      length > 0 && sign (steps + length)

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
          ~help:"several values have labels, as in `Point(.x = 1, .y = 2)`"

(** [(a + b)], or a product such as [(.name = "nut", .count = 3)]. *)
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
    ~help:"write `(.x = 1, .y = 2)`, or `(\"tea\" = 1, \"nut\" = 2)`. A key that isn't written out goes in with `put`"

and part p : part =
  let value () =
    if is p Gives then
      Diagnostic.error (here p) "a value has `=` after a label or a key"
        ~help:"write `(\"tea\" = 20)`; `->` stands in types, functions and arms";
    need p Is "`=`";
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
          tight_before p (advance p);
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

(* --- if and arms *)

and if_ p =
  let start = here p in
  let head = (advance p).token in
  let test = applied_arms p in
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
  | Token If ->
      Diagnostic.error (here p)
        (Printf.sprintf "an `if` can't stand right after `%s`" word)
        ~help:"put it in `( )`, or use arms"
  | _ -> applied_arms p

(** Arms apply to the whole expression before the opening brace. *)
and applied_arms p =
  let start = here p in
  more_pipes p start (steps p)

and more_pipes p start left =
  match ahead p 0 with
  | _ when has_ended p -> left
  | Token Pipe ->
      skip p;
      more_pipes p start (if is p Open_curly then with_arms p start left else send p start left)
  | Token Or ->
      skip p;
      let right = steps p in
      more_pipes p start (make p start (Or (left, right)))
  | Token Open_curly ->
      Diagnostic.error (here p) "a `|>` stands before arms" ~help:"write `size |> { Small -> 20, Large -> 27 }`"
  | _ -> left

(** What stands after [|>] is asked with what stands before it. *)
and send p start value =
  let f = pipe_target p in
  let reaches = is p Bang in
  if reaches then (
    tight_before p (piece p);
    skip p);
  (match f.it with
  | Effect_name _ when not reaches -> Diagnostic.error (here p) "an effect needs a `!`" ~help:"write `() |> Ticket!`"
  | _ -> ());
  if is p Open_round then
    Diagnostic.error (here p) "the input to a pipe goes on its left" ~help:"write `(.x = a, .y = b) |> f`";
  let call = make p start (Call { f; reaches; args = [ value ] }) in
  if is p Question then question p call else call

and pipe_target p =
  let start = here p in
  match ahead p 0 with
  | Token Dot -> Diagnostic.error start "a pipe can't select a receiver method" ~help:"write `value.method(...)`"
  | Token Open_round -> round p
  | _ when path_length p 0 > 0 -> make p start (Effect_name (path p "an effect"))
  | _ ->
      let first = name p "a function, effect or arm group after `|>`" in
      if first.name = "_" then Diagnostic.error start "`_` has no value";
      let value = make p start (Name first.name) in
      if is p Dot then (
        tight_before p (piece p);
        let label = label_name p in
        make p start (Access (value, label)))
      else value

and with_arms p start ask =
  let value = arm_match p start ask in
  if is p Question then question p value else value

(** Arms alone are a function of what they take. *)
and arm_function p =
  let start = here p in
  let subject = Printf.sprintf "$subject%d" !(p.ids) in
  let takes = [ { from = start; takes = Named_as { name = subject; at = start } } ] in
  let body = arm_match p start (make p start (Name subject)) in
  (match body.it with
  | Match { failures = []; effects = []; _ } -> ()
  | _ ->
      Diagnostic.error start "a standalone arm group takes a value"
        ~help:"write `subject |> { .. }` to handle failures or effects");
  make p start (Function { takes; body })

and arm_match p start ask =
  let arms = bracketed p Close_curly (fun () -> match_arm p) in
  if arms = [] then Diagnostic.error (since p start) "there are no arms here";
  let answers = List.filter_map (function Answer arm -> Some arm | Failure _ | Asked _ -> None) arms in
  let failures = List.filter_map (function Failure arm -> Some arm | Answer _ | Asked _ -> None) arms in
  let effects = List.filter_map (function Asked arm -> Some arm | Answer _ | Failure _ -> None) arms in
  make p start (Match { ask; answers; failures; effects })

and rest_arm p first =
  if is p Gives then `Rest []
  else if is_name p 0 && (not (is p (Name "_"))) && ahead p 1 = Token Gives then `Rest [ [ pattern p ] ]
  else
    Diagnostic.error first "only a name can follow `...` in a value arm"
      ~help:"write `...rest -> ..` to bind the remaining value, or `... -> ..` to ignore it"

(** An effect arm only needs brackets when it looks at the input. *)
and asked_arm p =
  let path = path p "an effect" in
  bang p "the effect";
  if not (is p Open_round) then `Asked (path, [ [ { from = path.name.at; takes = Any } ] ])
  else
    let opener = here p and token = next_token p in
    tight_before p (piece p);
    let patterns =
      if at_slot p 1 || ahead p 1 = Token Close_round then alternatives p
      else
        match bracketed p Close_round (fun () -> alternatives p) with
        | [ ({ takes = Map_is { slots = _ :: _; _ }; _ } :: _ as all) ] ->
            spare_brackets p token;
            all
        | [ all ] -> all
        | _ ->
            Diagnostic.error (since p opener) "an effect takes one input"
              ~help:"several values have labels, as in `Move!(.x = x, .y = y) -> ..`"
    in
    let takes_nothing (one : pattern) = one.takes = Map_is { slots = []; others = None_left } in
    if List.for_all takes_nothing patterns then spare_brackets p token;
    `Asked (path, List.map (fun one -> [ one ]) patterns)

and match_arm p =
  let start = here p in
  let length = path_length p 0 in
  let head =
    match ahead p 0 with
    | Token Gives -> `Answer [ [ { from = start; takes = Any } ] ]
    | Token Rest ->
        skip p;
        if is p Question then all_failures p start;
        rest_arm p start
    | Token Question ->
        skip p;
        `Failure []
    | _ when length > 0 && ahead p length = Token Bang -> asked_arm p
    | _ ->
        if is_name p 0 && ahead p 1 = Token Dot && is_name p 2 then unexpected p "a pattern";
        if is p (Name "_") && ahead p 1 = Token Gives then p.marks.spare.((piece p).token) <- true;
        let patterns = alternatives p in
        let lines = List.map (fun p -> [ p ]) patterns in
        if is p Question then (
          question_mark p;
          List.iter
            (fun (patt : pattern) ->
              match patt.takes with Any | Map_is { slots = []; others = None_left } -> all_failures p start | _ -> ())
            patterns;
          `Failure lines)
        else `Answer lines
  in
  if is p Bar then
    Diagnostic.error (here p) "put alternative patterns in braces"
      ~help:"write `{ Small, Medium } -> ..` or `{ Down, Full }? -> ..`";
  let body = body p in
  (match (head, body.it) with
  | `Failure [], Fail { it = Record []; _ } -> only_passes_on p start
  | `Failure [ [ { takes = Named_as name; _ } ] ], Fail { it = Name again; _ } when again = name.name ->
      only_passes_on p start
  | _ -> ());
  let arm ?(is_rest = false) choices = { at = since p start; is_rest; choices; body } in
  match head with
  | `Rest choices -> Answer (arm ~is_rest:true choices)
  | `Answer choices -> Answer (arm choices)
  | `Failure choices -> Failure (arm ~is_rest:(choices = []) choices)
  | `Asked (effect_, choices) -> Asked { effect_; arm = arm choices }

and only_passes_on p start =
  Diagnostic.error (since p start) "this arm only passes the failure on"
    ~help:"leave it out, and write `?` after the arms, as in `f(n) |> { No? -> 0 }?`"

and all_failures p start = Diagnostic.error (since p start) "a `?` alone takes every failure" ~help:"write `? -> ..`"

(* --- functions *)

and function_ p =
  let start = here p in
  let input =
    if (not (is p Open_round)) || at_slot p 1 || ahead p 1 = Token Close_round then pattern p
    else
      let token = next_token p in
      match bracketed p Close_round (fun () -> untyped p) with
      | [ one ] ->
          (match one.takes with Any | Named_as _ | Map_is { slots = _ :: _; _ } -> spare_brackets p token | _ -> ());
          one
      | _ -> one_input (since p start) ~help:"several values have labels, as in `(.x = x, .y = y) -> ..`"
  in
  let body = body p in
  make p start (Function { takes = [ input ]; body })

(** What stands after [->]: one expression, or lines in braces. *)
and body p =
  if is p Is then
    Diagnostic.error (here p) "`->` stands between what comes in and what it gives"
      ~help:"write `Small -> 20`; `=` stands in values and patterns";
  need p Gives "`->`";
  body_after p (fun () -> braces_or_expression p)

and braces_or_expression p =
  if is p Open_curly && holds_steps p then
    Diagnostic.error (here p) "steps stand in `[ ]`"
      ~help:"`{ }` holds arms, as in `size -> { Small -> 20, Large -> 27 }`";
  expression p

(** Whether the first line in these braces is a step, and no arm. *)
and holds_steps p =
  let rec go at =
    match ahead p at with
    | Token Gives -> false
    | Token Is | Next | End -> true
    | Token kind when Lexer.opens kind -> go (partner p at + 1)
    | Token kind when Lexer.closes kind -> at > 1
    | Token _ -> go (at + 1)
  in
  go 1

(** Steps one after another. The last one is the answer. *)
and lines p close =
  let start = here p in
  match bracketed p close (fun () -> step p) with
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

(** What a type is declared as, and what it fills in. *)
let holds p : ty * fill list =
  let start = here p in
  let arrow_after () = ahead p (partner p 0 + 1) = Token Gives in
  if is p Open_curly && not (arrow_after ()) then (choices p, [])
  else if is p Open_round && not (arrow_after ()) then in_all p start (bracketed p Close_round (fun () -> inner p))
  else (ty p, [])

(** [Item] in [Change(Item): ..]. *)
let type_inputs p =
  if not (is p Open_round) then []
  else (
    tight_before p (piece p);
    let start = here p in
    match bracketed p Close_round (fun () -> capital p "a name for any type, which starts with a capital") with
    | [] -> Diagnostic.error (since p start) "no type stands in these brackets" ~help:"leave them out"
    | names -> names)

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

(** What a type fills in, written outside of their type, as in the older forms. *)
let refuse_outside p start =
  let whole = path_length p 0 in
  let help = "write `Drink: (.name -> String, .price = 20)`" in
  if is p Dot then Diagnostic.error start "a label stands in the `( )` of a type" ~help;
  if whole > 0 && ahead p whole = Token Dot then
    Diagnostic.error start "what a type fills in stands in its own `( )`" ~help;
  match ahead p whole with
  | Token (Name "with") when whole > 0 ->
      Diagnostic.error (here p) "a type that is there already can't get more labels"
        ~help:"make a type of your own, `Title: (...String, .loud = \"{this}!\")`"
  | _ -> ()

let item p =
  let start = here p in
  if is p Double_slash then
    Diagnostic.error start
      (Printf.sprintf "a comment starts with `%s`" Lexer.comment_mark)
      ~help:"`//` divides, and gives a whole number";
  let made exported item = { place = since p start; exported; item } in
  refuse_outside p start;
  if is p Private then
    Diagnostic.error start "`private` stands before a label" ~help:"without `export`, a name stays here";
  let exported = eat p (Token Export) in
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
  | Token (Capital _), Token Bang ->
      let name = capital p "an effect" in
      bang p "the effect";
      let inputs = type_inputs p in
      need p Colon "`:`";
      let ty = ty p in
      let signature =
        match ty.is with
        | Function signature -> signature
        | _ -> Diagnostic.error ty.place "an effect needs the type of a function" ~help:"write it as `String -> Int`"
      in
      made exported (Effect { name; inputs; signature })
  | Token (Capital _), Token Is ->
      Diagnostic.error start "only a type or an effect starts with a capital"
        ~help:"write `:` after the name of a type, or start the name with a small letter"
  | Token (Capital _), _ ->
      let name = capital p "a type" in
      if is p Less && match ahead p 1 with Token (Capital _) -> true | _ -> false then
        Diagnostic.error (here p) "what a type is for stands in `( )`" ~help:"write `Change(Item): ..`";
      let inputs = type_inputs p in
      need p Colon (Printf.sprintf "`:` after `%s`" name.name);
      let holds, fills = holds p in
      made exported (Type { name; inputs; holds; fills })
  | Token (Name _), Token Bang ->
      Diagnostic.error start "an effect starts with a capital" ~help:"a function gets no `!` where it is written"
  | Token (Name _), Token Colon ->
      Diagnostic.error (here p) "a value gets its name with `=`"
        ~help:"only a type and an effect have `:`, and start with a capital"
  | Token (Name _), _ ->
      let name = name p "a name" in
      need p Is "`=` after the name";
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
