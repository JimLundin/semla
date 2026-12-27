type kind =
  | Name of string  (** starts with a small letter, or is [_] *)
  | Capital of string  (** a type or a choice *)
  | Number of string
  | Text  (** [".."] *)
  | Raw_text of int  (** [r".."] or [r#".."#], with the number of [#] *)
  | Import
  | Export
  | Private
  | When
  | Then
  | Else
  | With
  | For
  | In
  | From
  | And
  | Or
  | Not
  | Open_round
  | Close_round
  | Open_square
  | Close_square
  | Open_curly
  | Close_curly
  | Comma
  | Colon
  | Is  (** [=] *)
  | Gives  (** [=>] *)
  | Holds  (** [->] *)
  | One_of  (** [<-] *)
  | Ampersand
  | Bar
  | Question
  | Bang
  | Dot
  | Up_to
  | Rest
  | Plus
  | Minus
  | Star
  | Slash
  | Percent
  | Equal
  | Not_equal
  | Less
  | Greater
  | Less_or_equal
  | Greater_or_equal

type token = {
  kind : kind;
  place : Source.place;
  first : bool;  (** the first token on its line *)
  column : int;  (** signs before it on its line *)
}

type comment = { at : Source.place; own_line : bool; column : int; before : int  (** the number of tokens before it *) }
type t = { tokens : token array; comments : comment list }

let opens = function Open_round | Open_square | Open_curly -> true | _ -> false
let closes = function Close_round | Close_square | Close_curly -> true | _ -> false

let words =
  [
    ("import", Import);
    ("export", Export);
    ("private", Private);
    ("when", When);
    ("then", Then);
    ("else", Else);
    ("with", With);
    ("for", For);
    ("in", In);
    ("and", And);
    ("or", Or);
    ("not", Not);
  ]

(** Longest first, so that [...] isn't read as [..] and [.]. *)
let marks =
  [
    ("...", Rest);
    ("..", Up_to);
    ("=>", Gives);
    ("->", Holds);
    ("<-", One_of);
    ("==", Equal);
    ("!=", Not_equal);
    ("<=", Less_or_equal);
    (">=", Greater_or_equal);
    ("(", Open_round);
    (")", Close_round);
    ("[", Open_square);
    ("]", Close_square);
    ("{", Open_curly);
    ("}", Close_curly);
    (",", Comma);
    (":", Colon);
    ("=", Is);
    ("&", Ampersand);
    ("|", Bar);
    ("?", Question);
    ("!", Bang);
    (".", Dot);
    ("+", Plus);
    ("-", Minus);
    ("*", Star);
    ("/", Slash);
    ("%", Percent);
    ("<", Less);
    (">", Greater);
  ]

(* A sign outside of ASCII is taken for a letter. *)
let is_digit c = c >= '0' && c <= '9'
let is_letter c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || Char.code c >= 0x80
let in_word c = is_letter c || is_digit c || c = '_'

(** Whether a word starts with a capital, also one such as [Å]. *)
let is_capital word =
  (word.[0] >= 'A' && word.[0] <= 'Z')
  || (String.length word > 1 && word.[0] = '\xC3' && word.[1] >= '\x80' && word.[1] <= '\x9E' && word.[1] <> '\x97')

(** The place after all signs that fit, from [at]. *)
let rec skip fits text at stop = if at < stop && fits text.[at] then skip fits text (at + 1) stop else at

(** The place after the closing quote, for a text whose first quote is at [at]. *)
let text_end text at stop =
  let rec go at =
    if at >= stop then None
    else
      match text.[at] with
      | '"' -> Some (at + 1)
      | '\n' -> None
      | '\\' when at + 1 < stop && text.[at + 1] <> '\n' -> go (at + 2)
      | '\\' -> None
      | _ -> go (at + 1)
  in
  go (at + 1)

let starts_with mark text at stop = at + String.length mark <= stop && String.sub text at (String.length mark) = mark

(** [from] is only a word where a pattern comes after it, as in [from sum = 0]. Anywhere else it is a name. *)
let mark_from tokens =
  let is_word at =
    at + 1 < Array.length tokens
    &&
    let next = tokens.(at + 1) in
    match next.kind with
    | _ when next.first -> false
    | Name _ | Capital _ -> true
    | Open_round -> next.place.start > tokens.(at).place.stop
    | _ -> false
  in
  Array.mapi
    (fun at token -> if token.kind = Name "from" && is_word at then { token with kind = From } else token)
    tokens

let read_part ~file text start stop =
  let tokens = ref [] and count = ref 0 and comments = ref [] in
  let line = ref start and first = ref true in
  let place start stop : Source.place = { file; start; stop } in
  let column at = Source.signs (String.sub text !line (at - !line)) in
  let push kind at stop =
    tokens := { kind; place = place at stop; first = !first; column = column at } :: !tokens;
    incr count;
    first := false;
    stop
  in
  let unclosed at ending =
    Diagnostic.error
      (place at (at + 1))
      "this text is never closed"
      ~help:("end it with " ^ ending ^ " on the same line")
  in
  let comment at =
    let stop = skip (fun c -> c <> '\n') text at stop in
    let written = String.trim (String.sub text at (stop - at)) in
    let at_ = place at (at + String.length written) in
    comments := { at = at_; own_line = !first; column = column at; before = !count } :: !comments;
    stop
  in
  let raw_text at =
    let quote = skip (( = ) '#') text (at + 1) stop in
    let hashes = quote - at - 1 in
    let ending = "\"" ^ String.make hashes '#' in
    let rec find place =
      if place >= stop || text.[place] = '\n' then unclosed at ("`" ^ ending ^ "`")
      else if starts_with ending text place stop then place + String.length ending
      else find (place + 1)
    in
    push (Raw_text hashes) at (find (quote + 1))
  in
  let number at =
    let whole = skip is_digit text at stop in
    let has_decimals = whole + 1 < stop && text.[whole] = '.' && is_digit text.[whole + 1] in
    let ending = if has_decimals then skip is_digit text (whole + 1) stop else whole in
    let tail = skip in_word text ending stop in
    if tail > ending then
      Diagnostic.error (place at tail) "a number can't run into a word"
        ~help:"numbers are written `12` or `27.5`, and names start with a letter";
    push (Number (String.sub text at (ending - at))) at ending
  in
  let word at =
    let ending = skip in_word text at stop in
    let word = String.sub text at (ending - at) in
    let kind =
      match List.assoc_opt word words with
      | Some kind -> kind
      | None when word.[0] = '_' && word <> "_" ->
          Diagnostic.error (place at ending) "a name starts with a letter"
            ~help:"`_` alone takes any value without naming it"
      | None -> if is_capital word then Capital word else Name word
    in
    push kind at ending
  in
  let mark at =
    let ends_word at = at >= stop || List.mem text.[at] [ ' '; '\n'; '\r' ] in
    let fits (mark, kind) =
      (* `a <-1` is a comparison with -1 *)
      starts_with mark text at stop && (kind <> One_of || ends_word (at + 2))
    in
    match List.find_opt fits marks with
    | Some (mark, kind) -> push kind at (at + String.length mark)
    | None ->
        let help = if text.[at] = ';' then Some "start a new line instead" else None in
        Diagnostic.error ?help (place at (at + 1)) (Printf.sprintf "`%c` means nothing in Rostfri" text.[at])
  in
  let is_raw at =
    let quote = skip (( = ) '#') text (at + 1) stop in
    quote < stop && text.[quote] = '"'
  in
  let rec go at =
    if at < stop then
      go
        (match text.[at] with
        | '\n' ->
            line := at + 1;
            first := true;
            at + 1
        | ' ' -> at + 1
        | '\r' when starts_with "\r\n" text at stop -> at + 1
        | '\t' ->
            Diagnostic.error (place at (at + 1)) "a tab can't be used here" ~help:"use four spaces for each step in"
        | '/' when starts_with "//" text at stop -> comment at
        | '"' -> ( match text_end text at stop with Some ending -> push Text at ending | None -> unclosed at "`\"`")
        | 'r' when is_raw at -> raw_text at
        | c when is_digit c -> number at
        | c when is_letter c || c = '_' -> word at
        | _ -> mark at)
  in
  go start;
  { tokens = mark_from (Array.of_list (List.rev !tokens)); comments = List.rev !comments }

let read ~file text = read_part ~file text 0 (String.length text)
