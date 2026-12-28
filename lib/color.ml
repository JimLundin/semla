type t =
  | Comment
  | Keyword  (** also the marks that steer a program, [?] and [!] *)
  | Type  (** and choices *)
  | Function  (** where it gets its name and where it is called, and what a signature reaches *)
  | Text
  | Number

(** What a terminal needs before the colored piece. [plain] comes after it. *)
let code = function
  | Comment | Number -> "\027[32m"
  | Keyword -> "\027[35m"
  | Type -> "\027[36m"
  | Function -> "\027[33m"
  | Text -> "\027[31m"

let plain = "\027[39m"
let wanted ~is_terminal = is_terminal && Option.value (Sys.getenv_opt "NO_COLOR") ~default:"" = ""

(** Whether a function, or the type of one, starts at this token: what it takes stands before its [=>]. *)
let starts_function (tokens : Lexer.token array) start =
  let rec go at depth =
    at < Array.length tokens
    && (at = start || depth > 0 || not tokens.(at).first)
    &&
    match tokens.(at).kind with
    | Gives when depth = 0 -> true
    | kind when Lexer.opens kind -> go (at + 1) (depth + 1)
    | kind when Lexer.closes kind -> depth > 0 && go (at + 1) (depth - 1)
    | Name _ | Capital _ | Dot -> go (at + 1) depth
    | _ -> depth > 0 && go (at + 1) depth
  in
  go start 0

let kind_at (tokens : Lexer.token array) at =
  if at >= 0 && at < Array.length tokens then Some tokens.(at).kind else None

let is_function (tokens : Lexer.token array) at =
  let kind = kind_at tokens in
  let starts_line = (tokens.(at).first && tokens.(at).column = 0) || kind (at - 1) = Some Lexer.Export in
  match (kind (at + 1), kind (at + 2)) with
  (* [f(x)], [f!(x)], and a method where it is written, [shelf.sell(drink) => ..] *)
  | Some Open_round, _ when not tokens.(at + 1).first -> true
  | Some Bang, Some Open_round -> true
  (* [name = x => ..] *)
  | Some Is, Some _ -> starts_function tokens (at + 2)
  (* the trait [price: This => Number] *)
  | Some Colon, Some _ -> starts_line && starts_function tokens (at + 2)
  | _ -> false

(** An effect is written as a type, and does what a function does: [Read!(name)], [Ask!: Int => Int], and both names in
    [! file.Read & Ask]. *)
let is_effect (tokens : Lexer.token array) at =
  let kind = kind_at tokens in
  let before =
    match (kind (at - 1), kind (at - 2)) with
    (* The [!] at the end of an import belongs to the line above. *)
    | _ when tokens.(at).first && tokens.(at).column = 0 -> None
    | Some Lexer.Dot, Some (Lexer.Name _) -> kind (at - 3)
    | before, _ -> before
  in
  (* In [This => Int ! file.Read] the [!] belongs to what comes after it. *)
  let ends = match kind (at + 2) with Some (Lexer.Name _ | Capital _) -> tokens.(at + 2).first | _ -> true in
  (kind (at + 1) = Some Lexer.Bang && ends) || before = Some Lexer.Bang || before = Some Lexer.Ampersand

(** A text has the color of a text, and the values in its braces those of code. *)
let rec of_text ~file text (place : Source.place) =
  let piece start stop = if start < stop then [ ({ place with start; stop }, Text) ] else [] in
  let rec go start at =
    if at >= place.stop then piece start place.stop
    else
      match text.[at] with
      | '\\' -> go start (at + 2)
      | '{' when text.[at + 1] = '{' -> go start (at + 2)
      | '{' -> (
          match String.index_from_opt text at '}' with
          | Some stop when stop < place.stop ->
              let ends = if text.[stop - 1] = '?' && text.[stop - 2] = ':' then stop - 2 else stop in
              let inside =
                match Lexer.read_part ~file text (at + 1) ends with
                | { tokens; _ } -> of_tokens ~file text tokens
                | exception Diagnostic.Error _ -> []
              in
              piece start at @ inside @ go (stop + 1) (stop + 1)
          | _ -> piece start place.stop)
      | _ -> go start (at + 1)
  in
  go place.start place.start

and of_tokens ~file text tokens =
  let one at (token : Lexer.token) =
    let is color = [ (token.place, color) ] in
    match token.kind with
    | Text -> of_text ~file text token.place
    | Raw_text _ -> is Text
    | Number _ -> is Number
    | Capital _ -> is (if is_effect tokens at then Function else Type)
    | Name _ -> if is_function tokens at then is Function else []
    | Import | Export | Private | From | With | Match | If | Then | Else | And | Or | Not | Question | Bang ->
        is Keyword
    | _ -> []
  in
  List.concat (List.mapi one (Array.to_list tokens))

let all text =
  match Lexer.read ~file:0 text with
  | exception Diagnostic.Error _ -> []
  | { tokens; comments } ->
      let comments = List.map (fun (comment : Lexer.comment) -> (comment.at, Comment)) comments in
      let by_place ((a : Source.place), _) ((b : Source.place), _) = Int.compare a.start b.start in
      List.sort by_place (of_tokens ~file:0 text tokens @ comments)

let paint () : Diagnostic.paint =
  let known = Hashtbl.create 4 in
  fun file part ->
    let colors =
      match Hashtbl.find_opt known file.name with
      | Some colors -> colors
      | None ->
          let colors = all file.text in
          Hashtbl.replace known file.name colors;
          colors
    in
    let out = Buffer.create 100 in
    let copy start stop = Buffer.add_string out (Source.slice file.text { part with start; stop }) in
    let one at ((place : Source.place), color) =
      let start = max place.start at and stop = min place.stop part.stop in
      if start >= stop then at
      else (
        copy at start;
        Buffer.add_string out (code color);
        copy start stop;
        Buffer.add_string out plain;
        stop)
    in
    let last = List.fold_left one part.start colors in
    copy last part.stop;
    Buffer.contents out
