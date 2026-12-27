(** Which colors a program has in the terminal. They follow the VS Code extension for Rostfri.

    The colors are given as places in the file, so that whoever shows a program can put its own text between the
    words. *)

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

(** Whether to write colors: only to a terminal, and never if [NO_COLOR] is set. *)
let wanted ~is_terminal = is_terminal && Option.value (Sys.getenv_opt "NO_COLOR") ~default:"" = ""

(** Whether a function starts at this token: an arm, with its [=>] before anything that no pattern has. *)
let starts_arm (tokens : Lexer.token array) start =
  let rec go at depth =
    at < Array.length tokens
    && (at = start || depth > 0 || not tokens.(at).first)
    &&
    match tokens.(at).kind with
    | Gives when depth = 0 -> true
    | kind when Lexer.opens kind -> go (at + 1) (depth + 1)
    | kind when Lexer.closes kind -> depth > 0 && go (at + 1) (depth - 1)
    | Name _ | Capital _ | Number _ | Text | Raw_text _ | Colon | Holds | Bar | Dot | Minus | Rest -> go (at + 1) depth
    | _ -> depth > 0 && go (at + 1) depth
  in
  go start 0

let is_function (tokens : Lexer.token array) at =
  let kind at = if at >= 0 && at < Array.length tokens then Some tokens.(at).kind else None in
  let starts_line = (tokens.(at).first && tokens.(at).column = 0) || kind (at - 1) = Some Export in
  match (kind (at + 1), kind (at + 2)) with
  (* [f(x)] and [f!(x)] *)
  | Some Open_round, _ when not tokens.(at + 1).first -> true
  | Some Bang, Some Open_round -> true
  (* [name = x => ..], or [name =] with arms under it *)
  | Some Is, Some _ when starts_arm tokens (at + 2) -> true
  (* [price: This => Number], and [random!: Int => Int] *)
  | Some Colon, Some _ when starts_line && starts_arm tokens (at + 2) -> true
  | Some Bang, Some Colon -> starts_line
  (* [file] and [net] in [! file & net] *)
  | next, _ -> ( match kind (at - 1) with Some (Bang | Ampersand) -> next <> Some Dot | _ -> false)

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
    | Capital _ -> is Type
    | Name _ -> if is_function tokens at then is Function else []
    | Import | Export | Private | When | Then | Else | With | For | In | From | And | Or | Not | Question | Bang -> is Keyword
    | _ -> []
  in
  List.concat (List.mapi one (Array.to_list tokens))

(** The colored pieces of a whole file, in order. Names and marks without a color are left out. What isn't Rostfri
    has no colors. *)
let all text =
  match Lexer.read ~file:0 text with
  | exception Diagnostic.Error _ -> []
  | { tokens; comments } ->
      let comments = List.map (fun (comment : Lexer.comment) -> (comment.at, Comment)) comments in
      let by_place ((a : Source.place), _) ((b : Source.place), _) = Int.compare a.start b.start in
      List.sort by_place (of_tokens ~file:0 text tokens @ comments)

(** Shows any part of these files with its colors. *)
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
