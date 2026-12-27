(** Turns new lines and indentation into pieces that the parser can read.

    - A line that starts where the one before it started does what a comma does: [Next].
    - A line further in opens a body after [=>], [->], [<-], [then], [else] and [with], and after [=] if it is an
      arm: [Indent] and [Outdent].
    - Any other line further in goes on with the line above, and so does one that starts with a dot. *)

open Lexer

type shape = Token of kind | Next | Indent | Outdent | End

type piece = {
  shape : shape;
  place : Source.place;
  token : int;  (** the token that it is, or that it stands before *)
  level : bool;  (** [then], [else] or [with] on a line that starts where the statement did *)
}

type t = {
  pieces : piece array;
  starts_item : bool array;  (** for each token: a new step, arm, field or line of the file starts with it *)
  partner : int array;  (** for each bracket the one that belongs to it, and for other tokens themselves *)
}

type frame = {
  bracket : int option;  (** the bracket that opened it, or nothing for a body and the file itself *)
  mutable column : int option;  (** where its lines start. A bracket may have no line of its own. *)
  base : int;  (** where the line that opened it starts *)
}

(** Whether an arm starts at this token: a pattern, and [=>] on the same line. *)
let arm_ahead tokens index =
  let rec go at depth =
    at < Array.length tokens
    && (not (at > index && tokens.(at).first && depth = 0))
    &&
    match tokens.(at).kind with
    | Gives when depth = 0 -> true
    | (Or | When | For | From | Then | Else | With | Is | Comma) when depth = 0 -> false
    | kind when opens kind -> go (at + 1) (depth + 1)
    | kind when closes kind -> depth > 0 && go (at + 1) (depth - 1)
    | _ -> go (at + 1) depth
  in
  go index 0

let closer = function
  | Open_round -> (Close_round, ")")
  | Open_square -> (Close_square, "]")
  | _ -> (Close_curly, "}")

let arrange text ~stop (tokens : token array) =
  let count = Array.length tokens in
  let pieces = ref [] in
  let starts_item = Array.make count false in
  let partner = Array.init count Fun.id in
  let file = { bracket = None; column = Some 0; base = 0 } in
  let frames = ref [ file ] in
  let line_column = ref 0 in
  let end_place = match tokens with [||] -> 0 | _ -> tokens.(0).place.file in
  let end_place : Source.place = { file = end_place; start = stop; stop } in
  let written index = Source.slice text tokens.(index).place in
  let top () = List.hd !frames in
  let is_body () = match !frames with { bracket = None; _ } :: _ :: _ -> true | _ -> false in

  let mark shape token =
    (* A body ends where its last token ends, not where the next line starts. *)
    let place =
      match (shape, !pieces) with
      | (Outdent | Next), last :: _ -> { last.place with start = last.place.stop }
      | _ when token < count -> { (tokens.(token).place) with stop = tokens.(token).place.start }
      | _ -> end_place
    in
    pieces := { shape; place; token; level = false } :: !pieces
  in
  let close_body token =
    frames := List.tl !frames;
    mark Outdent token
  in
  let astray (token : token) =
    Diagnostic.error token.place "this line doesn't line up with any line above it"
      ~help:"start it where the step, arm or item before it starts"
  in
  let not_further_in bracket (token : token) =
    let line, _ = Source.position text token.place.start in
    Diagnostic.error tokens.(bracket).place
      (Printf.sprintf "this `%s` isn't closed before line %d" (written bracket) line)
      ~help:"close it, or move the lines that belong in it further in"
  in

  (* The first token of a line. Says whether it is a word at the level of the statement. *)
  let line index =
    let token = tokens.(index) in
    let opens_body = function
      | Gives | Holds | One_of | Then | Else | With -> true
      | Is -> arm_ahead tokens index
      | _ -> false
    in
    if index = 0 then (
      if token.column > 0 then Diagnostic.error token.place "the first line can't be indented";
      false)
    else if closes token.kind then false
    else
      let before = tokens.(index - 1).kind in
      if opens_body before then (
        let top = top () in
        if token.column <= Option.value top.column ~default:top.base then
          Diagnostic.error token.place
            (Printf.sprintf "something is missing after `%s`" (written (index - 1)))
            ~help:"what belongs to it stands on the same line, or further in on the next";
        mark Indent index;
        frames := { bracket = None; column = Some token.column; base = token.column } :: !frames;
        false)
      else if opens before then (
        let top = top () in
        if token.column <= top.base then not_further_in (index - 1) token;
        top.column <- Some token.column;
        false)
      else
        let is_left () = match (top ()).column with Some start -> token.column < start | None -> false in
        let closed = is_body () && is_left () in
        while is_body () && is_left () do
          close_body index
        done;
        let top = top () in
        if top.column = Some token.column && not (List.mem token.kind [ Dot; Ampersand; Bar ]) then (
          match token.kind with
          | Then | Else | With -> true
          | _ ->
              starts_item.(index) <- true;
              if before <> Comma then mark Next index;
              false)
        else (
          Option.iter (fun bracket -> if token.column <= top.base then not_further_in bracket token) top.bracket;
          if top.bracket <> None && is_left () then astray token;
          (* A line that goes on after a body has to say so. *)
          let goes_on = List.mem token.kind [ Then; Else; With; And; Or; Dot; Ampersand; Bar ] in
          if closed && not goes_on then astray token;
          false)
  in

  let close_bracket index =
    let place = tokens.(index).place in
    match (top ()).bracket with
    | None -> Diagnostic.error place (Printf.sprintf "this `%s` closes nothing" (written index))
    | Some opener ->
        let wanted, sign = closer tokens.(opener).kind in
        (if wanted <> tokens.(index).kind then
           let line, _ = Source.position text tokens.(opener).place.start in
           Diagnostic.error place
             (Printf.sprintf "`%s` can't close `%s` from line %d" (written index) (written opener) line)
             ~help:(Printf.sprintf "a `%s` is missing before it" sign));
        frames := List.tl !frames;
        partner.(opener) <- index;
        partner.(index) <- opener
  in

  let token index =
    let { kind; place; first; column } = tokens.(index) in
    let level = first && line index in
    if first then line_column := column;
    if closes kind then (
      while is_body () do
        close_body index
      done;
      close_bracket index);
    if kind = Comma then (
      let in_bracket = List.exists (fun frame -> frame.bracket <> None) !frames in
      while in_bracket && is_body () do
        close_body index
      done;
      if not in_bracket then
        Diagnostic.error place "a comma can only stand inside brackets" ~help:"start a new line instead");
    let shape = if kind = Comma then Next else Token kind in
    pieces := { shape; place; token = index; level } :: !pieces;
    if opens kind then frames := { bracket = Some index; column = None; base = !line_column } :: !frames
  in
  for index = 0 to count - 1 do
    token index
  done;
  while is_body () do
    close_body count
  done;
  Option.iter
    (fun opener ->
      Diagnostic.error tokens.(opener).place (Printf.sprintf "this `%s` is never closed" (written opener)))
    (top ()).bracket;
  mark End count;
  { pieces = Array.of_list (List.rev !pieces); starts_item; partner }
