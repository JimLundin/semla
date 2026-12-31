open Lexer

type shape = Token of kind | Next | End
type piece = { shape : shape; place : Source.place; token : int  (** the token that it is, or that it stands before *) }

type t = {
  pieces : piece array;
  starts_item : bool array;  (** for each token: a new step, arm, part or line of the file starts with it *)
  partner : int array;  (** for each bracket the one that belongs to it, and for other tokens themselves *)
}

type frame = {
  bracket : int option;  (** the bracket that opened it, or nothing for the file itself *)
  mutable column : int option;  (** where its lines start. What follows on the same line has no line of its own. *)
  base : int;  (** where the line that opened it starts *)
}

let closer = function
  | Open_round -> (Close_round, ")")
  | Open_square -> (Close_square, "]")
  | _ -> (Close_curly, "}")

let arrange text ~stop (tokens : token array) =
  let count = Array.length tokens in
  let pieces = ref [] in
  let starts_item = Array.make count false in
  let partner = Array.init count Fun.id in
  let frames = ref [ { bracket = None; column = Some 0; base = 0 } ] in
  let line_column = ref 0 in
  let written index = Source.slice text tokens.(index).place in
  let line_of index = fst (Source.position text tokens.(index).place.start) in
  let top () = Must.first !frames ~why:"the frame of the file is never closed" in
  let astray index =
    match (top ()).bracket with
    | Some opener when tokens.(index).column <= (top ()).base ->
        Diagnostic.error tokens.(opener).place
          (Printf.sprintf "this `%s` isn't closed before line %d" (written opener) (line_of index))
          ~help:"close it, or move the lines that belong in it further in"
    | _ ->
        Diagnostic.error tokens.(index).place "this line doesn't line up with any line above it"
          ~help:"start it where the step, arm or part before it starts"
  in
  (* The first token of a line. *)
  let line index =
    let token = tokens.(index) and top = top () in
    if index = 0 then (if token.column > 0 then Diagnostic.error token.place "the first line can't be indented")
    else if not (closes token.kind || List.mem token.kind [ Then; Else; Pipe ]) then
      if opens tokens.(index - 1).kind then (
        if token.column <= top.base then astray index;
        top.column <- Some token.column)
      else
        match top.column with
        | Some start when token.column < start -> astray index
        | Some start when token.column = start ->
            starts_item.(index) <- true;
            if tokens.(index - 1).kind <> Comma then
              let last = tokens.(index - 1).place in
              pieces := { shape = Next; place = { last with start = last.stop }; token = index } :: !pieces
        | _ -> if token.column <= top.base && top.bracket <> None then astray index
  in
  let close index =
    let place = tokens.(index).place in
    match (top ()).bracket with
    | None -> Diagnostic.error place (Printf.sprintf "this `%s` closes nothing" (written index))
    | Some opener ->
        let wanted, sign = closer tokens.(opener).kind in
        if wanted <> tokens.(index).kind then
          Diagnostic.error place
            (Printf.sprintf "`%s` can't close `%s` from line %d" (written index) (written opener) (line_of opener))
            ~help:(Printf.sprintf "a `%s` is missing before it" sign);
        frames := List.drop 1 !frames;
        partner.(opener) <- index;
        partner.(index) <- opener
  in
  let token index ({ kind; place; first; column } : token) =
    if first then (
      line index;
      line_column := column);
    if closes kind then close index;
    let shape = if kind = Comma then Next else Token kind in
    pieces := { shape; place; token = index } :: !pieces;
    if opens kind then frames := { bracket = Some index; column = None; base = !line_column } :: !frames
  in
  Array.iteri token tokens;
  Option.iter
    (fun opener -> Diagnostic.error tokens.(opener).place (Printf.sprintf "this `%s` is never closed" (written opener)))
    (top ()).bracket;
  let file = if count = 0 then 0 else tokens.(0).place.file in
  pieces := { shape = End; place = { file; start = stop; stop }; token = count } :: !pieces;
  { pieces = Array.of_list (List.rev !pieces); starts_item; partner }
