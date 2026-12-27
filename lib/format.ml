(** Writes a program in the standard layout.

    Spaces, indentation, and the columns of arms and of the parts of a value follow from the program, and so does the
    empty line after a value on several lines. A [when] or a [for] stands on one line, or has each of its steps on a
    line of its own. Other line breaks, comments and single empty lines stay where they were written. *)

open Lexer

(** The longest line that a [when] or a [for] may make. *)
let widest = 100

(** The most spaces that lining up in columns may add to a line. *)
let most_padding = 16

let step = 4

type word = {
  token : int option;  (** nothing for a comment *)
  mutable gap : int;  (** the spaces before it *)
  text : string;
}

type line = { empty_before : bool; indent : int; mutable words : word list }

(** A body, or what stands between two brackets. *)
type frame = {
  stop : int;  (** the first token that isn't in it *)
  mutable column : int option;  (** where its lines start, if it has lines of its own *)
  mutable written : int;  (** where they started in the file *)
  base : int;  (** where the line that opened it starts *)
}

type t = {
  source : string;
  parsed : Parser.parsed;
  tokens : token array;
  heads : Parser.head list;  (** in the order in which they start *)
  breaks : bool array;  (** the tokens that start a line. This is what changes until all is right. *)
  after_comment : bool array;  (** the tokens right after a comment, which always start a line *)
  body_end : int option array;  (** for a token with a body after it, such as [=>]: the first token after the body *)
  step_of : (int * int) option array;
      (** for the [and], [then] and so on of a [when] or a [for]: where that starts, and how much further in this is *)
  after_value : int list array;  (** for a statement right after a value: the [->] before the parts of the value *)
}

let prepare source (parsed : Parser.parsed) =
  let tokens = parsed.lexed.tokens and marks = parsed.marks in
  let count = Array.length tokens in
  let after_comment = Array.make count false in
  List.iter (fun comment -> if comment.before < count then after_comment.(comment.before) <- true) parsed.lexed.comments;
  let body_end = Array.make count None and after_value = Array.make (count + 1) [] in
  List.iter
    (fun ({ opener; stop; kind } : Parser.body) ->
      body_end.(opener) <- Some stop;
      (* The empty line is for what comes after a statement, not for the next part of the same value. *)
      if kind = Held_body && List.mem stop marks.steps then after_value.(stop) <- opener :: after_value.(stop))
    marks.bodies;
  let step_of = Array.make count None in
  List.iter
    (fun ({ start; ask; ands; words; _ } : Parser.head) ->
      List.iter (fun token -> step_of.(token) <- Some (start, step)) ands;
      List.iter (fun token -> step_of.(token) <- Some (start, 0)) (Option.to_list ask @ words))
    marks.heads;
  { source; parsed; tokens;
    heads = List.sort (fun (a : Parser.head) (b : Parser.head) -> compare a.start b.start) marks.heads;
    breaks = Array.map (fun (token : token) -> token.first) tokens;
    after_comment; body_end; step_of; after_value }

let kind f token = f.tokens.(token).kind
let starts_line f token = f.breaks.(token) || f.after_comment.(token) || token = 0

(** A comma at the end of a line says the same as the new line, so it is left out. *)
let is_spare_comma f token =
  let starts = f.parsed.layout.starts_item in
  kind f token = Comma && token + 1 < Array.length starts && starts.(token + 1)

let has_space_between f left right =
  let marks = f.parsed.marks in
  not
    (marks.tight_after.(left) || marks.tight_before.(right)
    || List.mem (kind f left) [ Open_round; Open_square; Dot; Up_to ]
    || (kind f left = Rest && kind f right <> Gives)
    || List.mem (kind f right) [ Close_round; Close_square; Comma; Colon; Dot; Up_to ])

(* --- lines *)

let rec leave frames token = match frames with frame :: rest when frame.stop <= token -> leave rest token | _ -> frames

(** Where a line that starts with this token starts. [current] is the indent of the line before. *)
let indent_of f frames indents ~current token =
  frames := leave !frames token;
  if closes (kind f token) then indents.(f.parsed.layout.partner.(token))
  else
    match f.step_of.(token) with
    | Some (head, more) -> indents.(head) + more
    | None when token = 0 -> 0
    | None -> (
        let written = f.tokens.(token).column in
        match f.body_end.(token - 1) with
        | Some stop ->
            let column = current + step in
            frames := { stop; column = Some column; written; base = column } :: !frames;
            column
        | None ->
            let frame = List.hd !frames in
            let is_first = opens (kind f (token - 1)) in
            if is_first then (
              frame.column <- Some (frame.base + step);
              frame.written <- written);
            let column = Option.value frame.column ~default:frame.base in
            if is_first || f.parsed.layout.starts_item.(token) then column else column + step)

(** Of all the places where a comment can stand, it takes the one furthest in that it was written at. Each is a column
    in the file, and the one that it becomes. *)
let comment_indent (comment : comment) places =
  let furthest = function [] -> None | all -> Some (snd (List.fold_left max (List.hd all) all)) in
  match furthest (List.filter (fun (written, _) -> written <= comment.column) places) with
  | Some column -> column
  | None -> snd (List.fold_left min (List.hd places) places)

let lines f =
  let count = Array.length f.tokens in
  let lines = ref [] in
  let frames = ref [ { stop = max_int; column = Some 0; written = 0; base = 0 } ] in
  let indents = Array.make (count + 1) 0 in
  let comments = ref f.parsed.lexed.comments in
  (* Where the last thing that was written ends in the file, and the last token before this one. *)
  let written = ref 0 and previous = ref None in
  let is_empty_until stop =
    let between = String.sub f.source !written (stop - !written) in
    List.length (String.split_on_char '\n' between) > 2
  in
  let add_word word = let line = List.hd !lines in line.words <- line.words @ [ word ] in
  for token = 0 to count do
    let next = if token < count then Some f.tokens.(token) else None in
    let closing = match next with Some t -> closes t.kind | None -> false in
    (* Everything that ends here has a place for comments. *)
    let ended = List.filter (fun frame -> frame.stop <= token + Bool.to_int closing) !frames in
    let places = List.filter_map (fun frame -> Option.map (fun column -> (frame.written, column)) frame.column) ended in
    let starts = token < count && (!previous = None || starts_line f token) in
    let indent =
      if token = count then 0
      else if starts then
        let current = Option.fold !previous ~none:0 ~some:(fun previous -> indents.(previous)) in
        indent_of f frames indents ~current token
      else (
        frames := leave !frames token;
        indents.(token - 1))
    in
    let places =
      match next with
      | Some _ when closing -> if places = [] then [ (0, indent + step) ] else places
      | Some t -> (t.column, indent) :: places
      | None -> (0, 0) :: places
    in
    (* The first line of a body or a bracket has no empty line before it. *)
    let is_first = Option.fold !previous ~none:true ~some:(fun p -> opens (kind f p) || f.body_end.(p) <> None) in
    let needs_empty = ref (List.exists (fun value -> starts_line f (value + 1)) f.after_value.(token)) in
    let commented = ref false in
    let write_comment (comment : comment) =
      let text = Source.slice f.source comment.at in
      (if (not comment.own_line) && !lines <> [] then
         (* It may stand in a column with others, so the spaces before it stay. *)
         add_word { token = None; gap = max 1 (comment.at.start - !written); text }
       else
         let own = comment_indent comment places in
         (* A comment beside the next statement belongs to it. *)
         let is_needed = !needs_empty && own = indent in
         if is_needed then needs_empty := false;
         let was_empty = is_empty_until comment.at.start && (!commented || not is_first) in
         lines :=
           { empty_before = !lines <> [] && (is_needed || was_empty); indent = own; words = [ { token = None; gap = 0; text } ] }
           :: !lines;
         commented := true);
      written := comment.at.stop
    in
    let here, later = List.partition (fun (comment : comment) -> comment.before <= token) !comments in
    comments := later;
    List.iter write_comment here;
    indents.(token) <- indent;
    match next with
    | None -> ()
    | Some { place; _ } when is_spare_comma f token -> written := place.stop
    | Some { place; kind; _ } ->
        let word = { token = Some token; gap = 0; text = Source.slice f.source place } in
        (if starts then
           let starts_item = !previous = None || f.parsed.layout.starts_item.(token) in
           let was_empty = is_empty_until place.start && starts_item in
           lines := { empty_before = !lines <> [] && (!needs_empty || was_empty); indent; words = [ word ] } :: !lines
         else
           let gap = Bool.to_int (has_space_between f (Option.get !previous) token) in
           add_word { word with gap });
        if opens kind then
          frames := { stop = f.parsed.layout.partner.(token) + 1; column = None; written = 0; base = indent } :: !frames;
        written := place.stop;
        previous := Some token
  done;
  Array.of_list (List.rev !lines)

(* --- columns *)

let width words = List.fold_left (fun width word -> width + word.gap + Source.signs word.text) 0 words

(** Without the comment at its end. *)
let line_width line = line.indent + width (List.filter (fun word -> word.token <> None) line.words)

(** Where a word starts on its line. *)
let column_of line word =
  let rec before = function first :: rest when first != word -> first :: before rest | _ -> [] in
  line.indent + width (before line.words) + word.gap

exception Not_in_columns

(** The marks to line up in a body: the first [=>] of each arm, or the first [->] of each part of a value. *)
let marks_in f lines place ({ opener; stop; kind = body } : Parser.body) =
  let mark = if body = Arms_body then Gives else Holds in
  let line_of token = fst (Hashtbl.find place token) in
  let first = opener + 1 in
  if first >= stop || not (starts_line f first) then raise Not_in_columns;
  for line = line_of first to line_of (stop - 1) do
    if lines.(line).empty_before then raise Not_in_columns
  done;
  let rec go token ~member ~found marks =
    if token >= stop then marks
    else
      let starts = token = first || (f.parsed.layout.starts_item.(token) && starts_line f token) in
      let member = if starts then token else member and found = found && not starts in
      let on_one_line token = if line_of token <> line_of member then raise Not_in_columns in
      if not (is_spare_comma f token) then on_one_line token;
      (* The [->] in a loop or after [...] isn't the one of a field or a key. *)
      let is_mark =
        (not found) && kind f token = mark && not (mark = Holds && List.mem (kind f member) [ For; Rest ])
      in
      let next =
        if opens (kind f token) then (
          let partner = f.parsed.layout.partner.(token) in
          on_one_line partner;
          partner + 1)
        else token + 1
      in
      go next ~member ~found:(found || is_mark) (if is_mark then token :: marks else marks)
  in
  go first ~member:first ~found:false []

let line_up f lines =
  let place = Hashtbl.create 256 in
  let add number line = List.iter (fun word -> Option.iter (fun t -> Hashtbl.replace place t (number, word)) word.token) line.words in
  Array.iteri add lines;
  let of_body (body : Parser.body) =
    match if body.kind = Other_body then [] else marks_in f lines place body with
    | exception Not_in_columns -> ()
    | [] | [ _ ] -> ()
    | marks ->
        let marks = List.map (fun token -> let number, word = Hashtbl.find place token in (lines.(number), word)) marks in
        let columns = List.map (fun (line, word) -> (line, word, column_of line word)) marks in
        let right = List.fold_left (fun right (_, _, column) -> max right column) 0 columns in
        let fits (line, _, column) =
          right - column <= most_padding && line_width line + right - column <= widest
        in
        if List.for_all fits columns then List.iter (fun (_, word, column) -> word.gap <- word.gap + right - column) columns
  in
  List.iter of_body (f.parsed.marks.bodies @ f.parsed.marks.maps)

let write lines =
  let out = Buffer.create 4096 in
  let spaces count = Buffer.add_string out (String.make count ' ') in
  let line { empty_before; indent; words } =
    if empty_before then Buffer.add_char out '\n';
    spaces indent;
    List.iter (fun word -> spaces word.gap; Buffer.add_string out word.text) words;
    Buffer.add_char out '\n'
  in
  Array.iter line lines;
  Buffer.contents out

(* --- when and for *)

let is_below f word = starts_line f (word + 1)

(** The words that come after a body on lines further in, so that they start a line in any layout. *)
let after_body f (head : Parser.head) =
  let ends_below word =
    match f.body_end.(word) with
    | Some stop ->
        (* Also [then x =>] with the steps of the arm on the next lines. *)
        let is_last token =
          f.body_end.(token) = Some stop && token + 1 < stop && is_below f token
        in
        List.exists is_last (List.init (stop - word) (( + ) word))
    | None -> false
  in
  let rec go = function a :: (b :: _ as rest) -> (if ends_below a then [ b ] else []) @ go rest | _ -> [] in
  go head.words

(** Whether a line can end before this token, where nothing ended before. *)
let can_break f token =
  starts_line f token || List.mem (kind f (token - 1)) [ Gives; Holds; Then; Else; With; Is; Open_round ]

let break_before f token =
  if not (starts_line f token) then (
    f.breaks.(token) <- true;
    if kind f (token - 1) = Open_round then f.breaks.(f.parsed.layout.partner.(token - 1)) <- true)

(** Puts one [when] or [for] right, one thing at a time. Tells whether something had to change.

    Each of its words has a line of its own or none has, and the same goes for each [and]. Which of them it is stays
    as it was written, unless a line gets too long. *)
let improve f lines (head : Parser.head) =
  let after_body = after_body f head in
  let is_free token = not (List.mem token after_body || f.after_comment.(token)) in
  let words = List.sort compare (Option.to_list head.ask @ head.words) in
  let change value tokens =
    let wrong = List.filter (fun token -> f.breaks.(token) <> value) tokens in
    List.iter (fun token -> f.breaks.(token) <- value) wrong;
    wrong <> []
  in
  let are_broken tokens = List.exists (fun t -> f.after_comment.(t) || (is_free t && f.breaks.(t))) tokens in
  let ands = are_broken head.ands in
  let all = ands || are_broken words in
  let is_long token =
    let has (line : line) = List.exists (fun word -> word.token = Some token) line.words in
    Array.exists (fun line -> line_width line > widest && has line) lines
  in
  (* A word whose line is too long can have what it gives on the next one. [then x =>] stays where it is. *)
  let below word =
    match f.body_end.(word) with
    | Some stop when is_long word && not (starts_line f (word + 1)) ->
        let is_arm token = kind f token = Gives && f.body_end.(token) = Some stop in
        let opener = Option.value (List.find_opt is_arm (List.init (stop - word) (( + ) word))) ~default:word in
        change true [ opener + 1 ]
    | _ -> false
  in
  if not (can_break f head.start) then false
  else if (all || after_body <> []) && not (starts_line f head.start) then (
    break_before f head.start;
    true)
  else
    change ands head.ands
    || (if all then change true words else change true after_body || change false (List.filter is_free words))
    || (is_long head.start && (not all) && List.length words > 1 && change true words)
    || (is_long head.start && change true head.ands)
    || List.exists below head.words

(** Goes on until everything is right. A [when] inside another one is looked at when the outer one is. *)
let rec settle f rounds =
  let lines = lines f in
  let outermost (changed, at) (head : Parser.head) =
    if head.start >= at && improve f lines head then (true, head.stop) else (changed, at)
  in
  let changed, _ = List.fold_left outermost (false, 0) f.heads in
  if changed && rounds > 0 then settle f (rounds - 1) else lines

(** The program in the standard layout, or what is wrong with it if it can't be read. *)
let format ?(file = 0) source =
  match Parser.read ~file ~ids:(ref 0) source with
  | Error errors -> Error errors
  | Ok parsed ->
      let f = prepare source parsed in
      let lines = settle f (8 * (1 + List.length f.heads)) in
      line_up f lines;
      Ok (write lines)
