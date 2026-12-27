(** Writes a program in the standard layout.

    Spaces, indentation, and the columns of arms and of the parts of a value follow from the program, and so does the
    empty line after a value on several lines. A [when] or a [for] stands on one line, or has each of its steps on a
    line of its own. A line that is too long is broken where the program's structure has a place for it, outermost first.
    Other line breaks, comments and single empty lines stay where they were written. *)

open Lexer

(** Longer lines are broken. Texts and comments never are, so a line with one of those can still be longer. *)
let widest = 60

(** Brackets with less in them than this aren't worth lines of their own. *)
let least_in_brackets = 20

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
  items : bool array;  (** the tokens that start a step, an arm or a part. Changes together with [breaks]. *)
  within : int array;  (** the bracket that a token stands in, or -1 *)
  after_comment : bool array;  (** the tokens right after a comment, which always start a line *)
  body_end : int option array;  (** for a token with a body after it, such as [=>]: the first token after the body *)
  step_of : (int * int) option array;
      (** for the [and], [from], [then] and so on of a [when] or a [for]: where that starts, and how much further in this is *)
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
  let within = Array.make count (-1) in
  let enter around token =
    let around = if closes tokens.(token).kind then within.(parsed.layout.partner.(token)) else around in
    within.(token) <- around;
    if opens tokens.(token).kind then token else around
  in
  ignore (List.fold_left enter (-1) (List.init count Fun.id));
  let step_of = Array.make count None in
  List.iter
    (fun ({ start; parts; ands; words; _ } : Parser.head) ->
      List.iter (fun token -> step_of.(token) <- Some (start, step)) ands;
      List.iter (fun token -> step_of.(token) <- Some (start, 0)) (parts @ words))
    marks.heads;
  { source; parsed; tokens;
    heads = List.sort (fun (a : Parser.head) (b : Parser.head) -> compare a.start b.start) marks.heads;
    breaks = Array.map (fun (token : token) -> token.first) tokens;
    items = Array.copy parsed.layout.starts_item;
    within; after_comment; body_end; step_of; after_value }

let kind f token = f.tokens.(token).kind
let starts_line f token = f.breaks.(token) || f.after_comment.(token) || token = 0

(** A comma at the end of a line says the same as the new line, so it is left out. *)
let is_spare_comma f token =
  kind f token = Comma && token + 1 < Array.length f.items && f.items.(token + 1)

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
            if is_first || f.items.(token) then column
            else
              (* What goes on with a step of a [when] or a [for] stands further in than the step. *)
              let is_around (head : Parser.head) =
                (head.start < token && token < head.stop)
                && starts_line f head.start
                && indents.(head.start) = column + step
              in
              if List.exists is_around f.heads then column + (2 * step) else column + step)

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
           let starts_item = !previous = None || f.items.(token) in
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
      let starts = token = first || (f.items.(token) && starts_line f token) in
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

(** Tells whether something had to change. *)
let change f value tokens =
  let wrong = List.filter (fun token -> f.breaks.(token) <> value) tokens in
  List.iter (fun token -> f.breaks.(token) <- value) wrong;
  wrong <> []

(** Puts one [when] or [for] right, one thing at a time. Tells whether something had to change.

    Each of its words has a line of its own or none has, and the same goes for each [and]. Which of them it is stays
    as it was written, unless [shorten] changes it. *)
let improve f (head : Parser.head) =
  let after_body = after_body f head in
  let is_free token = not (List.mem token after_body || f.after_comment.(token)) in
  let words = List.sort compare (head.parts @ head.words) in
  let are_broken tokens = List.exists (fun t -> f.after_comment.(t) || (is_free t && f.breaks.(t))) tokens in
  let ands = are_broken head.ands in
  let all = ands || are_broken words in
  if not (can_break f head.start) then false
  else if (all || after_body <> []) && not (starts_line f head.start) then (
    break_before f head.start;
    true)
  else
    change f ands head.ands
    || if all then change f true words else change f true after_body || change f false (List.filter is_free words)

(* --- lines that are too long *)

(** Gives each part between two brackets a line of its own. *)
let spread f opener =
  let stop = f.parsed.layout.partner.(opener) in
  let is_next token = kind f (token - 1) = Comma && f.within.(token - 1) = opener in
  let next = List.filter is_next (List.init (stop - opener - 1) (( + ) (opener + 1))) in
  List.iter (fun token -> f.items.(token) <- true) next;
  change f true ((opener + 1) :: stop :: next)

(** Whether [then] or [else] is followed by a key or a name and [->], as in a loop that gives a map. *)
let gives_row f word =
  let is_held key = key + 1 < Array.length f.tokens && kind f (key + 1) = Holds in
  match kind f (word + 1) with
  | Open_square -> is_held f.parsed.layout.partner.(word + 1)
  | Name _ -> is_held (word + 1)
  | _ -> false

(** Breaks a line that is too long at one kind of place, the outermost that there is. What fits on a line of its own
    is moved there whole before anything in it is broken. Tells whether there was such a place. *)
let shorten f line =
  let words = List.filter_map (fun word -> Option.map (fun token -> (token, word)) word.token) line.words in
  let first = fst (List.hd words) and last = fst (List.nth words (List.length words - 1)) in
  let layout = f.parsed.layout and marks = f.parsed.marks in
  let end_of_line = line_width line in
  let depths = Hashtbl.create 32 in
  let enter depth (token, _) =
    let depth = if closes (kind f token) then max 0 (depth - 1) else depth in
    Hashtbl.replace depths token depth;
    if opens (kind f token) then depth + 1 else depth
  in
  ignore (List.fold_left enter 0 words);
  let deepest = Hashtbl.fold (fun _ -> max) depths 0 in
  let at ~is_last_resort depth =
    let here = List.filter (fun (token, _) -> Hashtbl.find depths token = depth) words in
    let tokens = List.map fst here in
    let is_here token = List.mem token tokens in
    let inner = List.filter (fun token -> token > first) tokens in
    let of_kind kinds = List.filter (fun token -> List.mem (kind f token) kinds) inner in
    (* Where the line would end if what comes after this token stood on the next one. *)
    let end_below token = line.indent + step + end_of_line - column_of line (List.assoc (token + 1) words) in
    let break_after fits token =
      let is_inside = token < last && not (starts_line f (token + 1)) in
      is_inside && fits (end_below token) && change f true [ token + 1 ]
    in
    let fits width = width <= widest and is_shorter width = width + step <= end_of_line in
    let parts () =
      let is_broken token =
        let around = f.within.(token) in
        kind f token = Comma && around < first && kind f around = Open_round
      in
      depth = 0
      && List.exists (fun token -> is_broken token && spread f f.within.(token)) tokens
    in
    let steps_of (head : Parser.head) =
      let words = head.parts @ head.words in
      (* A lone [then] can stay where it is, with what it gives below, unless that is a row of a map. *)
      let rows = List.filter (gives_row f) head.words in
      let is_alone = match head.words with [ word ] -> List.length words = 1 && kind f word <> Else | _ -> false in
      let is_whole = rows <> [] || not is_alone in
      let is_broken = is_whole && can_break f head.start && List.exists is_here words && change f true words in
      if is_broken then ignore (change f false (List.map succ rows));
      is_broken
      || (List.exists is_here head.ands && change f true head.ands)
    in
    let bodies fits =
      let is_opener token =
        match (kind f token, f.body_end.(token)) with
        | Gives, Some _ -> true
        (* [then x =>] stays where it is. *)
        | (Then | Else | With), Some _ -> not (gives_row f token || Layout.arm_ahead f.tokens (token + 1))
        | _ -> false
      in
      (* In the middle of a line, what comes after a word always gets lines of its own. *)
      let break token = break_after (if kind f token = Gives || token = first then fits else is_shorter) token in
      List.exists break (List.filter is_opener tokens)
    in
    (* Not where the part before the first one is too long already: that has to be broken first. *)
    let break_all tokens =
      match List.sort compare tokens with
      | [] -> false
      | first :: _ -> (is_last_resort || fits (column_of line (List.assoc first words))) && change f true tokens
    in
    let joined kinds =
      let is_joining token = has_space_between f (token - 1) token && has_space_between f token (token + 1) in
      break_all (List.filter is_joining (of_kind kinds))
    in
    let brackets ?(of_pattern = false) ~of_call () =
      let is_worth opener =
        let stop = layout.partner.(opener) in
        let is_pattern =
          stop < last
          && (List.mem (kind f (stop + 1)) [ Is; In ] || (kind f (stop + 1) = Gives && f.body_end.(stop + 1) <> None))
        in
        let is_between token = kind f token = Comma && f.within.(token) = opener in
        let has_parts = List.exists is_between (List.init (stop - opener) (( + ) opener)) in
        (* In a bracket around one part that ends with a bracket, that one is broken instead. *)
        let has_one = stop > opener + 2 && kind f (stop - 1) <> Close_round in
        let start = column_of line (List.assoc opener words) in
        let stop = match List.assoc_opt stop words with Some word -> column_of line word | None -> end_of_line in
        is_pattern = of_pattern
        && marks.tight_before.(opener) = of_call
        && (has_parts || has_one)
        && stop - start > least_in_brackets
        && not (starts_line f (opener + 1))
      in
      let all = List.filter (fun token -> kind f token = Open_round && is_worth token) tokens in
      List.exists (spread f) (List.rev all)
    in
    let values =
      let is_value token = kind f token = Is && token < last && not (Layout.arm_ahead f.tokens (token + 1)) in
      List.filter is_value tokens
    in
    let calls () =
      let is_next token = kind f (token - 1) = Close_round && kind f token = Dot in
      break_all (List.filter is_next (of_kind [ Dot ]))
    in
    let last_resort () =
      let holding = List.filter (fun token -> kind f token = Holds && f.body_end.(token) <> None) tokens in
      bodies is_shorter
      || brackets ~of_pattern:true ~of_call:false ()
      || List.exists (break_after is_shorter) (values @ holding)
      || List.exists joined [ [ And ]; [ Or ]; [ Plus; Minus ]; [ Star; Slash ] ]
    in
    if is_last_resort then last_resort () else
    parts ()
    || List.exists steps_of f.heads
    || bodies fits
    || joined [ And ] || joined [ Or ]
    || brackets ~of_call:false ()
    || List.exists (break_after fits) values
    || calls ()
    || brackets ~of_call:true ()
    || List.exists joined [ [ Plus; Minus ]; [ Star; Slash ] ]
  in
  let all = List.init (deepest + 1) Fun.id in
  List.exists (at ~is_last_resort:false) all || List.exists (at ~is_last_resort:true) all

(** Goes on until everything is right. A [when] inside another one is looked at when the outer one is. *)
let rec settle f rounds =
  let lines = lines f in
  let outermost (changed, at) (head : Parser.head) =
    if head.start >= at && improve f head then (true, head.stop) else (changed, at)
  in
  let changed, _ = List.fold_left outermost (false, 0) f.heads in
  let is_long line = List.exists (fun word -> word.token <> None) line.words && line_width line > widest in
  let shortened () = List.filter (fun line -> is_long line && shorten f line) (Array.to_list lines) <> [] in
  if rounds > 0 && (changed || shortened ()) then settle f (rounds - 1) else lines

(** The program in the standard layout, or what is wrong with it if it can't be read. *)
let format ?(file = 0) source =
  match Parser.read ~file ~ids:(ref 0) source with
  | Error errors -> Error errors
  | Ok parsed ->
      let f = prepare source parsed in
      let lines = settle f (100 + (8 * List.length f.heads)) in
      line_up f lines;
      Ok (write lines)
