open Lexer

(** Longer lines are broken. Texts and comments never are, so a line with one of those can still be longer. *)
let widest = 60

(** Brackets with less in them than this aren't worth lines of their own. *)
let least_in_brackets = 20

(** The spaces for each step in. *)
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
  questions : Parser.question list;  (** in the order in which they start *)
  chains : int list list;  (** for each value with calls after it, such as [text.split(" ").len()]: their dots *)
  breaks : bool array;  (** the tokens that start a line. This is what changes until all is right. *)
  items : bool array;  (** the tokens that start a step, an arm or a part. Changes together with [breaks]. *)
  within : int array;  (** the bracket that a token stands in, or -1 *)
  after_comment : bool array;  (** the tokens right after a comment, which always start a line *)
  body_end : int option array;  (** for a token with a body after it, such as [=>]: the first token after the body *)
  if_of : int option array;  (** for a [then] and an [else]: its [if] *)
}

(** The dots of all calls that follow each other on one value. *)
let chains_in (tokens : token array) partner =
  let count = Array.length tokens in
  let is at kind = at < count && tokens.(at).kind = kind in
  let is_name at = at < count && match tokens.(at).kind with Name _ -> true | _ -> false in
  let seen = Array.make count false in
  (* From a dot to the end of what it belongs to. *)
  let rec follow at calls =
    if not (is at Dot && is_name (at + 1)) then List.rev calls
    else (
      seen.(at) <- true;
      let after = if is (at + 2) Bang then at + 3 else at + 2 in
      let rec past at = if is at Open_round then past (partner.(at) + 1) else at in
      if is after Open_round then follow (past after) (at :: calls) else follow (at + 2) calls)
  in
  let is_label at =
    at = 0
    || (tokens.(at).first && match tokens.(at - 1).kind with Open_round | Comma -> true | _ -> is (at + 2) Gives)
    || match tokens.(at - 1).kind with Open_round | Comma | Private -> true | _ -> false
  in
  let chain at = if seen.(at) || (not (is at Dot)) || is_label at then [] else follow at [] in
  List.filter (( <> ) []) (List.init count chain)

let prepare source (parsed : Parser.parsed) =
  let tokens = parsed.lexed.tokens and marks = parsed.marks in
  let count = Array.length tokens in
  let after_comment = Array.make count false in
  List.iter (fun comment -> if comment.before < count then after_comment.(comment.before) <- true) parsed.lexed.comments;
  let body_end = Array.make count None and if_of = Array.make count None in
  List.iter (fun ({ opener; stop } : Parser.body) -> body_end.(opener) <- Some stop) marks.bodies;
  List.iter
    (fun ({ start; words; _ } : Parser.question) -> List.iter (fun word -> if_of.(word) <- Some start) words)
    marks.questions;
  let within = Array.make count (-1) in
  let enter around token =
    let around = if closes tokens.(token).kind then within.(parsed.layout.partner.(token)) else around in
    within.(token) <- around;
    if opens tokens.(token).kind then token else around
  in
  let (_ : int) = List.fold_left enter (-1) (List.init count Fun.id) in
  {
    source;
    parsed;
    tokens;
    questions = List.sort (fun (a : Parser.question) (b : Parser.question) -> compare a.start b.start) marks.questions;
    chains = chains_in tokens parsed.layout.partner;
    breaks = Array.map (fun (token : token) -> token.first) tokens;
    items = Array.copy parsed.layout.starts_item;
    within;
    after_comment;
    body_end;
    if_of;
  }

let kind f token = f.tokens.(token).kind
let starts_line f token = f.breaks.(token) || f.after_comment.(token) || token = 0

(** A comma at the end of a line says the same as the new line, so it is left out. *)
let is_spare_comma f token = kind f token = Comma && token + 1 < Array.length f.items && f.items.(token + 1)

let has_space_between f left right =
  let marks = f.parsed.marks in
  not
    (marks.tight_after.(left) || marks.tight_before.(right)
    || List.mem (kind f left) [ Open_round; Dot; Up_to ]
    || (kind f left = Rest && kind f right <> Gives)
    || List.mem (kind f right) [ Close_round; Comma; Colon; Up_to ]
    || (kind f right = Dot && not (List.mem (kind f left) [ Comma; Private; Open_curly ])))

(* --- lines *)

let rec leave frames token =
  match frames with frame :: rest when frame.stop <= token -> leave rest token | _ -> frames

(** Where a line that starts with this token starts. [current] is the indent of the line before. *)
let indent_of f frames indents ~current token =
  frames := leave !frames token;
  if closes (kind f token) then indents.(f.parsed.layout.partner.(token))
  else
    match f.if_of.(token) with
    | Some start -> indents.(start)
    | None when token = 0 -> 0
    | None -> (
        let written = f.tokens.(token).column in
        match f.body_end.(token - 1) with
        | Some stop ->
            let column = current + step in
            frames := { stop; column = Some column; written; base = column } :: !frames;
            column
        | None ->
            let frame = Must.first !frames ~why:"the frame of the file is never closed" in
            let is_first = opens (kind f (token - 1)) in
            if is_first then (
              frame.column <- Some (frame.base + step);
              frame.written <- written);
            let column = Option.value frame.column ~default:frame.base in
            if is_first || f.items.(token) then column else column + step)

(** Of all the places where a comment can stand, it takes the one furthest in that it was written at. Each is a column
    in the file, and the one that it becomes. *)
let comment_indent (comment : comment) places =
  let furthest = function [] -> None | first :: rest -> Some (snd (List.fold_left max first rest)) in
  match furthest (List.filter (fun (written, _) -> written <= comment.column) places) with
  | Some column -> column
  | None -> snd (List.fold_left min (Must.first places ~why:"a comment has a place") places)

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
  let add_word word =
    let line = Must.first !lines ~why:"a word comes after the start of its line" in
    line.words <- line.words @ [ word ]
  in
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
    let commented = ref false in
    let write_comment (comment : comment) =
      let text = Source.slice f.source comment.at in
      (if (not comment.own_line) && !lines <> [] then
         (* It may stand in a column with others, so the spaces before it stay. *)
         add_word { token = None; gap = max 1 (comment.at.start - !written); text }
       else
         let own = comment_indent comment places in
         let was_empty = is_empty_until comment.at.start && (!commented || not is_first) in
         lines :=
           { empty_before = !lines <> [] && was_empty; indent = own; words = [ { token = None; gap = 0; text } ] }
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
        (match !previous with
        | Some before when not starts ->
            let gap = Bool.to_int (has_space_between f before token) in
            add_word { word with gap }
        | _ ->
            let starts_item = !previous = None || f.items.(token) in
            let was_empty = is_empty_until place.start && starts_item in
            lines := { empty_before = !lines <> [] && was_empty; indent; words = [ word ] } :: !lines);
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
  let rec before = function first :: rest when first.token <> word.token -> first :: before rest | _ -> [] in
  line.indent + width (before line.words) + word.gap

(** The arrows of the rows between two brackets, if they stood in a column. They only do if somebody put spaces there. *)
let column_in f opener =
  let stop = f.parsed.layout.partner.(opener) in
  let rec arrow token =
    if token >= stop then None
    else if kind f token = Gives then Some token
    else if kind f token = Comma then None
    else if opens (kind f token) then arrow (f.parsed.layout.partner.(token) + 1)
    else arrow (token + 1)
  in
  let is_row token = f.within.(token) = opener && (token = opener + 1 || f.items.(token)) in
  let rows = List.filter is_row (List.init (stop - opener - 1) (( + ) (opener + 1))) in
  let arrows = List.filter_map arrow rows in
  let column token =
    ( fst (Source.position f.source f.tokens.(token).place.start),
      snd (Source.position f.source f.tokens.(token).place.start) )
  in
  let has_padding token = f.tokens.(token).place.start - f.tokens.(token - 1).place.stop > 1 in
  match List.map column arrows with
  | (_, first) :: _ :: _ as all
    when List.length arrows = List.length rows
         && List.for_all (fun (_, column) -> column = first) all
         && List.length (List.sort_uniq compare (List.map fst all)) = List.length all
         && List.exists has_padding arrows ->
      arrows
  | _ -> []

let line_up f lines =
  let place = Hashtbl.create 256 in
  let add line =
    List.iter (fun word -> Option.iter (fun t -> Hashtbl.replace place t (line, word)) word.token) line.words
  in
  Array.iter add lines;
  let of_bracket opener =
    let find token = Must.find place token ~why:"every token stands on a line" in
    let columns =
      List.map
        (fun token ->
          let line, word = find token in
          (line, word, column_of line word))
        (column_in f opener)
    in
    let right = List.fold_left (fun right (_, _, column) -> max right column) 0 columns in
    let fits (line, _, column) = line_width line + right - column <= widest in
    if List.for_all fits columns then List.iter (fun (_, word, column) -> word.gap <- word.gap + right - column) columns
  in
  List.iter of_bracket (List.filter (fun token -> opens (kind f token)) (List.init (Array.length f.tokens) Fun.id))

let write lines =
  let out = Buffer.create 4096 in
  let spaces count = Buffer.add_string out (String.make count ' ') in
  let line { empty_before; indent; words } =
    if empty_before then Buffer.add_char out '\n';
    spaces indent;
    List.iter
      (fun word ->
        spaces word.gap;
        Buffer.add_string out word.text)
      words;
    Buffer.add_char out '\n'
  in
  Array.iter line lines;
  Buffer.contents out

(* --- where lines end *)

(** Tells whether something had to change. *)
let change f value tokens =
  let wrong = List.filter (fun token -> f.breaks.(token) <> value) tokens in
  List.iter (fun token -> f.breaks.(token) <- value) wrong;
  wrong <> []

let partner f token = f.parsed.layout.partner.(token)

(** The tokens after [first] up to and including [last]. *)
let between first last = List.init (max 0 (last - first)) (fun at -> first + 1 + at)

(** The first token of each part between two brackets. *)
let parts_of f opener =
  let stop = partner f opener in
  let is_part token =
    f.within.(token) = opener && (token = opener + 1 || f.items.(token) || kind f (token - 1) = Comma)
  in
  if stop = opener + 1 then [] else List.filter is_part (between opener (stop - 1))

(** Gives each part between two brackets a line of its own. *)
let spread f opener =
  let parts = parts_of f opener in
  List.iter (fun token -> f.items.(token) <- true) (List.drop 1 parts);
  change f true (partner f opener :: parts)

(** The [=>] of a function that is the last thing between two brackets. Then only its body gets lines of its own. *)
let last_function f opener =
  let stop = partner f opener in
  match List.rev (parts_of f opener) with
  | [] -> None
  | part :: _ ->
      let is_row =
        match kind f part with Dot | Number _ | Text | Raw_text _ | Minus | Capital _ -> true | _ -> false
      in
      let is_arrow token = f.within.(token) = opener && kind f token = Gives && f.body_end.(token) = Some stop in
      if is_row then None else List.find_opt is_arrow (between part (stop - 1))

(** A brace stands on the line of what it belongs to, and so does [with]. *)
let never_first f =
  let is_wrong token =
    token > 0 && f.breaks.(token)
    &&
    match kind f token with
    | With -> true
    | Open_curly -> not (f.items.(token) || List.mem (kind f (token - 1)) [ Comma; Open_round; Open_curly ])
    | _ -> false
  in
  change f false (List.filter is_wrong (List.init (Array.length f.tokens) Fun.id))

(** What stands in braces is on one line, or has a line for each part. In [( )] some parts may share a line. *)
let improve_bracket f opener =
  let stop = partner f opener in
  let parts = parts_of f opener in
  let is_broken = List.exists (starts_line f) in
  if parts = [] then change f false (List.filter (fun token -> not f.after_comment.(token)) [ stop ])
  else if kind f opener = Open_curly then is_broken (between opener stop) && spread f opener
  else if is_broken parts then (
    let new_lines = List.filter (starts_line f) (List.drop 1 parts) in
    let are_known = List.for_all (fun token -> f.items.(token)) new_lines in
    List.iter (fun token -> f.items.(token) <- true) new_lines;
    change f true [ opener + 1; stop ] || not are_known)
  else
    let is_below = match last_function f opener with Some arrow -> starts_line f (arrow + 1) | None -> false in
    if is_below then change f true [ stop ] else (not f.after_comment.(stop)) && change f false [ stop ]

(** An [if] on several lines has its [then] and its [else] below it. *)
let improve_question f ({ start; words; stop } : Parser.question) =
  let can_start = start = 0 || starts_line f start || List.mem (kind f (start - 1)) [ Gives; Is; Open_round ] in
  List.exists (starts_line f) (between start (stop - 1)) && change f true (if can_start then start :: words else words)

(** Either every call has a line of its own or none has. If one goes on over several lines, the next can't follow it. *)
let improve_chain f dots =
  let ends_lower (dot, next) = List.exists (starts_line f) (between dot (next - 1)) in
  let rec pairs = function a :: (b :: _ as rest) -> (a, b) :: pairs rest | _ -> [] in
  (List.exists (starts_line f) dots || List.exists ends_lower (pairs dots)) && change f true dots

let improve f =
  let brackets = List.filter (fun token -> opens (kind f token)) (List.init (Array.length f.tokens) Fun.id) in
  let any one all = List.fold_left (fun changed it -> one f it || changed) false all in
  List.exists Fun.id
    [ never_first f; any improve_bracket brackets; any improve_question f.questions; any improve_chain f.chains ]

(* --- lines that are too long *)

(** Breaks a line that is too long at one kind of place, the outermost that there is. What fits on a line of its own
    is moved there whole before anything in it is broken. Tells whether there was such a place. *)
let shorten f line =
  let words = List.filter_map (fun word -> Option.map (fun token -> (token, word)) word.token) line.words in
  let why = "a line that is too long has a word" in
  let first = fst (Must.first words ~why) and last = fst (Must.last words ~why) in
  let word_of token = Must.some (List.assoc_opt token words) ~why:"the token stands on this line" in
  let marks = f.parsed.marks in
  let end_of_line = line_width line in
  let depths = Hashtbl.create 32 in
  let enter depth (token, _) =
    let depth = if closes (kind f token) then max 0 (depth - 1) else depth in
    Hashtbl.replace depths token depth;
    if opens (kind f token) then depth + 1 else depth
  in
  let (_ : int) = List.fold_left enter 0 words in
  let deepest = Hashtbl.fold (fun _ -> max) depths 0 in
  let at ~is_last_resort depth =
    let tokens = List.filter (fun token -> Hashtbl.find_opt depths token = Some depth) (List.map fst words) in
    let is_here token = List.mem token tokens in
    let of_kind kinds = List.filter (fun token -> token > first && List.mem (kind f token) kinds) tokens in
    (* Where the line would end if what comes after this token stood on the next one. *)
    let end_below token = line.indent + step + end_of_line - column_of line (word_of (token + 1)) in
    let break_after fits token =
      let is_inside = token < last && not (starts_line f (token + 1) || kind f (token + 1) = Open_curly) in
      is_inside && fits (end_below token) && change f true [ token + 1 ]
    in
    let fits width = width <= widest and is_shorter width = width + step <= end_of_line in
    let parts () =
      let is_broken token = kind f token = Comma && f.within.(token) >= 0 && f.within.(token) < first in
      depth = 0 && List.exists (fun token -> is_broken token && spread f f.within.(token)) tokens
    in
    let questions () =
      let of_question ({ start; words; _ } : Parser.question) =
        List.exists is_here (start :: words) && change f true words
      in
      List.exists of_question f.questions
    in
    let braces () =
      let is_whole token = kind f token = Open_curly && token < last && not (starts_line f (token + 1)) in
      List.exists (spread f) (List.filter is_whole tokens)
    in
    let bodies fits =
      List.exists (break_after fits) (List.filter (fun t -> kind f t = Gives && f.body_end.(t) <> None) tokens)
    in
    (* Not where the part before the first one is too long already: that has to be broken first. *)
    let break_all tokens =
      match List.sort compare tokens with
      | [] -> false
      | first :: _ -> (is_last_resort || fits (column_of line (word_of first))) && change f true tokens
    in
    let joined kinds =
      let is_joining token = has_space_between f (token - 1) token && has_space_between f token (token + 1) in
      break_all (List.filter is_joining (of_kind kinds))
    in
    let hug opener =
      match last_function f opener with
      | Some arrow
        when match List.assoc_opt arrow words with Some word -> fits (column_of line word + 2) | None -> false ->
          if kind f (arrow + 1) = Open_curly then spread f (arrow + 1)
          else change f true [ arrow + 1; partner f opener ]
      | _ -> false
    in
    let brackets ?(of_pattern = false) ~of_call () =
      let is_worth opener =
        let stop = partner f opener in
        let is_pattern =
          stop < last && (kind f (stop + 1) = Is || (kind f (stop + 1) = Gives && f.body_end.(stop + 1) <> None))
        in
        (* In a bracket around one part that ends with a bracket, that one is broken instead. *)
        let has_one = stop > opener + 2 && kind f (stop - 1) <> Close_round in
        let start = column_of line (word_of opener) in
        let stop = match List.assoc_opt stop words with Some word -> column_of line word | None -> end_of_line in
        is_pattern = of_pattern
        && marks.tight_before.(opener) = of_call
        && (List.length (parts_of f opener) > 1 || has_one)
        && stop - start > least_in_brackets
        && not (starts_line f (opener + 1))
      in
      let all = List.filter (fun token -> kind f token = Open_round && is_worth token) tokens in
      List.exists (fun opener -> hug opener || spread f opener) (List.rev all)
    in
    let values = List.filter (fun token -> kind f token = Is && token < last) tokens in
    let calls () =
      let is_long dots = List.length dots > 1 && List.exists is_here dots in
      List.exists
        (fun dots -> is_long dots && break_all (List.filter (fun dot -> dot > first && is_here dot) dots))
        f.chains
    in
    let names () =
      let is_next token = kind f token = Comma && f.within.(token) < 0 && token < last in
      let out = List.filter (fun t -> column_of line (word_of t) > widest - step) (List.filter is_next tokens) in
      match out with next :: _ -> change f true [ next + 1 ] | [] -> false
    in
    let last_resort () =
      bodies is_shorter
      || brackets ~of_pattern:true ~of_call:false ()
      || List.exists (break_after is_shorter) values
      || List.exists joined [ [ And ]; [ Or ]; [ Plus; Minus ]; [ Star; Slash ]; [ Bar ]; [ Ampersand ] ]
      || names ()
    in
    if is_last_resort then last_resort ()
    else
      parts () || questions () || braces () || bodies fits || joined [ And ] || joined [ Or ]
      || brackets ~of_call:false ()
      || List.exists (break_after fits) values
      || calls () || brackets ~of_call:true ()
      || List.exists joined [ [ Plus; Minus ]; [ Star; Slash ]; [ Bar ] ]
  in
  let all = List.init (deepest + 1) Fun.id in
  List.exists (at ~is_last_resort:false) all || List.exists (at ~is_last_resort:true) all

(** Goes on until everything is right. *)
let rec settle f rounds =
  if rounds > 0 && improve f then settle f (rounds - 1)
  else
    let lines = lines f in
    let is_long line = List.exists (fun word -> word.token <> None) line.words && line_width line > widest in
    let shortened = List.filter (fun line -> is_long line && shorten f line) (Array.to_list lines) in
    if rounds > 0 && shortened <> [] then settle f (rounds - 1) else lines

(** Without the brackets that say nothing, as in [(line) => ..]. *)
let without_spare source (parsed : Parser.parsed) =
  let is_spare at (token : token) = if parsed.marks.spare.(at) then Some token.place else None in
  let spare = List.filter_map Fun.id (List.mapi is_spare (Array.to_list parsed.lexed.tokens)) in
  let copy (out, from) (place : Source.place) = (out ^ String.sub source from (place.start - from), place.stop) in
  let out, from = List.fold_left copy ("", 0) spare in
  if spare = [] then None else Some (out ^ String.sub source from (String.length source - from))

let rec format source =
  match Parser.read ~file:0 ~ids:(ref 0) source with
  | Error errors -> Error errors
  | Ok parsed -> (
      match without_spare source parsed with
      | Some source -> format source
      | None ->
          let f = prepare source parsed in
          let lines = settle f (100 + Array.length f.tokens) in
          line_up f lines;
          Ok (write lines))
