type t = { name : string; text : string }
type place = { file : int; start : int; stop : int }

let upto first last = { first with stop = max first.start last.stop }
let slice text place = String.sub text place.start (place.stop - place.start)

let signs text =
  let is_start byte = Char.code byte land 0xC0 <> 0x80 in
  String.fold_left (fun count byte -> if is_start byte then count + 1 else count) 0 text

let line_start text at =
  match String.rindex_from_opt text (at - 1) '\n' with
  | Some before when at > 0 -> before + 1
  | _ -> 0
  | exception Invalid_argument _ -> 0

let line_at text at =
  let start = line_start text at in
  let stop = Option.value (String.index_from_opt text start '\n') ~default:(String.length text) in
  let stop = if stop > start && text.[stop - 1] = '\r' then stop - 1 else stop in
  String.sub text start (stop - start)

let position text at =
  let at = min at (String.length text) in
  let start = line_start text at in
  let lines = String.fold_left (fun count c -> if c = '\n' then count + 1 else count) 1 (String.sub text 0 start) in
  (lines, 1 + signs (String.sub text start (at - start)))

let without_margin line =
  let rec first at = if at < String.length line && line.[at] = ' ' then first (at + 1) else at in
  let at = first 0 in
  String.sub line at (String.length line - at)
