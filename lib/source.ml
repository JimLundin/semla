(** The files of a program, and places in them. *)

type t = { name : string; text : string }

(** A piece of a file, in bytes, up to but not including [stop]. [file] is a place in the list of files. *)
type place = { file : int; start : int; stop : int }

(** From the start of the first to the end of the second. *)
let upto first last = { first with stop = max first.start last.stop }

let slice text place = String.sub text place.start (place.stop - place.start)

(** The number of signs in a text, where [å] is one and not two. *)
let signs text =
  let is_start byte = Char.code byte land 0xC0 <> 0x80 in
  String.fold_left (fun count byte -> if is_start byte then count + 1 else count) 0 text

(** The byte where the line around this byte starts. *)
let line_start text at =
  match String.rindex_from_opt text (at - 1) '\n' with
  | Some before when at > 0 -> before + 1
  | _ -> 0
  | exception Invalid_argument _ -> 0

(** Without the end of the line. *)
let line_at text at =
  let start = line_start text at in
  let stop = Option.value (String.index_from_opt text start '\n') ~default:(String.length text) in
  let stop = if stop > start && text.[stop - 1] = '\r' then stop - 1 else stop in
  String.sub text start (stop - start)

(** The line and the column, both counted from 1. *)
let position text at =
  let at = min at (String.length text) in
  let start = line_start text at in
  let lines = String.fold_left (fun count c -> if c = '\n' then count + 1 else count) 1 (String.sub text 0 start) in
  (lines, 1 + signs (String.sub text start (at - start)))

let without_margin line =
  let rec first at = if at < String.length line && line.[at] = ' ' then first (at + 1) else at in
  let at = first 0 in
  String.sub line at (String.length line - at)
