(** What is wrong in a program, with a hint on how to fix it when there is one. *)

type t = {
  place : Source.place;
  message : string;
  help : string option;
  notes : (Source.place * string) list;  (** other places that have to do with it *)
}

exception Error of t

let make ?help ?(notes = []) place message = { place; message; help; notes }
let error ?help place message = raise (Error (make ?help place message))

(** How to show a piece of a file, for example with colors. *)
type paint = Source.t -> Source.place -> string

let plain (file : Source.t) place = Source.slice file.text place

(** A place in a file, with its line and what there is to say about it. *)
let show_place (paint : paint) (files : Source.t array) ((place : Source.place), message) =
  let file = files.(place.file) in
  let line, column = Source.position file.text place.start in
  let text = Source.line_at file.text place.start in
  let start = Source.line_start file.text place.start in
  let shown = paint file { place with start; stop = start + String.length text } in
  let covered = List.hd (String.split_on_char '\n' (Source.slice file.text place)) in
  let left = Source.signs text - column + 1 in
  let width = max 1 (min (Source.signs covered) left) in
  let number = string_of_int line in
  let margin = String.make (String.length number) ' ' in
  let pointer = String.make (column - 1) ' ' ^ String.make width '^' in
  let pointer = if message = "" then pointer else pointer ^ " " ^ message in
  Printf.sprintf "%s--> %s:%d:%d\n%s |\n%s | %s\n%s | %s\n" margin file.name line column margin number shown margin
    pointer

(** The error as shown in a terminal, with the lines it is about. *)
let render ?paint files error =
  let word = if paint = None then "error" else "\027[1;31merror\027[0m" in
  let show = show_place (Option.value paint ~default:plain) files in
  let help =
    match error.help with
    | None -> ""
    | Some help ->
        let line, _ = Source.position files.(error.place.file).text error.place.start in
        Printf.sprintf "%s = help: %s\n" (String.make (String.length (string_of_int line)) ' ') help
  in
  Printf.sprintf "%s: %s\n" word error.message
  ^ show (error.place, "")
  ^ help
  ^ String.concat "" (List.map show error.notes)

(** The error in short: one line for the message, and one for each note. The name of [file] is left out. *)
let in_lines ~file:name (files : Source.t array) error =
  let line ((place : Source.place), message) =
    let file = files.(place.file) in
    let number = string_of_int (fst (Source.position file.text place.start)) in
    (if file.name = name then number else file.name ^ ":" ^ number) ^ ": " ^ message
  in
  line (error.place, error.message) :: List.map (fun note -> "   " ^ line note) error.notes
