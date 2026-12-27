(** The files of a program, and places in them. *)

type t = { name : string; text : string }

(** A piece of a file, in bytes, up to but not including [stop]. [file] is a place in the list of files. *)
type place = { file : int; start : int; stop : int }

(** From the start of the first to the end of the second. *)
val upto : place -> place -> place

val slice : string -> place -> string

(** The number of signs in a text, where [å] is one and not two. *)
val signs : string -> int

(** The byte where the line around this byte starts. *)
val line_start : string -> int -> int

(** Without the end of the line. *)
val line_at : string -> int -> string

(** The line and the column, both counted from 1. *)
val position : string -> int -> int * int

val without_margin : string -> string
