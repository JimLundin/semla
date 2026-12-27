(** What is wrong in a program, with a hint on how to fix it when there is one. *)

type t = {
  place : Source.place;
  message : string;
  help : string option;
  notes : (Source.place * string) list;  (** other places that have to do with it *)
}

exception Error of t

val make : ?help:string -> ?notes:(Source.place * string) list -> Source.place -> string -> t
val error : ?help:string -> Source.place -> string -> 'a

(** How to show a piece of a file, for example with colors. *)
type paint = Source.t -> Source.place -> string

val plain : Source.t -> Source.place -> string

(** The error as shown in a terminal, with the lines it is about. *)
val render : ?paint:paint -> Source.t array -> t -> string

(** The error in short: one line for the message, and one for each note. The name of [file] is left out. *)
val in_lines : file:string -> Source.t array -> t -> string list
