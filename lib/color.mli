(** Which colors a program has in the terminal. They follow the VS Code extension for Rostfri.

    The colors are given as places in the file, so that whoever shows a program can put its own text between the
    words. *)

type t =
  | Comment
  | Keyword  (** also the marks that steer a program, [?] and [!] *)
  | Type  (** and choices *)
  | Function  (** where it gets its name and where it is called, and what a signature reaches *)
  | Text
  | Number

(** Whether to write colors: only to a terminal, and never if [NO_COLOR] is set. *)
val wanted : is_terminal:bool -> bool

(** The colored pieces of a whole file, in order. Names and marks without a color are left out. What isn't Rostfri
    has no colors. *)
val all : string -> (Source.place * t) list

(** Shows any part of these files with its colors. *)
val paint : unit -> Diagnostic.paint
