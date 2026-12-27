(** Turns new lines and indentation into pieces that the parser can read.

    - A line that starts where the one before it started does what a comma does: [Next].
    - A line further in opens a body after [=>], [->], [<-], [then], [else] and [with], and after [=] if it is an
      arm: [Indent] and [Outdent].
    - Any other line further in goes on with the line above, and so does one that starts with a dot. *)

open Lexer

type shape = Token of kind | Next | Indent | Outdent | End

type piece = {
  shape : shape;
  place : Source.place;
  token : int;  (** the token that it is, or that it stands before *)
  level : bool;  (** [then], [else] or [with] on a line that starts where the statement did *)
}

type t = {
  pieces : piece array;
  starts_item : bool array;  (** for each token: a new step, arm, field or line of the file starts with it *)
  partner : int array;  (** for each bracket the one that belongs to it, and for other tokens themselves *)
}

(** Whether an arm starts at this token: a pattern, and [=>] on the same line. *)
val arm_ahead : Lexer.token array -> int -> bool

val arrange : string -> stop:int -> Lexer.token array -> t
