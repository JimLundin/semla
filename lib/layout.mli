(** Says which new lines separate, so that the parser can read them as a comma.

    A line that starts where the first line inside the same brackets starts does what a comma does: [Next]. Any other
    line goes on with the line above, and so does one that starts with [then] or [else]. *)

type shape = Token of Lexer.kind | Next | End

type piece = {
  shape : shape;
  place : Source.place;
  token : int;  (** the token that it is, or that it stands before *)
}

type t = {
  pieces : piece array;
  starts_item : bool array;  (** for each token: a new step, arm, part or line of the file starts with it *)
  partner : int array;  (** for each bracket the one that belongs to it, and for other tokens themselves *)
}

val arrange : string -> stop:int -> Lexer.token array -> t
