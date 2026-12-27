(** Finds where a value was made that turned out to be of the wrong type.

    A mistake often shows far from where it was made: a function gives a text instead of a number, and the error is
    in the line that adds it up. From the line with the error, this goes back through names, calls and branches to
    the expression that made the value. *)

(** Where a value was made, or the part of it that has the type [bad]. *)
val find : State.checker -> State.key -> Syntax.expr -> Types.t -> Syntax.expr

(** Goes back from what a call was sent to where it was made. *)
val find_sent : State.checker -> State.key -> Syntax.expr -> State.key -> Types.t -> (Syntax.expr * Types.t) option
