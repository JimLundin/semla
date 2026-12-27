(** Writes a program in the standard layout.

    Spaces, indentation, and the columns of arms and of the parts of a value follow from the program, and so does the
    empty line after a value on several lines. A [when] or a [for] stands on one line, or has each of its steps on a
    line of its own. A line that is too long is broken where the program's structure has a place for it, outermost first.
    Other line breaks, comments and single empty lines stay where they were written. *)

(** The program in the standard layout, or what is wrong with it if it can't be read. *)
val format : string -> (string, Diagnostic.t list) result
