(** Writes a program in the standard layout.

    A bracket keeps what stands in it on one line, or has each part on a line of its own, four spaces further in, with the
    closing bracket on its own line. Arrows of parts and arms that follow each other stand in one column where that fits.
    A line that is too long is broken where the program's structure has a place for it, outermost first. Texts are never
    broken. Comments and single empty lines stay where they were written. *)

(** The program in the standard layout, or what is wrong with it if it can't be read. *)
val format : string -> (string, Diagnostic.t list) result
