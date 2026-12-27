(** A program with its types in it: what every name is, and the whole type under each function. *)

(** Something to show after a byte in the file. A whole type stands on lines of its own, as far in as [from]. *)
type insert = { at : int; text : string; from : int; own_line : bool }

(** Everything there is to show in a file. *)
val inserts : State.checker -> int -> insert list

(** The file with all of it written in. [mark] is put around what isn't there, and [paint] shows the file itself. *)
val write : mark:(string -> string) -> paint:Diagnostic.paint -> Source.t -> int -> insert list -> string
