(** Errors: what is wrong, where the mistake is likely made, and which call led there. *)

(** All errors, in the order of the files and their lines. *)
val all : State.checker -> State.key list -> Diagnostic.t list
