(** The functions that can't be written in Rostfri itself. *)

(** A call that no program should make, and that the checker doesn't find. *)
exception Wrong of { message : string; help : string option }

(** Where [mark] stands in the text from [start] on. *)
val find : string -> string -> int -> int option

val call : Program.built_in -> Value.t list -> Value.t
