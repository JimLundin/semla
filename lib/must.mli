(** Values that are always there, for a reason that the types can't tell. [why] is that reason, and it is shown if it
    turns out to be wrong. *)

(** A mistake in Rostfri itself, never in the program that it reads. *)
exception Broken of string

val broken : string -> 'a
val some : why:string -> 'a option -> 'a
val find : ('key, 'value) Hashtbl.t -> 'key -> why:string -> 'value
val at : 'a list -> int -> why:string -> 'a
val first : 'a list -> why:string -> 'a
val last : 'a list -> why:string -> 'a
