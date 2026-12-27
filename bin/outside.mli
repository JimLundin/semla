(** The real world: the terminal, files and the network. *)

open Rostfri

(** What went wrong, without the name of the file, which the program knows. *)
val reason_of : string -> string -> string

val write_file : string -> string -> (unit, string) result
val world : unit -> World.t
