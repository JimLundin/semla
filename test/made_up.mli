(** A made-up world for the programs, where everything they do outside is written down. *)

open Rostfri

(** A new world, and what has been printed in it so far. *)
val world : unit -> World.t * Buffer.t
