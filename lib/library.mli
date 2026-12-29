(** The part of the language that is written in Rostfri itself, as the name of each file and what is in it. The build
    makes this from the files in [library/]. *)

val files : (string * string) list

(** The functions for maps that go into a program as wasm. No program can import them. *)
val map_in_wasm : string
