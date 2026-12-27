(** What a program can reach outside of itself. The tests put a made-up world here. *)

type request = { verb : string; path : string; body : string }

type t = {
  print : string -> unit;
  read_line : unit -> (string, string) result;
  read_file : string -> (string, string) result;
  write_file : string -> string -> (unit, string) result;
  get : string -> (string, string) result;
  next_request : int -> (request option, string) result;  (** [None] ends the program *)
  answer : request -> status:int -> string -> unit;
}

(** The program has nothing left to do. *)
exception Ended

(** Does what an effect of the library asks for. [file] and [name] are as in [file.read]. *)
val reach : t -> file:string -> name:string -> Value.t list -> Value.t
