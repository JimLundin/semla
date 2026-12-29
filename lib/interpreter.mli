(** Runs a program that the checker has found no mistakes in.

    A failure is an exception in OCaml too, and what a program does outside is an effect there, so a [match] with its
    three kinds of arms becomes a [match] here. *)

(** Does a call that something else waits for. A web page has little room for those, so it makes some here. *)
type wait = (unit -> Value.t) -> Value.t

type outcome = (unit, Diagnostic.t) result

(** Runs [main]. What comes out is a mistake in the program that only shows when it runs. *)
val run : ?wait:wait -> Program.t -> World.t -> outcome

(** Runs every function whose name starts with [test_], and gives what came of each. *)
val test : Program.t -> World.t -> ((string * outcome) list, Diagnostic.t) result
