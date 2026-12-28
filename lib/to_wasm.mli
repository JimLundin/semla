(** Makes wasm of a program that the checker has found no mistakes in.

    It leaves as much as it can to wasm: a failure that leaves a function is an exception, a [match] that answers effects
    switches stacks, a call on the last line takes the place of its function, and texts and memory belong to the engine.
    Only what [main] needs is in the module.

    Not everything in the language works yet. What doesn't is a mistake in the program, with its place. *)

val program : State.checker -> (Wasm.t, Diagnostic.t) result
