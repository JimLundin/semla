(** Which values patterns take: what no arm takes, and what two arms take. *)

open Syntax

(** The patterns for one value after another. Nothing stands for a pattern that takes everything. *)
type line = pattern option list

val is_all : Syntax.pattern option -> bool

(** The keys and the values of a map, if it is one. *)
val map_of : State.checker -> Types.t -> (Types.t * Types.t) option

(** The labels of a product, if it is one. *)
val record_of : State.checker -> Types.t -> (string * Types.t) list option

(** Whether a part of a pattern is for this key. *)
val is_key : Types.literal -> Syntax.key_pattern * Syntax.pattern -> bool

(** The only value that a pattern takes, if there is just one. *)
val literal : State.checker -> Syntax.pattern option -> Types.literal option

(** Whether it looks for fields by name. *)
val has_fields : Syntax.pattern -> bool

(** [Card(n)] asks an [Order] only which payment it is, so for that it becomes [(...Card(n), ...)]. *)
val on_core : State.checker -> Types.t -> Syntax.pattern -> Syntax.pattern

(** A type for which nothing is said about its inputs. *)
val any_of : State.checker -> int -> Types.t

(** The type that a pattern asks for, if it isn't just a name. Its inputs can be {!Types.Any}. *)
val type_of_pattern : State.checker -> Syntax.pattern -> Types.t option

(** Values that no line takes, as they are shown in an error. *)
val missing : State.checker -> line list -> Types.t list -> string list option

(** Whether some value fits both lines. *)
val both_take : State.checker -> line -> line -> Types.t list -> bool

(** The possible types of the original value in an arm with this pattern. *)
val narrow : State.checker -> Syntax.pattern -> Types.t -> Types.t

(** What is left of the type of one value when these lines have taken theirs. *)
val left : State.checker -> line list -> Types.t -> Types.t

(** Whether every value of the type fits the pattern. *)
val always_fits : State.checker -> Syntax.pattern -> Types.t -> bool
