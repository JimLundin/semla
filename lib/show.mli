(** Types as people read them. *)

open Types

(** The names of the unknown types in one piece of text: [A], [B] and so on, [K] for keys and [E] for failures. *)
type letters = {
  mutable types : (unknown * string) list;
  mutable failures : (unknown * string) list;
  mutable shown : unknown list;  (** in the order in which they were first shown *)
  mutable inside : unknown list;  (** those that are being written now, from the inside out *)
  mutable round : unknown list;  (** those that have themselves as a part, so they need a letter as well *)
  mutable keys : int;
  mutable values : int;
}

val letters : unit -> letters
val letter : letters -> Types.unknown -> is_key:bool -> string

(** Without the ones that look the same. *)
val distinct : 'a list -> 'a list

val asks_of : State.checker -> Types.unknown -> Types.ask list

(** A value as it is written out. *)
val literal : State.checker -> Types.literal -> string

(** A type as people read it. *)
val show : State.checker -> letters -> Types.t -> string

(** With brackets around an arrow. *)
val show_simple : State.checker -> letters -> Types.t -> string

(** [(A, Int) -> B ? E], for a function that isn't known. *)
val call_of : State.checker -> letters -> Types.t list -> Types.unknown -> string

val function_ : State.checker -> letters -> Types.t list -> Types.outcome -> string

(** The reasons of failures, with their [?], as in a type. Nothing if there are none. *)
val show_fails : State.checker -> letters -> Types.Reasons.t -> string

(** The effects, as after the [!] in a type. *)
val show_reaches : State.checker -> Types.Reaches.t -> string

val quoted : State.checker -> letters -> Types.t -> string
val piece : State.checker -> letters -> State.piece -> string
