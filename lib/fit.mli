(** Which types fit where, and what several types give together. *)

(** The number of choices of a type, if none of them holds anything. Then all its values are known. *)
val count_of_values : State.checker -> Types.t -> int option

(** A type as it is written. One with an arrow is that of a function. *)
val written : State.checker -> ?this:Types.t -> Syntax.ty -> Types.t

(** As {!written}, for something that a value holds or a function gives. There [String => Int ?] is a map, and
    [Color => Int] a map with a value for every color. *)
val held : State.checker -> ?this:Types.t -> Syntax.ty -> Types.t

(** What a type with a name is made of. One with choices stays as it is. *)
val made_of : State.checker -> int -> Types.t

(** What a type is made from in the end, if it has a name. A [Shelf] can do what its map can. *)
val base : State.checker -> Types.t -> Types.t

(** Everything that a value of this type can be, one by one. *)
val parts : State.checker -> Types.t -> Types.t list

(** Whether it is so for some type inside this one. *)
val exists : State.checker -> (Types.t -> bool) -> Types.t -> bool

val has_any : State.checker -> Types.t -> bool
val has_unknown : State.checker -> Types.t -> bool

(** A type that is a step away from another unknown one. *)
val step_from : Types.unknown -> Types.t

(** As [settled], also inside maps, records and so on. *)
val deep : State.checker -> Types.t -> Types.t

(** As {!deep}, but values that are written out stay. *)
val keep : State.checker -> Types.t -> Types.t

(** As {!deep}, but maps that are written out stay. This is what a function gives. *)
val keep_maps : State.checker -> Types.t -> Types.t

(** Says what an unknown type is from now on. *)
val settle : State.checker -> Types.unknown -> Types.t -> unit

(** Whether an [a] can go where a [b] is wanted. With [settling], unknown types in [a] become what is wanted. *)
val fits : ?settling:bool -> State.checker -> Types.t -> Types.t -> bool

(** Whether a written type allows this failure. *)
val may_fail : State.checker -> Types.t option -> Types.Reasons.elt -> bool

val may_reach : State.checker -> Syntax.signature -> Types.Reaches.elt -> bool

(** The type of something that comes from several places. *)
val join : State.checker -> Types.t list -> Types.t

(** As {!join}, but what is written out counts as any other value. *)
val join_general : State.checker -> Types.t list -> Types.t

(** Whether these are all the keys that there can be. *)
val has_every_key : State.checker -> (Types.literal * Types.t) list -> bool

(** What a map that is written out is when nothing asks for its keys. *)
val widen : State.checker -> (Types.literal * Types.t) list -> Types.t

(** Whether some value could be both. *)
val meets : State.checker -> Types.t -> Types.t -> bool

(** Whether this is [()], a map of nothing, or never comes. *)
val gives_nothing : State.checker -> Types.t -> bool
