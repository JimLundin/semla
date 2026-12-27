(** Exact numbers. They can't be compared with [=] or [compare], so [Q.equal] and [Q.compare] do that. *)

val is_whole : Q.t -> bool
val has_end : Q.t -> bool

(** [0.25] if it has an end, and otherwise [1/3]. *)
val show : Q.t -> string

(** Reads [12], [-3] or [27.5]. *)
val read : string -> Q.t option

(** What is left of [a] after as many whole [b] as fit, so [-7] and [3] give [2]. *)
val remainder : Q.t -> Q.t -> Q.t

(** The nearest whole number. A half goes away from 0. *)
val round : Q.t -> Q.t
