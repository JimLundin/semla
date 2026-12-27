(** The tree of a program as text, with brackets around every part, to show how it was read. *)

val expr : Syntax.expr -> string
val show : Syntax.item list -> string
