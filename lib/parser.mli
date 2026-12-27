(** Builds the tree of a file. Each function reads one rule of the grammar in the design document. *)

open Syntax

type body_is = Arms_body | Held_body  (** the parts of a value, after [->] *) | Other_body

(** What stands after a token such as [=>] or [then], up to but not including the token [stop]. *)
type body = { opener : int; stop : int; kind : body_is }

(** A [when] or a [for], as places in the list of tokens. *)
type head = {
  start : int;
  parts : int list;  (** the [from] and the [when] of a [for] *)
  ands : int list;
  words : int list;  (** its [then], [else] and [with], as they were written *)
  stop : int;  (** the first token after it *)
}

type marks = {
  tight_before : bool array;  (** no space before this token, such as the [(] of a call *)
  tight_after : bool array;
  mutable heads : head list;
  mutable bodies : body list;
  mutable maps : body list;  (** the same for the [(] of a map *)
  mutable steps : int list;  (** the tokens that start a line in a body or in the file *)
}

type parsed = { items : item list; lexed : Lexer.t; layout : Layout.t; marks : marks }

(** Reads a file, or gives one error for each part of it that has one. *)
val read : file:int -> ids:int ref -> string -> (parsed, Diagnostic.t list) result
