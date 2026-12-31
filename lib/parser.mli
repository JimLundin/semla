(** Builds the tree of a file. Each function reads one rule of the grammar in the design document. *)

open Syntax

(** What stands after a [=] or a [->] that has a value on its right: up to but not including the token [stop]. *)
type body = { opener : int; stop : int }

(** An [if], as places in the list of tokens. *)
type question = {
  start : int;
  words : int list;  (** its [then] and [else] *)
  stop : int;  (** the first token after it *)
}

type marks = {
  tight_before : bool array;  (** no space before this token, such as the [(] of a call *)
  tight_after : bool array;
  spare : bool array;  (** tokens that can be omitted, as in [(line) -> ..] *)
  narrowing : bool array;  (** write [->] for a field type test *)
  mutable questions : question list;
  mutable bodies : body list;
  mutable fills : int list;  (** where the rows start that a type fills in *)
}

type parsed = { items : item list; lexed : Lexer.t; layout : Layout.t; marks : marks }

(** Reads a file, or gives one error for each part of it that has one. *)
val read : file:int -> ids:int ref -> string -> (parsed, Diagnostic.t list) result

val legacy : bool ref
