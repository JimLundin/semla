(** Texts in wasm. This is the only part of the compiler that knows how the engine holds them, apart from {!Wasm.Text}
    for those that are written in a program: these are the texts of the proposal "Reference-Typed Strings", or [stringref].
    An engine with other texts needs another version of this file. *)

open Wasm

val type_ : type_

(** Puts two texts together. *)
val join : instruction

(** 1 if two texts are the same, and otherwise 0. *)
val same : instruction

(** Less than 0, 0 or more than 0. *)
val order : instruction

(** Whether anything is a text. A text can stand where anything can, so only the way back needs an instruction. *)
val is_text : instruction

val as_text : instruction

(** How many signs a text has. *)
val count : instruction list

(** The number of the first sign, or -1 if there is none. *)
val first_sign : instruction list

(** The text with one sign, from its number. *)
val of_sign : instruction

(** Whether a text is null, which only the helper [to text] gives. *)
val is_missing : instruction

(** What needs more than one instruction. Only what a program uses gets into its module. *)
val helpers : func list
