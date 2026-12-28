(** What the wasm of a program can need besides the program: how values are held, and functions for what wasm has no
    instruction for. *)

open Wasm

(** A whole number where anything can stand. *)
val boxed : shape

(** A choice that holds something: its number, and what it holds. One that holds nothing is only a small number. *)
val choice : shape

(** A product, with its labels in alphabetical order. *)
val record : 'a list -> shape

(** The first row of a map: its key, all other rows, and its value. The keys are in order. It is held as the product that
    [take] gives, and a map without rows is [()]. *)
val row : shape

(** [()], which is also the first of the small numbers. *)
val nothing : instruction list

(** What every failure is, as an exception. It carries the reason. *)
val failure : tag

(** Only those that a program uses get into its module. Some of them call [order], which {!order_of} makes. *)
val helpers : func list

(** What every engine with JavaScript has for texts. *)
val text_functions : import list

(** Values that can be put in order: keys, and what is compared. *)
type kind = Numbers | Choices | Texts

(** A function that gives less than 0, 0 or more than 0. It only knows these kinds. *)
val order_of : kind list -> func
