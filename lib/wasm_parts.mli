(** What the wasm of a program can need besides the program: how values are held, and functions for what wasm has no
    instruction for. *)

open Wasm

(** A whole number where anything can stand. *)
val boxed : shape

(** A choice that holds something: its number, and what it holds. One that holds nothing is only a small number. *)
val choice : shape

(** A product, with its labels in alphabetical order. *)
val record : 'a list -> shape

(** What a node of a map has. The map itself is a {!choice} with number 1 that holds this, or [()]. The rest is in
    [in_wasm/map.semla]. *)
val node : shape

(** From a node to its item. *)
val item_of : instruction list

(** [()], which is also the first of the small numbers. *)
val nothing : instruction list

(** What every failure is, as an exception. It carries the reason. *)
val failure : tag

(** Only those that a program uses get into its module. Some of them call [order], which {!order_of} makes. *)
val helpers : func list

(** The body of a function that makes a map with whole numbers as keys. [key], [count] and [half] are the places of the
    first key, of how many there are, and of something to work with. [make] calls the function itself for a part of them,
    and [item] gives the item for [key + half]. The items are asked for in order. *)
val balanced :
  key:int ->
  count:int ->
  half:int ->
  make:(instruction list -> instruction list -> instruction list) ->
  item:instruction list ->
  instruction list

(** Values that can be put in order: keys, and what is compared. *)
type kind = Numbers | Choices | All_bytes | Products of int  (** with so many labels *) | Texts

(** A function that gives less than 0, 0 or more than 0. It only knows these kinds. The engine's texts come from
    elsewhere: how anything becomes one, and how two are put in order. *)
val order_of : as_text:instruction -> order_of_texts:instruction -> kind list -> func
