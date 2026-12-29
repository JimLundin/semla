(** A program with the files it imports, and what every name in it means.

    What is wrong with names shows here, before any type is worked out. *)

open Syntax
module Names : Map.S with type key = string
module Name_set : Set.S with type elt = string

(** Functions that can't be written in Rostfri itself. *)
type built_in =
  | Take
  | Put
  | Remove
  | Len
  | Split
  | Chars
  | Contains
  | To_int
  | To_number
  | Code
  | To_bytes
  | Round
  | Abs
  | Char
  | Byte
  | Bytes_len
  | Bytes_add
  | To_text

(** What fills in a label. An [Int] has those of a number. *)
type owner = Maps | Texts | Numbers | All_bytes | A of int

(** Something at the top of a file, with a name. [is] tells what it is. *)
type 'a named = { called : string; at : place; exported : bool; is : 'a }

(** A label that is worked out each time, and is no part of a value. *)
type fill = { label : string; at : place; is_private : bool; value : value }

and value =
  | Own of expr  (** a function that gets the whole value first *)
  | Built_in of built_in
  | From of int * ty list  (** as this type does, which is taken in with [...] *)

(** What a type that is taken in says about a label, which is filled in now. *)
type promise = { label : string; says : ty; by : string  (** the name of that type *) }

type type_ = {
  id : int;
  inputs : string list;  (** the names that stand for any type *)
  is_hidden : bool;  (** choices that are written inside another type, and have no name of their own *)
  mutable definition : ty;  (** what a value has, with the rows of the types that it takes in *)
  mutable fills : fill list;
  mutable unfilled : string list;  (** functions that nothing fills in, so that no value can be made *)
  mutable promises : promise list;
}

type effect_ = { inputs : string list; signature : signature }
type choice = { of_type : int; number : int;  (** among those of its type *) holds : ty option }

type meaning =
  | Local of expr option  (** a name inside a function, with what a line gave it *)
  | Value of expr named
  | Effect of effect_ named
  | Type of type_ named
  | Choice of choice named
  | File of int
  | Several_choices of choice named list  (** two types have a choice with this name *)
  | Assert

type file = {
  name : string;  (** as it is imported *)
  items : item list;
  is_library : bool;
  imports : int Names.t;  (** the files that it imports whole *)
  sources_of : int Names.t;  (** and these too, if only some names are imported *)
  mutable top : meaning Names.t;
}

type t = {
  sources : Source.t array;
  files : file array;  (** a place in here is that of a [Source.place] *)
  order : int list;  (** each file after those that it imports, so the last one is what was asked for *)
  types : type_ named Dynarray.t;
  raw : (int, ty * Syntax.fill list) Hashtbl.t;  (** the types as they are written, until their rows are put together *)
  mutable for_all : (owner * fill) list;  (** what every map, text and number has *)
  meanings : (int, meaning) Hashtbl.t;  (** of every expression that is a name *)
  used : (int, Name_set.t) Hashtbl.t;  (** the names from around it that a function uses *)
  errors : Diagnostic.t Dynarray.t;
}

val file : t -> place -> file
val main_file : t -> file

(** Whether running or testing the program starts with the function that has this name. *)
val is_start : string -> bool

val meaning : t -> expr -> meaning option

(** The name of an effect in a type: [Read], or [file.Read] if no file imports it by its name. *)
val effect_name : t -> effect_ named -> string

val same_effect : effect_ named -> effect_ named -> bool

(** As it is written. *)
val sign : operator -> string

val choices_of : ty -> Syntax.choice list

(** The type or the choice with this name, as seen from the file where it is written. *)
val find : t -> path -> meaning option

(** Whether this key can be one of those that a type has written out. *)
val may_be_one_of : expr -> expr list -> bool

(** What an owner fills in under this label. *)
val fill : t -> owner -> string -> fill option

(** Whether a value can hold what has an arrow: a function with an answer for every key, or with a [?], is a map. *)
val is_map : t -> signature -> bool

(** The same type for these inputs. *)
val with_inputs : ty list -> ty -> ty

(** Whether this is [Place(Item)], which the library declares but the language makes. *)
val is_place : t -> type_ named -> bool

type memory = New | Load | Save

(** What an effect does with a place, if it is one of those. *)
val memory_effect : t -> effect_ named -> memory option

val same_key : key_pattern -> key_pattern -> bool

(** The effect with this name. If there is none, that is an error. *)
val effect_of : t -> path -> effect_ named option

(** A whole program, ready to be checked, or the errors that stop it. *)
val read : read:(string -> (string, string) result) -> string -> Source.t array * (t, Diagnostic.t list) result
