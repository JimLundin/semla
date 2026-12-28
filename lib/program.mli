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
  | Divide
  | Remainder
  | Round
  | Abs

(** What a method belongs to. An [Int] has those of a number. *)
type owner = Maps | Texts | Numbers | A of int

(** Something at the top of a file, with a name. [is] tells what it is. *)
type 'a named = { called : string; at : place; exported : bool; is : 'a }

type type_ = { id : int; definition : ty }
type choice = { of_type : int; number : int;  (** among those of its type *) holds : ty option }
type body = Written of expr | Built_in of built_in

type method_ = {
  owner : owner;
  keeps : int option;  (** the file with its trait *)
  file : int option;  (** the file that it stands in *)
  is_private : bool;
  body : body;
}

type meaning =
  | Local of expr option  (** a name inside a function, with what a line gave it *)
  | Value of expr named
  | Effect of signature named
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
  mutable traits : signature named Names.t;
  mutable picked_traits : int list Names.t;  (** the traits that are imported by their name, and their files *)
}

type t = {
  sources : Source.t array;
  files : file array;  (** a place in here is that of a [Source.place] *)
  order : int list;  (** each file after those that it imports, so the last one is what was asked for *)
  types : type_ named Dynarray.t;
  fronts : (place, meaning) Hashtbl.t;  (** what stands in front of a method, which knows its type *)
  mutable methods : method_ named list;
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
val effect_name : t -> signature named -> string

val same_effect : signature named -> signature named -> bool
val choices_of : ty -> Syntax.choice list

(** The type or the choice with this name, as seen from the file where it is written. *)
val find : t -> path -> meaning option

(** Whether this key can be one of those that a type has written out. *)
val may_be_one_of : expr -> expr list -> bool

type pick =
  | Picked of method_ named
  | Not_there
  | Not_imported of string  (** it is there, but this file doesn't import the trait *)
  | Several of string list

(** The method with this name, as seen from the file [here]. *)
val pick : t -> here:int -> owner -> string -> pick

val same_key : key_pattern -> key_pattern -> bool

(** The effect with this name. If there is none, that is an error. *)
val effect_of : t -> path -> signature named option

(** A whole program, ready to be checked, or the errors that stop it. *)
val read : read:(string -> (string, string) result) -> string -> Source.t array * (t, Diagnostic.t list) result
