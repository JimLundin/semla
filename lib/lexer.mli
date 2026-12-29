(** Cuts a file into tokens and comments. *)

type kind =
  | Name of string  (** starts with a small letter, or is [_] *)
  | Capital of string  (** a type or a choice *)
  | Number of string
  | Text  (** [".."] *)
  | Raw_text of int  (** [r".."] or [r#".."#], with the number of [#] *)
  | Import
  | Export
  | Private
  | From
  | This
  | Match
  | If
  | Then
  | Else
  | And
  | Or
  | Not
  | Open_round
  | Close_round
  | Open_curly
  | Close_curly
  | Comma
  | Colon
  | Is  (** [=] *)
  | Gives  (** [->] *)
  | Old_arrow  (** [=>], which only an error needs *)
  | Ampersand
  | Bar
  | Question
  | Bang
  | Dot
  | Up_to
  | Rest
  | Plus
  | Minus
  | Star
  | Slash
  | Double_slash  (** [//] *)
  | Percent
  | Equal
  | Not_equal
  | Less
  | Greater
  | Less_or_equal
  | Greater_or_equal

type token = {
  kind : kind;
  place : Source.place;
  first : bool;  (** the first token on its line *)
  column : int;  (** signs before it on its line *)
}

type comment = { at : Source.place; own_line : bool; column : int; before : int  (** the number of tokens before it *) }
type t = { tokens : token array; comments : comment list }

val opens : kind -> bool
val closes : kind -> bool

(** Reads one part of a file, such as a value inside a text. *)
val read_part : file:int -> string -> int -> int -> t

val read : file:int -> string -> t

(** What a comment starts with, to the end of its line. *)
val comment_mark : string
