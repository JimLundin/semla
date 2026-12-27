(** What is wrong in a program, with a hint on how to fix it when there is one. *)

type t = {
  place : Source.place;
  message : string;
  help : string option;
  notes : (Source.place * string) list;  (** other places that have to do with it *)
}

exception Error of t

let make ?help ?(notes = []) place message = { place; message; help; notes }
let error ?help place message = raise (Error (make ?help place message))
