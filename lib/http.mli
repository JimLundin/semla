(** Requests and answers as they are sent between a browser and a program. *)

(** What has come in so far. *)
type read =
  | Whole of World.request
  | More of { needed : int; waits : bool }
      (** How long all of it has to be, as far as that is known. With [waits], the other side sends the rest only
          once it has been asked to. *)
  | Refused of int * string

val read : string -> read

(** An answer to a request with this [verb], after which nothing more comes. *)
val answer : verb:string -> status:int -> string -> string

val go_on : string
