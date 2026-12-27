(** The standard library without the functions that can stop the program, or that easily do something else than it
    seems. All code is built with [-open Strict], so using one of them is an error.

    Where a value is always there, {!Rostfri.Must} takes it and says why. Where one of these is right after all, put
    [[@alert "-banned"]] on that expression, with the reason in a comment. *)

module List : sig
  include module type of struct
    include Stdlib.List
  end

  val hd : 'a list -> 'a [@@alert banned "Match on the list, or use `Must.first`."]
  val tl : 'a list -> 'a list [@@alert banned "Match on the list."]
  val nth : 'a list -> int -> 'a [@@alert banned "Use `List.nth_opt`, or `Must.at`."]
  val find : ('a -> bool) -> 'a list -> 'a [@@alert banned "Use `List.find_opt`."]
  val assoc : 'a -> ('a * 'b) list -> 'b [@@alert banned "Use `List.assoc_opt`."]
  val assq : 'a -> ('a * 'b) list -> 'b [@@alert banned "Use `List.assoc_opt`."]
  val memq : 'a -> 'a list -> bool [@@alert banned "It compares addresses. Use `List.mem`."]
end

module Option : sig
  include module type of struct
    include Stdlib.Option
  end

  val get : 'a option -> 'a [@@alert banned "Match on it, or use `Must.some`."]
end

module Result : sig
  include module type of struct
    include Stdlib.Result
  end

  val get_ok : ('a, 'e) result -> 'a [@@alert banned "Match on it."]
  val get_error : ('a, 'e) result -> 'e [@@alert banned "Match on it."]
end

module Hashtbl : sig
  include module type of struct
    include Stdlib.Hashtbl
  end

  val find : ('a, 'b) t -> 'a -> 'b [@@alert banned "Use `Hashtbl.find_opt`, or `Must.find`."]

  val add : ('a, 'b) t -> 'a -> 'b -> unit
  [@@alert banned "It keeps the value from before underneath. Use `Hashtbl.replace`."]
end

module Map : sig
  module type OrderedType = Stdlib.Map.OrderedType

  module type S = sig
    include Stdlib.Map.S

    val find : key -> 'a t -> 'a [@@alert banned "Use `find_opt`, with `Must.some` if it is always there."]
  end

  module Make (Key : OrderedType) : S with type key = Key.t and type 'a t = 'a Stdlib.Map.Make(Key).t
end

module Obj : sig end [@@alert banned "It goes around the types."]

val ( == ) : 'a -> 'a -> bool [@@alert banned "It compares addresses. Use `=`."]
val ( != ) : 'a -> 'a -> bool [@@alert banned "It compares addresses. Use `<>`."]
val failwith : string -> 'a [@@alert banned "Give back a `result`, or use `Must.broken`."]
val invalid_arg : string -> 'a [@@alert banned "Give back a `result`, or use `Must.broken`."]
val exit : int -> 'a [@@alert banned "Only the command line decides when the program ends."]
