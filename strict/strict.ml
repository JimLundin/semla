module List = Stdlib.List
module Option = Stdlib.Option
module Result = Stdlib.Result
module Hashtbl = Stdlib.Hashtbl

module Map = struct
  module type OrderedType = Stdlib.Map.OrderedType

  module type S = sig
    include Stdlib.Map.S

    val find : key -> 'a t -> 'a [@@alert banned "Use `find_opt`, with `Must.some` if it is always there."]
  end

  module Make = Stdlib.Map.Make
end

module Obj = struct end

let ( == ) = Stdlib.( == )
let ( != ) = Stdlib.( != )
let failwith = Stdlib.failwith
let invalid_arg = Stdlib.invalid_arg
let exit = Stdlib.exit
