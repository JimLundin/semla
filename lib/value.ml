(** What a program works with while it runs. Nothing here ever changes. *)

module Names = Program.Names

module rec Value : sig
  type t =
    | Number of Q.t
    | Text of string
    | Bytes of string
    | Map of { fields : t Names.t; rows : t Rows.t }
        (** a product or a map, or both at once. The choice, text or number that it is too is under {!Syntax.core} *)
    | Choice of { of_type : int; number : int; holds : t option }
    | Of of int * t  (** made with the name of a type that has no choices *)
    | Function of { takes : Syntax.pattern list; body : Syntax.expr; around : t Names.t }
    | Built_in of Program.built_in * t  (** for this map, text or number *)
    | Outside of Program.effect_ Program.named  (** an effect, which can be passed on as a function *)
    | Place of t ref  (** made by [New!]. The only thing that changes, and only [Save!] does that *)

  val compare : t -> t -> int
end = struct
  type t =
    | Number of Q.t
    | Text of string
    | Bytes of string
    | Map of { fields : t Names.t; rows : t Rows.t }
    | Choice of { of_type : int; number : int; holds : t option }
    | Of of int * t
    | Function of { takes : Syntax.pattern list; body : Syntax.expr; around : t Names.t }
    | Built_in of Program.built_in * t
    | Outside of Program.effect_ Program.named
    | Place of t ref

  let rank = function
    | Number _ -> 0
    | Text _ -> 1
    | Map _ -> 2
    | Choice _ -> 3
    | Bytes _ -> 4
    | Of _ | Function _ | Built_in _ | Outside _ | Place _ -> 5

  (* A [Price] can be compared with a plain number. The built-in [compare] can't be used on a [Q.t]. *)
  let rec compare a b =
    let or_else next order = if order = 0 then next () else order in
    match (a, b) with
    | Of (x, a), Of (y, b) -> Int.compare x y |> or_else (fun () -> compare a b)
    | Of (_, a), b | a, Of (_, b) -> compare a b
    | Number a, Number b -> Q.compare a b
    | Text a, Text b | Bytes a, Bytes b -> String.compare a b
    | Map a, Map b -> Names.compare compare a.fields b.fields |> or_else (fun () -> Rows.compare compare a.rows b.rows)
    | Choice a, Choice b ->
        Int.compare a.of_type b.of_type
        |> or_else (fun () -> Int.compare a.number b.number)
        |> or_else (fun () -> Option.compare compare a.holds b.holds)
    | _ -> Int.compare (rank a) (rank b)
end

(** A map from keys to values, in the order of the keys. *)
and Rows : (Map.S with type key = Value.t) = Map.Make (Value)

include Value

(** Something failed, and what is around it can take care of that. *)
exception Failed of t

let of_rows rows = Map { fields = Names.empty; rows }
let nothing = of_rows Rows.empty
let whole n = Number (Q.of_int n)

(** With the keys 0, 1, 2 and so on. *)
let numbered values = of_rows (Rows.of_list (List.mapi (fun at value -> (whole at, value)) values))

let record fields = Map { fields = Names.of_list fields; rows = Rows.empty }

(** Without the names of the types that it was made with. *)
let rec plain = function Of (_, value) -> plain value | value -> value

(** The checker finds everything that would end up here. *)
let impossible what = Must.broken ("the checker lets through " ^ what)

(** What stands under these labels. *)
let labelled names value =
  match plain value with
  | Map { fields; _ } -> List.map (fun name -> Must.some (Names.find_opt name fields) ~why:"the types fit") names
  | _ -> impossible "a value without labels"

let bytes value = match plain value with Bytes b -> b | _ -> impossible "something that is no bytes"
let number value = match plain value with Number n -> n | _ -> impossible "something that is no number"
let text value = match plain value with Text t -> t | _ -> impossible "something that is no text"
let rows value = match plain value with Map { rows; _ } -> rows | _ -> impossible "something that is no map"

(** How a number or a text looks in a text. *)
let show value = match plain value with Number n -> Number.show n | Text t -> t | _ -> impossible "data in a text"

let quoted text =
  let sign = function
    | '\n' -> "\\n"
    | '\t' -> "\\t"
    | ('"' | '\\') as c -> Printf.sprintf "\\%c" c
    | ('{' | '}') as c -> Printf.sprintf "%c%c" c c
    | c -> String.make 1 c
  in
  "\"" ^ String.concat "" (List.map sign (List.of_seq (String.to_seq text))) ^ "\""

(** As it looks in a program. Fields stand in the order of the alphabet, so that equal values look the same. *)
let rec write (program : Program.t) value =
  let write = write program in
  let type_ id = Dynarray.get program.types id in
  match value with
  | Number n -> Number.show n
  | Text t -> quoted t
  | Bytes b ->
      "Bytes("
      ^ String.concat ", " (List.map (fun c -> string_of_int (Char.code c)) (List.of_seq (String.to_seq b)))
      ^ ")"
  | Of (id, value) -> (type_ id).called ^ in_brackets program value
  | Choice { of_type; number; holds } ->
      let choice =
        Must.at (Program.choices_of (type_ of_type).is.definition) number ~why:"a choice is one of its type"
      in
      choice.name.name ^ Option.fold holds ~none:"" ~some:(in_brackets program)
  | Map { fields; rows } ->
      let field (name, value) =
        if name = Syntax.core then "..." ^ write value else Printf.sprintf ".%s = %s" name (write value)
      in
      let row (key, value) = Printf.sprintf "%s = %s" (write key) (write value) in
      "(" ^ String.concat ", " (List.map field (Names.bindings fields) @ List.map row (Rows.bindings rows)) ^ ")"
  | Function _ | Built_in _ | Outside _ | Place _ -> impossible "a function in a text"

and in_brackets program value =
  let text = write program value in
  match value with Map _ -> text | _ -> "(" ^ text ^ ")"
