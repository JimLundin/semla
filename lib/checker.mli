(** Finds mistakes before a program runs, and works out all types in it.

    The checker runs the program with types instead of values. Every call works through the function with the types
    of that call, and the result is kept in a table. When functions call themselves, the table is used as it is, and
    all of the work is repeated until nothing in it changes.

    Every function is also worked out by itself, with unknown types for what it takes. What it does with them says
    what it asks for: “anything that has a [price]”.

    The rules are in the document “Rostfri, how types are worked out”. *)

(** The expression that gives the value of a body. *)
val last_of : Syntax.expr -> Syntax.expr

val arms_of : Syntax.expr -> Syntax.arm list option

(** Whether the function is written as [() -> ..]. *)
val takes_unit : Syntax.arm list -> bool

val code : State.checker -> int -> State.code
val file_of : State.checker -> int -> int

(** The functions, the values and what types fill in, in a file, with unknown types for what they take. *)
val own_keys : State.checker -> int -> (State.key * Syntax.item) list

(** The function that a type fills in for a label, if this is the key of such a label: [drink -> ..] in
    [.sell = drink -> ..]. *)
val inner_function : State.checker -> State.key -> State.key option

(** Works out the whole program, and gives the places where the work starts. With [~only_main] it looks only at what
    [main] leads to, which is faster but leaves mistakes elsewhere out. *)
val everything : ?only_main:bool -> Program.t -> State.checker * State.key list
