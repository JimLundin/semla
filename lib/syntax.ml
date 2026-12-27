(** The tree of a program. It holds what a program means, not how it is laid out. *)

type place = Source.place
type name = { name : string; at : place }

(** [Drink], or [stock.Item] for a name from another file. *)
type path = { from : name option; name : name }

(* --- types *)

type ty = { place : place; is : ty_is }

and ty_is =
  | Int
  | Number
  | String
  | Named of path
  | Product of row list  (** what it has, all of it. Without rows it is [()], nothing. *)
  | Choices of choice list  (** it is one of these *)
  | Either of ty list  (** [Number | String] *)
  | Function of signature

and row =
  | Field of { name : name; ty : ty; default : expr option; is_private : bool }
  | Keys of ty * ty  (** [[String] -> Int] *)

and choice = { name : name; holds : ty option }

(** [(Int, Int) => Int ? Problem ! file & net] *)
and signature = { takes : ty list; gives : ty; fails : ty option; reaches : name list }

(* --- expressions *)

and expr = {
  id : int;  (** no other expression in the program has it *)
  place : place;
  it : expr_is;
}

and expr_is =
  | Number of Q.t
  | Text of piece list
  | Name of string
  | Make of path * expr option  (** [Small], or [Cash -> 5] *)
  | Record of part list  (** [(name -> "nut", ["tea"] -> 3, ...rest)] *)
  | Access of expr * name  (** a field, a method, or a name from a file *)
  | Call of { f : expr; reaches : bool;  (** has a [!] *) args : expr list }
  | Lookup of expr * expr  (** [prices["tea"]] *)
  | Negate of expr
  | Calculate of operator * expr * expr
  | Compare of comparison * expr * expr
  | Up_to of expr * expr  (** [0..10] *)
  | Not of expr
  | And of expr * expr
  | Or of expr * expr
  | Fits of pattern * expr
      (** The value if it fits, and otherwise a failure. Made from each attempt in [(a -> b) = first or second]. *)
  | Fail of expr  (** [Unknown?] *)
  | Pass of expr  (** [f()?] *)
  | When of { ask : check list; branches : branches }
  | For of { loops : loop list; ask : check list; branches : branches }
  | Row of expr * expr  (** [[key] -> value], as the last thing that a loop does *)
  | Function of arm list
  | Block of step list

and operator = Add | Subtract | Multiply | Divide | Remainder
and comparison = Equal | Not_equal | Less | Greater | Less_or_equal | Greater_or_equal

and piece =
  | Plain of string  (** with [\n], [{{] and so on already replaced *)
  | Hole of { value : expr; as_data : bool }  (** [{name}], or [{name:?}] *)

and part =
  | Field_is of name list * expr  (** [count -> 3], or [customer.town -> x] for something deeper *)
  | Key_is of expr * expr
  | Spread of expr
  | Rows of expr  (** a loop that puts its rows here *)

(** One part of a question. The name or the pattern before [=] is optional. *)
and check = { fits : pattern option; value : expr }

(** [[key] -> item in items] *)
and loop = { key : pattern; item : pattern; source : expr }

and branches = {
  then_ : branch option;
  else_ : branch option;
  with_ : answer list;
}

and branch =
  | Gives of expr
  | Arms of arm list

(** [file.read!(name) => ..] after [with] *)
and answer = { effect_ : effect_name; arm : arm }

and effect_name = { library : name option; called : name }

and arm = {
  at : place;
  rest : bool;  (** starts with [...], so it takes what the other arms leave *)
  choices : pattern list list;  (** what it takes, one pattern for each value. [A | B] has two. *)
  body : expr;
}

and step =
  | Let of pattern * expr
  | Do of expr

(* --- patterns *)

and pattern = { from : place; takes : pattern_is }

and pattern_is =
  | Any of ty option  (** [_] or [_: Number] *)
  | Named_as of name * ty option
  | Is_number of Q.t
  | Is_text of string
  | Choice_is of path * pattern option
  | Map_is of { slots : (key_pattern * pattern) list; others : others }

and key_pattern =
  | At_field of name
  | At_number of Q.t
  | At_text of string
  | First of pattern  (** [[key]], the first of the keys that are left *)

(** What a pattern for a map says about the keys that it doesn't name. *)
and others =
  | None_left
  | Ignored  (** [...] *)
  | Kept of name  (** [...rest] *)

(* --- the file *)

type owner = Every_map | Every_text | Every_number | Of of path

type item = { place : place; exported : bool; item : item_is }

and item_is =
  | Import of name
  | Type of name * ty
  | Trait of name * signature
  | Effect of name * signature
  | Value of name * expr
  | Method of { owner : owner; trait : name option; name : name; value : expr; is_private : bool }

(** Whether a pattern takes any value, whatever it is. *)
let takes_all (pattern : pattern) = match pattern.takes with Any None | Named_as (_, None) -> true | _ -> false
