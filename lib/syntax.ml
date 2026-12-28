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
  | Product of label list  (** what it has, all of it. Without labels it is [()], nothing. *)
  | Rows of { labels : label list; written : (expr * ty) list; open_ : ty option }
      (** A product that has keys too: some that are always there, as in [("tea" => Int)], and in [...(String => Int ?)]
          any others, by the type of such a map. *)
  | Choices of choice list  (** it is one of these *)
  | Either of ty list  (** [{ Number, String }] *)
  | Function of signature  (** also a map, where a value holds it *)

(** [.count => Int = 1] *)
and label = { name : name; ty : ty; default : expr option; is_private : bool }

and choice = { name : name; holds : ty option }

(** [(Int, Int) => Int ? Problem ! Ask & file.Read] *)
and signature = { takes : ty list; gives : ty; fails : ty option; reaches : path list }

(* --- expressions *)
and expr = { id : int;  (** no other expression in the program has it *) place : place; it : expr_is }

and expr_is =
  | Number of Q.t
  | Text of piece list
  | Name of string
  | Effect_name of path  (** [Read!] or [file.Read!], which always stands before the brackets of a call *)
  | Make of path * expr option  (** [Small], [Card(5)] or [Point(.x => 1, .y => 2)] *)
  | Record of part list  (** [(.name => "nut", ...rest)] or [("tea" => 3)] *)
  | Access of expr * name  (** a field, a method, or a name from a file *)
  | Call of { f : expr; reaches : bool;  (** has a [!] *) args : expr list }
      (** Of a function, or of a map, which then gives what it has for a key *)
  | Negate of expr
  | Calculate of operator * expr * expr
  | Compare of comparison * expr * expr
  | Up_to of expr * expr  (** [0..10] *)
  | Not of expr
  | And of expr * expr
  | Or of expr * expr
  | Fits of pattern * expr
      (** The value if it fits, and otherwise a failure. Made from each attempt in [(.x => a) = first or second]. *)
  | Fail of expr  (** [Unknown?] *)
  | Pass of expr  (** [f()?] *)
  | If of { test : expr; then_ : expr; else_ : expr option }
  | Match of { ask : expr; answers : arm list; failures : arm list; effects : effect_arm list }
  | Function of arm list  (** Only a method can have more than one arm. *)
  | Block of step list

and operator = Add | Subtract | Multiply | Divide
and comparison = Equal | Not_equal | Less | Greater | Less_or_equal | Greater_or_equal

and piece =
  | Plain of string  (** with [\n], [{{] and so on already replaced *)
  | Hole of { value : expr; as_data : bool }  (** [{name}], or [{name:?}] *)

and part =
  | Field_is of name list * expr  (** [.count => 3], or [.customer.town => x] for something deeper *)
  | Key_is of expr * expr
  | Spread of expr

(** [Read!(name) => ..] in a match *)
and effect_arm = { effect_ : path; arm : arm }

and arm = {
  at : place;
  rest : bool;  (** starts with [...], so it takes what the other arms leave *)
  choices : pattern list list;
      (** what it takes, one pattern for each value. [1 | 2] has two, and [...] alone has none. *)
  body : expr;
}

and step = Let of pattern * expr | Do of expr

(* --- patterns *)
and pattern = { from : place; takes : pattern_is }

and pattern_is =
  | Any of ty option  (** [_] or [_: Number] *)
  | Named_as of name * ty option
  | Is_number of Q.t
  | Is_text of string
  | Choice_is of path * pattern option  (** also of a type, [Drink(.size => Small, ...)] *)
  | Map_is of { slots : (key_pattern * pattern) list; others : others }

and key_pattern =
  | At_field of name
  | At_number of Q.t
  | At_text of string
  | First  (** [_], the first of the keys that are left *)

(** What a pattern for a map says about the keys that it doesn't name. *)
and others = None_left | Ignored  (** [...] *) | Kept of name  (** [...rest] *)

(* --- the file *)

type owner = Every_map | Every_text | Every_number | Of of path

type method_ = {
  name : name;  (** where its first arm says it *)
  value : expr;  (** a function that gets the value in front of the dot first *)
  is_private : bool;
}

(** What stands after [import]. *)
type imported = { name : name; is_effect : bool }

type item = { place : place; exported : bool; item : item_is }

and item_is =
  | Import of name  (** the whole file *)
  | Import_from of name * imported list
  | Type of name * ty * method_ list
  | More of owner * method_ list  (** methods for a type that was written elsewhere *)
  | Trait of name * signature
  | Effect of name * signature
  | Value of name * expr

let labels_of (t : ty) = match t.is with Product labels | Rows { labels; _ } -> labels | _ -> []

(** Whether a pattern takes any value, whatever it is. *)
let takes_all (pattern : pattern) = match pattern.takes with Any None | Named_as (_, None) -> true | _ -> false

(** The expressions directly inside this one. *)
let inside (e : expr) =
  let bodies = List.map (fun arm -> arm.body) in
  match e.it with
  | Number _ | Name _ | Effect_name _ | Make (_, None) -> []
  | Text pieces -> List.filter_map (function Hole { value; _ } -> Some value | Plain _ -> None) pieces
  | Make (_, Some e) | Access (e, _) | Negate e | Not e | Fits (_, e) | Fail e | Pass e -> [ e ]
  | Record all -> List.concat_map (function Field_is (_, e) | Spread e -> [ e ] | Key_is (a, b) -> [ a; b ]) all
  | Call { f; args; _ } -> f :: args
  | Calculate (_, a, b) | Compare (_, a, b) | Up_to (a, b) | And (a, b) | Or (a, b) -> [ a; b ]
  | If { test; then_; else_ } -> test :: then_ :: Option.to_list else_
  | Match { ask; answers; failures; effects } ->
      (ask :: bodies (answers @ failures)) @ List.map (fun e -> e.arm.body) effects
  | Function all -> bodies all
  | Block all -> List.map (function Let (_, e) | Do e -> e) all

(** Goes through an expression and everything in it. *)
let rec iter f e =
  f e;
  List.iter (iter f) (inside e)
