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
  | For of { loops : loop list; ask : check list; carry : carry option; branches : branches }
  | Row of { key : row_key; value : expr; so_far : pattern option }
      (** [[key] -> value], as the last thing that a loop does. In a loop with [from], [so_far] is what stands after
          that word. Its names only stand in the value, since every key has its own. *)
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

(** [from total = 0]: a name for what a key has so far, and what every key starts with *)
and carry = { names : pattern; start : expr }

and row_key =
  | With_key of expr
  | With_name of name  (** [all -> total + n], which makes a field. It is there without rows too *)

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

(** The names that a pattern gives a value. *)
let rec names_in (pattern : pattern) =
  match pattern.takes with
  | Named_as (name, _) -> [ name.name ]
  | Choice_is (_, inside) -> List.concat_map names_in (Option.to_list inside)
  | Map_is { slots; others } ->
      let of_slot (at, inside) = (match at with First key -> names_in key | _ -> []) @ names_in inside in
      List.concat_map of_slot slots @ (match others with Kept name -> [ name.name ] | None_left | Ignored -> [])
  | Any _ | Is_number _ | Is_text _ -> []

(** The expressions directly inside this one. *)
let inside (e : expr) =
  let of_branch = function Gives e -> [ e ] | Arms all -> List.map (fun arm -> arm.body) all in
  let of_branches { then_; else_; with_ } =
    List.concat_map of_branch (Option.to_list then_ @ Option.to_list else_) @ List.map (fun a -> a.arm.body) with_
  in
  let of_checks = List.map (fun check -> check.value) in
  match e.it with
  | Number _ | Name _ | Make (_, None) -> []
  | Text pieces -> List.filter_map (function Hole { value; _ } -> Some value | Plain _ -> None) pieces
  | Make (_, Some e) | Access (e, _) | Negate e | Not e | Fits (_, e) | Fail e | Pass e -> [ e ]
  | Record all ->
      List.concat_map (function Field_is (_, e) | Spread e | Rows e -> [ e ] | Key_is (a, b) -> [ a; b ]) all
  | Call { f; args; _ } -> f :: args
  | Lookup (a, b) | Calculate (_, a, b) | Compare (_, a, b) | Up_to (a, b) | And (a, b) | Or (a, b) -> [ a; b ]
  | Row { key = With_key key; value; _ } -> [ key; value ]
  | Row { key = With_name _; value; _ } -> [ value ]
  | When { ask; branches } -> of_checks ask @ of_branches branches
  | For { loops; ask; carry; branches } ->
      Option.to_list (Option.map (fun carry -> carry.start) carry)
      @ List.map (fun (loop : loop) -> loop.source) loops
      @ of_checks ask @ of_branches branches
  | Function all -> List.map (fun arm -> arm.body) all
  | Block all -> List.map (function Let (_, e) | Do e -> e) all

(** The rows that a loop can give, in all of its branches. *)
let rec rows_in (e : expr) =
  match e.it with
  | Row { key; value; _ } -> [ (key, value) ]
  | When { branches; _ } -> rows_of branches
  | Block steps -> ( match List.nth steps (List.length steps - 1) with Do e | Let (_, e) -> rows_in e)
  | _ -> []

and rows_of { then_; else_; _ } =
  let of_branch = function Gives e -> rows_in e | Arms all -> List.concat_map (fun arm -> rows_in arm.body) all in
  List.concat_map of_branch (Option.to_list then_ @ Option.to_list else_)

(** The names of the rows that have one, each of them once. *)
let row_names branches =
  List.sort_uniq String.compare
    (List.filter_map (function With_name name, _ -> Some name.name | With_key _, _ -> None) (rows_of branches))

(** Goes through an expression and everything in it. *)
let rec iter f e =
  f e;
  List.iter (iter f) (inside e)
