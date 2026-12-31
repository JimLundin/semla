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
  | Bytes
  | Named of path * ty list  (** with what it is for, as in [Change(Int)] *)
  | Product of label list  (** what it has, all of it. Without labels it is [()], nothing. *)
  | Rows of { labels : label list; written : (expr * ty) list; open_ : ty option }
      (** A product that has keys too: some that are always there, as in [("tea" -> Int)], and in [...String -> Int ?]
          any others, by the type of such a map. *)
  | Product_with of { labels : label list; written : (expr * ty) list; open_ : ty option; puts_in : ty list }
      (** The same with rows from other types, as in [(...Person, .pay -> Number)]. {!Program} puts them in, so that
          the definition of a type never has one. *)
  | Choices of choice list  (** it is one of these *)
  | Choices_with of { own : choice list; puts_in : ty list }
      (** [{ ...FileError, Late }]. It is gone from definitions too. *)
  | Numbered of int * ty list
      (** only in definitions: a type by its number, for choices that are written inside another type *)
  | Input of int  (** only in definitions and effects: what stands in this place, as [Item] does in [Change(Item)] *)
  | Either of ty list  (** [{ Number, String }] *)
  | Function of signature  (** also a map, where a value holds it *)

(** [.count -> Int = 1] *)
and label = { name : name; ty : ty; default : expr option; is_private : bool }

and choice = { name : name; holds : ty option }

(** [(Int, Int) -> Int ? Problem ! Ask & file.Read]. In a chain, [Int -> String ? -> Int], what the first arrow gives is
    a function again. *)
and signature = { takes : ty list; gives : ty; fails : ty option; reaches : path list }

(* --- expressions *)
and expr = { id : int;  (** no other expression in the program has it *) place : place; it : expr_is }

and expr_is =
  | Number of Q.t
  | Text of piece list
  | Name of string  (** also [this], the value that a row of its type is about *)
  | Effect_name of path  (** [Read!] or [file.Read!], which always stands before the brackets of a call *)
  | Make of path * expr option  (** [Small], [Card(5)] or [Point(.x = 1, .y = 2)] *)
  | Record of part list  (** [(.name = "nut", ...rest)] or [("tea" = 3)] *)
  | Access of expr * name  (** a label, or a name from a file. [.size] alone is that of [this] *)
  | Call of { f : expr; reaches : bool;  (** has a [!] *) args : expr list }
      (** Of a function, or of a map, which then gives what it has for a key *)
  | Negate of expr
  | Calculate of operator * expr * expr
  | Compare of comparison * expr * expr
  | Not of expr
  | And of expr * expr
  | Or of expr * expr
  | Fits of pattern * expr
      (** The value if it fits, and otherwise a failure. Made from each attempt in [(.x = a) = first or second]. *)
  | Fail of expr  (** [Unknown?] *)
  | Pass of expr  (** [f()?] *)
  | If of { test : expr; then_ : expr; else_ : expr option }
  | Match of { ask : expr; answers : arm list; failures : arm list; effects : effect_arm list }
  | Function of { takes : pattern list; body : expr }
  | Block of step list

and operator = Add | Subtract | Multiply | Divide | Whole  (** [//], rounded down *) | Remainder  (** [%] *)
and comparison = Equal | Not_equal | Less | Greater | Less_or_equal | Greater_or_equal

and piece =
  | Plain of string  (** with [\n], [{{] and so on already replaced *)
  | Hole of { value : expr; as_data : bool }  (** [{name}], or [{name:?}] *)

and part =
  | Field_is of name list * expr  (** [.count = 3], or [.customer.town = x] for something deeper *)
  | Key_is of expr * expr
  | Spread of expr

(** [Read!(name) -> ..] in a match *)
and effect_arm = { effect_ : path; arm : arm }

and arm = {
  at : place;
  is_rest : bool;  (** [ ... ], [ ...name ] or [?] takes what the other arms leave, wherever it is written. *)
  choices : pattern list list;
      (** One pattern per value. [{ 1, 2 }] has two alternatives, [...] has none and [...name] binds one name. *)
  body : expr;
}

and step = Let of pattern * expr | Do of expr

(* --- patterns *)
and pattern = { from : place; takes : pattern_is }

and pattern_is =
  | Any  (** [_] *)
  | Named_as of name
  | Is_number of Q.t
  | Is_text of string
  | Choice_is of path * pattern option  (** also of a type, [Drink(.size -> Small, ...)] *)
  | Map_is of { slots : (key_pattern * pattern) list; others : others }

and key_pattern =
  | At_field of name  (** or [...Card(n)], the choice of what has labels too. Its name is {!core} *)
  | At_number of Q.t
  | At_text of string

(** What a pattern for a map says about the keys that it doesn't name. *)
and others = None_left | Ignored  (** [...] *) | Kept of name  (** [...rest] *)

(* --- the file *)

(** What a type fills in: [.price = ..], [.sell = drink -> ..]. *)
type fill = {
  name : name;
  value : expr;  (** a function that gets the whole value first, as [this] *)
  is_private : bool;
}

(** What stands after [import]. *)
type imported = { name : name; is_effect : bool }

type item = { place : place; exported : bool; item : item_is }

and item_is =
  | Import of name  (** the whole file *)
  | Import_from of name * imported list
  | Type of { name : name; inputs : name list;  (** [Item] in [Change(Item)] *) holds : ty; fills : fill list }
  | Effect of { name : name; inputs : name list; signature : signature }
  | Value of name * expr

(** The label under which a product keeps the choice, the text or the number that it is too, as in
    [(...Payment, .number -> Int)]. No label that is written has this name. *)
let core = ""

let labels_of (t : ty) =
  match t.is with Product labels | Rows { labels; _ } | Product_with { labels; _ } -> labels | _ -> []

(** The same type with some parts of it replaced. *)
let rec replace f (t : ty) : ty =
  let go = replace f in
  let label (l : label) = { l with ty = go l.ty } and row (key, t) = (key, go t) in
  let choice (c : choice) = { c with holds = Option.map go c.holds } in
  match f t with
  | Some other -> other
  | None ->
      let is =
        match t.is with
        | (Int | Number | String | Bytes | Input _) as is -> is
        | Named (path, all) -> Named (path, List.map go all)
        | Numbered (id, all) -> Numbered (id, List.map go all)
        | Product labels -> Product (List.map label labels)
        | Rows { labels; written; open_ } ->
            Rows { labels = List.map label labels; written = List.map row written; open_ = Option.map go open_ }
        | Product_with { labels; written; open_; puts_in } ->
            let labels = List.map label labels and written = List.map row written in
            Product_with { labels; written; open_ = Option.map go open_; puts_in = List.map go puts_in }
        | Choices all -> Choices (List.map choice all)
        | Choices_with { own; puts_in } -> Choices_with { own = List.map choice own; puts_in = List.map go puts_in }
        | Either all -> Either (List.map go all)
        | Function signature -> Function (replace_in f signature)
      in
      { t with is }

and replace_in f { takes; gives; fails; reaches } =
  let go = replace f in
  { takes = List.map go takes; gives = go gives; fails = Option.map go fails; reaches }

(** Whether a pattern takes any value, whatever it is. *)
let takes_all (pattern : pattern) = match pattern.takes with Any | Named_as _ -> true | _ -> false

(** The pattern [()], for the one value that says nothing. *)
let takes_nothing (pattern : pattern) =
  match pattern.takes with Map_is { slots = []; others = None_left } -> true | _ -> false

(** A function has one arm, which takes what it takes. *)
let only_arm (e : expr) takes body = { at = e.place; is_rest = false; choices = [ takes ]; body }

(** The expressions directly inside this one. *)
let inside (e : expr) =
  let bodies = List.map (fun arm -> arm.body) in
  match e.it with
  | Number _ | Name _ | Effect_name _ | Make (_, None) -> []
  | Text pieces -> List.filter_map (function Hole { value; _ } -> Some value | Plain _ -> None) pieces
  | Make (_, Some e) | Access (e, _) | Negate e | Not e | Fits (_, e) | Fail e | Pass e -> [ e ]
  | Record all -> List.concat_map (function Field_is (_, e) | Spread e -> [ e ] | Key_is (a, b) -> [ a; b ]) all
  | Call { f; args; _ } -> f :: args
  | Calculate (_, a, b) | Compare (_, a, b) | And (a, b) | Or (a, b) -> [ a; b ]
  | If { test; then_; else_ } -> test :: then_ :: Option.to_list else_
  | Match { ask; answers; failures; effects } ->
      (ask :: bodies (answers @ failures)) @ List.map (fun e -> e.arm.body) effects
  | Function { body; _ } -> [ body ]
  | Block all -> List.map (function Let (_, e) | Do e -> e) all

(** Goes through an expression and everything in it. *)
let rec iter f e =
  f e;
  List.iter (iter f) (inside e)
