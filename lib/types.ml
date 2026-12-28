(** What the checker knows about a value: its type, how it can fail, and what it does outside. *)

type place = Source.place

(** A value that is written out, such as [20] or ["tea"]. The number is written as {!Number.show} does. *)
type literal =
  | A_number of { text : string; is_whole : bool }
  | A_text of string
  | A_choice of { of_type : int; number : int }  (** one that holds nothing *)

type t =
  | Literal of literal  (** Only that value. Where nothing asks for more, it counts as an [Int] and so on. *)
  | Some_of of int * int list  (** only these choices of a type, in order. The others were taken before *)
  | Written_map of (literal * t) list  (** a map with exactly these keys, in order *)
  | Never  (** no value ever comes *)
  | Int
  | Number
  | Some_number  (** a number that may be an [Int]. Something calculates with it, and nothing else is known *)
  | Text
  | Map of t * t  (** [()] is a map from [Never] to [Never] *)
  | Total of t * t  (** a map with a value for every key, and these are the choices of a type *)
  | Record of (string * t) list  (** a product, with its labels in alphabetical order *)
  | Mixed of rows  (** what is none of these: labels with keys, or a map with keys that are always there *)
  | Named of int
  | Joined of t list  (** two or more, in order, and none of them is joined itself *)
  | Function of code list  (** all the functions that it can be, in order *)
  | Unknown of unknown
  | Any  (** too deep to follow, so it fits everywhere *)

(** Labels in alphabetical order, keys that are always there in their order, and what any other key has. *)
and rows = { labels : (string * t) list; keys : (literal * t) list; others : (t * t) option }

and code =
  | Written of callee
  | Built_in of Program.built_in
  | Outside of place  (** an effect, by the place of its name *)
  | Signature of place * t option  (** only its type is known. The second is what [This] stands for *)

(** A function in the program, by the number of its expression. *)
and callee = { id : int; around : (string * slot) list  (** the names it uses from around it *) }

(** A name inside a function. *)
and slot = { ty : t; sent : bool  (** whoever calls the function gave it *) }

(** A type that is only known by what is done with it. *)
and unknown =
  | Parameter of int * int  (** of which function, and its place there *)
  | Key of unknown
  | Item of unknown
  | Field of unknown * string
  | Result of unknown * string * t list  (** what a method gives *)
  | Called of unknown * t list
  | Reason_of of unknown  (** why the call that gives this fails *)

(** What an unknown type must have. *)
type ask =
  | Has_items
  | Looked_up of t
  | Has of string
  | Can of string * t list
  | Keeps of string
  | Called_with of t list
  | Ordered
  | Printed

(** Why something fails. *)
type reason =
  | Plain
  | Because of t
  | No_arm of string  (** the function has no arm for this value, which is an error where it is called *)
  | Open of unknown option  (** as the unknown function does that gives this, or after an error *)

type reach = Known of { shown : string; at : place } | Passed of unknown option

module Reasons = Set.Make (struct
  type t = reason

  let compare = compare
end)

module Reaches = Set.Make (struct
  type t = reach

  let compare = compare
end)

(** What a call comes to. *)
type outcome = { gives : t; fails : Reasons.t; reaches : Reaches.t }

let nothing = Map (Never, Never)
let not_yet = { gives = Never; fails = Reasons.empty; reaches = Reaches.empty }

(** After an error, so that it doesn't lead to more of them. *)
let broken = { gives = Never; fails = Reasons.singleton (Open None); reaches = Reaches.singleton (Passed None) }

let is_open = function Unknown _ | Any -> true | _ -> false

(** Puts types next to each other, without looking at what fits. *)
let joined types =
  let flat = List.concat_map (function Joined all -> all | Never -> [] | t -> [ t ]) types in
  match List.sort_uniq compare flat with [] -> Never | [ one ] -> one | all -> Joined all

(** The simplest type with these rows. *)
let of_rows rows =
  match { rows with others = (match rows.others with Some (Never, _) -> None | others -> others) } with
  | { labels = []; keys = []; others = None } -> nothing
  | { labels = []; keys = []; others = Some (key, value) } -> Map (key, value)
  | { labels; keys = []; others = None } -> Record labels
  | rows -> Mixed rows

let rec distance = function
  | Parameter _ -> 0
  | Key u | Item u | Field (u, _) | Result (u, _, _) | Called (u, _) -> 1 + distance u
  | Reason_of u -> distance u

(** How many maps and records are inside each other. *)
let rec depth = function
  | Map (key, value) | Total (key, value) -> 1 + max (depth key) (depth value)
  | Record labels -> 1 + deepest (List.map snd labels)
  | Written_map rows -> 1 + deepest (List.map snd rows)
  | Mixed { labels; keys; others } ->
      let others = match others with Some (key, value) -> [ key; value ] | None -> [] in
      1 + deepest (List.map snd labels @ List.map snd keys @ others)
  | Joined all -> deepest all
  | _ -> 0

and deepest all = List.fold_left (fun most t -> max most (depth t)) 0 all
