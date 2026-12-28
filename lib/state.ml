(** What the checker has found so far. *)

open Types

(** A function or a value, with the types that it is worked out for. *)
type key = { code : callee; takes : Types.t list }

(** A part of a message that depends on what is known when all of the work is done. *)
type piece = Is of Types.t | Fails of Reasons.t | Reaches of Reaches.t

(** An error in one function, for the types that it was worked out with. *)
type fault = {
  place : place;
  say : (piece -> string) -> string;
  help : string option;
  about : (Syntax.expr * Types.t) option;  (** the expression whose type is wrong, and which part of its type *)
}

(** What is shown after a place in the program. *)
type hint = {
  types : Types.t list;
  fails : Reasons.t;
  reaches : Reaches.t;
  mutable known : bool;  (** the name in front of it says the same already *)
}

(** What was found in a function, for one [key]. *)
type work = {
  mutable faults : fault list;  (** the last one comes first, as in the other lists *)
  mutable notes : (place * string * bool) list;  (** what isn't needed, or is needed after all *)
  mutable calls : (key * Syntax.expr) list;
  mutable made : callee list;  (** the functions that are written inside it *)
  hints : (int, hint) Hashtbl.t;
  seen : (int, Types.t) Hashtbl.t;  (** the type of every expression *)
}

(** Something that is being worked out. *)
type frame = {
  key : key;
  file : int;
  mutable at : Syntax.expr;  (** the call that is being worked out *)
  mutable sent : Syntax.expr list;  (** what that call sends *)
  mutable leaves : Reasons.t;
  mutable reaches : Reaches.t;
  work : work;
}

(** A function or a value in the program. *)
type code = {
  value : Syntax.expr;
  title : string;
  home : int;  (** the one at the top of a file that it is written in *)
}

(** A method, and the type that it gets first. *)
type found =
  | Found of Types.code * Types.t
  | Not_there
  | Hidden of string  (** it keeps a trait from this file, which isn't imported *)
  | Unclear of string list  (** the files that it could come from *)

(** What is done with an unknown type anywhere, to find the types that it can be. *)
type uses = { mutable methods : string list; mutable items : bool }

type checker = {
  program : Program.t;
  codes : (int, code) Hashtbl.t;
  names : (int, place) Hashtbl.t;  (** the names of those at the top of a file *)
  signatures : (place, Syntax.signature) Hashtbl.t;
  effects : (place, Syntax.signature Program.named) Hashtbl.t;
  fields : (string, unit) Hashtbl.t;  (** the names of all fields and methods in the program *)
  methods : (string, unit) Hashtbl.t;
  (* These stay from one round to the next. *)
  table : (key, outcome) Hashtbl.t;
  bound : (unknown, Types.t) Hashtbl.t;
  endless : (key, unit) Hashtbl.t;
  uses : (unknown, uses) Hashtbl.t;
  mutable changed : bool;
  (* These start again in every round. *)
  finished : (key, work) Hashtbl.t;
  asks : (unknown, ask list) Hashtbl.t;
  can_fail : (unknown, unit) Hashtbl.t;  (** unknown functions whose failures are taken care of *)
  reaches_out : (unknown, unit) Hashtbl.t;  (** unknown functions that are called with a [!] *)
  mutable stack : frame list;
  mutable deep : int;  (** how deep the comparison of two types is *)
  mutable apply : checker -> Types.t -> Types.t list -> outcome;  (** calls a function. The checker puts it here *)
  widen : checker -> (literal * Types.t) list -> Types.t;  (** what a written map is when nothing asks for its keys *)
}

let frame c = Must.first c.stack ~why:"something is being worked out"
let here c = (frame c).file

let ask c unknown ask =
  let before = Option.value (Hashtbl.find_opt c.asks unknown) ~default:[] in
  if not (List.mem ask before) then Hashtbl.replace c.asks unknown (List.sort compare (ask :: before));
  match ask with
  | Has_items | Looked_up _ -> (
      match Hashtbl.find_opt c.uses unknown with
      | Some uses ->
          (* A method that was called before this may be clear now. *)
          if (not uses.items) && uses.methods <> [] then c.changed <- true;
          uses.items <- true
      | None -> Hashtbl.replace c.uses unknown { methods = []; items = true })
  | _ -> ()

(** What an unknown type turned out to be. *)
let rec exact c = function
  | Unknown u as t -> ( match Hashtbl.find_opt c.bound u with Some t -> exact c t | None -> t)
  | t -> t

let is_literal = function Literal _ -> true | _ -> false

(** The type that a value has when it isn't known which one it is. *)
let general = function
  | A_number { is_whole = true; _ } -> Int
  | A_number _ -> Number
  | A_text _ -> Text
  | A_choice { of_type; _ } -> Named of_type

(** The whole type of a value of which more is known. *)
let widest = function Literal one -> general one | Some_of (id, _) -> Named id | t -> t

let is_some_of = function Some_of _ -> true | _ -> false

(** As {!exact}, but what is written out counts as any other value. *)
let settled c t =
  match exact c t with
  | (Literal _ | Some_of _) as t -> widest t
  | Written_map rows -> c.widen c rows
  | Joined all when List.exists (fun t -> is_literal t || is_some_of t) all -> joined (List.map widest all)
  | t -> t

let type_named c id = Dynarray.get c.program.types id

(* --- errors *)

let fault ?help ?about c place say =
  let work = (frame c).work in
  work.faults <- { place; say; help; about } :: work.faults

(** An error that needs no types to say what is wrong. *)
let fault_ ?help c place = Printf.ksprintf (fun text -> fault ?help c place (fun _ -> text))

(** Something that isn't needed is only an error if no call ever needs it. *)
let needless c place is_so message =
  let work = (frame c).work in
  work.notes <- (place, message, is_so) :: work.notes

(* --- what is shown inside the program *)

let hint ?(fails = Reasons.empty) ?(reaches = Reaches.empty) c (place : place) t =
  let hints = (frame c).work.hints in
  if not (Hashtbl.mem hints place.stop) then
    Hashtbl.replace hints place.stop { types = [ t ]; fails; reaches; known = false }

(** The value here got a name, so its type is shown there. *)
let same_as_name c (place : place) =
  Option.iter (fun hint -> hint.known <- true) (Hashtbl.find_opt (frame c).work.hints place.stop)
