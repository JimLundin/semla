(** What the checker has found so far. *)

open Types

(** A function or a value, with the types that it is worked out for. *)
type key = { code : callee; takes : Types.t list }

(** A part of a message that depends on what is known when all of the work is done. *)
type piece = Is of Types.t | Fails of Reasons.t | Reaches of Reaches.t

(** An error in one function, for the types that it was worked out with. *)
type fault = {
  place : Source.place;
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

(** What isn't needed, or is needed after all. *)
type note = { on : Source.place; message : string; advice : string option; is_so : bool }

(** What was found in a function, for one [key]. *)
type work = {
  mutable faults : fault list;  (** the last one comes first, as in the other lists *)
  mutable notes : note list;
  mutable calls : (key * Syntax.expr) list;
  mutable made : callee list;  (** the functions that are written inside it *)
  hints : (int, hint) Hashtbl.t;
  seen : (int, Types.t) Hashtbl.t;  (** the type of every expression *)
  reasons : (int, Types.t) Hashtbl.t;  (** why something in a [match] fails, by the number of that expression *)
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

(** What is done with an unknown type anywhere, to find the types that it can be. *)
type uses = { mutable labels : string list; mutable items : bool }

type checker = {
  program : Program.t;
  codes : (int, code) Hashtbl.t;
  names : (int, Source.place) Hashtbl.t;  (** the names of those at the top of a file *)
  signatures : (Source.place, Syntax.signature list) Hashtbl.t;
  effects : (Source.place, Program.effect_ Program.named) Hashtbl.t;
  fields : (string, unit) Hashtbl.t;  (** all labels in the program *)
  loose_fields : (string, unit) Hashtbl.t;  (** those of products without a type *)
  owners : (int, Program.owner) Hashtbl.t;  (** of what a type fills in, by its expression *)
  (* These stay from one round to the next. *)
  table : (key, outcome) Hashtbl.t;
  bound : (unknown, Types.t) Hashtbl.t;
  endless : (key, unit) Hashtbl.t;
  uses : (unknown, uses) Hashtbl.t;
  contents : (site, Types.t) Hashtbl.t;  (** what the places made there hold, with all that is written to them *)
  loose : (site, unit) Hashtbl.t;  (** places that something may reach that no type shows *)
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
          (* A label that was asked for before this may be clear now. *)
          if (not uses.items) && uses.labels <> [] then c.changed <- true;
          uses.items <- true
      | None -> Hashtbl.replace c.uses unknown { labels = []; items = true })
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
  | A_choice { of_type; inputs; _ } -> Named (of_type, List.init inputs (fun _ -> Never))

(** The whole type of a value of which more is known. *)
let widest = function Literal one -> general one | Some_of (id, inputs, _) -> Named (id, inputs) | t -> t

let is_some_of = function Some_of _ -> true | _ -> false
let content c site = Option.value (Hashtbl.find_opt c.contents site) ~default:(snd site)

(** As {!exact}, but what is written out counts as any other value. *)
let rec settled c t =
  match exact c t with
  | (Literal _ | Some_of _) as t -> widest t
  | Written_map rows -> c.widen c rows
  | Kept_at site -> settled c (content c site)
  | Joined all when List.exists (function Kept_at _ -> true | _ -> false) all -> joined (List.map (settled c) all)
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
let needless ?help c place is_so message =
  let work = (frame c).work in
  work.notes <- { on = place; message; advice = help; is_so } :: work.notes

(* --- what is shown inside the program *)

let hint ?(fails = Reasons.empty) ?(reaches = Reaches.empty) c (place : Source.place) t =
  let hints = (frame c).work.hints in
  if not (Hashtbl.mem hints place.stop) then
    Hashtbl.replace hints place.stop { types = [ t ]; fails; reaches; known = false }

(** The value here got a name, so its type is shown there. *)
let same_as_name c (place : Source.place) =
  Option.iter (fun hint -> hint.known <- true) (Hashtbl.find_opt (frame c).work.hints place.stop)
