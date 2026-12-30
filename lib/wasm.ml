type type_ =
  | I32
  | I64
  | Any  (** any value that the garbage collector takes care of *)
  | Engine_type of string  (** one that only a part of the compiler knows, in bytes *)
  | Ref of shape  (** it can be null, but only before it is set *)

and shape =
  | Struct of type_ list
  | Function of type_ list * type_ list
  | Closure of { code : shape; holds : type_ list }  (** what a function value is, with what it uses from around it *)
  | Continuation of shape  (** a function that is waiting to go on *)
  | Cell  (** a struct with one field that can change *)
  | Octets  (** an array of bytes *)

type target = int
type tag = { takes : type_ list; gives : type_ list; called : string }

(** The operators for numbers that take values from the stack and give one back. *)
type operator =
  | Zero_i32
  | And_i32
  | Add_i32
  | Equal_i32
  | Unequal_i32
  | Add_i64
  | Subtract_i64
  | Multiply_i64
  | Divide_i64
  | Divide_unsigned_i64
  | Remainder_i64
  | Remainder_unsigned_i64
  | And_i64
  | Xor_i64
  | Zero_i64
  | Equal_i64
  | Unequal_i64
  | Less_i64
  | Less_unsigned_i64
  | Greater_i64
  | Less_or_equal_i64
  | Greater_or_equal_i64
  | To_i32
  | Less_i32
  | Less_unsigned_i32
  | Subtract_i32
  | To_i64
  | To_i64_signed
  | Greater_i32
  | Less_or_equal_i32
  | Greater_or_equal_i32

(** What can be done with {!Octets}. *)
type on_octets =
  | New_octets  (** all 0, as many as the number on the stack says *)
  | One_octet
  | Octet_at
  | How_many_octets
  | Copy_octets

type instruction =
  | Number_i32 of int
  | Number of int64
  | Text of string
  | Get of int
  | Set of int
  | Tee of int
  | Get_global of string
  | Set_global of string
  | Operate of operator
  | Drop
  | Unreachable
  | Block of target * type_ list * instruction list
  | Loop of target * type_ list * instruction list
  | If of type_ list * instruction list * instruction list
  | Try of { gives : type_ list; catch : tag; goes_to : target; body : instruction list }
  | Break of target
  | Break_if of target
  | Branch_table of target list * target
  | Throw of tag
  | Return
  | Call of string
  | Call_last of string  (** in place of the function that it stands in *)
  | Call_value of shape
  | Call_value_last of shape
  | Function_value of string
  | Make of shape
  | Take of shape * int  (** a field of a struct *)
  | Change_cell
  | On_octets of on_octets
  | Is of shape
  | As of shape
  | Make_small  (** a small number in place of a struct *)
  | Is_small
  | As_small
  | Engine of string  (** one that only a part of the compiler knows, in bytes *)
  | Continue_new of shape
  | Continue_with of { from : shape; into : shape }  (** gives a continuation the first of its values *)
  | Suspend of tag
  | Resume of shape * (tag * target) list
  | Resume_throw of shape * tag * (tag * target) list

let new_label =
  let last = ref 0 in
  fun () ->
    incr last;
    !last

type func = { name : string; takes : type_ list; gives : type_ list; locals : type_ list; body : instruction list }
type import = { name : string; from : string * string; takes : type_ list; gives : type_ list }

type t = {
  imports : import list;
  functions : func list;
  globals : (string * type_) list;  (** they start with nothing in them *)
  exported : (string * string) list;  (** the name outside, and the function *)
  exported_tag : tag option;
}

(** What the engine has to know, besides what every engine has. *)
type feature = Garbage_collection | Tail_calls | Exceptions | Stack_switching | Texts

let rec ends all =
  match List.rev all with
  | (Break _ | Branch_table _ | Throw _ | Return | Unreachable | Call_last _ | Call_value_last _) :: _ -> true
  | If (_, a, b) :: _ -> ends a && ends b
  | _ -> false

(* --- bytes *)

(** A number without a sign. *)
let rec count n =
  if n < 128 then String.make 1 (Char.chr n) else String.make 1 (Char.chr (n land 127 lor 128)) ^ count (n lsr 7)

(** A number that can be negative. *)
let rec signed n =
  let low = Int64.to_int (Int64.logand n 127L) and rest = Int64.shift_right n 7 in
  let is_last = (rest = 0L && low < 64) || (rest = -1L && low >= 64) in
  if is_last then String.make 1 (Char.chr low) else String.make 1 (Char.chr (low lor 128)) ^ signed rest

let many parts = count (List.length parts) ^ String.concat "" parts
let name_ text = count (String.length text) ^ text
let index_type n = signed (Int64.of_int n)

(** Things that get a number in the order that they are first used in. *)
type 'a numbered = { mutable all : 'a list;  (** the last one comes first *) mutable size : int }

let numbered () = { all = []; size = 0 }
let place_in table one = Option.map (fun at -> table.size - 1 - at) (List.find_index (( = ) one) table.all)

let add table one =
  table.all <- one :: table.all;
  table.size <- table.size + 1;
  table.size - 1

let number_of table one = match place_in table one with Some at -> at | None -> add table one

type writer = {
  types : string numbered;
  tags : tag numbered;
  texts : string numbered;
  values : string numbered;  (** the functions that are used as values *)
  calls : string list;  (** the functions, in order *)
  kept : string list;  (** the globals that are no texts, in order *)
}

let position names name =
  Must.some (List.find_index (String.equal name) names) ~why:(Printf.sprintf "the module has `%s`" name)

let rec type_ w = function
  | I32 -> "\x7f"
  | I64 -> "\x7e"
  | Any -> "\x6e"
  | Engine_type bytes -> bytes
  | Ref shape -> "\x63" ^ index_type (shape_at w shape)

(** Which type of the module a shape is. The ones that it is made of come before it. *)
and shape_at w shape =
  let types all = many (List.map (type_ w) all) in
  let field t = type_ w t ^ "\x00" in
  let base code = "\x50\x00\x5f" ^ many [ field (Ref code) ] in
  let written =
    match shape with
    | Struct fields -> "\x5f" ^ many (List.map field fields)
    | Function (takes, gives) ->
        let takes = types takes in
        "\x60" ^ takes ^ types gives
    | Closure { code; holds = [] } -> base code
    | Closure { code; holds } ->
        let above = shape_at w (Closure { code; holds = [] }) in
        "\x4f" ^ many [ count above ] ^ "\x5f" ^ many (List.map field (Ref code :: holds))
    | Continuation f -> "\x5d" ^ index_type (shape_at w f)
    | Cell -> "\x5f\x01\x6e\x01"
    | Octets -> "\x5e\x78\x01"
  in
  number_of w.types written

let operator = function
  | Zero_i32 -> "\x45"
  | Equal_i32 -> "\x46"
  | Unequal_i32 -> "\x47"
  | Less_i32 -> "\x48"
  | Less_unsigned_i32 -> "\x49"
  | Greater_i32 -> "\x4a"
  | Less_or_equal_i32 -> "\x4c"
  | Greater_or_equal_i32 -> "\x4e"
  | Zero_i64 -> "\x50"
  | Equal_i64 -> "\x51"
  | Unequal_i64 -> "\x52"
  | Less_i64 -> "\x53"
  | Less_unsigned_i64 -> "\x54"
  | Greater_i64 -> "\x55"
  | Less_or_equal_i64 -> "\x57"
  | Greater_or_equal_i64 -> "\x59"
  | Add_i32 -> "\x6a"
  | Subtract_i32 -> "\x6b"
  | And_i32 -> "\x71"
  | Add_i64 -> "\x7c"
  | Subtract_i64 -> "\x7d"
  | Multiply_i64 -> "\x7e"
  | Divide_i64 -> "\x7f"
  | Divide_unsigned_i64 -> "\x80"
  | Remainder_i64 -> "\x81"
  | Remainder_unsigned_i64 -> "\x82"
  | And_i64 -> "\x83"
  | Xor_i64 -> "\x85"
  | To_i32 -> "\xa7"
  | To_i64 -> "\xad"
  | To_i64_signed -> "\xac"

let rec code w around all = String.concat "" (List.map (instruction w around) all)

(** [around] has the labels that a jump can go to, from the inside out. *)
and instruction w around one =
  let shape s = count (shape_at w s) in
  let tag t = count (number_of w.tags t) in
  let label l = count (Must.some (List.find_index (Int.equal l) around) ~why:"a jump goes to a label around it") in
  let call name = count (position w.calls name) in
  let global name = count (position w.kept name) in
  let block gives =
    match gives with [] -> "\x40" | [ t ] -> type_ w t | _ -> index_type (shape_at w (Function ([], gives)))
  in
  let handlers all = many (List.map (fun (t, l) -> "\x00" ^ tag t ^ label l) all) in
  match one with
  | Number_i32 n -> "\x41" ^ signed (Int64.of_int n)
  | Number n -> "\x42" ^ signed n
  | Text text -> "\xfb\x82\x01" ^ count (Must.some (place_in w.texts text) ~why:"the texts are collected first")
  | Get at -> "\x20" ^ count at
  | Set at -> "\x21" ^ count at
  | Tee at -> "\x22" ^ count at
  | Get_global name -> "\x23" ^ global name
  | Set_global name -> "\x24" ^ global name
  | Operate o -> operator o
  | Drop -> "\x1a"
  | Unreachable -> "\x00"
  | Block (l, gives, body) -> "\x02" ^ block gives ^ code w (l :: around) body ^ "\x0b"
  | Loop (l, gives, body) -> "\x03" ^ block gives ^ code w (l :: around) body ^ "\x0b"
  (* What comes after the first part needs no `else` if that part never gets there. *)
  | If (_, a, b) when b <> [] && ends a -> instruction w around (If ([], a, [])) ^ code w around b
  | If (gives, a, b) ->
      let around = 0 :: around in
      let otherwise = if b = [] then "" else "\x05" ^ code w around b in
      "\x04" ^ block gives ^ code w around a ^ otherwise ^ "\x0b"
  | Try { gives; catch; goes_to; body } ->
      "\x1f" ^ block gives ^ many [ "\x00" ^ tag catch ^ label goes_to ] ^ code w (0 :: around) body ^ "\x0b"
  | Break l -> "\x0c" ^ label l
  | Break_if l -> "\x0d" ^ label l
  | Branch_table (cases, absent) -> "\x0e" ^ many (List.map label cases) ^ label absent
  | Return -> "\x0f"
  | Throw t -> "\x08" ^ tag t
  | Call name -> "\x10" ^ call name
  | Call_last name -> "\x12" ^ call name
  | Call_value s -> "\x14" ^ shape s
  | Call_value_last s -> "\x15" ^ shape s
  | Function_value name ->
      let (_ : int) = number_of w.values name in
      "\xd2" ^ call name
  | Make s -> "\xfb\x00" ^ shape s
  | Take (s, at) -> "\xfb\x02" ^ shape s ^ count at
  | Change_cell -> "\xfb\x05" ^ shape Cell ^ "\x00"
  | On_octets New_octets -> "\xfb\x07" ^ shape Octets
  | On_octets One_octet -> "\xfb\x08" ^ shape Octets ^ "\x01"
  | On_octets Octet_at -> "\xfb\x0d" ^ shape Octets
  | On_octets How_many_octets -> "\xfb\x0f"
  | On_octets Copy_octets -> "\xfb\x11" ^ shape Octets ^ shape Octets
  | Is s -> "\xfb\x14" ^ index_type (shape_at w s)
  | As s -> "\xfb\x16" ^ index_type (shape_at w s)
  | Make_small -> "\xfb\x1c"
  | Is_small -> "\xfb\x14\x6c"
  | As_small -> "\xfb\x16\x6c\xfb\x1d"
  | Engine bytes -> bytes
  | Continue_new s -> "\xe0" ^ shape s
  | Continue_with { from; into } ->
      let from = shape from in
      "\xe1" ^ from ^ shape into
  | Suspend t -> "\xe2" ^ tag t
  | Resume (s, all) ->
      let s = shape s in
      "\xe3" ^ s ^ handlers all
  | Resume_throw (s, t, all) ->
      let s = shape s in
      let t = tag t in
      "\xe4" ^ s ^ t ^ handlers all

let rec iter f one =
  f one;
  match one with
  | Block (_, _, all) | Loop (_, _, all) | Try { body = all; _ } -> List.iter (iter f) all
  | If (_, a, b) -> List.iter (iter f) (a @ b)
  | _ -> ()

(** The same instructions with something else in place of some of them. *)
let rec change f all =
  let inside = change f in
  let one = function
    | Block (l, t, all) -> [ Block (l, t, inside all) ]
    | Loop (l, t, all) -> [ Loop (l, t, inside all) ]
    | Try it -> [ Try { it with body = inside it.body } ]
    | If (t, a, b) -> [ If (t, inside a, inside b) ]
    | one -> f one
  in
  List.concat_map one all

let every f m = List.iter (fun (one : func) -> List.iter (iter f) one.body) m.functions

let features m =
  let found = ref [] in
  let need feature = if not (List.mem feature !found) then found := feature :: !found in
  let look = function
    | Make _ | Take _ | Is _ | As _ | Make_small | Is_small | As_small -> need Garbage_collection
    | Call_last _ | Call_value_last _ -> need Tail_calls
    | Throw _ | Try _ -> need Exceptions
    | Suspend _ | Resume _ -> need Stack_switching
    | Text _ | Engine _ -> need Texts
    | _ -> ()
  in
  every look m;
  List.sort compare !found

(** Types that stand next to each other in a function are written once, with how many there are. *)
let rec groups = function
  | [] -> []
  | t :: rest -> (
      match groups rest with (n, other) :: more when other = t -> (n + 1, t) :: more | more -> (1, t) :: more)

let bytes m =
  let texts = numbered () in
  let look = function
    | Text text ->
        let (_ : int) = number_of texts text in
        ()
    | _ -> ()
  in
  every look m;
  let w =
    {
      types = numbered ();
      tags = numbered ();
      texts;
      values = numbered ();
      calls = List.map (fun (one : import) -> one.name) m.imports @ List.map (fun (one : func) -> one.name) m.functions;
      kept = List.map fst m.globals;
    }
  in
  let in_order table = List.rev table.all in
  let from (file, name) = name_ file ^ name_ name in
  let import (one : import) = from one.from ^ "\x00" ^ count (shape_at w (Function (one.takes, one.gives))) in
  let imports = List.map import m.imports in
  let functions = List.map (fun (one : func) -> count (shape_at w (Function (one.takes, one.gives)))) m.functions in
  let global (_, t) =
    let start =
      match t with
      | I32 -> "\x41\x00"
      | I64 -> "\x42\x00"
      | Any -> "\xd0\x71"
      | Engine_type bytes -> "\xd0" ^ bytes
      | Ref s -> "\xd0" ^ index_type (shape_at w s)
    in
    type_ w t ^ "\x01" ^ start ^ "\x0b"
  in
  let globals = List.map global m.globals in
  let body (one : func) =
    let locals = List.map (fun (n, t) -> count n ^ type_ w t) (groups one.locals) in
    let all = many locals ^ code w [] one.body ^ "\x0b" in
    count (String.length all) ^ all
  in
  let bodies = List.map body m.functions in
  let exported_tag =
    Option.map (fun (t : tag) -> name_ t.called ^ "\x04" ^ count (number_of w.tags t)) m.exported_tag
  in
  let exports =
    List.map (fun (outside, name) -> name_ outside ^ "\x00" ^ count (position w.calls name)) m.exported
    @ Option.to_list exported_tag
  in
  let tags = List.map (fun (t : tag) -> "\x00" ^ count (shape_at w (Function (t.takes, t.gives)))) (in_order w.tags) in
  (* A function that is used as a value has to be named outside the code too. *)
  let values =
    match in_order w.values with
    | [] -> []
    | all -> [ "\x03\x00" ^ many (List.map (fun name -> count (position w.calls name)) all) ]
  in
  let types = in_order w.types in
  let section ?(before = "") id title parts =
    if parts = [] then None
    else
      let inside = before ^ many parts in
      Some (title, String.make 1 (Char.chr id) ^ count (String.length inside) ^ inside)
  in
  let sections =
    List.filter_map Fun.id
      [
        section 1 "types" types;
        section 2 "imports" imports;
        section 3 "functions" functions;
        section 13 "tags" tags;
        section ~before:"\x00" 14 "texts" (List.map name_ (in_order texts));
        section 6 "globals" globals;
        section 7 "exports" exports;
        section 9 "function values" values;
        section 10 "code" bodies;
      ]
  in
  let start = "\x00asm\x01\x00\x00\x00" in
  let sizes = ("start", String.length start) :: List.map (fun (title, all) -> (title, String.length all)) sections in
  (start ^ String.concat "" (List.map snd sections), sizes)
