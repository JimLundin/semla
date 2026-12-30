(** A wasm module, and the bytes for it. Types are written out where they are used, and the bytes hold each of them once,
    as they do for texts. *)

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

type target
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

val new_label : unit -> target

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

val features : t -> feature list

(** Goes through an instruction and all in it. *)
val iter : (instruction -> unit) -> instruction -> unit

(** The same instructions with others in place of each one that has none in it. *)
val change : (instruction -> instruction list) -> instruction list -> instruction list

(** Whether nothing after this instruction can run. *)
val ends : instruction list -> bool

(** The bytes of a module, and how many each part of it takes. *)
val bytes : t -> string * (string * int) list
