open Wasm
open Wasm_parts

(* The instructions of the proposal "Reference-Typed Strings". All of them start with the same byte, and those that look
   inside a text need a view of it. *)

let instruction number = Engine (Printf.sprintf "\xfb%c\x01" (Char.chr number))
let type_ = Engine_type "\x67"

(** Goes from sign to sign. *)
let signs = Engine_type "\x61"

let join = instruction 0x88
let same = instruction 0x89
let order = instruction 0xa8
let of_sign = instruction 0xa9
let length = instruction 0x85
let units_of = instruction 0x98
let unit_at = instruction 0x9a
let part = instruction 0x9c
let signs_of = instruction 0xa0
let move_on = instruction 0xa2
let next_signs = instruction 0xa4
let next = instruction 0xa1
let utf8_length = instruction 0x83
let into_octets = instruction 0xb2
let of_octets = instruction 0xb8

(* A text can stand where anything can, so only the way back needs something. *)
let is_text = Engine "\xfb\x14\x67"
let as_text = Engine "\xfb\x17\x67"

(** Goes to the end, and says how many signs that were. *)
let count = [ signs_of; Number_i32 (-1); move_on; Operate To_i64 ]

let first_sign = [ signs_of; next; Operate To_i64_signed ]
let is_missing = Engine "\xd1"

let helpers : func list =
  [
    {
      name = "digits";
      takes = [ I64 ];
      gives = [ type_ ];
      locals = [];
      body =
        [ Get 0; Number 10L; Operate Less_unsigned_i64 ]
        @ [ If ([ type_ ], [ Text "" ], [ Get 0; Number 10L; Operate Divide_unsigned_i64; Call "digits" ]) ]
        @ [ Get 0; Number 10L; Operate Remainder_unsigned_i64; Operate To_i32; Number_i32 48; Operate Add_i32 ]
        @ [ of_sign; join ];
    };
    {
      name = "show";
      takes = [ I64 ];
      gives = [ type_ ];
      locals = [];
      body =
        (let below = [ Text "-"; Number 0L; Get 0; Operate Subtract_i64; Call "digits"; join ] in
         [ Get 0; Number 0L; Operate Less_i64; If ([ type_ ], below, [ Get 0; Call_last "digits" ]) ]);
    };
    (* The unit where the second text starts in the first one, or -1. *)
    {
      name = "where";
      takes = [ type_; type_ ];
      gives = [ I32 ];
      locals = [ I32 ];
      body =
        (let again = new_label () and at = 2 in
         let look =
           [ Get 0; units_of; Get at; Get at; Get 1; length; Operate Add_i32; part; Get 1; same ]
           @ [ If ([], [ Get at; Return ], []); Get at; Number_i32 1; Operate Add_i32; Tee at ]
           @ [ Get 0; length; Operate Less_or_equal_i32; Break_if again ]
         in
         [ Loop (again, [], look); Number_i32 (-1) ]);
    };
    {
      name = "split";
      takes = [ type_; type_ ];
      gives = [ Any ];
      locals = [ I32; I64; Any ];
      body =
        (let again = new_label () and at = 2 and key = 3 and rows = 4 in
         let next =
           [ Get 0; units_of; Get at; Get 1; length; Operate Add_i32; Number_i32 (-1); part; Set 0 ]
           @ [ Get key; Number 1L; Operate Add_i64; Set key; Break again ]
         in
         let one =
           (* Without another mark this ends at -1, which is past the end. *)
           [ Get rows; Get key; Make boxed; Get 0; units_of; Number_i32 0; Get 0; Get 1; Call "where"; Tee at; part ]
           @ [ Call "put"; Set rows; Get at; Number_i32 0; Operate Greater_or_equal_i32; If ([], next, []) ]
         in
         (* Between all signs there is nothing, so this would never end. *)
         [ Get 1; length; Operate Zero_i32; If ([], [ Unreachable ], []) ]
         @ nothing
         @ [ Set rows; Loop (again, [], one); Get rows ]);
    };
    {
      name = "chars";
      takes = [ type_ ];
      gives = [ Any ];
      locals = [];
      body = (Get 0 :: signs_of :: Number 0L :: Get 0 :: count) @ [ Call_last "next signs" ];
    };
    (* A map of as many signs, from the key on. *)
    {
      name = "next signs";
      takes = [ signs; I64; I64 ];
      gives = [ Any ];
      locals = [ I64 ];
      body =
        balanced ~key:1 ~count:2 ~half:3
          ~make:(fun key count -> (Get 0 :: key) @ count @ [ Call "next signs" ])
          ~item:[ Get 0; Number_i32 1; next_signs; Get 0; Number_i32 1; move_on; Drop ];
    };
    {
      name = "to bytes";
      takes = [ type_ ];
      gives = [ Any ];
      locals = [ Ref Octets ];
      body =
        [ Get 0; utf8_length; On_octets New_octets; Set 1 ] @ [ Get 0; Get 1; Number_i32 0; into_octets; Drop; Get 1 ];
    };
    (* Null if they are no text. *)
    {
      name = "to text";
      takes = [ Any ];
      gives = [ type_ ];
      locals = [ Ref Octets ];
      body = [ Get 0; As Octets; Tee 1; Number_i32 0; Get 1; On_octets How_many_octets; of_octets ];
    };
    (* The number in a text, and whether there is one. *)
    {
      name = "to int";
      takes = [ type_ ];
      gives = [ I64; I32 ];
      locals = [ I32; I32; I64; I32 ];
      body =
        (let again = new_label () in
         let is_minus = 1 and at = 2 and total = 3 and digit = 4 in
         let none = [ Number 0L; Number_i32 0 ] in
         let one =
           [ Get 0; units_of; Get at; unit_at; Number_i32 (-48); Operate Add_i32; Tee digit; Number_i32 10 ]
           @ [ Operate Less_unsigned_i32; Operate Zero_i32; If ([], none @ [ Return ], []) ]
           (* Counting down also reaches the smallest number that there is. *)
           @ [ Get total; Number 10L; Call "multiply"; Get digit; Operate To_i64; Call "subtract"; Set total ]
           @ [ Get at; Number_i32 1; Operate Add_i32; Tee at; Get 0; length; Operate Less_i32; Break_if again ]
         in
         let all =
           [ Loop (again, [], one); Get is_minus ]
           @ [ If ([ I64 ], [ Get total ], [ Number 0L; Get total; Call "subtract" ]); Number_i32 1; Return ]
         in
         [ Get 0; units_of; Number_i32 0; Number_i32 1; part; Text "-"; same; Tee is_minus; Tee at ]
         @ [ Get 0; length; Operate Less_i32; If ([], all, []) ]
         @ none);
    };
  ]
