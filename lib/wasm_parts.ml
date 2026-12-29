open Wasm

(** A whole number where anything can stand. *)
let boxed = Struct [ I64 ]

(** A choice that holds something: its number, and what it holds. One that holds nothing is only a small number. *)
let choice = Struct [ I32; Any ]

let record labels = Struct (List.map (fun _ -> Any) labels)

(** What a node of a map has, in the order of [in_wasm/map.fri]. *)
let node = record [ "item"; "key"; "left"; "right"; "size" ]

let item_of = [ As choice; Take (choice, 1); As node; Take (node, 0) ]
let nothing = [ Number_i32 0; Make_small ]
let failure = { takes = [ Any ]; gives = []; called = "fail" }

(* --- what the module needs besides the program *)

(** The body of a function that makes a map with whole numbers as keys. The items are asked for in order. *)
let balanced ~key ~count ~half ~make ~item =
  [ Get count; Number 1L; Operate Less_i64; If ([], nothing @ [ Return ], []) ]
  @ [ Get count; Number 2L; Operate Divide_i64; Set half ]
  @ make [ Get key ] [ Get half ]
  @ [ Get key; Get half; Operate Add_i64; Make boxed ]
  @ item
  @ make
      [ Get key; Get half; Operate Add_i64; Number 1L; Operate Add_i64 ]
      [ Get count; Get half; Operate Subtract_i64; Number (-1L); Operate Add_i64 ]
  @ [ Call_last "node" ]

(** Functions that wasm has no instruction for. Only those that are used get into the module. *)
let helpers : func list =
  let whole name body = { name; takes = [ I64; I64 ]; gives = [ I64 ]; locals = [ I64 ]; body } in
  [
    (* Whole numbers are exact, so the program stops where 64 bits are not enough. *)
    whole "add"
      [
        Get 0;
        Get 1;
        Operate Add_i64;
        Tee 2;
        Get 0;
        Operate Xor_i64;
        Get 2;
        Get 1;
        Operate Xor_i64;
        Operate And_i64;
        Number 0L;
        Operate Less_i64;
        If ([], [ Unreachable ], []);
        Get 2;
      ];
    whole "subtract"
      [
        Get 0;
        Get 1;
        Operate Subtract_i64;
        Tee 2;
        Get 0;
        Operate Xor_i64;
        Get 0;
        Get 1;
        Operate Xor_i64;
        Operate And_i64;
        Number 0L;
        Operate Less_i64;
        If ([], [ Unreachable ], []);
        Get 2;
      ];
    whole "multiply"
      [
        Get 0;
        Get 1;
        Operate Multiply_i64;
        Set 2;
        Get 0;
        Operate Zero_i64;
        Operate Zero_i32;
        If ([], [ Get 2; Get 0; Operate Divide_i64; Get 1; Operate Unequal_i64; If ([], [ Unreachable ], []) ], []);
        Get 2;
      ];
    (* What is left after dividing has the sign of the second number, as in the language. *)
    whole "remainder"
      [
        Get 0;
        Get 1;
        Operate Remainder_i64;
        Tee 2;
        Get 1;
        Operate Xor_i64;
        Number 0L;
        Operate Less_i64;
        Get 2;
        Operate Zero_i64;
        Operate Zero_i32;
        Operate And_i32;
        If ([ I64 ], [ Get 2; Get 1; Operate Add_i64 ], [ Get 2 ]);
      ];
    (* As many numbers as the first input says. The key of the first one is the second input, and it is itself the sum of
       that and the third. *)
    {
      name = "range";
      takes = [ I64; I64; I64 ];
      gives = [ Any ];
      locals = [ I64 ];
      body =
        balanced ~key:1 ~count:0 ~half:3
          ~make:(fun key count -> count @ key @ [ Get 2; Call "range" ])
          ~item:[ Get 1; Get 3; Operate Add_i64; Get 2; Operate Add_i64; Make boxed ];
    };
    (* Which choice something is, or -1 if it is none. *)
    {
      name = "which";
      takes = [ Any ];
      gives = [ I32 ];
      locals = [];
      body =
        [
          Get 0;
          Is_small;
          If
            ( [ I32 ],
              [ Get 0; As_small ],
              [ Get 0; Is choice; If ([ I32 ], [ Get 0; As choice; Take (choice, 0) ], [ Number_i32 (-1) ]) ] );
        ];
    };
  ]

(** Values that can be put in order: keys, and what is compared. *)
type kind = Numbers | Choices | Texts

let order_of ~as_text ~order_of_texts kinds =
  let both code = (Get 0 :: code) @ (Get 1 :: code) in
  let of_kind = function
    | Numbers ->
        let numbers = both [ As boxed; Take (boxed, 0) ] in
        numbers @ (Operate Greater_i64 :: numbers) @ [ Operate Less_i64; Operate Subtract_i32 ]
    | Texts -> both [ as_text ] @ [ order_of_texts ]
    | Choices ->
        both [ Call "which" ]
        @ [ Operate Subtract_i32; Tee 2; Operate Zero_i32; Get 0; Is choice; Operate And_i32 ]
        @ [ If ([ I32 ], both [ As choice; Take (choice, 1) ] @ [ Call "order" ], [ Get 2 ]) ]
  in
  let is_it = function
    | Numbers -> [ Get 0; Is boxed ]
    | Choices -> [ Get 0; Call "which"; Number_i32 0; Operate Greater_or_equal_i32 ]
    | Texts -> [ Number_i32 1 ]
  in
  let rec go = function
    | [] -> [ Unreachable ]
    | [ last ] -> of_kind last
    | kind :: rest -> is_it kind @ [ If ([ I32 ], of_kind kind, go rest) ]
  in
  { name = "order"; takes = [ Any; Any ]; gives = [ I32 ]; locals = [ I32 ]; body = go (List.sort compare kinds) }
