open Wasm

(** A whole number where anything can stand. *)
let boxed = Struct [ I64 ]

(** A choice that holds something: its number, and what it holds. One that holds nothing is only a small number. *)
let choice = Struct [ I32; Any ]

(** The first row of a map, with the others behind it, in the order of their keys. So it is what [take] gives, and a map
    without rows is the same as [()]. *)
let row = Struct [ Any; Any; Any ]

let key_of = [ As row; Take (row, 0) ]
let others_of = [ As row; Take (row, 1) ]
let value_of = [ As row; Take (row, 2) ]
let record labels = Struct (List.map (fun _ -> Any) labels)
let nothing = [ Number_i32 0; Make_small ]
let failure = { takes = [ Any ]; gives = []; called = "fail" }

(* --- what the module needs besides the program *)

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
    {
      name = "digits";
      takes = [ I64 ];
      gives = [ Extern ];
      locals = [];
      body =
        [
          Get 0;
          Number 10L;
          Operate Less_unsigned_i64;
          If ([ Extern ], [ Text "" ], [ Get 0; Number 10L; Operate Divide_unsigned_i64; Call "digits" ]);
          Get 0;
          Number 10L;
          Operate Remainder_unsigned_i64;
          Operate To_i32;
          Number_i32 48;
          Operate Add_i32;
          Call "sign";
          Call "concat";
        ];
    };
    {
      name = "show";
      takes = [ I64 ];
      gives = [ Extern ];
      locals = [];
      body =
        [
          Get 0;
          Number 0L;
          Operate Less_i64;
          If
            ( [ Extern ],
              [ Text "-"; Number 0L; Get 0; Operate Subtract_i64; Call "digits"; Call "concat" ],
              [ Get 0; Call "digits" ] );
        ];
    };
    (* The row with this key, or something small if there is none. *)
    {
      name = "find";
      takes = [ Any; Any ];
      gives = [ Any ];
      locals = [];
      body =
        [ Get 0; Is row; Operate Zero_i32; If ([], [ Get 0; Return ], []); Get 0 ]
        @ key_of
        @ [ Get 1; Call "order"; Operate Zero_i32; If ([], [ Get 0; Return ], []); Get 0 ]
        @ others_of @ [ Get 1; Call_last "find" ];
    };
    (* The map itself if this is its first key, or something small. *)
    {
      name = "first is";
      takes = [ Any; Any ];
      gives = [ Any ];
      locals = [];
      body =
        (let look = (Get 0 :: key_of) @ [ Get 1; Call "order"; Operate Zero_i32; If ([], [ Get 0; Return ], []) ] in
         [ Get 0; Is row; If ([], look, []) ] @ nothing);
    };
    {
      name = "put";
      takes = [ Any; Any; Any ];
      gives = [ Any ];
      locals = [ I32 ];
      body =
        (let before =
           (Get 0 :: key_of) @ (Get 0 :: others_of) @ [ Get 1; Get 2; Call "put"; Get 0 ] @ value_of
           @ [ Make row; Return ]
         in
         let same = (Get 0 :: others_of) @ [ Set 0 ] in
         let look =
           (Get 0 :: key_of)
           @ [ Get 1; Call "order"; Tee 3; Number_i32 0; Operate Less_i32; If ([], before, []) ]
           @ [ Get 3; Operate Zero_i32; If ([], same, []) ]
         in
         [ Get 0; Is row; If ([], look, []); Get 1; Get 0; Get 2; Make row ]);
    };
    {
      name = "remove";
      takes = [ Any; Any ];
      gives = [ Any ];
      locals = [];
      body =
        [ Get 0; Is row; Operate Zero_i32; If ([], [ Get 0; Return ], []); Get 0 ]
        @ key_of
        @ [ Get 1; Call "order"; Operate Zero_i32; If ([], (Get 0 :: others_of) @ [ Return ], []); Get 0 ]
        @ key_of @ (Get 0 :: others_of) @ [ Get 1; Call "remove"; Get 0 ] @ value_of @ [ Make row ];
    };
    (* Puts all rows of the second map in the first one. *)
    {
      name = "join";
      takes = [ Any; Any ];
      gives = [ Any ];
      locals = [];
      body =
        (let next =
           (Get 0 :: Get 1 :: key_of) @ (Get 1 :: value_of) @ (Call "put" :: Get 1 :: others_of) @ [ Call_last "join" ]
         in
         [ Get 1; Is row; If ([], next, []); Get 0 ]);
    };
    (* How many numbers, the first one, and the rows after these. It starts at the end. *)
    {
      name = "range";
      takes = [ I64; I64; Any ];
      gives = [ Any ];
      locals = [];
      body =
        (let next =
           [ Get 0; Number (-1L); Operate Add_i64; Tee 0; Get 1; Get 0; Make boxed; Get 2; Get 0; Get 1 ]
           @ [ Operate Add_i64; Make boxed; Make row; Call_last "range" ]
         in
         [ Get 0; Number 0L; Operate Greater_i64; If ([], next, []); Get 2 ]);
    };
    (* Where the second text starts in the first one, or -1. *)
    {
      name = "where";
      takes = [ Extern; Extern ];
      gives = [ I32 ];
      locals = [ I32 ];
      body =
        (let again = new_label () in
         let look =
           [ Get 0; Get 2; Get 2; Get 1; Call "length"; Operate Add_i32; Call "part"; Get 1; Call "same" ]
           @ [ If ([], [ Get 2; Return ], []); Get 2; Number_i32 1; Operate Add_i32; Tee 2 ]
           @ [ Get 0; Call "length"; Operate Less_or_equal_i32; Break_if again ]
         in
         [ Loop (again, [], look); Number_i32 (-1) ]);
    };
    (* The last input is the key of the first part. *)
    {
      name = "split";
      takes = [ Extern; Extern; I64 ];
      gives = [ Any ];
      locals = [ I32 ];
      body =
        (let others =
           [ Get 0; Get 3; Get 1; Call "length"; Operate Add_i32; Number_i32 (-1); Call "part"; Get 1 ]
           @ [ Get 2; Number 1L; Operate Add_i64; Call "split" ]
         in
         [ Get 2; Make boxed; Get 0; Get 1; Call "where"; Tee 3; Number_i32 0; Operate Less_i32 ]
         @ [ If ([ Any ], nothing, others) ]
         (* Without another mark this ends at -1, which is past the end. *)
         @ [ Get 0; Number_i32 0; Get 3; Call "part"; Text_to_any; Make row ]);
    };
    (* A large sign takes two units of the engine. *)
    {
      name = "signs";
      takes = [ Extern ];
      gives = [ I64 ];
      locals = [ I32; I64 ];
      body =
        (let again = new_label () and at = 1 and found = 2 in
         let one =
           [ Get 0; Get at; Call "code at"; Number_i32 0xffff; Operate Greater_i32; Number_i32 1; Operate Add_i32 ]
           @ [ Get at; Operate Add_i32; Set at; Get found; Number 1L; Operate Add_i64; Set found; Break again ]
         in
         [ Loop (again, [], [ Get at; Get 0; Call "length"; Operate Less_i32; If ([], one, []) ]); Get found ]);
    };
    (* From the last sign to the first. *)
    {
      name = "chars";
      takes = [ Extern ];
      gives = [ Any ];
      locals = [ I32; I32; I64; Any ];
      body =
        (let again = new_label () and at = 1 and stop = 2 and key = 3 and rows = 4 in
         let one =
           [ Get at; Set stop; Get at; Number_i32 (-1); Operate Add_i32; Get 0; Get at; Number_i32 (-1) ]
           @ [ Operate Add_i32; Call "code at"; Number_i32 0xfc00; Operate And_i32; Number_i32 0xdc00 ]
           @ [ Operate Equal_i32; Operate Subtract_i32; Set at; Get key; Number (-1L); Operate Add_i64; Tee key ]
           @ [
               Make boxed; Get rows; Get 0; Get at; Get stop; Call "part"; Text_to_any; Make row; Set rows; Break again;
             ]
         in
         [ Get 0; Call "signs"; Set key; Get 0; Call "length"; Set at ]
         @ nothing
         @ [ Set rows; Loop (again, [], [ Get at; If ([], one, []) ]); Get rows ]);
    };
    (* The number in a text, and whether there is one. *)
    {
      name = "to int";
      takes = [ Extern ];
      gives = [ I64; I32 ];
      locals = [ I32; I32; I64; I32 ];
      body =
        (let again = new_label () in
         let is_minus = 1 and at = 2 and total = 3 and digit = 4 in
         let none = [ Number 0L; Number_i32 0 ] in
         let one =
           [ Get 0; Get at; Call "code at"; Number_i32 (-48); Operate Add_i32; Tee digit; Number_i32 10 ]
           @ [ Operate Less_unsigned_i32; Operate Zero_i32; If ([], none @ [ Return ], []) ]
           (* Counting down also reaches the smallest number that there is. *)
           @ [ Get total; Number 10L; Call "multiply"; Get digit; Operate To_i64; Call "subtract"; Set total ]
           @ [ Get at; Number_i32 1; Operate Add_i32; Tee at; Get 0; Call "length"; Operate Less_i32; Break_if again ]
         in
         let all =
           [ Loop (again, [], one); Get is_minus ]
           @ [ If ([ I64 ], [ Get total ], [ Number 0L; Get total; Call "subtract" ]); Number_i32 1; Return ]
         in
         [ Get 0; Number_i32 0; Number_i32 1; Call "part"; Text "-"; Call "same"; Tee is_minus; Tee at ]
         @ [ Get 0; Call "length"; Operate Less_i32; If ([], all, []) ]
         @ none);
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

(** What every engine with JavaScript has for texts. *)
let text_functions : import list =
  let one name outside takes gives = { name; from = ("wasm:js-string", outside); takes; gives } in
  [
    one "concat" "concat" [ Extern; Extern ] [ Extern_there ];
    one "same" "equals" [ Extern; Extern ] [ I32 ];
    one "compare texts" "compare" [ Extern; Extern ] [ I32 ];
    one "length" "length" [ Extern ] [ I32 ];
    one "part" "substring" [ Extern; I32; I32 ] [ Extern_there ];
    one "code at" "codePointAt" [ Extern; I32 ] [ I32 ];
    one "is_text" "test" [ Extern ] [ I32 ];
    one "sign" "fromCharCode" [ I32 ] [ Extern_there ];
  ]

(** Values that can be put in order: keys, and what is compared. *)
type kind = Numbers | Choices | Texts

let order_of kinds =
  let both code = (Get 0 :: code) @ (Get 1 :: code) in
  let of_kind = function
    | Numbers ->
        let numbers = both [ As boxed; Take (boxed, 0) ] in
        numbers @ (Operate Greater_i64 :: numbers) @ [ Operate Less_i64; Operate Subtract_i32 ]
    | Texts -> both [ Any_to_text ] @ [ Call "compare texts" ]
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
