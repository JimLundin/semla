(** The tree of a program as text, with brackets around every part, to show how it was read. *)

open Syntax

let spaced = String.concat " "
let group word parts = "(" ^ spaced (word :: parts) ^ ")"

let number = Number.show
let quoted text = "\"" ^ String.escaped text ^ "\""

let path { from; name } =
  match from with Some file -> file.name ^ "." ^ name.name | None -> name.name

let rec ty (t : ty) =
  match t.is with
  | Int -> "Int"
  | Number -> "Number"
  | String -> "String"
  | Named name -> path name
  | Product rows -> group "all" (List.map row rows)
  | Choices choices ->
      let choice (c : choice) =
        match c.holds with Some holds -> group c.name.name [ ty holds ] | None -> c.name.name
      in
      group "one" (List.map choice choices)
  | Either types -> group "either" (List.map ty types)
  | Function s -> signature s

and row = function
  | Field { name; ty = t; default; is_private } ->
      let private_ = if is_private then [ "private" ] else [] in
      group name.name (private_ @ (ty t :: List.map expr (Option.to_list default)))
  | Keys (key, value) -> group "keys" [ ty key; ty value ]

and signature { takes; gives; fails; reaches } =
  let fails = match fails with Some t -> [ "?"; ty t ] | None -> [] in
  let reaches = List.map (fun (name : name) -> "!" ^ name.name) reaches in
  group "takes" (List.map ty takes @ ("gives" :: ty gives :: fails) @ reaches)

and pattern p =
  let typed word = function Some t -> group word [ ty t ] | None -> word in
  match p.takes with
  | Any t -> typed "_" t
  | Named_as (name, t) -> typed name.name t
  | Is_number n -> number n
  | Is_text text -> quoted text
  | Choice_is (name, None) -> path name
  | Choice_is (name, Some inside) -> group (path name) [ pattern inside ]
  | Map_is { slots; others } ->
      let key = function
        | At_field name -> name.name
        | At_number n -> number n
        | At_text text -> quoted text
        | First p -> "[" ^ pattern p ^ "]"
      in
      let others = match others with None_left -> [] | Ignored -> [ "..." ] | Kept name -> [ "..." ^ name.name ] in
      group "map" (List.map (fun (k, p) -> group (key k) [ pattern p ]) slots @ others)

and operator = function
  | Add -> "+" | Subtract -> "-" | Multiply -> "*" | Divide -> "/" | Remainder -> "%"

and comparison = function
  | Equal -> "==" | Not_equal -> "!=" | Less -> "<" | Greater -> ">" | Less_or_equal -> "<=" | Greater_or_equal -> ">="

and expr e =
  match e.it with
  | Number n -> number n
  | Text [] -> "\"\""
  | Text [ Plain text ] -> quoted text
  | Text pieces ->
      let piece = function
        | Plain text -> quoted text
        | Hole { value; as_data } -> if as_data then group "data" [ expr value ] else expr value
      in
      group "text" (List.map piece pieces)
  | Name name -> name
  | Make (name, None) -> path name
  | Make (name, Some value) -> group (path name) [ expr value ]
  | Record parts -> group "map" (List.map part parts)
  | Access (value, name) -> expr value ^ "." ^ name.name
  | Call { f; reaches; args } -> group (if reaches then "call!" else "call") (List.map expr (f :: args))
  | Lookup (map, key) -> expr map ^ "[" ^ expr key ^ "]"
  | Negate value -> group "-" [ expr value ]
  | Calculate (op, a, b) -> group (operator op) [ expr a; expr b ]
  | Compare (sign, a, b) -> group (comparison sign) [ expr a; expr b ]
  | Up_to (a, b) -> group ".." [ expr a; expr b ]
  | Not value -> group "not" [ expr value ]
  | And (a, b) -> group "and" [ expr a; expr b ]
  | Or (a, b) -> group "or" [ expr a; expr b ]
  | Fits (p, value) -> group "fits" [ pattern p; expr value ]
  | Fail value -> group "fail" [ expr value ]
  | Pass value -> group "pass" [ expr value ]
  | When { ask; branches = b } -> group "when" (List.map check ask @ branches b)
  | For { loops; ask; carry; branches = b } ->
      let loop { key; item; source } = group "in" [ pattern key; pattern item; expr source ] in
      let carry = match carry with Some { names; start } -> [ group "from" [ pattern names; expr start ] ] | None -> [] in
      let ask = if ask = [] then [] else [ group "when" (List.map check ask) ] in
      group "for" (List.map loop loops @ ask @ carry @ branches b)
  | Row { key; value; _ } ->
      let key = match key with With_key key -> expr key | With_name name -> "." ^ name.name in
      group "row" [ key; expr value ]
  | Function arms -> group "function" (List.map arm arms)
  | Block steps ->
      let step = function Let (p, value) -> group "let" [ pattern p; expr value ] | Do value -> expr value in
      group "block" (List.map step steps)

and part = function
  | Field_is (names, value) ->
      group (String.concat "." (List.map (fun (n : name) -> n.name) names)) [ expr value ]
  | Key_is (key, value) -> group ("[" ^ expr key ^ "]") [ expr value ]
  | Spread value -> "..." ^ expr value
  | Rows loop -> expr loop

and check { fits; value } =
  match fits with Some p -> group "=" [ pattern p; expr value ] | None -> expr value

and branches { then_; else_; with_ } =
  let branch word = function
    | None -> []
    | Some (Gives value) -> [ group word [ expr value ] ]
    | Some (Arms arms) -> [ group word (List.map arm arms) ]
  in
  let answer { effect_; arm = a } =
    let file = match effect_.library with Some file -> file.name ^ "." | None -> "" in
    group (file ^ effect_.called.name ^ "!") [ arm a ]
  in
  let answers = if with_ = [] then [] else [ group "with" (List.map answer with_) ] in
  branch "then" then_ @ branch "else" else_ @ answers

and arm { rest; choices; body; _ } =
  let choice = function [ one ] -> pattern one | several -> group "" (List.map pattern several) in
  let rest = if rest then [ "..." ] else [] in
  group "arm" (rest @ List.map choice choices @ [ "=>"; expr body ])

let item { exported; item; _ } =
  let exported = if exported then [ "export" ] else [] in
  match item with
  | Import name -> group "import" [ name.name ]
  | Type (name, t) -> group "type" (exported @ [ name.name; ty t ])
  | Trait (name, s) -> group "trait" (exported @ [ name.name; signature s ])
  | Effect (name, s) -> group "effect" (exported @ [ name.name ^ "!"; signature s ])
  | Value (name, value) -> group "value" (exported @ [ name.name; expr value ])
  | Method { owner; trait; name; value; is_private } ->
      let owner =
        match owner with
        | Every_map -> "[]"
        | Every_text -> "String"
        | Every_number -> "Number"
        | Of name -> path name
      in
      let trait = match trait with Some file -> [ file.name ] | None -> [] in
      let private_ = if is_private then [ "private" ] else [] in
      group "method" (private_ @ [ String.concat "." ((owner :: trait) @ [ name.name ]); expr value ])

let show items = String.concat "\n" (List.map item items)
