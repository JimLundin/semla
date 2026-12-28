open Syntax

let spaced = String.concat " "
let group word parts = "(" ^ spaced (word :: parts) ^ ")"
let number = Number.show
let quoted text = "\"" ^ String.escaped text ^ "\""
let path { from; name } = match from with Some file -> file.name ^ "." ^ name.name | None -> name.name

let rec ty (t : ty) =
  match t.is with
  | Int -> "Int"
  | Number -> "Number"
  | String -> "String"
  | Named name -> path name
  | Product labels -> group "all" (List.map label labels)
  | Rows { labels; written; open_ } ->
      let row (key, t) = group (expr key) [ ty t ] in
      let rest t = group "..." [ ty t ] in
      group "all" (List.map label labels @ List.map row written @ List.map rest (Option.to_list open_))
  | Choices choices ->
      let choice (c : choice) =
        match c.holds with Some holds -> group c.name.name [ ty holds ] | None -> c.name.name
      in
      group "one" (List.map choice choices)
  | Either types -> group "either" (List.map ty types)
  | Function s -> signature s

and label { name; ty = t; default; is_private } =
  let private_ = if is_private then [ "private" ] else [] in
  group name.name (private_ @ (ty t :: List.map expr (Option.to_list default)))

and signature { takes; gives; fails; reaches } =
  let fails = match fails with Some t -> [ "?"; ty t ] | None -> [] in
  let reaches = List.map (fun name -> "!" ^ path name) reaches in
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
        | First -> "_"
      in
      let others = match others with None_left -> [] | Ignored -> [ "..." ] | Kept name -> [ "..." ^ name.name ] in
      group "map" (List.map (fun (k, p) -> group (key k) [ pattern p ]) slots @ others)

and operator = function Add -> "+" | Subtract -> "-" | Multiply -> "*" | Divide -> "/"

and comparison = function
  | Equal -> "=="
  | Not_equal -> "!="
  | Less -> "<"
  | Greater -> ">"
  | Less_or_equal -> "<="
  | Greater_or_equal -> ">="

and expr e =
  match e.it with
  | Number n -> number n
  | Text [] -> "\"\""
  | Text [ Plain text ] -> quoted text
  | Text pieces ->
      let piece = function
        | Plain text -> quoted text
        | Hole { value; as_data = true } -> group "data" [ expr value ]
        | Hole { value; as_data = false } -> expr value
      in
      group "text" (List.map piece pieces)
  | Name name -> name
  | Effect_name name -> path name ^ "!"
  | Make (name, None) -> path name
  | Make (name, Some value) -> group (path name) [ expr value ]
  | Record parts -> group "map" (List.map part parts)
  | Access (value, name) -> expr value ^ "." ^ name.name
  | Call { f; reaches; args } -> group (if reaches then "call!" else "call") (List.map expr (f :: args))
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
  | If { test; then_; else_ } ->
      let else_ = match else_ with Some value -> [ group "else" [ expr value ] ] | None -> [] in
      group "if" (expr test :: group "then" [ expr then_ ] :: else_)
  | Match { ask; answers; failures; effects } ->
      let effect_ { effect_ = name; arm = a } = group (path name ^ "!") [ arm a ] in
      let some word one all = if all = [] then [] else [ group word (List.map one all) ] in
      let arms = some "answers" arm answers @ some "failures" arm failures @ some "effects" effect_ effects in
      group "match" (expr ask :: arms)
  | Function arms -> group "function" (List.map arm arms)
  | Block steps ->
      let step = function Let (p, value) -> group "let" [ pattern p; expr value ] | Do value -> expr value in
      group "block" (List.map step steps)

and part = function
  | Field_is (names, value) -> group (String.concat "." (List.map (fun (n : name) -> n.name) names)) [ expr value ]
  | Key_is (key, value) -> group "key" [ expr key; expr value ]
  | Spread value -> "..." ^ expr value

and arm { rest; choices; body; _ } =
  let choice = function [ one ] -> pattern one | several -> group "" (List.map pattern several) in
  let rest = if rest then [ "..." ] else [] in
  group "arm" (rest @ List.map choice choices @ [ "=>"; expr body ])

let method_ { name; value; is_private } =
  let private_ = if is_private then [ "private" ] else [] in
  group "method" (private_ @ [ name.name; expr value ])

let item { exported; item; _ } =
  let exported = if exported then [ "export" ] else [] in
  match item with
  | Import name -> group "import" [ name.name ]
  | Import_from (file, all) ->
      let one (i : imported) = i.name.name ^ if i.is_effect then "!" else "" in
      group "from" (file.name :: List.map one all)
  | Type (name, t, all) -> group "type" (exported @ (name.name :: ty t :: List.map method_ all))
  | More (owner, all) ->
      let owner =
        match owner with Every_map -> "Map" | Every_text -> "String" | Every_number -> "Number" | Of name -> path name
      in
      group "more" (owner :: List.map method_ all)
  | Trait (name, s) -> group "trait" (exported @ [ name.name; signature s ])
  | Effect (name, s) -> group "effect" (exported @ [ name.name ^ "!"; signature s ])
  | Value (name, value) -> group "value" (exported @ [ name.name; expr value ])

let show items = String.concat "\n" (List.map item items)
