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
  | Bytes -> "Bytes"
  | Named (name, []) -> path name
  | Named (name, all) -> group (path name) (List.map ty all)
  | Numbered (id, all) -> group (Printf.sprintf "type-%d" id) (List.map ty all)
  | Input at -> Printf.sprintf "input-%d" at
  | Product labels -> group "all" (List.map label labels)
  | Rows { labels; written; open_ } -> rows labels written open_ []
  | Product_with { labels; written; open_; puts_in } -> rows labels written open_ puts_in
  | Choices own -> group "one" (List.map choice own)
  | Choices_with { own; puts_in } -> group "one" (List.map rest puts_in @ List.map choice own)
  | Either types -> group "either" (List.map ty types)
  | Function s -> signature s

and rest t = group "..." [ ty t ]

and rows labels written open_ puts_in =
  let row (key, t) = group (expr key) [ ty t ] in
  group "all"
    (List.map rest puts_in @ List.map label labels @ List.map row written @ List.map rest (Option.to_list open_))

and choice (c : choice) = match c.holds with Some holds -> group c.name.name [ ty holds ] | None -> c.name.name

and label { name; ty = t; default; is_private } =
  let private_ = if is_private then [ "private" ] else [] in
  group name.name (private_ @ (ty t :: List.map expr (Option.to_list default)))

and signature { takes; gives; fails; reaches } =
  let fails = match fails with Some t -> [ "?"; ty t ] | None -> [] in
  let reaches = List.map (fun name -> "!" ^ path name) reaches in
  group "takes" (List.map ty takes @ ("gives" :: ty gives :: fails) @ reaches)

and pattern p =
  match p.takes with
  | Any -> "_"
  | Named_as name -> name.name
  | Is_number n -> number n
  | Is_text text -> quoted text
  | Choice_is (name, None) -> path name
  | Choice_is (name, Some inside) -> group (path name) [ pattern inside ]
  | Map_is { slots; others } ->
      let key = function
        | At_field { name; _ } when name = core -> "..."
        | At_field { name; _ } -> name
        | At_number n -> number n
        | At_text text -> quoted text
      in
      let others = match others with None_left -> [] | Ignored -> [ "..." ] | Kept name -> [ "..." ^ name.name ] in
      group "map" (List.map (fun (k, p) -> group (key k) [ pattern p ]) slots @ others)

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
  | Calculate (op, a, b) -> group (Program.sign op) [ expr a; expr b ]
  | Compare (sign, a, b) -> group (comparison sign) [ expr a; expr b ]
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
  | Function { takes; body } -> group "function" (List.map pattern takes @ [ "->"; expr body ])
  | Block steps ->
      let step = function Let (p, value) -> group "let" [ pattern p; expr value ] | Do value -> expr value in
      group "block" (List.map step steps)

and part = function
  | Field_is (names, value) -> group (String.concat "." (List.map (fun (n : name) -> n.name) names)) [ expr value ]
  | Key_is (key, value) -> group "key" [ expr key; expr value ]
  | Spread value -> "..." ^ expr value

and arm { choices; body; is_rest; _ } =
  let choice = function [ one ] -> pattern one | several -> group "" (List.map pattern several) in
  let heads =
    match (is_rest, choices) with
    | true, [] -> [ "..." ]
    | true, [ one ] -> [ "..." ^ choice one ]
    | _ -> List.map choice choices
  in
  group "arm" (heads @ [ "->"; expr body ])

let fill ({ name; value; is_private } : fill) =
  let private_ = if is_private then [ "private" ] else [] in
  group "fill" (private_ @ [ name.name; expr value ])

let item { exported; item; _ } =
  let named (name : name) inputs =
    if inputs = [] then name.name else group name.name (List.map (fun (i : name) -> i.name) inputs)
  in
  let exported = if exported then [ "export" ] else [] in
  match item with
  | Import name -> group "import" [ name.name ]
  | Import_from (file, all) ->
      let one (i : imported) = i.name.name ^ if i.is_effect then "!" else "" in
      group "from" (file.name :: List.map one all)
  | Type { name; inputs; holds; fills } ->
      group "type" (exported @ (named name inputs :: ty holds :: List.map fill fills))
  | Effect { name; inputs; signature = s } ->
      group "effect" (exported @ [ named { name with name = name.name ^ "!" } inputs; signature s ])
  | Value (name, value) -> group "value" (exported @ [ name.name; expr value ])

let show items = String.concat "\n" (List.map item items)
