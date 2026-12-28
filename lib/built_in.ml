open Value

exception Wrong of { message : string; help : string option }

let fail reason = raise (Failed (Text reason))

let rec find text mark start =
  let length = String.length mark in
  if start + length > String.length text then None
  else if String.sub text start length = mark then Some start
  else find text mark (start + 1)

let split text mark =
  let rec from start =
    match find text mark start with
    | None -> [ String.sub text start (String.length text - start) ]
    | Some at -> String.sub text start (at - start) :: from (at + String.length mark)
  in
  from 0

(** Each sign by itself, where [å] is one. *)
let rec signs text at =
  if at >= String.length text then []
  else
    let length = Uchar.utf_decode_length (String.get_utf_8_uchar text at) in
    String.sub text at length :: signs text (at + length)

(** The first row of a map, and all others. *)
let take map =
  let rows = rows map in
  match Rows.min_binding_opt rows with
  | Some (key, value) -> record [ ("key", key); ("value", value); ("rest", of_rows (Rows.remove key rows)) ]
  | None -> raise (Failed nothing)

(** The labels stay. *)
let with_rows map rows = match plain map with Map { fields; _ } -> Map { fields; rows } | _ -> of_rows rows

let call (f : Program.built_in) arguments =
  match (f, arguments) with
  | Len, [ t ] -> whole (Source.signs (text t))
  | Split, [ _; mark ] when text mark = "" ->
      raise (Wrong { message = "a text can't be split at nothing"; help = Some "use `chars()`" })
  | Split, [ t; mark ] -> numbered (List.map (fun part -> Text part) (split (text t) (text mark)))
  | Chars, [ t ] -> numbered (List.map (fun sign -> Text sign) (signs (text t) 0))
  | Contains, [ t; part ] -> if find (text t) (text part) 0 = None then raise (Failed nothing) else nothing
  | To_int, [ t ] -> (
      match Number.read (text t) with
      | Some n when not (String.contains (text t) '.') -> Number n
      | _ -> fail (Printf.sprintf "\"%s\" is not a whole number" (text t)))
  | To_number, [ t ] -> (
      match Number.read (text t) with
      | Some n -> Number n
      | None -> fail (Printf.sprintf "\"%s\" is not a number" (text t)))
  | (Divide | Remainder), [ _; by ] when Q.sign (number by) = 0 -> fail "divided by zero"
  | Divide, [ a; b ] -> Number (Q.div (number a) (number b))
  | Remainder, [ a; b ] -> Number (Number.remainder (number a) (number b))
  | Round, [ n ] -> Number (Number.round (number n))
  | Take, [ map ] -> take map
  | Put, [ map; key; value ] -> with_rows map (Rows.add key value (rows map))
  | Remove, [ map; key ] -> with_rows map (Rows.remove key (rows map))
  | Abs, [ n ] -> Number (Q.abs (number n))
  | _ -> impossible "a call with too few values"
