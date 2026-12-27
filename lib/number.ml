(** Exact numbers. They can't be compared with [=] or [compare], so [Q.equal] and [Q.compare] do that. *)

let is_whole n = Z.equal (Q.den n) Z.one

(** How often [by] goes into [n], and what is left of it. *)
let rec take_out by n count =
  let quotient, rest = Z.div_rem n by in
  if Z.equal rest Z.zero then take_out by quotient (count + 1) else (n, count)

(** How many decimals it has, unless they never end. *)
let decimals n =
  let left, twos = take_out (Z.of_int 2) (Q.den n) 0 in
  let left, fives = take_out (Z.of_int 5) left 0 in
  if Z.equal left Z.one then Some (max twos fives) else None

let has_end n = decimals n <> None

(** [0.25] if it has an end, and otherwise [1/3]. *)
let show n =
  let top = Q.num n and bottom = Q.den n in
  match decimals n with
  | None -> Q.to_string n
  | Some 0 -> Z.to_string top
  | Some places ->
      let digits = Z.to_string (Z.div (Z.mul (Z.abs top) (Z.pow (Z.of_int 10) places)) bottom) in
      let digits = String.make (max 0 (places + 1 - String.length digits)) '0' ^ digits in
      let whole = String.length digits - places in
      let sign = if Q.sign n < 0 then "-" else "" in
      sign ^ String.sub digits 0 whole ^ "." ^ String.sub digits whole places

(** Reads [12], [-3] or [27.5]. *)
let read text =
  let is_minus = String.starts_with ~prefix:"-" text in
  let unsigned = if is_minus then String.sub text 1 (String.length text - 1) else text in
  let are_digits part = part <> "" && String.for_all (fun c -> c >= '0' && c <= '9') part in
  let number =
    match String.split_on_char '.' unsigned with
    | ([ whole ] | [ whole; _ ]) as parts when List.for_all are_digits parts ->
        let places = String.length unsigned - String.length whole - 1 in
        let digits = Z.of_string (String.concat "" parts) in
        Some (Q.make digits (Z.pow (Z.of_int 10) (max 0 places)))
    | _ -> None
  in
  if is_minus then Option.map Q.neg number else number

(** What is left of [a] after as many whole [b] as fit, so [-7] and [3] give [2]. *)
let remainder a b =
  let times = Q.div a b in
  Q.sub a (Q.mul b (Q.of_bigint (Z.fdiv (Q.num times) (Q.den times))))

(** The nearest whole number. A half goes away from 0. *)
let round n =
  let half = Q.of_ints (if Q.sign n < 0 then -1 else 1) 2 in
  Q.of_bigint (Q.to_bigint (Q.add n half))
