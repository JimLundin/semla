(** Exact numbers. They can't be compared with [=] or [compare], so [Q.equal] and [Q.compare] do that. *)

let is_whole n = Z.equal (Q.den n) Z.one

(** How often [by] goes into [n], and what is left of it. *)
let rec take_out by n count =
  let quotient, rest = Z.div_rem n by in
  if Z.equal rest Z.zero then take_out by quotient (count + 1) else (n, count)

(** [0.25] if it has an end, and otherwise [1/3]. *)
let show n =
  let top = Q.num n and bottom = Q.den n in
  if is_whole n then Z.to_string top
  else
    let left, twos = take_out (Z.of_int 2) bottom 0 in
    let left, fives = take_out (Z.of_int 5) left 0 in
    if not (Z.equal left Z.one) then Q.to_string n
    else
      let places = max twos fives in
      let digits = Z.to_string (Z.div (Z.mul (Z.abs top) (Z.pow (Z.of_int 10) places)) bottom) in
      let digits = String.make (max 0 (places + 1 - String.length digits)) '0' ^ digits in
      let whole = String.length digits - places in
      let sign = if Q.sign n < 0 then "-" else "" in
      sign ^ String.sub digits 0 whole ^ "." ^ String.sub digits whole places
