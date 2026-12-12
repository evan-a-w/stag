open! Import

(* Counts must fit the evaluators' signed 63-bit indices. Doubling any
   representable count fits a Stag i64 before the range check. *)
let max_length = 0x3fff_ffff_ffff_ffff
let initial = 4
let growth_factor = 2

let grow ~limit cap =
  if cap = 0
  then Option.some_if (initial <= limit) initial
  else if cap > limit / growth_factor
  then None
  else Some (cap * growth_factor)
;;
