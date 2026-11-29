open! Import

type t =
  | O0
  | O1
  | O2
  | O3
[@@deriving sexp_of, compare, equal, enumerate]

val to_flag : t -> string
val of_int : int -> t Or_error.t
val to_int : t -> int
