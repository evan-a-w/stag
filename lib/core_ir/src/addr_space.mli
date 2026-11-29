open! Import

type t =
  | Raw
  | Gc
[@@deriving sexp_of, compare, equal, hash]

val to_string : t -> string
