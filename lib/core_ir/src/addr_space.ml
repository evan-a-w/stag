open! Import

type t =
  | Raw
  | Gc
[@@deriving sexp_of, compare, equal, hash]

let to_string = function
  | Raw -> "raw"
  | Gc -> "gc"
;;
