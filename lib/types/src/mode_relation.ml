open! Import

type t =
  | Submode
  | Equal
[@@deriving sexp_of, equal]

let of_row t ~context = if context then Equal else t

let crosses = function
  | Submode -> true
  | Equal -> false
;;

let unwritten_curry_is_any = function
  | Submode -> false
  | Equal -> true
;;
