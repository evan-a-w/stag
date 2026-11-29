open! Import

type t =
  | O0
  | O1
  | O2
  | O3
[@@deriving sexp_of, compare, equal, enumerate]

let to_flag = function
  | O0 -> "-O0"
  | O1 -> "-O1"
  | O2 -> "-O2"
  | O3 -> "-O3"
;;

let to_int = function
  | O0 -> 0
  | O1 -> 1
  | O2 -> 2
  | O3 -> 3
;;

let of_int = function
  | 0 -> Ok O0
  | 1 -> Ok O1
  | 2 -> Ok O2
  | 3 -> Ok O3
  | n ->
    Or_error.error_s
      [%message "Invalid optimization level (expected 0..3)" (n : int)]
;;
