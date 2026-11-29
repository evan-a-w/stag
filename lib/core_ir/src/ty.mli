open! Import

type t =
  | I64
  | I32
  | I16
  | I8
  | F64
  | Ptr of Addr_space.t
[@@deriving sexp_of, compare, equal, hash]

val is_int : t -> bool
val is_ptr : t -> bool
val int_bits : t -> int option
val of_shape_scalar : Shape.Scalar.t -> t Or_error.t
val to_string : t -> string
