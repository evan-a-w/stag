open! Import

type t =
  | I64
  | I32
  | I16
  | I8
  | F64
  | Ptr of Addr_space.t
[@@deriving sexp_of, compare, equal, hash]

let is_int = function
  | I64 | I32 | I16 | I8 -> true
  | F64 | Ptr _ -> false
;;

let is_ptr = function
  | Ptr _ -> true
  | I64 | I32 | I16 | I8 | F64 -> false
;;

let int_bits = function
  | I8 -> Some 8
  | I16 -> Some 16
  | I32 -> Some 32
  | I64 -> Some 64
  | F64 | Ptr _ -> None
;;

let of_shape_scalar : Shape.Scalar.t -> t Or_error.t = function
  | I8 -> Ok I8
  | I16 -> Ok I16
  | I32 -> Ok I32
  | I64 -> Ok I64
  | F64 -> Ok F64
  | Code -> Ok (Ptr Raw)
  | F32 -> Or_error.error_s [%message "Core_ir.Ty: F32 scalar is not supported"]
;;

let to_string = function
  | I64 -> "i64"
  | I32 -> "i32"
  | I16 -> "i16"
  | I8 -> "i8"
  | F64 -> "f64"
  | Ptr Raw -> "ptr"
  | Ptr Gc -> "gcptr"
;;
