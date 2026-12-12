open! Import

type t =
  { offset : int
  ; layout : Layout.t
  }
[@@deriving sexp_of, compare, equal]

let unit_layout =
  Layout.of_shape (Struct { repr = Default; fields = [] }) |> Or_error.ok_exn
;;

let ptr_layout = Layout.of_shape Ptr |> Or_error.ok_exn

let i64_layout =
  Layout.of_shape (Scalar { scalar = I64; valid = None }) |> Or_error.ok_exn
;;

let root_place layout = { Layout.Place.offset = 0; layout }
