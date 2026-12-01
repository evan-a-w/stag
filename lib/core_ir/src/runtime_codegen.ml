open! Import

type t =
  { program : string
  ; lib : string
  }
[@@deriving sexp_of]
