open! Import

type t =
  { id : Global_id.t
  ; name : string
  ; scalar_bytes : int
  ; scalar_align : int
  ; ptr_words : int
  ; mutable_ : bool
  }
[@@deriving sexp_of, compare, equal]
