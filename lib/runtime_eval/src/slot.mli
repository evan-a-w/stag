open! Import

(** A value's location within a unified stack frame: its byte offset from the
    frame base and its runtime [Layout.t]. *)
type t =
  { offset : int
  ; layout : Layout.t
  }
[@@deriving sexp_of, compare, equal]

val unit_layout : Layout.t
val ptr_layout : Layout.t
val i64_layout : Layout.t
val root_place : Layout.t -> Layout.Place.t
