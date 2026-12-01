(** The rules for an application with [mut] arguments, checked at the outermost
    application of its spine. *)

open! Import

(** Whether the spine of [f x] has a [mut] argument. *)
val in_spine : Source.Expr.t -> Source.Expr.t -> bool

(** The errors of the typed spine [app]: a result that may be a function (a
    partial application), and accesses overlapping a place passed [mut]. *)
val check : Typed.Expr.t -> string list
