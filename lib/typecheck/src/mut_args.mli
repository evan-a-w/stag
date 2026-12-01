(** The rules for an application with [mut] arguments, checked at the outermost
    application of its spine. *)

open! Import

(** Whether the spine of [f x] has a [mut] argument. *)
val in_spine : Source.Expr.t -> Source.Expr.t -> bool

(** The errors of the typed spine [app]: accesses overlapping a place passed
    [mut]. *)
val check : Typed.Expr.t -> string list

(** Whether the result of the typed spine [app] is known not to be a function
    (not a partial application), or the error if it is one. A result of a type
    variable is not known until [final], then an error. *)
val complete : Typed.Expr.t -> final:bool -> (bool, string) Result.t
