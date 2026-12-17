open! Import

(** The JS signature of an [external ... [@@js]]: how its stag type maps to JS
    calling conventions. Unlike [C_signature], any stag type is accepted,
    including 0-arg values. *)

type t =
  { arity : int (** 0 for non-function values, >= 1 for curried functions. *)
  ; unit_arg : bool (** true iff [arity = 1] and the sole arg is [unit]. *)
  }
[@@deriving sexp_of, equal, compare, hash]

val of_type : Type.ty -> t
