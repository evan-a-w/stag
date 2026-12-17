open! Import

(** The JS signature of an [external ... [@@js]]: how its stag type maps to JS
    calling conventions. Unlike [C_signature], any stag type is accepted,
    including 0-arg values. *)

module Shape : sig
  type t =
    | Value
    | Fn of
        { args : t list
        ; unit_arg : bool
        ; ret : t
        }
  [@@deriving sexp_of, equal, compare, hash]
end

type t =
  { arity : int (** 0 for non-function values, >= 1 for curried functions. *)
  ; unit_arg : bool (** true iff [arity = 1] and the sole arg is [unit]. *)
  ; arg_shapes : Shape.t list (** Parameter shapes, length equals [arity]. *)
  }
[@@deriving sexp_of, equal, compare, hash]

val of_type : Type.ty -> t
