open! Import

(** Structural deduplication keys for reported typechecker errors and warnings,
    replacing sexp and printed-message deduplication. *)

module Error_key : sig
  module Kind : sig
    type t [@@deriving compare, equal, hash, sexp_of]

    val of_kind : Typecheck_error.Kind.t -> t
  end

  type t =
    { loc : Loc.t
    ; kind : Kind.t
    }
  [@@deriving compare, equal, hash, sexp_of]

  val of_error : Typecheck_error.t -> t

  include Hashable.S_plain with type t := t
end

type t =
  | Warning of Error_key.t
  | Mode_mismatch of Mode.Reason.t list
  | Mode_has_pointers of Mode.Reason.t
  | Mode_error of Mode.Error.t
  | Quoted_use of
      { loc : Loc.t
      ; error : Error_key.t
      }
  | Seal_item of
      { path : string list
      ; kind : Error_key.Kind.t
      }
  | Generated_declaration of
      { loc : Loc.t
      ; declaration : string
      }
[@@deriving compare, equal, hash, sexp_of]

include Hashable.S_plain with type t := t
