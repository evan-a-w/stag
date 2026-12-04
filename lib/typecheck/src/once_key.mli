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
      { path : Module_path.t
      ; kind : Error_key.Kind.t
      }
  | Generated_declaration of
      { loc : Loc.t
      ; declaration : string
      }
  | Initialization_cycle of Loc.t
  | Functor_cut of Loc.t
  (** A cut functor instance, reported once at its location even from instances,
      whose errors are muted. *)
[@@deriving compare, equal, hash, sexp_of]

include Hashable.S_plain with type t := t
