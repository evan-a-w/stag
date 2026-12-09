open! Import

(** Structural, cycle-safe keys for types, rows, arguments, and unification
    errors, with encounter-order variable numbering so alpha-equivalent
    snapshotted errors share a key without printing or sexp serialization. *)

module Presence : sig
  type t =
    | Present
    | Absent
    | Var of int
  [@@deriving compare, equal, hash, sexp_of]
end

module Mode_arg_key : sig
  type t =
    | Fixed of
        { stage : int
        ; provenance : int
        }
    | Var of int
  [@@deriving compare, equal, hash, sexp_of]
end

type t =
  | Con of Canonical_name.t * arg list
  | Abbrev of Canonical_name.t * arg list
  | Arrow of t * t
  | Tuple of t list
  | Code of t * row
  | Record of row
  | Variant of row
  | Var of int
  | Cycle of int
  | Struct_cycle of int

and row =
  { entries : (string * Presence.t * Presence.t * t) list
  ; tail : row_tail
  }

and row_tail =
  | Empty
  | Var of int
  | Cycle of int

and arg =
  | Ty of t
  | Row of row
  | Mode of Mode_arg_key.t
[@@deriving compare, equal, hash, sexp_of]

val of_ty : Type.ty -> t

module Unification_error_key : sig
  module Type_mismatch_reason : sig
    type t =
      | Base_types_not_equal of Canonical_name.t * Canonical_name.t
      | Args_length_mismatch of int * int
      | Mismatch_arg_kind of arg * arg
      | Structural_mismatch
      | Modes of Mode.Error.t
      | Unknown_variances of Canonical_name.t * Mode.Error.t
    [@@deriving compare, equal, hash, sexp_of]
  end

  module Row_mismatch_reason : sig
    type t =
      | Missing_label of string
      | Presence_mismatch of string
      | Assigned of string
      | Modes of string * Mode.Error.t
      | Cyclic_row
    [@@deriving compare, equal, hash, sexp_of]
  end

  type nonrec t =
    | Type_mismatch of t * t * Type_mismatch_reason.t
    | Row_mismatch of row * row * Row_mismatch_reason.t
    | Occurs_check_failed of arg
    | Assigned_in_record of string * row
    | Bound_var of Mode.Error.t
  [@@deriving compare, equal, hash, sexp_of]

  val of_error : Unification_error.t -> t
end

(** A key that also distinguishes modes (of arrows, code types and context
    entries), whether each type, row and presence variable is generic, and a
    generic variable's constraints: its bounds (as [Type.same_bound] and
    unification compare them: row, shadowed labels, locks and viewpoint, not
    the location they were reported at), the bounds it keeps, and whether it is
    a record's. Records and variants are keyed by their structure, as
    unification compares them: their ids only identify the cycles through them.
    Equal closed keys mean the types are equal up to renaming of their
    variables. *)
module Moded : sig
  type t [@@deriving compare, equal, sexp_of]

  include Comparator.S with type t := t

  (** Of the type with each mode variable [fix] gives a point fixed to it, as
      [Type.fix_modes] fixes it. *)
  val of_ty : ?fix:(Mode.Var.t -> Mode.Const.t option) -> Type.ty -> t

  (** Whether the type has no mode variables (also in its variables'
      constraints, which [fix] does not fix, as [Type.fix_modes] doesn't) and no
      non-generic variables (also those constraints relate it to), so that equal
      keys mean interchangeable types. *)
  val is_closed : t -> bool
end
