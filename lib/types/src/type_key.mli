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

module Member_modality_key : sig
  type t =
    | Id
    | Meet of
        { stage : int
        ; provenance : int
        ; locality : int
        ; access : int
        }
    | Param of int
  [@@deriving compare, equal, hash, sexp_of]
end

type t =
  | Con of Canonical_name.t * arg list
  | Abbrev of Canonical_name.t * arg list
  | Arrow of t * t
  | Tuple of t list
  | Code of t * row
  | Coroutine of
      { arg : t
      ; yield : t
      ; ret : t
      ; frame : t
      }
  | Frame of Frame_id.t * t list
  | Record of row
  | Variant of row
  | Package of package_sig
  | Implicit of
      { sig_name : Canonical_name.t option
      ; named_sigs : Canonical_name.t list
      ; with_types : (string list * string * arg list * t) list
      ; sig_types : (string * t option) list
      ; inline_sig : package_sig option
      ; body : t
      }
  | Var of int
  | Cycle of int
  | Struct_cycle of int

and package_sig =
  { self : Module_path.t
  ; items : package_item list
  }

and package_item =
  | PType of
      { name : string
      ; params : arg list
      ; kind : package_type_kind
      }
  | PVal of
      { name : string
      ; mut_ : bool
      ; unsized : bool
      ; ty : t
      ; stage : int
      ; provenance : int
      ; access : int
      }
  | PException of
      { name : string
      ; args : t list
      ; modalities : Member_modality_key.t list
      }
  | PModule of
      { name : string
      ; sig_ : package_sig
      }
  | PModule_alias of
      { name : string
      ; target : Module_path.t
      }
  | PModule_type of
      { name : string
      ; sig_ : package_sig
      }

and package_type_kind =
  | PAbstract
  | PAlias of t
  | PVariant of (string * t list * Member_modality_key.t list) list
  | PRecord of (string * t * Member_modality_key.t) list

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
val of_row : Type.row -> row

module Unification_error_key : sig
  module Type_mismatch_reason : sig
    type t =
      | Base_types_not_equal of Canonical_name.t * Canonical_name.t
      | Args_length_mismatch of int * int
      | Mismatch_arg_kind of arg * arg
      | Structural_mismatch
      | Modes of Mode.Error.t
      | Unknown_variances of Canonical_name.t * Mode.Error.t
      | Distinct_coroutine_frames of Frame_id.t * Frame_id.t
    [@@deriving compare, equal, hash, sexp_of]
  end

  module Row_mismatch_reason : sig
    type t =
      | Missing_label of string
      | Presence_mismatch of string
      | Assigned of string
      | Modes of string * Mode.Error.t
      | Cyclic_row
      | Structural_mismatch
    [@@deriving compare, equal, hash, sexp_of]
  end

  type nonrec t =
    | Type_mismatch of t * t * Type_mismatch_reason.t
    | Row_mismatch of row * row * Row_mismatch_reason.t
    | Occurs_check_failed of arg
    | Assigned_in_record of string * row
    | Bound_var of Mode.Error.t
    | Abstract_type_escapes of Module_path.t
    | Unsized_type of t
  [@@deriving compare, equal, hash, sexp_of]

  val of_error : Unification_error.t -> t
end

(** A key that also distinguishes modes (of arrows, code types and context
    entries), whether each type, row and presence variable is generic, and a
    generic variable's constraints: its bounds (as [Type.same_bound] and
    unification compare them: row, shadowed labels, locks and viewpoint, not the
    location they were reported at), the bounds it keeps, and whether it is a
    record's. Records and variants are keyed by their structure, as unification
    compares them, not by node: their ids only number the cycles through them.
    Equal closed keys mean the types are equal up to renaming of their variables
    and up to which of their equal records and variants are the same node. Type
    checking sees nodes through [Type.same_ty], which compares records and
    variants by node: unification ([Unify]) and [Entry_types] use it to drop an
    [If_present (ty1, ty2)] bound (or kept bound) at once when [ty1] and [ty2]
    are the same. With equal entries, as under equal keys, the bound would
    equate them anyway once its presence is known, so node identity changes when
    such a bound is discharged (and whether a type prints it), never what a
    check finds. *)
module Moded : sig
  type t [@@deriving compare, equal, sexp_of]

  include Comparator.S with type t := t

  (** Of the type with each mode variable [fix] gives a point fixed to it, as
      [Type.fix_modes] fixes it. *)
  val of_ty
    :  ?expand_abbreviations:bool
    -> ?fix:(Mode.Var.t -> Mode.Const.t option)
    -> Type.ty
    -> t

  (** Whether the type has no mode variables (also in its variables'
      constraints, which [fix] does not fix, as [Type.fix_modes] doesn't), no
      non-generic variables (also those constraints relate it to), and no
      generic variable in the bounds of a variable outside the type (in its
      [in_bounds_of]: a constraint on it the key can't have), so that equal keys
      mean interchangeable types. *)
  val is_closed : t -> bool

  (** The structural key of a closed scheme, including the constraints copied
      when instantiating its quantified modes. Follows expanded abbreviations. *)
  val closed_scheme : Type.ty -> (t * Mode.Var.Scheme_key.t) option
end
