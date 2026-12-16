open! Import

module Type_mismatch_reason : sig
  type t = Type.type_mismatch_reason =
    | Base_types_not_equal of Canonical_name.t * Canonical_name.t
    | Args_length_mismatch of int * int
    | Mismatch_arg_kind of Type.arg * Type.arg
    | Structural_mismatch
    | Modes of Mode.Error.t
    | Unknown_variances of Canonical_name.t * Mode.Error.t
    (** The arguments of a type whose definition is not known yet, so are
        equated, have different modes. *)
    | Distinct_coroutine_frames of Frame_id.t * Frame_id.t
    (** The frames of two different coroutine literals. *)
  [@@deriving sexp_of]
end

module Row_mismatch_reason : sig
  type t = Type.row_mismatch_reason =
    | Missing_label of string
    | Presence_mismatch of string
    (** Both rows have the name, but one has it [Absent]. *)
    | Assigned of string
    (** One code context assigns the name, which the other has as not assigned. *)
    | Modes of string * Mode.Error.t
    | Cyclic_row
    | Structural_mismatch
  [@@deriving sexp_of]
end

type t = Type.unification_error =
  | Type_mismatch of Type.ty * Type.ty * Type_mismatch_reason.t
  | Row_mismatch of Type.row * Type.row * Row_mismatch_reason.t
  | Occurs_check_failed of Type.arg
  (** The variable that would occur in the type it is bound to. *)
  | Assigned_in_record of string * Type.row
  (** The row has the name [assigned], but is also a record's or variant's,
      whose entries can't be. *)
  | Bound_var of Mode.Error.t
  (** What a mode constraint needs once a type variable is bound
      ([Watcher.bind]). *)
  | Abstract_type_escapes of Module_path.t
  (** A local module's abstract type or module path (or a package's [#self])
      would escape its scope. *)
  | Unsized_type of Type.ty
  (** An unsized abstract type from an unpacked first-class module appeared
      where a sized value type is required. *)
[@@deriving sexp_of]

(** With its types as they are now ([Type.Snapshot]). *)
val snapshot : t -> t
