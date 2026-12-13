open! Import

(** Shared type-expansion, parameter-substitution, layout lookup, and synthetic
    type-id helpers used across [Lower], [Value], [Syntax_decode], and
    [Syntax_lift]. *)

(** Thread-safe negative synthetic type-id generator. *)
val fresh_id : unit -> int

val addr_to_nativeint : Memory.Addr.t -> Nativeint.t
val addr_of_nativeint : Nativeint.t -> Memory.Addr.t

(** The member [name] of the module declaring [type_name]. *)
val qualify_member : type_name:Canonical_name.t -> string -> Canonical_name.t

val expand_ty : Runtime_types.t -> Type.ty -> Type.ty

(** Substitutes [decl.params] with [args]. Raises if [decl.params] and [args]
    have different lengths. *)
val subst_decl_params
  :  Signature.Type_decl.t
  -> Type.arg list
  -> Type.ty
  -> Type.ty

val extract_single_ty_arg : Type.arg list -> Type.ty option
val is_unit_ty : Runtime_types.t -> Type.ty -> bool

val error_of_runtime_type_error
  :  where:string
  -> ty:Type.ty
  -> Runtime_types.Error.t
  -> Error.t

val layout_of_ty : Runtime_types.t -> Type.ty -> Layout.t Or_error.t
val layout_of_ty_exn : Runtime_types.t -> Type.ty -> Layout.t

(** Single-source-of-truth fixed-prefix shape and layout of a first-class module
    package block from its flattened [Type.Package_slot.t] list. Callable at
    unpack sites even when [Unsized_val] / [Unsized_mut] slots hold abstract
    types. *)
val package_fixed_shape
  :  Runtime_types.t
  -> Type.Package_slot.t list
  -> Shape.t Or_error.t

val package_fixed_layout
  :  Runtime_types.t
  -> Type.Package_slot.t list
  -> Layout.t Or_error.t

(** Single-block concrete layout of a packed first-class module: a [repr C]
    outer struct with [fixed_shape] at [Field 0] (byte offset 0, matching
    [package_fixed_layout] verbatim) followed by [trailing_shapes] at
    [Field (1 + j)] for inline unsized payloads. *)
val package_concrete_layout
  :  fixed_shape:Shape.t
  -> trailing_shapes:Shape.t list
  -> Layout.t Or_error.t

(** Registers concrete [PType] declarations of a [package_sig] (recursing into
    nested [PModule]s) into [Runtime_types.t] so self-referential slot types in
    a [TPackage] can be laid out without unpacking. *)
val register_package_sig_types : Runtime_types.t -> Type.package_sig -> unit
