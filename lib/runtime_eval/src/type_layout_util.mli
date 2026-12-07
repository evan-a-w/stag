open! Import

(** Shared type-expansion, parameter-substitution, layout lookup, and synthetic
    type-id helpers used across [Lower], [Value], [Syntax_decode], and
    [Syntax_lift]. *)

(** Thread-safe negative synthetic type-id generator. *)
val fresh_id : unit -> int

val stag_type_name : string
val cons_canonical_name : string
val ref_type_names : String.Set.t
val addr_to_nativeint : Memory.Addr.t -> Nativeint.t
val addr_of_nativeint : Nativeint.t -> Memory.Addr.t
val qualify_member : type_name:string -> string -> string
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
