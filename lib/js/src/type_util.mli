open! Import

(** Head-expands type aliases using [Stag_eval.Alias_expansion.expand_once]
    until the head is no longer a transparent alias (or fuel runs out). *)
val expand_head : Runtime_types.t -> Type.ty -> Type.ty

(** Substitutes [decl.params] with [args] across [ty] (covering all type, row,
    and mode parameters via [Stag_eval.Alias_expansion]). *)
val instantiate_decl_ty
  :  decl:Signature.Type_decl.t
  -> args:Type.arg list
  -> Type.ty
  -> Type.ty

(** Looks up a label in a structural record/variant row. *)
val find_row_field : Type.row -> string -> Type.ty option

(** Computes [Layout.bytes] for the target type of a [Stag.Type.t['a]] value, if
    concrete. *)
val layout_bytes_of_type_arg : Runtime_types.t -> Type.ty -> int64 option

(** Computes [Layout.bytes] directly from a resolved [Syntax.Type_expr.t] (as
    carried by [Treewalk.Value.Type]), if concrete. *)
val layout_bytes_of_type_expr
  :  Runtime_types.t
  -> Syntax.Type_expr.t
  -> int64 option
