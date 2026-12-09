open! Import
open Lower_ctx

type t

val create : Prog_ctx.t -> t
val type_expr_layout : t -> Layout.t
val type_ref_path_layout : t -> Layout.t
val emit_decl_ref : t -> Decl_ref.t -> Static_id.t
val emit_sealed_expr : t -> Syntax.Sealed_expr.t -> Static_id.t
val emit_type_val : t -> Syntax.Type_expr.t -> Static_id.t
val emit_static_annot : t -> Syntax.Annot.t -> Static_id.t

(** A quote's template: its bytes, and the block of the statics it points at.

    Its binders are numbered from 1 in the order they appear ([stamps]), so
    equal code has one template whatever stamps its binders have. This is sound
    because a template's numbers never meet another's, or another code value
    built from the same template:
    - a template refers to what it does not bind by name (toplevels, entries),
      never by another quote's number;
    - building code from it renames the binders it captures, and every embedding
      of a code value in another (a splice, a run) renames its binders;
    - the runtime numbers the binders it makes from 2[{^40}], above any
      template's, and rejects a template binder numbered there. *)
module Template : sig
  type t =
    { bytes : Static_id.t
    ; length : int
    ; static_ptrs : Static_id.t option
    ; stamps : int Typed.Ident.Map.t
    }

  (** An error for an ident the template does not number. *)
  val stamp : t -> Typed.Ident.t -> int Or_error.t
end

val emit_quote_template
  :  t
  -> for_quote:bool
  -> ?viewpoint:Module_path.t
  -> ?splice_tys:Type.ty array
  -> types:Code_wire.Writer.Types.t
  -> ?captures:(Typed.Ident.t, Type.ty * Mode.Const.t Int.Map.t) Code_wire.Capture.t list
  -> Typed.Expr.t
  -> Template.t Or_error.t

val emit_erase_layout_desc : t -> (Static_id.t * int * Static_id.t) Or_error.t

(** Of [Stag.Expr.t]. *)
val expr_layout : t -> Layout.t

(** Each static block emitted for a ref. *)
val decl_refs : t -> (Static_id.t * Decl_ref.t) list

(** Each static block emitted for an annotation. *)
val annots : t -> (Static_id.t * Syntax.Annot.t) list

(** Each static block emitted for a [Stag.Type.t] value. *)
val type_vals : t -> (Static_id.t * Syntax.Type_expr.t) list
