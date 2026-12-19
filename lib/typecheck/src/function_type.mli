open! Import

module Param : sig
  type t =
    { ident : Typed.Ident.t
    ; ty : Type.ty
    ; binding_name : string option
    }
end

module Level : sig
  type t =
    { args : (Typed.Ident.t * Type.ty) list
    ; annots : (Typed.Ident.t * Syntax.Annot.t) list
    ; ty : Type.ty
    ; loc : Loc.t
    }
end

type t =
  { args : (Typed.Ident.t * Type.ty) list (** The outermost [fun]'s. *)
  ; annots : (Typed.Ident.t * Syntax.Annot.t) list
  ; inner : Level.t list
  (** The [fun]s directly nested in its body, outermost first: one function with
      theirs, as [fun a b -> e] is. *)
  ; params : Param.t list
  ; body : Source.Expr.t (** The innermost [fun]'s. *)
  ; result_annot : Syntax.Type_expr.t option
  ; res_ty : Type.ty
  ; ty : Type.ty
  ; arg_modes : Mode.Var.t list (** Of every level's arguments. *)
  ; res_mode : Mode.Var.t (** The mode of the body's value. *)
  ; partial_modes : Mode.Var.t list
  (** Those of the closures of partial applications, of all but the last
      argument. *)
  ; export_c_ints : (C_int.t option list * C_int.t option) option
  }

val params : t -> Param.t list
val prepend : Scope.t -> t -> (Typed.Ident.t * Type.ty * Mode.Var.t) list -> t

(** An annotation that fails to elaborate is reported, and ignored. Mode
    annotations on the arguments, and with [res_mode] on the result, bound their
    modes. Unless [merge] is false, [fun]s directly nested in an unannotated
    body are arguments of the same function. An unannotated result is the join
    of what is used at it with [~result:`Join] (a mutable value's). *)
val create
  :  ?merge:bool
  -> ?result:[ `Fresh | `Join ]
  -> ?c_export:bool
  -> Fresh.t
  -> Scope.t
  -> args:(Source.Binder.t * Syntax.Annot.t) list
  -> annot:Syntax.Type_expr.t option
  -> res_mode:Syntax.Mode_expr.t option
  -> body:Source.Expr.t
  -> loc:Loc.t
  -> t
