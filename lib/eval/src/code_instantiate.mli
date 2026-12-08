open! Import

(** Copying a code value's tree where it is spliced or run, shared by the
    interpreters. *)

module Ctx : sig
  type t =
    { stamps : Stamp_counter.t
    ; budget : Budget.t (** Charged a step per node copied. *)
    ; find_ident_info : Typed.Ident.t -> Typed.Ident_info.t
    ; add_ident_info : ident:Typed.Ident.t -> info:Typed.Ident_info.t -> unit
    (** Registers each fresh binder. *)
    }
end

(** A copy of [code] with fresh binders, so copies spliced into one program are
    distinct, and the entries of its context resolved by [entry]. A persistent
    local the code does not bind is one it embeds, and is kept. *)
val instantiate
  :  Ctx.t
  -> Typed.Expr.t
  -> code_viewpoint:Module_path.t
  -> splice_viewpoint:Module_path.t
  -> entry:(string -> (Typed.Var_ref.t * Syntax.Decl_name.View.t list) option)
  -> Typed.Expr.t Or_error.t

(** [code], built at [code_viewpoint], spliced into a quote at
    [splice_viewpoint] at [level] with [subs], seen through [sealed_ty] if the
    viewpoints differ. *)
val splice_code
  :  Ctx.t
  -> Typed.Expr.t
  -> code_viewpoint:Module_path.t
  -> splice_viewpoint:Module_path.t
  -> sealed_ty:Type.ty
  -> loc:Loc.t
  -> subs:Typed.Expr.t Typed.Expr.Subs.t
  -> level:int
  -> Typed.Expr.t Or_error.t

(** [code] as a toplevel splice at [splice_viewpoint] uses it, to be checked
    there. *)
val toplevel_splice
  :  Ctx.t
  -> Typed.Expr.t
  -> code_viewpoint:Module_path.t
  -> splice_viewpoint:Module_path.t
  -> entry:(string -> (Typed.Var_ref.t * Syntax.Decl_name.View.t list) option)
  -> Typed.Expr.t Or_error.t

(** [code], built at [viewpoint], as [Stag.Code.run] checks it. *)
val for_run
  :  Ctx.t
  -> Typed.Expr.t
  -> viewpoint:Module_path.t
  -> Typed.Expr.t Or_error.t
