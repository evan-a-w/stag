open! Import

(** Copying a code value's tree where it is spliced or run, shared by the
    interpreters. *)

module Ctx : sig
  type t =
    { stamps : Stamp_counter.t
    ; budget : Budget.t (** Charged a step per node copied. *)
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

(** A copy of [expr] with fresh binders for those it binds, each with its
    original's info: the locals it does not bind are kept. Raises if a binder
    has no info. *)
val refresh : Stamp_counter.t -> Typed.Expr.t -> Typed.Expr.t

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
    there by the check [owner], which owns its binders and gives them their
    infos. *)
val toplevel_splice
  :  Ctx.t
  -> Typed.Expr.t
  -> owner:Typed.Ident.Owner.t
  -> code_viewpoint:Module_path.t
  -> splice_viewpoint:Module_path.t
  -> entry:(string -> (Typed.Var_ref.t * Syntax.Decl_name.View.t list) option)
  -> Typed.Expr.t Or_error.t

(** [f] of a copy of [code], built at [level] at [viewpoint], as [Stag.Code.run]
    checks and runs it, one level below [level], and at compile time below level
    0, which is [f]'s [run_level]. The copy owns every binder it hands the
    check: its own, made without infos for the check to give them, and a fresh
    one, with the original's info, for each of [captured] (the persistent locals
    the code embeds, which [f]'s [captured] maps to theirs). So the check, whose
    [owner] it is, changes nothing of the code it copies. *)
val with_run_copy
  :  Ctx.t
  -> Typed.Expr.t
  -> captured:Typed.Ident.t list
  -> viewpoint:Module_path.t
  -> level:int
  -> compile_time:bool
  -> f:
       (Typed.Expr.t
        -> run_level:int
        -> owner:Typed.Ident.Owner.t
        -> captured:Typed.Ident.t Typed.Ident.Map.t
        -> 'a Or_error.t)
  -> 'a Or_error.t
