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

module Binders : sig
  (** What becomes of a run copy's binders once [with_run_copy]'s [f] returns:
      kept while something may still refer to them (the copy runs later, or code
      built while it runs instantiates them), else removed. *)
  type t =
    | Keep
    | Remove

  (** Of a copy that has run, as [checked]: kept if it builds code, whose quotes
      instantiate its binders. *)
  val after_run : Typed.Expr.t -> t
end

(** [f] of a copy of [code], built at [level] at [viewpoint], as [Stag.Code.run]
    checks and runs it: with fresh binders, one level below [level], and at
    compile time below level 0, which is [f]'s [run_level]. The copy's binders
    are removed with [remove_ident_info] after [f] unless it says to keep them,
    or raises or fails. *)
val with_run_copy
  :  Ctx.t
  -> Typed.Expr.t
  -> viewpoint:Module_path.t
  -> level:int
  -> compile_time:bool
  -> remove_ident_info:(Typed.Ident.t -> unit)
  -> f:(Typed.Expr.t -> run_level:int -> ('a * Binders.t) Or_error.t)
  -> 'a Or_error.t
