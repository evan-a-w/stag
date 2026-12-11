(** Resolving the entries of the context of spliced code where it is spliced:
    which binders capture them, and which pass through to the enclosing quote. *)

open! Import

(** The entry a toplevel's use sees from [scope], through [seals]. *)
type seen_toplevel_entry :=
  Fresh.t
  -> Scope.t
  -> Toplevel_binding.t
  -> seals:Module_scope.Seal.t list
  -> loc:Loc.t
  -> (Env.Entry.t, Typecheck_error.t) Result.t

(** Resolves the entries of the context of code spliced outside quotes, which
    runs now, so must be known: the rest of it is empty. *)
val substitute_outside_quotes
  :  seen_toplevel_entry:seen_toplevel_entry
  -> Fresh.t
  -> Scope.t
  -> at:Mode_rules.Expected.t
  -> context:Type.row
  -> loc:Loc.t
  -> providers:Source.Expr.Subs.Provider.t String.Map.t option
  -> ((string * Provided.t) list, Typecheck_error.t) Result.t

(** Resolves the code's entries known here, giving the binder each that may be
    captured is captured by and, if the rest of its context isn't known, what
    settles it once the definition the splice is in is inferred. [providers]:
    the static resolutions recorded when the code was first checked, of code
    checked again: they resolve its entries here, as they do when it runs. *)
val substitute_in_quote
  :  seen_toplevel_entry:seen_toplevel_entry
  -> Fresh.t
  -> Scope.t
  -> Scope.quote
  -> at:Mode_rules.Expected.t
  -> context:Type.row
  -> loc:Loc.t
  -> providers:Source.Expr.Subs.Provider.t String.Map.t option
  -> ( (string * Provided.t) list
       * (unit -> ((string * Provided.t) list, Error_sink.Reported.t) Result.t)
           option
       , Typecheck_error.t )
       Result.t

(** Constrains an assigned entry provided by a binder [held] in [scope]. *)
val constrain_assigned
  :  Fresh.t
  -> Scope.t
  -> held:Binding.t
  -> crossed:Env.Lock.t list
  -> ty:Type.ty
  -> name:string
  -> assigned:Type.presence
  -> loc:Loc.t
  -> Mode.Var.t
  -> unit

(** Whether a seal [scope] sees the toplevel [path] names through declares it
    [val], not [val mut], or hides it. *)
val sealed_immutable : path:Syntax.Decl_path.t -> Scope.t -> loc:Loc.t -> bool

(** The assignedness of an entry provided by [binder]: code may assign it only
    if it is mutable. *)
val may_be_assigned
  :  views:Syntax.Decl_name.View.t list
  -> Fresh.t
  -> Scope.t
  -> Typed.Binder.t
  -> Type.presence
