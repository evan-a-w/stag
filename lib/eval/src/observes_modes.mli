open! Import

(** Which definitions observe the modes of their instances on other axes than
    locality: those that build code or run it, themselves or through the
    definitions they refer to, transitively. Nothing else of an instance reads
    those modes (its layout reads only locality), so the engines fix and key
    them only in the instances of these. *)

(** Whether the definition [ident], of [body], observes modes, as memoised in
    each definition's binder for [engine], which alone looks definitions up with
    [toplevel] and [local]. The definitions it refers to are searched in turn,
    as [toplevel] and [local] find them: a toplevel's body, else a polymorphic
    local's (a generalized [let] in scope, or one captured into code), in the
    [context] it is reached in. *)
val observes
  :  Typed.Ident.t
  -> engine:Typed.Ident.Engine.t
  -> body:Typed.Expr.t
  -> context:'context
  -> toplevel:(Typed.Toplevel_ident.t -> Typed.Expr.t option)
  -> local:(Typed.Ident.t -> 'context -> (Typed.Expr.t * 'context) option)
  -> bool
