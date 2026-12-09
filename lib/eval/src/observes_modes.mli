open! Import

(** Which definitions observe the modes of their instances on other axes than
    locality: those that build code or run it, themselves or through the
    definitions they refer to, transitively. Nothing else of an instance reads
    those modes (its layout reads only locality), so the engines fix and key
    them only in the instances of these. *)

type t

val create : unit -> t

(** Whether the definition [ident], of [body], observes modes, as memoised in
    [memo ident] for each definition [ident] (by its binder). The definitions it
    refers to are searched in turn, as [toplevel] and [local] find them: a
    toplevel's body, else a polymorphic local's (a generalized [let] in scope,
    or one captured into code), in the [context] it is reached in. *)
val observes
  :  memo:(Typed.Ident.t -> t)
  -> Typed.Ident.t
  -> body:Typed.Expr.t
  -> context:'context
  -> toplevel:(Typed.Toplevel_ident.t -> Typed.Expr.t option)
  -> local:(Typed.Ident.t -> 'context -> (Typed.Expr.t * 'context) option)
  -> bool

(** Drops what is memoised of the definition [ident]: once it is gone. *)
val forget : t -> Typed.Ident.t -> unit

val length : t -> int
