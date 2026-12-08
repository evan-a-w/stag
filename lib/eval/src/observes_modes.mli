open! Import

(** Which definitions observe the modes of their instances on other axes than
    locality: those that build code or run it, themselves or through the
    definitions they refer to, transitively. Nothing else of an instance reads
    those modes (its layout reads only locality), so the engines fix and key
    them only in the instances of these. *)

type t

val create : unit -> t

(** Whether the definition [ident], of [body], observes modes, as memoised in
    [memo ident] for each definition [ident] (by its binder). [definition] finds
    the body of a definition it refers to, in the [context] it is reached in
    (where engine-specific definitions are found), if there is one to search: a
    toplevel's, or a polymorphic local's not within [body]. *)
val observes
  :  memo:(Typed.Ident.t -> t)
  -> Typed.Ident.t
  -> body:Typed.Expr.t
  -> context:'context
  -> definition:(Typed.Ident.t -> 'context -> (Typed.Expr.t * 'context) option)
  -> bool

val length : t -> int
