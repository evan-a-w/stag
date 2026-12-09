open! Import

(** The implicit splices of a binding group's code (a [let]'s definition, a
    component of toplevels, other code checked on its own) whose code's context
    wasn't all known at the splice. Each is settled once the group owning the
    rest of its context, the variable it ends in, is inferred, before it is
    generalized: it resolves the entries known then as names written at the
    splice, and gives the rest of its context the type of what may reach it, as
    for code of an unknown context: entries the quote's locals there may
    capture, and others passing through to the quote's context. So what a splice
    resolves doesn't depend on the order its context is inferred in. *)
type t

module Pending : sig
  type t =
    { resolve_known : unit -> unit
    (** Resolves the entries of the code's context known now, not yet
        resolved. *)
    ; generalized_above : Type.Rank.t -> bool
    (** Once its known entries are resolved: whether the rest of the context is
        of a rank above the one given, or there is no rest. *)
    ; settle : unit -> unit
    (** Once the group owning the rest of the context is inferred: settles
        it. *)
    ; rewrite : Typed.Expr.t -> Typed.Expr.t
    (** The splice node, once settled. *)
    }
end

val create : unit -> t

(** [splice] is a [Splice] node of the group's code. *)
val add : t -> splice:Typed.Expr.t -> Pending.t -> unit

(** Moves [t]'s splices to [into], as when its group joins [into]'s. *)
val transfer : t -> into:t -> unit

(** Drops its splices, as when its group is abandoned. *)
val clear : t -> unit

val is_empty : t -> bool
val length : t -> int

(** Resolves the entries known now of each splice. *)
val resolve_known : t -> unit

(** Settles the splices of the group of [bodies], the whole of the code they are
    part of, which it empties, and gives the bodies with all the splices settled
    for it rewritten, in one pass: so each splice node is the one made at the
    splice. *)
val settle : t -> Typed.Expr.t list -> Typed.Expr.t list

(** [settle] of the one [body]. *)
val settle_one : t -> Typed.Expr.t -> Typed.Expr.t

(** Settles the splices of [t], of a [let]'s definition, whose context's rest
    the [let] generalizes, if it does ([generalized_above] the rank of
    [enclosing]'s group), and hands them to [enclosing], whose code they are
    part of, to rewrite; the others are left to [enclosing]'s group. *)
val finish
  :  t
  -> enclosing:t
  -> generalized_above:Type.Rank.t option
  -> unit
