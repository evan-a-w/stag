open! Import

(** The bindings of one activation: a closure's captures and arguments, and the
    locals bound while evaluating its body (or the toplevels). Idents are
    unique, so a binding is never shadowed or removed. Lookups fall back to the
    env [t] [extend]s, then to [fallback] (the toplevels). *)

type 'value t

module Slot : sig
  (** [Null] until set. Shared by the envs of the closures capturing it. *)
  type 'value t = { mutable value : 'value or_null }
end

(** Of the binders of [scope]. *)
val create : scope:Scope.t -> _ t

(** What is known of the binders [t] binds: inherited by the envs made from [t]. *)
val scope : _ t -> Scope.t

(** An env whose own bindings are seen only by it, falling back to [t]'s. [t]
    gets no new bindings afterwards, as they would be seen through the new env
    (its slots may still be set): [declare] or [set] binding in it raise. *)
val extend : 'value t -> 'value t

(** An env extending [onto], an ancestor of [t], with the bindings of [t] and
    its ancestors below [onto]: the same slots, without the chain. *)
val flatten : 'value t -> onto:'value t -> 'value t

val mem : _ t -> Typed.Ident.t -> bool

(** Mark every binding currently in [t] (and its parent chain) as needing
    instantiation when looked up, for a generalized closure whose [type_subst]
    was just updated. Does not mutate [t]. *)
val mark_captures_for_instantiation : 'value t -> 'value t

(** True iff [ident] was marked by [mark_captures_for_instantiation]. *)
val needs_instantiation : _ t -> Typed.Ident.t -> bool

(** The slot of [ident], empty until [set]. *)
val find_slot
  :  'value t
  -> fallback:'value t
  -> Typed.Ident.t
  -> 'value Slot.t or_null
[@@zero_alloc]

(** Errors if [ident] is unbound, or declared but not yet [set]. *)
val lookup
  :  ?fallback:'value t
  -> 'value t
  -> ident:Typed.Ident.t
  -> 'value Or_error.t

(** Binds [ident] to an empty slot, to be [set] later, eg. for each member of a
    recursive binding before evaluating their bodies. *)
val declare : _ t -> ident:Typed.Ident.t -> unit

(** Binds [ident] to [slot], shared with whoever else holds it. *)
val bind : 'value t -> ident:Typed.Ident.t -> 'value Slot.t -> unit

(** Fills the slot of [ident], binding it first if needed. *)
val set : 'value t -> ident:Typed.Ident.t -> value:'value -> unit

(** A new env sharing the slots of [captures] with [t], so slots filled later
    are seen by both. *)
val of_captures
  :  'value t
  -> fallback:'value t
  -> captures:Typed.Ident.Hash_set.t
  -> 'value t Or_error.t

val iter : 'value t -> f:(ident:Typed.Ident.t -> value:'value -> unit) -> unit
