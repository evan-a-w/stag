open! Import

(** The implicit splices of a definition's code (a [let]'s definition, a
    toplevel's, other code checked on its own) whose code's context wasn't all
    known at the splice. Each is settled once the definition is inferred, before
    it is generalized, from what is known of the context then: so what a splice
    resolves doesn't depend on the order the definition is inferred in, nor on
    anything outside it (see [Typecheck.pending_splice]). *)
type t

val create : unit -> t

(** [settle] settles the splice, writing its [Settled_splice] node. *)
val add : t -> settle:(unit -> unit) -> unit

(** Settles its splices, in the order they were added, emptying [t]. *)
val settle : t -> unit
