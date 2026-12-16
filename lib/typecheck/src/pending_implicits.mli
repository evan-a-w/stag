open! Import

(** A scope's deferred implicit obligations, settled once its definition is
    inferred ([Scope.settle_pending]). *)

module Item : sig
  type t =
    { min_unbound_rank : unit -> Type.Rank.t option
    ; targets : unit -> Type.ty list
    ; settle : escaping_ids:Int.Hash_set.t option -> unit
    }
end

type t

val create : unit -> t

(** Adds [item] to [t], or, once [t] is [forward]ed, to where it forwards. *)
val add : t -> Item.t -> unit

val dequeue : t -> Item.t option

(** Those added to [t] from now on are [outer]'s. A [let] settled within its
    enclosing definition bubbles its obligations out to the enclosing one's;
    settling those can still add to the [let]'s (a specialisation the [let]'s
    code is the caller of), and these belong where it bubbled to. *)
val forward : t -> outer:t -> unit
