open! Import

(** Which of the members of the implicit parameters around a coroutine literal
    its frame holds ([Held_members]): written once, by the check that decides
    it. A generic check decides only once the literals nested in it have,
    after its tree is made; every other check knows it from the start. *)
type t [@@deriving sexp_of]

val undecided : unit -> t
val decided : Held_members.t -> t

(** Raises if [t] is decided already. *)
val decide : t -> Held_members.t -> unit

(** Raises if [t] is not decided: after checking, every literal's is. *)
val decided_exn : t -> Held_members.t

(** Whether the frame may hold [member]: every candidate until [t] is decided,
    so that what the literal refers to is over-approximated until then. *)
val may_hold : t -> Held_members.Member.t -> bool

(** Raises if [t] is not decided. *)
val holds_exn : t -> Held_members.Member.t -> bool
