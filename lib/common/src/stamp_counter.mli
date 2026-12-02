open! Import

(** Hands out stamps for [Typed.Ident]s, unique among the stamps of one counter. *)
type t

(** The first stamp is [first] (default 0). *)
val create : ?first:int -> unit -> t

val next : t -> int

(** The next [next] gives, without taking it. *)
val peek : t -> int
