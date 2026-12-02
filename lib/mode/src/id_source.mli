open! Import

(** Ids of mode variables. Ids appear in sexps, so depend only on what was done
    with the [t]. *)
type t

(** The first id is [first] (default 0). *)
val create : ?first:int -> unit -> t

val next : t -> int

(** The next [next] gives, without taking it. *)
val peek : t -> int
