open! Import
include Lift_intf.Lift

(** The prelude's [Stag] constructors whose one argument is a [ptr], with how
    many components (of a tuple) it points to. *)
val indirect_constructors : (Canonical_name.t * int) list

val indirect_arity : Canonical_name.t -> int option
