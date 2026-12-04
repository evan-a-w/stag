open! Import

(** The variables of a signature's type, with those its bounds reach, and their
    bounds, taken before the type is unified with the implementation's: those of
    the implementation's variables pass to the signature's they are unified
    with, so after unifying, a bound the signature does not write is one the
    implementation needs and the signature does not promise. *)
type t

(** Of the variables of [ty] of rank at least [rank]. *)
val take : Fresh.t -> rank:Type.Rank.t -> Type.ty -> t

(** After unifying: whether the variables are still distinct variables, and each
    of their bounds is one taken, of the same variable. A bound that is not is
    unified with one taken that it can be while keeping the variables distinct,
    as are the variables only the implementation's bounds reach with those only
    the signature's do. The mode variables this equates are left for the
    signature's mode generality to check. *)
val implied : t -> bool
