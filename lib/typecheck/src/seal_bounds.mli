open! Import

(** Whether a signature's [val] type, with its [where] bounds, promises no more
    than its implementation's type gives: see docs/modes.md, "Sealing bounds". *)
type t

(** The variables of the signature's types [tys], of rank at least [rank], with
    those their bounds reach, and their written bounds: taken before [tys] are
    unified with the implementation's. *)
val take : Fresh.t -> rank:Type.Rank.t -> Type.ty list -> t

(** After unifying [tys] with [implementation], an instance of the
    implementation's types: whether the signature's variables are still distinct
    variables of its rank, none of the rest of the program constrains them, and
    their written bounds entail the bounds they got from the implementation, for
    some choice of the variables only the implementation's bounds have. Mode
    variables this equates are left to the mode generality check. *)
val implied : t -> implementation:Type.ty list -> bool
