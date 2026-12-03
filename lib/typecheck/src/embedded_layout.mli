open! Import

(** Whether a value of [ty], made at compile time with its unknown type
    variables taken as [unit], may have another representation at the types they
    get later: whether one of them is under an arrow, or an abstract type other
    than [box] (eg. [ptr], [offset]), there or through the declarations of the
    records and variants it is in. Only data (tuples, records, variants, [box])
    is re-encoded at other types. *)
val unknown : Type_env.t -> Type.ty -> bool
