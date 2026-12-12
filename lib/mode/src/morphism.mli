open! Import

(** A monotone map [right] from the points of [src] to those of [dst], with a
    left adjoint [left]: [left p <= q] iff [p <= right q]. An edge [lo <= m(hi)]
    relates [lo] on [dst] to [hi] on [src]. Printed by name when it maps as a
    named morphism does. *)
type t [@@deriving compare, equal, sexp_of]

val identity : Axis.Any.t -> t

(** [x |-> f x] from stage to provenance, with [f const = static] and [external]
    otherwise: [provenance <= f stage] says [const] implies [static]. *)
val const_is_static : t

(** [x |-> f x] from provenance to stage, with [f static = const] and
    [nonportable] otherwise: [stage <= f provenance] says that what isn't
    [const] is at least [gc], as what is allocated at run time is. *)
val runtime_is_gc : t

(** On stage, the right adjoint of [x |-> meet x portable]: a value of a type
    crossing [portable] used at [nonportable]. *)
val cross_portable : t

(** On locality, the right adjoint of [x |-> meet x regional]: a value seen from
    a region nested in its own. *)
val borrow : t

(** On locality, the right adjoint of [regional |-> local]: a value of a region
    seen from the enclosing one. *)
val release : t

(** On locality, [x |-> join regional x]: [curry <= join_regional(res)] iff
    [curry <= join regional res], so [curry] is [local] only when [res] is. *)
val join_regional : t

(** On [axis], the right adjoint of [x |-> meet x point]: [x <= right y] iff
    [meet x point <= y]. *)
val meet_with : Axis.Any.t -> int -> t

val src : t -> Axis.Any.t
val dst : t -> Axis.Any.t
val is_identity : t -> bool

(** Whether [x <= right x] for every [x], so that [x <= m(x)] always holds. Only
    for morphisms from an axis to itself. *)
val is_inflationary : t -> bool

(** [le a b]: [x <= a(y)] implies [x <= b(y)]. *)
val le : t -> t -> bool

val right : t -> int -> int
val left : t -> int -> int

(** [compose m1 m2] is [m1 . m2]: [x <= m1(y)] and [y <= m2(z)] give
    [x <= (compose m1 m2)(z)]. *)
val compose : t -> t -> t

(** Identifies the morphism: equal codes, equal morphisms. *)
val code : t -> int
