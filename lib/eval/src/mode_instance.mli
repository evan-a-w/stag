open! Import

(** What an instance of a mode-polymorphic definition has fixed of its mode
    variables: a point, on each axis, of the generic variables of its scheme,
    read from the modes at the same positions of the type it is used at, and of
    the variables that type mentions, as the instance using it fixed them. Both
    engines key instances by it, and read the modes of the values code embeds
    through it, so that each embedded value is checked at the modes it has. *)

type t [@@deriving sexp_of]

(** Fixes nothing; variables the instances it makes read through it but leave
    open are at their upper bounds. *)
val empty : t

(** Like [empty], but at their lower bounds: at boundaries whose values escape
    to the heap. *)
val empty_global : t

(** [t], read at lower bounds, as [empty_global]. *)
val to_lower_unpinned : t -> t

(** [t], read by the instances it makes at upper bounds. *)
val clear_unpinned_to_lower : t -> t

val unpinned_to_lower : t -> bool

(** The bounds of [node], by index, once [t]'s points hold. *)
val bounds : t -> Mode.Var.Node.t -> int * int

(** [f bounds], with [bounds] as [bounds t], for many reads: [t]'s points are
    asserted once. [bounds] is only valid during [f]. *)
val reading : t -> f:((Mode.Var.Node.t -> int * int) -> 'a) -> 'a

(** [t] with every variable of [scheme] fixed to its lower bound on each axis,
    in turn: its least instance. *)
val least : observed:bool -> Type.ty -> t

(** [match_ ~expand ~parent ~caller ~nested ~observed ~scheme ~instance] fixes
    each generic mode variable of [scheme] to the mode at the same position of
    [instance], as [caller], where it is used, reads it: its point, or, where
    [caller] leaves a variable open, its least solution, but its upper bound on
    locality (the lower if [unpinned_to_lower caller]), within what the points
    fixed so far allow. The variables of [instance] keep [caller]'s points. When
    [nested] (a definition nested in [parent]'s), all of [parent]'s points are
    kept but those of [scheme]'s variables. Unless [observed] (something of the
    instance builds code or runs it), only locality is fixed: nothing else reads
    the other axes. [expand] expands an alias. *)
val match_
  :  expand:(Canonical_name.t -> Type.arg list -> Type.ty option)
  -> parent:t
  -> caller:t
  -> nested:bool
  -> observed:bool
  -> scheme:Type.ty
  -> instance:Type.ty
  -> t

(** The points [t] fixes of its scheme's variables: what distinguishes the
    instances of one definition, with the [atoms] of what it substitutes for its
    type and row variables. *)
module Key : sig
  type t [@@deriving compare, equal, hash, sexp_of]

  val empty : t
end

val key : t -> Key.t

(** Whether [a] and [b] fix the same points, of their schemes' variables and of
    their callers'. *)
val equal : t -> t -> bool

(** What a mode variable is at, on one axis, in [t]: the point its bounds meet
    at; else, for a generic variable, open, to be instantiated where it is used;
    else its lower bound, the least solution. *)
module Resolved : sig
  type t =
    | Point of int
    | Open of int (** Numbered by first occurrence. *)
  [@@deriving compare, equal, hash, sexp_of]
end

(** The resolution of every mode position of some types or rows, on each axis,
    in order. *)
module Atoms : sig
  type t [@@deriving compare, equal, hash, sexp_of]

  val empty : t
end

val atoms : t -> Type.arg list -> Atoms.t

(** The modes of [ty] as [t] has them, by variable id: each of its mode
    variables at its point, on every axis, or, but where [polymorphic] (when it
    is kept, to be instantiated where it is used), if [t] leaves it open on one,
    at its least solution. What code embedding a value of [ty] checks it at. *)
val fixed : t -> Type.ty -> polymorphic:bool -> Mode.Const.t Int.Map.t

(** Of [vars], those whose bounds in [t] meet at a point on every axis, at it,
    by id: the modes [t] determines, which no other check of the same code can
    find otherwise. *)
val points_of : t -> Mode.Var.t list -> Mode.Const.t Int.Map.t

(** The mode a binder of mode [mode] binds at in [t], its least solution:
    without one, a value computed at compile time, the least mode. *)
val binding : t -> Mode.Var.t option -> Mode.Const.t

(** [ty] with each of its mode variables fixed at its point, or where [t] leaves
    it open, as [match_] reads it: the type [Stag.Code.run] checks its code at,
    which leaves none of the program's modes open for the run to constrain, and
    agrees with the instance of the code it runs. *)
val close : t -> Type.ty -> id:(unit -> Type.Id.t) -> Type.ty

(** [f ()], checking, each time only the points joined to what is read are
    asserted ([Mode.Var.Node.connected]), that all of them imply the same
    bounds: a debugging check, also on whenever [STAG_CHECK_MODE_CONNECTED] is
    set. *)
val with_connected_checked : (unit -> 'a) -> 'a
