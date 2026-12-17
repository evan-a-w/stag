open! Import

(** A mode as written after [@]: [@ 'm] or [@ local portable]. *)

module Axis : sig
  type t =
    | Stage
    | Provenance
    | Locality
    | Access
    | Ownership
  [@@deriving sexp_of, compare, equal]

  val to_string : t -> string
  val of_string : string -> t option
end

module Atom : sig
  type t =
    | Const
    | Portable
    | Nonportable
    | Static
    | Gc
    | External
    | Global
    | Regional
    | Local
    | Writable
    | Read_only
    | Owned
    | Borrowed
  [@@deriving sexp, compare, equal, enumerate]

  val axis : t -> Axis.t
  val to_string : t -> string
  val of_string : string -> t option
  val of_constructor_name : string -> t option
  val has_duplicate_axis : t list -> bool
end

module Var_name : sig
  type t =
    | Named of string (** ['m] *)
    | Anonymous (** [_] *)
  [@@deriving sexp_of, compare, equal, hash]

  (** ['m] or [_]. *)
  val to_string : t -> string
end

(** A clause of a [Bounded] mode, on the axes of its atoms (non-empty, at most
    one of each axis). *)
module Bound : sig
  type t =
    | At_most of Atom.t list (** [<= atoms]: met with them. *)
    | At_least of Atom.t list (** [>= atoms]: joined with them. *)
  [@@deriving sexp_of, compare, equal]

  val to_string : t -> string
end

(** A bound written inline on a mode variable: ['m[<= global, >= portable]],
    [_[>= portable]], ['out[>= gc, >= stage('f, 'xs)]]. *)
module Var_bound : sig
  module Target : sig
    type t =
      | Atoms of Atom.t list (** Non-empty, distinct axes. *)
      | Var of Var_name.t (** [Named] only in valid syntax. *)
      | Axis of Axis.t * Var_name.t list
      (** Non-empty; 2+ only on [At_least]. *)
    [@@deriving sexp_of, compare, equal]

    val to_string : t -> string
  end

  type t =
    | At_most of Target.t
    | At_least of Target.t
  [@@deriving sexp_of, compare, equal]

  val to_string : t -> string
end

type desc =
  | Var of Var_name.t (** [@ 'm], standing for every axis. *)
  | Var_bounded of Var_name.t * Var_bound.t list
  (** [@ 'm[<= global, >= portable]]: constrains the variable itself (non-empty
      bounds). *)
  | Atoms of Atom.t list (** Non-empty, at most one of each axis. *)
  | Var_at of Atom.t * Var_name.t
  (** [@ local 'm]: a locality, and a variable for the other axes. *)
  | Meet_vars of Var_name.t * Var_name.t
  (** [@@ meet('m, 'n)]: a mode argument, the meet of two variables. *)
  | Exclave of t
  (** [@ exclave(m)]: [m] with its locality released, as a value of a region
      seen from the enclosing one ([regional] becomes [local]). *)
  | Bounded of t option * Bound.t list
  (** [@ (m <= global >= gc)]: [m] with each bound applied in turn (non-empty).
      Without [m], the first bound's identity: the greatest mode before [<=],
      the least before [>=]. *)
[@@deriving sexp_of, compare, equal]

and t = desc Located.t [@@deriving sexp_of, compare, equal]

(** If [bracketed] (default [false]), as written already inside brackets, as a
    curried arrow's [-> @(...)]: a [Bounded] mode isn't bracketed again,
    [-> @('m >= gc)]. *)
val to_string : ?bracketed:bool -> t -> string

(** Why an [Exclave] or [Bounded] mode isn't one here. *)
val inline_not_here : string

(** Why a [Var_bounded] mode isn't allowed inside a [with] constraint. *)
val var_bounded_in_constraint : string

(** Why [meet('m, 'n)] isn't a mode here. *)
val meet_vars_not_mode_argument : string

(** Why a mode with a locality and a variable isn't a side of a constraint. *)
val var_at_in_constraint : string

(** A side of a [with] clause's [lower <= upper]. *)
module Term : sig
  type mode := t

  type t =
    | Mode of mode
    (** On every axis: ['m], or atoms bounding the other side on theirs. *)
    | Axis of Axis.t * mode (** A variable on one axis: [stage('m)]. *)
    | Axis_join of Axis.t * mode list
    (** A join of two or more variables on one axis: [stage('f, 'xs)], on the
        left. *)
    | Meet of t * Atom.t (** [meet(t, gc)], on the left. *)
    | Meet_terms of t * t
    (** [meet('m, 'n)] or [meet(stage('m), stage('n))], on the left. A meet of
        more, [meet('a, 'b, 'c)], nests to the left:
        [Meet_terms (Meet_terms (a, b), c)]. *)
    | Release of t (** [release(t)], on locality, on the left. *)
    | Static_if_const of t
    (** [static_if_const(t)], from stage to provenance, on the right. *)
    | Const_if_static of t
    (** [const_if_static(t)], from provenance to stage, on the right. *)
  [@@deriving sexp_of, compare, equal]

  val to_string : t -> string
end

(** A type variable whose layout a constraint bounds: ['a], or the row variable
    [..'r]. Names are without their quote. *)
module Layout_var : sig
  type t =
    | Ty of string
    | Row of string
  [@@deriving sexp_of, compare, equal, hash]

  val to_string : t -> string
end

(** Of a [with] clause. [lower <= upper]: between modes, at least one of them a
    variable, on every axis; or between terms of variables on one axis. *)
module Constraint : sig
  type t =
    | Submode of
        { lower : Term.t
        ; upper : Term.t
        }
    | Pointer_free of Layout_var.t (** ['a : pointer_free]. *)
    | Unsized of Layout_var.t (** ['a : unsized]. *)
    | Row_implicit of
        { row : string
        ; sig_path : Decl_path.t Located.t
        } (** [..'r : Copy], [..'r : Mod.Copy], [..'r : .Mod.Copy]. *)
  [@@deriving sexp_of, compare, equal]

  val to_string : t -> string

  (** Why the constraint is not of one of these shapes, if it is not. *)
  val check : t -> (unit, string) Result.t
end
