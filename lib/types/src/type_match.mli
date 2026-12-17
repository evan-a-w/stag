open! Import

(** Coinductive cycle-safe walker over a primary type/row/arg, optionally paired
    with an instance type/row/arg. Memoises link, [RExtend], structural node,
    and expanded alias pairs so equi-recursive cycles through any constructor,
    row, or recursive type alias terminate cleanly. *)

module Handlers : sig
  type t =
    { ty_var : (Type.ty, Nothing.t) Type.Var.t -> Type.ty option -> unit
    ; row_var : (Type.row, Type.bound) Type.Var.t -> Type.row option -> unit
    ; presence_var :
        (Type.presence, Type.presence_bound) Type.Var.t -> Type.presence -> unit
    ; arrow_modes : Arrow_modes.t -> Arrow_modes.t option -> unit
    ; code_mode : Arrow_modes.Side.t -> Arrow_modes.Side.t option -> unit
    ; entry_modes : Entry_modes.t -> Entry_modes.t option -> unit
    ; mode_arg : Mode_arg.t -> Mode_arg.t option -> unit
    ; enter_shared : int -> unit
    ; exit_shared : int -> unit
    ; backref_shared : int -> unit
    }

  val noop : t
end

(** Walks [root] alone when [other] is [None], or in lockstep with [other] when
    [Some _].

    - When [other = None], each [TVar]/[RVar] [Link], [TRecord]/[TVariant] node,
      and [RExtend] cell is visited at most once globally (not per path),
      guaranteeing linear time on both equi-recursive cycles and DAG-shared
      links. Each such node is assigned a sequential ordinal on first visit and
      bracketed by [enter_shared] / [exit_shared]; revisits invoke
      [backref_shared] with that ordinal without re-traversing.
    - When [other = Some other], type aliases are expanded via [expand] on
      either side when constructors differ, with coinductive memoisation of
      expanded pairs and a per-path expansion depth limit. Whenever the two
      sides have incompatible structure after alias expansion (different
      constructors, tuple arities, or argument kinds), walking silently stops on
      that subtree without invoking handlers. *)
val walk
  :  expand:(Canonical_name.t -> Type.arg list -> Type.ty option)
  -> ?preserve_tail:bool
  -> Handlers.t
  -> Type.arg
  -> other:Type.arg option
  -> unit

(** Single-sided walk over multiple roots sharing visited state and sharing
    ordinals across the whole list. *)
val walk_single_many : Handlers.t -> Type.arg list -> unit

module Matched : sig
  type t =
    { ty_map : Type.ty Int.Map.t
    ; row_map : Type.row Int.Map.t
    ; pres_map : Type.presence Int.Map.t
    }

  val empty : t
  val is_empty : t -> bool

  (** [ty] with each variable [t] binds replaced by what it is bound to, copied
      as [Type.map_ty] copies. *)
  val apply : t -> fresh_id:(unit -> Type.Id.t) -> Type.ty -> Type.ty
end

(** Matches [Generic] type, row, and presence variables of [scheme] against
    [instance], updating [init]. When [preserve_tail] is [false], open row tails
    and unknown entry presences in [instance] are defaulted to [REmpty] and
    [Absent]. *)
val match_vars
  :  expand:(Canonical_name.t -> Type.arg list -> Type.ty option)
  -> preserve_tail:bool
  -> init:Matched.t
  -> scheme:Type.ty
  -> instance:Type.ty
  -> Matched.t

(** [match_vars], of the unbound variables of [scheme] too: a type taken as a
    scheme, as a frame's arguments where its literal is. *)
val match_all_vars
  :  expand:(Canonical_name.t -> Type.arg list -> Type.ty option)
  -> preserve_tail:bool
  -> init:Matched.t
  -> scheme:Type.ty
  -> instance:Type.ty
  -> Matched.t
