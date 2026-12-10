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
    }

  val noop : t
end

(** Walks [root] alone when [other] is [None], or in lockstep with [other] when
    [Some _].

    - When [other = None], each [TVar]/[RVar] [Link] and [TRecord]/[TVariant]
      node is visited at most once globally (not per path), guaranteeing linear
      time on both equi-recursive cycles and DAG-shared links.
    - When [other = Some other], type aliases are expanded via [expand] on
      either side when constructors differ, with coinductive memoisation of
      expanded pairs and a shared expansion budget. Whenever the two sides have
      incompatible structure after alias expansion (different constructors,
      tuple arities, or argument kinds), walking silently stops on that subtree
      without invoking handlers. *)
val walk
  :  expand:(Canonical_name.t -> Type.arg list -> Type.ty option)
  -> ?preserve_tail:bool
  -> Handlers.t
  -> Type.arg
  -> other:Type.arg option
  -> unit

module Matched : sig
  type t =
    { ty_map : Type.ty Int.Map.t
    ; row_map : Type.row Int.Map.t
    ; pres_map : Type.presence Int.Map.t
    }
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
