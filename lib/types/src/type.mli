open! Import

module Id : sig
  type t = int [@@deriving sexp, compare, equal]
end

module Rank : sig
  type t = int [@@deriving sexp, compare, equal]
end

type 'a var_state =
  | Unbound of Rank.t
  | Generic
  | Link of 'a

(** A unification variable standing for an ['a]. Only row and presence variables
    have bounds: for the other kinds, ['bound] is [Nothing.t]. [in_bounds_of]
    has the variables with a bound that has this variable (and maybe others: it
    is only added to), so that generalizing it can find them. [in_record] is for
    a row variable of a record or variant (or bound to one), whose entries are
    never [assigned]. *)
type ('a, 'bound) var = private
  { id : Id.t
  ; mutable state : 'a var_state
  ; mutable bounds : 'bound list
  ; mutable in_bounds_of : bounded list
  ; mutable kept : kept list
  ; mutable in_record : bool
  ; mutable watchers : ('a, unification_error) Watcher.t list
  ; mutable frontier : 'a frontier
  ; mutable abbreviation : abbreviation option
  (** Of a [Link] made by expanding a type alias. *)
  }

(** A type alias applied to [args]: [Printer] can print a [Link] with one by
    name rather than as its target. *)
and abbreviation =
  { name : Canonical_name.t
  ; args : arg list
  }

(** What is cached of a [Link]'s target: see [Type.frontier]. *)
and 'a frontier =
  | Not_computed
  | Variables of
      { target : 'a
      ; vars : (ty, Nothing.t) var list
      }
  | Not_only_variables of 'a

and ty =
  | TCon of Canonical_name.t * arg list
  | TArrow of ty * ty * Arrow_modes.t
  | TTuple of ty list
  | TCode of
      { inner : ty
      ; context : row
      ; mode : Arrow_modes.Side.t
      }
  | TRecord of
      { id : Id.t
      ; row : row
      }
  | TVariant of
      { id : Id.t
      ; row : row (** Tags without the backquote. *)
      }
  | TVar of (ty, Nothing.t) var
  | TPackage of package_sig
  | TImplicit of
      { param : implicit_sig
      ; body : ty
      }
  | TCoroutine of
      { arg : ty
      ; yield : ty
      ; ret : ty
      ; frame : ty
      ; modes : Coroutine_modes.t
      }
  (** [(arg =[yield]=> ret)[frame]], an unboxed coroutine: the value is its
      frame. Sized iff [frame] is. [a => b] is [ret = never]. *)
  | TFrame of
      { id : Frame_id.t
      ; args : ty list
      }
  (** A nominal frame type, distinct from every other [id]'s. [args] (invariant)
      are its instantiation: of a literal, its argument, yield and return types,
      its captures' types, then a tuple of the variables of what it holds that
      those do not mention; of a sealed frame, the type variables of its [val]'s
      type. *)

and implicit_with_type =
  { module_path : string list
  ; name : string
  ; params : arg list
  ; rhs : ty
  }

and implicit_sig =
  { param : string
  ; self : int
  ; sig_name : Canonical_name.t option
  ; named_sigs : Canonical_name.Set.t
  ; with_types : implicit_with_type list
  ; sig_types : (string * ty option) list
  ; inline_sig : package_sig option
  }

and package_sig =
  { self : Module_path.t (** [Module_path.self id []] *)
  ; items : package_item list
  ; name : Canonical_name.t option
  (** Optional named module type for pretty-printing, e.g. [SHOW]. *)
  }

and package_item =
  | PType of
      { name : string
      ; params : arg list
      ; kind : package_type_kind
      }
  | PVal of
      { name : string
      ; mut_ : bool
      ; unsized : bool
      ; ty : ty
      ; stage : Mode.Stage.t
      ; provenance : Mode.Provenance.t
      ; access : Mode.Access.t
      }
  | PException of
      { name : string
      ; args : ty list
      ; modalities : Member_modality.t list
      }
  | PModule of
      { name : string
      ; sig_ : package_sig
      }
  | PModule_alias of
      { name : string
      ; target : Module_path.t
      }
  | PModule_type of
      { name : string
      ; sig_ : package_sig
      }

and package_type_kind =
  | PAbstract
  | PAlias of ty
  | PVariant of (string * ty list * Member_modality.t list) list
  | PRecord of (string * ty * Member_modality.t) list

and row =
  | REmpty
  | RExtend of string * presence * presence * Entry_modes.t option * ty * row
  (** [RExtend (name, presence, assigned, mode, ty, rest)]. Labels are scoped:
      the first entry for a name shadows later ones. [assigned] is [Present] for
      an entry of a context the code assigns, which only a mutable variable can
      provide, and [Absent] in records and variants. [mode] is [Some] for quote
      contexts (carrying separate read and write modes) and [None] for records
      and variants. *)
  | RVar of (row, bound) var

(** Whether an entry is in the row (for a context, whether code uses it). An
    [Absent] entry may be dropped, so a row with entries of unknown presence can
    still unify with one that lacks them. *)
and presence =
  | Present
  | Absent
  | PVar of (presence, presence_bound) var

and assign_constraint =
  { name : string
  ; ty : ty
  ; outer : Arrow_modes.Side.t
  ; inner : Arrow_modes.Side.t
  ; locks : Mode.Lock_chain.Lock.t list
  ; loc : Loc.t
  ; viewpoint : Module_path.t option
  }

(** [p <= q], as [At_most q] in the bounds of [p] and [At_least p] in those of
    [q]: if [p] is [Present] so is [q], and if [q] is [Absent] so is [p]. Bounds
    may relate variables of different ranks: a generic variable keeps its bounds
    to variables that are not generalized, which drop theirs to it (see
    [Scheme.generalize]). *)
and presence_bound =
  | At_most of presence
  | At_least of presence
  | If_present of ty * ty
  (** The types of entries with this presence that must be equal if it is
      [Present]: the type of an entry it is absent from doesn't matter. *)
  | If_assigned of assign_constraint
  (** The assignment mode constraint for a quote context entry, deferred until
      its [assigned] presence becomes [Present]. *)

and arg =
  | ATy of ty
  | ARow of row
  | AMode of Mode_arg.t

(** An upper bound of a row variable: every entry the variable gets must also be
    an entry of [row], unless shadowed where the bound arose. The variables of
    [row] may have any ranks. [locks] are the locks (inner to outer) between the
    outer quote root and the splice site where the bound arose. *)
and bound =
  { row : row
  ; shadowed : String.Set.t
  ; locks : Mode.Lock_chain.Lock.t list
  ; loc : Loc.t
  ; viewpoint : Module_path.t option
  }

and bounded =
  | Row_var of (row, bound) var
  | Presence_var of (presence, presence_bound) var

(** A bound of a variable that is not generalized, with [Generic] variables:
    each of them keeps it rather than the variable, and each instance of the
    scheme adds it to the variable once (see [Scheme.generalize]). *)
and kept =
  | Row_bound of
      { id : Id.t
      ; lower : (row, bound) var
      ; bound : bound
      }
  | If_present_kept of
      { id : Id.t
      ; presence : (presence, presence_bound) var
      ; ty1 : ty
      ; ty2 : ty
      }
  | If_assigned_kept of
      { id : Id.t
      ; presence : (presence, presence_bound) var
      ; assign : assign_constraint
      }

(** Why unifying failed: see [Unification_error], which re-exports it. A
    watcher's errors are these too, as binding a variable is part of unifying. *)
and unification_error =
  | Type_mismatch of ty * ty * type_mismatch_reason
  | Row_mismatch of row * row * row_mismatch_reason
  | Occurs_check_failed of arg
  | Assigned_in_record of string * row
  | Bound_var of Mode.Error.t
  | Abstract_type_escapes of Module_path.t
  | Unsized_type of ty

and type_mismatch_reason =
  | Base_types_not_equal of Canonical_name.t * Canonical_name.t
  | Args_length_mismatch of int * int
  | Mismatch_arg_kind of arg * arg
  | Structural_mismatch
  | Modes of Mode.Error.t
  | Unknown_variances of Canonical_name.t * Mode.Error.t
  | Distinct_coroutine_frames of Frame_id.t * Frame_id.t

and row_mismatch_reason =
  | Missing_label of string
  | Presence_mismatch of string
  | Assigned of string
  | Modes of string * Mode.Error.t
  | Cyclic_row
  | Structural_mismatch

val kept_id : kept -> Id.t

module Var : sig
  type 'a state = 'a var_state =
    | Unbound of Rank.t
    | Generic
    | Link of 'a

  type ('a, 'bound) t = ('a, 'bound) var = private
    { id : Id.t
    ; mutable state : 'a state
    ; mutable bounds : 'bound list
    ; mutable in_bounds_of : bounded list
    ; mutable kept : kept list
    ; mutable in_record : bool
    ; mutable watchers : ('a, unification_error) Watcher.t list
    ; mutable frontier : 'a frontier
    ; mutable abbreviation : abbreviation option
    }

  val create : Id.t -> 'a state -> ('a, _) t

  (** A [Link] to [target], the expansion of [abbreviation]. *)
  val abbreviation : Id.t -> abbreviation -> target:ty -> (ty, _) t

  (** The setters record how to undo their change under [atomically]. *)

  val set_state : ('a, _) t -> 'a state -> unit
  val set_abbreviation : (ty, _) t -> abbreviation option -> unit

  (** Of an [Unbound] variable of a higher rank. *)
  val lower_rank : _ t -> rank:Rank.t -> unit

  val set_bounds : (_, 'bound) t -> 'bound list -> unit
  val add_bound : (_, 'bound) t -> 'bound -> unit
  val set_in_bounds_of : _ t -> bounded list -> unit
  val set_kept : _ t -> kept list -> unit
  val mark_in_record : _ t -> unit
  val set_watchers : ('a, _) t -> ('a, unification_error) Watcher.t list -> unit

  (** Of a type, row or presence variable, once a mode constraint at a viewpoint
      depends on whether its values have pointers (see [Var_layout]). *)
  val layout_key : (Module_path.t option * Mode.Layout.t) Type_equal.Id.t

  val layouts : _ t -> (Module_path.t option * Mode.Layout.t) list
  val layout_at : _ t -> viewpoint:Module_path.t option -> Mode.Layout.t option

  (** Attached to a type or row variable that must be instantiated with a sized
      type / row of sized entries. *)
  val sized_ty_key : unit Type_equal.Id.t

  val sized_row_key : unit Type_equal.Id.t
  val is_sized_ty : (ty, Nothing.t) t -> bool
  val is_sized_row : (row, bound) t -> bool

  (** Attached to a row variable constrained by [..'r : Sig], carrying the
      signature's canonical name. Multiple constraints attach separate watchers;
      binding propagates them to any tail row variable. *)
  val row_implicit_key : Canonical_name.t Type_equal.Id.t

  val row_implicits : (row, bound) t -> Canonical_name.t list
  val add_row_implicit : (row, bound) t -> Canonical_name.t -> unit

  (** Raises unless the variable is [Unbound]. *)
  val rank_exn : _ t -> Rank.t

  (** As [(Unbound id rank)], [(Generic id)] or [(Link a)]: bounds are omitted,
      as they may refer back to the variable. *)
  val sexp_of_t
    :  ('a -> Sexp.t)
    -> ('bound -> Sexp.t)
    -> ('a, 'bound) t
    -> Sexp.t
end

(** Types are graphs: [Link]s on [TVar] or [RVar] may close equi-recursive
    cycles through any indirection constructor ([TRecord], [TVariant], [list],
    [ptr], [box], [array], arrows, nominal types, or row-parameterised types),
    not only [TRecord] or [TVariant]. Traversals over types must guard [TVar]
    and [RVar] [Link]s before calling [canonical_ty] or [canonical_row], or use
    this module's cycle-safe combinators ([iter_ty], [map_ty], [rename_cons],
    [rewrite_cons], [Link_pairs]). Records and variants are identified by their
    [id], unique among them, so may be shared. Sexps omit ids, and print a
    record, variant, or [Link] reached again within itself as [(Cycle_ref n)],
    and the enclosing node as [(Cycle n ...)]. *)
val sexp_of_ty : ty -> Sexp.t

val sexp_of_row : row -> Sexp.t
val sexp_of_presence : presence -> Sexp.t
val sexp_of_arg : arg -> Sexp.t
val sexp_of_presence_bound : presence_bound -> Sexp.t
val sexp_of_bound : bound -> Sexp.t

module Implicit_with_type : sig
  type t = implicit_with_type =
    { module_path : string list
    ; name : string
    ; params : arg list
    ; rhs : ty
    }

  val sexp_of_t : t -> Sexp.t
end

module Implicit_sig : sig
  type t = implicit_sig =
    { param : string
    ; self : int
    ; sig_name : Canonical_name.t option
    ; named_sigs : Canonical_name.Set.t
    ; with_types : implicit_with_type list
    ; sig_types : (string * ty option) list
    ; inline_sig : package_sig option
    }

  val sexp_of_t : t -> Sexp.t
end

val int : ty
val bool : ty
val string : ty
val char : ty
val unit : ty

(** The prelude's uninhabited [never]: what an unboxed closure [a => b] returns. *)
val never : ty

val is_never : ty -> bool

(** [ty], a [TCoroutine] or [TFrame], with its types mapped by [f] (a
    coroutine's modes by [modes], a frame's id by [frame_id]): [ty] itself
    (physically) if none changes; any other [ty] unchanged. *)
val map_coroutine_children
  :  ?modes:(Coroutine_modes.t -> Coroutine_modes.t)
  -> ?frame_id:(Frame_id.t -> Frame_id.t)
  -> ty
  -> f:(ty -> ty)
  -> ty

(** The extensible type of exceptions, declared by [exception]. *)
val exn : ty

(** Internal type of a generative runtime exception tag (64-bit scalar), never
    declared in user scope. *)
val exn_tag : ty

val exn_name : Canonical_name.t

(** The type of what did not check, which unifies with any type, binding its
    variables to [error], so that what uses it is not in error too. *)
val error : ty

(** With the modes of an arrow in a declaration. *)
val arrow : ty -> ty -> ty

(** With the mode of a code type in a declaration. *)
val code : inner:ty -> context:row -> ty

val error_name : Canonical_name.t
val is_error : ty -> bool
val contains_error : ty -> bool
val ptr_name : Canonical_name.t

(** [ptr[pointee @@ held]], by default [ptr[pointee]], whose cell holds only
    values of provenance at most [held] ([gc] by default). *)
val ptr : ?held:Mode_arg.t -> ty -> ty

(** Of a pointer type, with what it points to. *)
val of_ptr : ty -> (ty * Mode_arg.t) option

val box_name : Canonical_name.t
val array_name : Canonical_name.t
val raw_ptr_name : Canonical_name.t
val raw_ptr : ty

(** [box[contents]]: an immutable block holding [contents], read as a part of
    the box (at most the box's mode). *)
val box : ty -> ty

val of_box : ty -> ty option
val offset_name : Canonical_name.t

(** [Stag.Type.t]'s canonical name. *)
val stag_type_name : Canonical_name.t

(** Builtin type constructors whose runtime representation is always sized
    regardless of their type arguments ([box], [ptr], [Stag.Type.t], [raw_ptr],
    [offset]). *)
val is_always_sized_con : Canonical_name.t -> bool

(** [offset[whole, part @@ modality]]: a path from a [whole] to a [part] inside
    it, through fields whose modalities compose to [modality] ([Const.top], the
    default, for none), a byte offset once monomorphised. *)
val offset : ?modality:Mode_arg.t -> ty -> ty -> ty

val of_offset : ty -> (ty * ty * Mode_arg.t) option

(** [array[elem]]: a mutable, resizable array holding global elements. *)
val array : ty -> ty

val of_array : ty -> ty option

(** Copies of types as they are now, unaffected by later unification, eg. for an
    error to show them as they were when it arose. Variables keep their ids, and
    only their state is copied, not their bounds. *)
module Snapshot : sig
  type t

  val create : unit -> t
  val ty : t -> ty -> ty
  val row : t -> row -> row
  val arg : t -> arg -> arg
end

(** Follows [Link]s, compressing the path, except past a [Link] with an
    [abbreviation]. *)
val canonical_ty : ty -> ty

val canonical_row : row -> row
val canonical_presence : presence -> presence

(** The row variable at the end of [row], if it is open. *)
val tail_var : row -> (row, bound) Var.t option

(** The variable of a presence bound, if it is not known. *)
val presence_bound_var
  :  presence_bound
  -> (presence, presence_bound) Var.t option

(** For a [Link], the variables it reaches (unbound or generic), if it reaches
    nothing else but tuples and constructors applied to types, and only a few:
    kept with the [Link], so found at once again while it reaches the same. *)
val frontier : (ty, Nothing.t) Var.t -> (ty, Nothing.t) Var.t list option

(** Whether two types are the same up to [Link]s: records and variants are only
    the same if they are the same node, so this is conservative. Mode variables
    are the same if [same_var] says so: by default, if they are the same. *)
val same_ty : ?same_var:(Mode.Var.t -> Mode.Var.t -> bool) -> ty -> ty -> bool

(** As [same_ty], but records and variants are the same if their entries are
    (coinductively, the entries of a closed row that are [Absent] left out),
    distinct [Generic] type, row or presence variables are the same if [generic]
    says their ids are (by default never), and [decide] has the first say on
    each pair of canonical types that are not the same node, given the
    comparison of arguments within this one. Mode variables are the same if
    [same_var] says so, as for [same_ty]. *)
val same_ty_structurally
  :  ?same_var:(Mode.Var.t -> Mode.Var.t -> bool)
  -> ?generic:(Id.t -> Id.t -> bool)
  -> ?decide:((arg -> arg -> bool) -> ty -> ty -> bool option)
  -> ty
  -> ty
  -> bool

val compare_ty : ty -> ty -> int

val same_row
  :  ?same_var:(Mode.Var.t -> Mode.Var.t -> bool)
  -> row
  -> row
  -> bool

val same_presence : presence -> presence -> bool

val same_assign_constraint
  :  ?same_var:(Mode.Var.t -> Mode.Var.t -> bool)
  -> assign_constraint
  -> assign_constraint
  -> bool

(** Whether two bounds have the same entries, in order, and shadow the same
    names. Entries of types that are not the same are still the same if
    [same_entry_ty presence ty1 ty2] says those of [presence] of types [ty1] and
    [ty2] are interchangeable in a bound. *)
val same_bound
  :  ?same_var:(Mode.Var.t -> Mode.Var.t -> bool)
  -> ?same_entry_ty:(presence -> ty -> ty -> bool)
  -> bound
  -> bound
  -> bool

(** Rebuilds a type, replacing each variable that is not a [Link] by the result
    of the callback for its kind. A [Link], record or variant whose variables
    all satisfy [keeps], so would be unchanged, is kept as is; others are copied
    once each, preserving sharing through them: a [Link] to a new [Link], of id
    [id ()], which closes the copy of a cycle (as does one to the copy of a
    record or variant reached again within itself). Copied records and variants
    get ids [id ()]. *)
module Mapper : sig
  type t =
    { ty : (ty, Nothing.t) Var.t -> ty
    ; row : (row, bound) Var.t -> row
    ; presence : (presence, presence_bound) Var.t -> presence
    ; keeps : 'a 'bound. ('a, 'bound) Var.t -> bool
    ; id : unit -> Id.t
    ; mode : Mode.Var.t -> Mode.Var.t
    }
end

val map_ty : Mapper.t -> ty -> ty
val map_row : Mapper.t -> row -> row

(** [ty] with each mode variable [fix] gives a point of fixed to it, where it is
    an arrow's or a code type's side, a mode argument (on the axes it relates)
    or a context entry's modes, copied as [map_ty] copies, its variables kept. *)
val fix_modes
  :  ty
  -> fix:(Mode.Var.t -> Mode.Const.t option)
  -> id:(unit -> Id.t)
  -> ty

(** [ty] with each type constructor [name] for which [rename name] is
    [Some name'] replaced by [con name' args] (its arguments renamed), copied as
    [map_ty] copies, its variables kept. *)
val rename_cons
  :  ty
  -> rename:(Canonical_name.t -> Canonical_name.t option)
  -> con:(Canonical_name.t -> arg list -> ty)
  -> id:(unit -> Id.t)
  -> ty

(** Single-source-of-truth runtime slot layout of a first-class module package:
    the flattened [PVal] and [PException] items in declaration order, descending
    recursively into [PModule]s. *)
module Package_slot : sig
  type kind =
    | Val of ty
    | Unsized_val of ty
    | Mut of ty
    | Unsized_mut of ty
    | Exn
  [@@deriving sexp_of]

  type t =
    { path : string list
    (** Nested module path + item name, e.g. ["Sub"; "x"] *)
    ; kind : kind
    }
  [@@deriving sexp_of]
end

(** Flattens the runtime slots of [package_sig] in declaration order. If
    [target] is given, substitutes the package's [self] root (and any nested
    module's independent [self] root) with [target] (and its child paths) in
    slot types. *)
val package_slots
  :  ?target:Module_path.t
  -> ?id:(unit -> Id.t)
  -> package_sig
  -> Package_slot.t list

(** Substitutes root [Self self] with [target] across every [TCon], [TPackage],
    and [PModule_alias] in [ty], preserving sharing and cycles. *)
val substitute_package_self
  :  self:int
  -> target:Module_path.t
  -> id:(unit -> Id.t)
  -> ty
  -> ty

(** As [substitute_package_self], on a [package_sig] (including its [self] and
    [items]). *)
val substitute_package_sig_self
  :  self:int
  -> target:Module_path.t
  -> id:(unit -> Id.t)
  -> package_sig
  -> package_sig

(** Visits every scoped ([Self] or [Local]) [Module_path.t] referenced by
    [TCon], [TPackage.self], or [PModule_alias.target] reachable in [ty]/[row]
    (skipping [Absent] row entries and [Frontier]-cached top-level-only
    subgraphs), stopping at the first error. *)
val iter_scoped_paths_ty
  :  ty
  -> f:(Module_path.t -> (unit, 'e) Result.t)
  -> (unit, 'e) Result.t

val iter_scoped_paths_row
  :  row
  -> f:(Module_path.t -> (unit, 'e) Result.t)
  -> (unit, 'e) Result.t

(** Visits every [TCon] [Canonical_name.t] reachable in [ty] (including inside
    [TPackage] and [TImplicit] signatures, skipping [Absent] row entries),
    stopping at the first error. *)
val iter_cons_ty
  :  ty
  -> f:(Canonical_name.t -> (unit, 'e) Result.t)
  -> (unit, 'e) Result.t

(** As [iter_cons_ty], visiting the id of every [TFrame]. *)
val iter_frames_ty
  :  ty
  -> f:(Frame_id.t -> (unit, 'e) Result.t)
  -> (unit, 'e) Result.t

(** Rewrites constructors in [ty], preserving sharing and cycles through
    [TVar]/[RVar] [Link]s and [TRecord]/[TVariant] nodes. Subgraphs that reach
    no constructor satisfying [needs_rewrite] are returned [phys_equal], as is
    [ty] if [rewrite_con] returns [`Unchanged] everywhere. *)
val rewrite_cons
  :  ty
  -> id:(unit -> Id.t)
  -> needs_rewrite:(Canonical_name.t -> bool)
  -> rewrite_con:
       (expanding:Canonical_name.Set.t
        -> Canonical_name.t
        -> arg list
        -> [ `Unchanged | `Replace of ty | `Expand of Canonical_name.t * ty ])
  -> ty

(** As [rewrite_cons], replacing each frame [TFrame { id; args }] with
    [needs_rewrite id] by [rewrite_frame id args'], [args'] its arguments
    rewritten. *)
val rewrite_frames
  :  ty
  -> id:(unit -> Id.t)
  -> needs_rewrite:(Frame_id.t -> bool)
  -> rewrite_frame:(Frame_id.t -> ty list -> ty)
  -> ty

(** Visits the variables that are not [Link]s, stopping at the first error.
    [guarded] is whether the occurrence is within a [TRecord] or [TVariant] of
    the type iterated over. An occurrence may be visited more than once, but
    each [Link], record and variant is followed at most twice. *)
module Iter : sig
  type 'e t =
    { ty : guarded:bool -> (ty, Nothing.t) Var.t -> (unit, 'e) Result.t
    ; row : guarded:bool -> (row, bound) Var.t -> (unit, 'e) Result.t
    ; presence :
        guarded:bool -> (presence, presence_bound) Var.t -> (unit, 'e) Result.t
    ; mode : Mode.Var.t -> (unit, 'e) Result.t
    }
end

(** Memoisation for comparisons of regular types whose recursion knots need not
    line up in the two unrollings being compared. [ty] and [row] are symmetric
    (undirected): [(a, b)] and [(b, a)] are treated as the same pair, suitable
    for symmetric relations such as equality and unification. Use [Directional]
    for asymmetric relations such as subtyping. *)
module Link_pairs : sig
  type 'a t

  val create : unit -> 'a t
  val ty : ty t -> ty -> ty -> bool
  val row : row t -> row -> row -> bool

  (** Asymmetric (directed) variant of [Link_pairs] for directional relations
      such as subtyping ([lower <= upper]), where [(a, b)] and [(b, a)] must be
      tracked separately. *)
  module Directional : sig
    type 'a t

    val create : unit -> 'a t
    val ty : ty t -> ty -> ty -> bool
    val row : row t -> row -> row -> bool
  end
end

val iter_ty : 'e Iter.t @ local -> ty -> (unit, 'e) Result.t
val iter_row : 'e Iter.t @ local -> row -> (unit, 'e) Result.t

(** The type variables of [ty], each once, in order of first occurrence. *)
val ty_vars : ty -> (ty, Nothing.t) Var.t list

(** Whether [ty] reaches an [Unbound] (weak) type, row or presence variable.
    Whether a context's entry is assigned is not a type: it is not looked at. *)
val has_weak_variable : ty -> bool

(** Whether [ty] reaches a [Generic] type, row or presence variable: whether it
    is still a scheme. *)
val has_generic_variable : ty -> bool

(** The variance of each arrow side's variable in a type, by [Mode.Var.id]: the
    join of its occurrences', [con] giving types' parameters'. Sides elsewhere
    (an entry's, a code type's) aren't given one. A link [opaque] gives the
    arguments of is taken as a type of them not known, as an abbreviation
    printed by name. *)
val side_variances
  :  ?opaque:(ty -> arg list option)
  -> con:Variance.of_con
  -> ty
  -> Variance.t Int.Table.t

(** Renders types for humans. Variables are named in order of appearance,
    consistently across the types one printer renders; weak (unbound) ones are
    prefixed with [_]. A cyclic type is written [(t as 'a)], with ['a] in [t]
    standing for itself, and later occurrences written ['a]; it is weak if it
    has a weak variable. *)
module Printer : sig
  type t

  (** [type_name] renders the canonical name of a type constructor: by default
      as is, except the prelude's, which are as within the prelude
      ([Prelude_path.to_string_hum]). With [modes], the mode variables of arrows
      are named, and the constraints between them listed by [where] (as
      [with 'm0 <= 'm1]); otherwise only the modes of arrows fixed to other than
      a declaration's default are, and with [name_mode_args], mode arguments not
      known are named, as [ptr[t @@ 'm0]], rather than left out. A side fixed to
      a constant is written by its atoms other than the default, as both
      declarations and annotations read an unwritten mode back. [declaration]
      prints the body of a type's declaration, whose mode variables are its
      parameters. A type that is the expansion of an alias satisfying
      [abbreviations] (none by default) is printed as the alias. With [modes], a
      function type's side of a type satisfying [crosses] (none by default),
      which crosses every mode axis, is written without its mode when it is an
      unconstrained variable: it reads back as general. With [modes], the access
      of a side whose type [crosses_access] (by default none) is unobservable
      where checking crosses it (the result spine of a non-[exact] value and
      subtyped code types), so left unprinted; with [exact] ([val mut], module
      types), nothing crosses. [name_modes] names every mode variable, even one
      written once. A curried arrow's result that reads back as written without
      a mode is printed so, unless [curried_moded]. With [signature], unprinted
      arrow [curry] modes in contravariant or invariant positions print as
      [-> @(...)] where their read-back [curry = join regional res] loses no
      generality, else read back as [regional] so variables constrained below
      them print their implied [regional] upper bound, and a mode variable may
      be written inline ([Mode_printing.create]'s [inline]); with [polar], as
      general under submoding ([Mode_printing.create]'s [polar]), as a [val] of
      an interface is matched. With [signature], a frame is written [_], or
      [_ : Copy] or [_ : Free] as its sealing or (of a literal's)
      [frame_ability] says it allows. *)
  val create
    :  ?type_name:(Canonical_name.t -> string)
    -> ?modes:bool
    -> ?signature:bool
    -> ?unsized:bool
    -> ?name_mode_args:bool
    -> ?declaration:bool
    -> ?abbreviations:(Canonical_name.t -> bool)
    -> ?crosses:(ty -> bool)
    -> ?name_modes:bool
    -> ?crosses_access:(ty -> bool)
    -> ?curried_moded:bool
    -> ?polar:bool
    -> ?exact:bool
    -> ?frame_ability:(ty -> Frame_ability.t)
    -> unit
    -> t

  (** With [atomic], parenthesized unless a single word or bracketed. *)
  val ty : ?atomic:bool -> t -> ty -> string

  (** Renders a package signature's module type (its name, or [sig ... end]). *)
  val package_sig : t -> package_sig -> string

  (** Renders a mode argument. *)
  val mode_arg : t -> Mode_arg.t -> string

  (** The head of a type's declaration, as [cell['a, 'm0 : mode]]. *)
  val declaration : t -> Canonical_name.t -> arg list -> string

  (** Renders [row] as the context of a code type. *)
  val context : t -> row -> string

  (** Renders [ty] with the occurrences of itself within it as [name]. *)
  val recursive : t -> ty -> name:string -> string

  (** Renders [implicit_with_type] constraints (e.g. [" with type t = int"]), or
      [""] if empty. *)
  val with_types : t -> implicit_with_type list -> string

  (** Runs [f] with [prefix] mapped to [param] (e.g. [Some "E"] for [{E : S}],
      so [#self<id>.t] prints as [E.t], or [None] to strip the prefix). *)
  val with_self_prefix
    :  t
    -> prefix:Module_path.t
    -> param:string option
    -> f:(unit -> 'a)
    -> 'a

  (** Pre-registers a type/row/mode parameter so later references to it use the
      same name, and returns its printed form (e.g. ["'a"], ["..'r"],
      ["'m : mode"]). *)
  val register_param : t -> arg -> string

  (** The bounds of the row and presence variables reached, as
      [" where ..'a <= {...}, 'b <= 'c"], and its type variables annotated
      pointer-free and, with [modes], the constraints between its modes, as
      [" with 'a : pointer_free and 'm0 <= 'm1"], or [""] if there are none. *)
  val where : t -> string

  (** Whether what it printed (with [where]) names a weak variable, which has no
      syntax. *)
  val weak : t -> bool
end

(** One type rendered by a [Printer], followed by its [Printer.where]. *)
val to_string_hum : ty -> string
