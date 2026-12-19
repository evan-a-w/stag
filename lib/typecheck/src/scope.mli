open! Import

module Param : sig
  type t =
    { ty : Type.ty
    ; mode : Mode.Var.t
    }
end

module Local_implicit_fun : sig
  type t =
    { stamp : int
    ; name : string
    ; level : Env.Level.t
    ; nonrec_ : bool
    ; implicit_params : Syntax.Implicit_param.t list
    ; args : (Source.Binder.t * Syntax.Annot.t) list
    ; annot : Syntax.Type_expr.t option
    ; mode_annot : Syntax.Mode_expr.t option
    ; whole_annot : bool
    ; body : Source.Expr.t
    ; loc : Loc.t
    ; scheme : Type.ty
    ; def_locals : Env.t
    ; def_local_modules : Local_module.t String.Map.t
    ; def_local_modules_by_path : Local_module.t Module_path.Map.t
    ; def_local_implicits : Implicit_resolve.Local_implicit.t list list
    ; def_row_args : (Canonical_name.t * Implicit_resolve.Resolved.t) Int.Map.t
    ; def_local_implicit_funs : t String.Map.t
    ; def_module : Module_scope.t
    ; def_functor_body_binding : string
    ; def_functor_body_sites : (Syntax.Expr.t -> int list option) option
    ; def_instance_params : Instance_param.t list
    }
end

(** Where the choices of implicit arguments in a toplevel's code are recorded:
    its generic check records them, its specialisations (and those of the local
    implicit functions in it) replay them, so that a specialisation runs the
    code the generic check typed. *)
module Implicit_choices : sig
  type t =
    { template : Canonical_name.t
    ; replay : bool
    }
end

(** The coroutine literal whose body is being checked: what its [yield]s and
    [yield_from]s are typed against. *)
module Coroutine_ctx : sig
  type t =
    { id : Coroutine_id.t
    ; arg_ty : Type.ty
    ; arg_mode : Mode.Var.t
    ; yield_ty : Type.ty
    ; yield_mode : Mode.Var.t
    ; ret_ty : Type.ty
    ; ret_mode : Mode.Var.t
    ; unboxed_closure : bool (** [fun p =>> e]: no [yield] directly inside. *)
    }
end

(** Where a [yield] in the code being checked goes. Local [let] functions keep
    their enclosing coroutine's (they may be yielding: see [Yielding_lets]). *)
module Yield_target : sig
  type t =
    | Outside (** Not within a coroutine, or within a quote or splice. *)
    | Coroutine of Coroutine_ctx.t
    | Behind_function of Loc.t
    (** Within a [->] function (at [Loc.t]) within a coroutine. *)
    | Behind_region of Typecheck_error.Region_kind.t * Loc.t
    (** Within a [region_] or [exclave_] (at [Loc.t]) within a coroutine. *)

  (** Entering a [->] function at [loc]. *)
  val enter_function : t -> loc:Loc.t -> t

  (** Entering a [region_] or [exclave_] at [loc]. *)
  val enter_region : t -> Typecheck_error.Region_kind.t -> loc:Loc.t -> t
end

module Local_spec_key : sig
  type t =
    { id : int
    ; args :
        [ `Exact of Implicit_resolve.Resolved.Key.t
        | `Evidence of Local_module.Evidence_site.t
        ]
          list
    ; row_keys : Type_key.row list
    ; row_args :
        (int * string * Canonical_name.t * Implicit_resolve.Resolved.Key.t) list
    }
  [@@deriving compare, equal, hash, sexp_of]

  include Hashable.S_plain with type t := t
end

module Inline_call : sig
  module Slot : sig
    type t =
      { index : int
      ; demand : int option
      }
  end

  module Component : sig
    type t

    val create : unit -> t
    val propagate : t -> (unit -> unit) -> unit
    val on_finish : t -> (unit -> unit) -> unit

    (** A component closes when its owner releases it and every deferred
        implicit call has settled, even those forwarded to an outer scope. *)
    val defer : t -> ('a -> unit) -> 'a -> unit

    val release : t -> unit
  end

  type t =
    { modules : Local_module.t list
    ; forward : (Slot.t -> unit) -> unit
    ; call : (Slot.t list -> Env.Entry.t -> Typed.Expr.t) -> Typed.Expr.t
    }
end

type t =
  { program : Program_env.t
  ; level : Env.Level.t
  ; rank : Type.Rank.t
  ; locals : Env.t
  ; local_modules : Local_module.t String.Map.t
  ; local_modules_by_path : Local_module.t Module_path.Map.t
  ; local_implicits : Implicit_resolve.Local_implicit.t list list
  ; row_args : (Canonical_name.t * Implicit_resolve.Resolved.t) Int.Map.t
  ; local_implicit_funs : Local_implicit_fun.t String.Map.t
  ; local_spec_memo : Inline_call.t Local_spec_key.Table.t
  ; evidence_component : Inline_call.Component.t option
  ; local_struct : Local_module.t option
  ; expanding_functors : Module_path.Set.t
  ; implicit_instance : Type_env.Implicit_instance.t option
  (** Of the implicit module whose body an application of it checks. *)
  ; quote : quote option
  ; module_ : Module_scope.t
  ; scc : Scc_frame.t
  ; annotation_vars : Type_env.Annotation_vars.t
  ; in_expect_test : bool
  ; in_generic_implicit_body : bool
  ; in_functor_specialization : bool
  ; instance_params : Instance_param.t list
  (** Of the functions around the code, outermost first. *)
  ; generated : Generated.t option
  ; syntax_splice : Syntax_splice.t option
  ; macro_depth : int
  ; locks : Env.Lock.t list (** Innermost first. *)
  ; params : Param.t list
  (** Of the functions being checked: their modes are decided by each use of
      their function. *)
  ; allocations : Allocation_sites.t option
  (** Of the toplevel being checked: its allocation sites, as its run time code
      is checked. *)
  ; owner : Allocation_sites.Frame.t option
  (** The innermost [let] whose function (or value) is being checked. *)
  ; uses : Local_uses.t
  (** The uses of toplevels being checked made by the code, by the innermost
      [let] whose definition is being checked. *)
  ; pending_splices : Pending_splices.t
  (** Of the innermost binding group being checked: the definition of a [let] or
      a toplevel, or code outside any. *)
  ; pending_implicits : Pending_implicits.t
  ; functor_body_binding : string
  ; functor_body_sites : (Syntax.Expr.t -> int list option) option
  ; functor_body_site : int list option
  ; implicit_choices : Implicit_choices.t option
  (** Of code not in a functor's body whose implicit arguments are indexed by
      [functor_body_sites]: of the toplevel whose generic check chooses them. *)
  ; expansion : bool (** See [Reporter.expansion]. *)
  ; warnings : Warning.Settings.t
  (** At the code: those of its module, changed by enclosing [warning]
      attributes. *)
  ; yield_target : Yield_target.t
  ; chosen_into : Chosen_modules.t list
  (** Of the code the code is in whose implicit arguments are collected (the
      coroutine literals and the definitions of locals around it): each gets
      what is chosen here. *)
  ; check_modes : bool
  (** [false] only in [check_run_code], where static checking has already
      verified modes and run-time elaboration only needs types for lowering. *)
  }

and quote =
  { id : int
  ; context : Type.row
  ; outside : t
  ; mode : Mode.Var.t
  (** The code's: of what it embeds from outside, and of the splices run when it
      is built. *)
  }

val quote_id : t -> int option
val add_local_module : t -> string -> Local_module.t -> t
val find_local_module : t -> string -> Local_module.t option
val find_local_module_by_path : t -> Module_path.t -> Local_module.t option
val push_local_implicits : t -> Implicit_resolve.Local_implicit.t list -> t

val find_local_implicit_by_name
  :  t
  -> string
  -> Implicit_resolve.Local_implicit.t option

val add_local_implicit_fun : t -> Local_implicit_fun.t -> t
val find_local_implicit_fun : t -> string -> Local_implicit_fun.t option
val add_pending_implicit : t -> Pending_implicits.Item.t -> unit

(** See [Pending_implicits.add_check]. *)
val add_pending_check : t -> (unit -> unit) -> unit

(** Settles pending splices and deferred implicit obligations until quiescent.
    When [bubble_to] is given (inside a nested [let]), obligations awaiting a
    recursive definition or mentioning an unbound variable of rank
    [<= bubble_to.rank] are bubbled up to [bubble_to.pending_implicits] rather
    than settled prematurely, with the checks; without [bubble_to], the checks
    then run. *)
val settle_pending : ?bubble_to:t -> ?escaping_tys:Type.ty list -> t -> unit

val local_lookup : t -> Type_env.Local_lookup.t

(** The entry of [ident], whose mode becomes the binder's unless [defining]: the
    entry a definition's body sees of itself. *)
val entry
  :  ?defining:bool
  -> ?held:Binding.t
  -> ?shape:Mode_shape.t
  -> t
  -> ident:Typed.Ident.t
  -> scheme:Type.ty
  -> mode:Binding.t
  -> Env.Entry.t

module Bounds : sig
  (** Upper bounds as they are when [known_stage] is called ([Snapshot]),
      however they are bounded later: as what a quote embeds then makes them.
      Else as they are when its result is. *)
  type t =
    | Snapshot
    | Live
end

(** What [mode] is at least however the functions being checked are used: with
    the modes of their parameters, those within their types, and those of the
    types of the components not finished yet raised to their upper bounds, and
    those of the parameters of every function, as one not generalized may be
    used later, raising what it returned before. *)
val known_stage : t -> bounds:Bounds.t -> Mode.Var.t -> Mode.Stage.t

val enter_closure : Fresh.t -> t -> Mode.Var.t -> t

(** The axes the values of [ty] cross. *)
val mode_crossing : t -> Type.ty -> Mode.Crossing.t

(** Whether the quote may embed a local of [ty] and [mode], by [known_stage]:
    plain data may be, else what is [portable] however the functions being
    checked are used. [`Wait]s while whether it has pointers, or whether what it
    is built from does, isn't known: unless [Final], assuming they do. *)
val embeddable
  :  t
  -> Type.ty
  -> Mode.Var.t
  -> known_stage:(Mode.Var.t -> Mode.Stage.t)
  -> finality:Var_layout.Finality.t
  -> [ `No | `Wait | `Yes ]

(** The scope of compile-time code (a splice's or a macro's) written outside any
    quote in [t]: run while [t] is checked, so not part of a generic body that
    only its specialisations run, even where [t] is. *)
val compile_time_outside : t -> t

val fresh_ty : Fresh.t -> t -> Type.ty
val join_ty : Fresh.t -> t -> Type.ty
val fresh_row : Fresh.t -> t -> Type.row
val fresh_presence : Fresh.t -> t -> Type.presence
val instantiate : ?at:Loc.t -> Fresh.t -> t -> Type.ty -> Type.ty

(** Type splices are evaluated in declarations, not in what is evaluated or
    quoted then. *)
val splices : t -> bool

val reporter : t -> Reporter.t
val report : ?once:Once_key.t -> t -> Typecheck_error.t -> Error_sink.Reported.t

(** Reports [warning], of the warning [name], as [t.warnings] say: not at all,
    as a warning, or as an error. *)
val warning : t -> Warning.Name.t -> Typecheck_error.t -> unit

(** Whether the mode constraint held: if not, it is reported. Each limit is
    shown once, at what first exceeded it. *)
val mode_holds : t -> loc:Loc.t -> (unit, Mode.Error.t) Result.t -> bool

val modes : t -> Mode_rules.Ctx.t
val arrow_mode : t -> Mode.Var.t
val mode_var : t -> Syntax.Mode_expr.Var_name.t -> loc:Loc.t -> Mode.Var.t

(** Whether they unify: if not, what checked is to become [Error]. *)
val unifies : Fresh.t -> t -> ty1:Type.ty -> ty2:Type.ty -> loc:Loc.t -> bool

(** Like [unifies], but what has [lower] may be used as an [upper]: the modes in
    them are related by variance. Types are seen from [viewpoint] (default [t]'s
    module). *)
val subtypes
  :  ?viewpoint:Module_scope.t
  -> Fresh.t
  -> t
  -> lower:Type.ty
  -> upper:Type.ty
  -> loc:Loc.t
  -> bool

val elaborate_resolved
  :  ?allow_implicit:bool
  -> t
  -> Syntax.Type_expr.t
  -> (Type.ty * Syntax.Type_expr.t, Typecheck_error.t) Result.t
