open! Import

(** What one call of [typecheck] checks. *)

module Embedded : sig
  type t =
    { ty : Type.ty
    ; mode : Mode.Const.t
    }
end

module Report : sig
  type t
end

(** The errors reported, and those muted. *)
module Sinks : sig
  type t
end

module Run_check : sig
  type t
end

module Compiled_seal : sig
  (** A seal's signature, elaborated once, with the errors of its elaboration
      until its check reports them, and the named module types it uses. *)
  type t =
    { uninstantiated : Compiled_sig.t
    ; instantiated : Compiled_sig.t
    ; errors : Typecheck_error.t Queue.t
    ; module_types : Canonical_name.t list
    }

  (** Reports the errors of its elaboration not yet reported, with [report]. *)
  val report_errors
    :  t
    -> report:(Typecheck_error.t -> Error_sink.Reported.t)
    -> unit
end

module Implicit_spec_key : sig
  type t =
    { template : Canonical_name.t
    ; args : Module_path.t list
    ; row_keys : Type_key.row list
    ; row_args : (int * string * Canonical_name.t * Module_path.t) list
    }
  [@@deriving compare, equal, hash, sexp_of]

  include Hashable.S_plain with type t := t
end

module Synth_key : sig
  module Slot : sig
    type t =
      | Static of Module_path.t
      | Apply_implicit of Module_path.t * t list
      | Synth of bool * Type_key.t * plan
      | Self of int

    and plan =
      | Trivial
      | Box_free of t
      | Box_copy of t
      | Tuple of t option list
      | Record of (string * t option) list
      | Variant of (string * t option) list
      | Coroutine_frame of t option list
      | Sealed_frame of Frame_id.t * t option list
    [@@deriving compare, equal, hash, sexp_of]
  end

  type t =
    { is_copy : bool
    ; target : Type_key.t
    ; plan : Slot.plan
    }
  [@@deriving compare, equal, hash, sexp_of]

  include Hashable.S_plain with type t := t
end

module Emission_dep : sig
  type t =
    | Specialization of Canonical_name.t
    | Instance of Module_scope.t
end

module Synth_entry : sig
  type t =
    { path : Module_path.t
    ; scope : Module_scope.t
    ; emission_deps : Emission_dep.t list
    }
end

module Synth_builder : sig
  type t =
    { ty : Type.ty
    ; arg : Typed.Ident.t
    ; build :
        resolve_toplevel:(Toplevel_binding.t -> Typed.Toplevel_ident.t)
        -> defer:(fn_ty:Type.ty -> (unit -> Typed.Expr.t) -> Typed.Expr.t)
        -> Typed.Expr.t
    }
end

module Functor_body_implicit_key : sig
  type t =
    { body_module : Module_path.t
    ; binding_name : string
    ; loc : Loc.t
    ; site : int list
    ; slot : Implicit_evidence.Slot.t
    }
  [@@deriving compare, equal, hash, sexp_of]

  include Hashable.S_plain with type t := t
end

(** The site of an implicit argument in the code of a toplevel ([template]), by
    [Implicit_specialize.index_sites]. *)
module Implicit_body_key : sig
  type t =
    { template : Canonical_name.t
    ; loc : Loc.t
    ; site : int list
    ; slot : Implicit_evidence.Slot.t
    }
  [@@deriving compare, equal, hash, sexp_of]

  include Hashable.S_plain with type t := t
end

module Implicit_body_choice : sig
  type t = (Implicit_evidence.Decision.t, Error_sink.Reported.t) Result.t
end

(** A site of the code of a toplevel ([Template]) or of a functor's body. *)
module Body_site : sig
  type t =
    | Template of Implicit_body_key.t
    | Functor_body of Functor_body_implicit_key.t
  [@@deriving compare, equal, hash, sexp_of]

  include Hashable.S_plain with type t := t
end

module Functor_body_implicit_val : sig
  type resolved = Implicit_evidence.Decision.t [@@deriving equal, sexp_of]

  type t =
    | Same of resolved
    | Varies
  [@@deriving sexp_of]
end

module Sig_macro_kind : sig
  type t =
    | Item
    | Block
  [@@deriving equal]
end

module Sig_macro : sig
  type state =
    | Evaluating
    | Evaluated of (Interpreter.Value.t, Typecheck_error.t) Result.t

  type t =
    { macro : Syntax.Macro.t
    ; kind : Sig_macro_kind.t
    ; module_ : Module_path.t
    ; mutable state : state
    }
end

module Sig_splice : sig
  type state =
    | Evaluating
    | Evaluated of (Syntax.Module_type.Item.t list, Typecheck_error.t) Result.t

  type t =
    { expr : Syntax.Expr.t
    ; module_ : Module_path.t
    ; mutable state : state
    }
end

type t = private
  { type_env : Type_env.t
  ; toplevels : Toplevel_binding.t Lazy.t Canonical_name.Table.t
  (** By canonical name. Those of a unit of the prelude are added with it. *)
  ; stamps : Stamp_counter.t
  ; interpreter : Interpreter.t
  ; sccs : (Typed.Scc.t * Typed.Allocation.t list) Queue.t
  (** With the allocations of each. *)
  ; implicit_templates : Typed.Toplevel.t Queue.t
  (** Checked implicit-parameterised and row-implicit toplevel templates. *)
  ; declaration_splices : Typed.Expr.t Queue.t
  ; unfinished : Type.ty Stack.t
  (** The types of the toplevels and binders of components not yet finished.
      Code checked later can reach them, so once their component is finished,
      the variables not generalized are lowered to rank 0, so that later
      components don't generalize them. *)
  ; sinks : Sinks.t
  ; mutable warnings : Report.t list (** Latest first. *)
  ; mutable syntax_errors : bool
  (** Whether the program has code that did not parse, reported by the parser. *)
  ; mutable muted : bool
  (** Errors are not reported: of a functor instance's code. *)
  ; splice_starts : int Stack.t
  (** The index each declaration splice being generated began at, innermost
      first. *)
  ; compile_time_viewpoints : Module_scope.t Stack.t
  (** The viewpoint of each compile-time splice currently running, innermost
      first. *)
  ; mutable_idents : Typed.Ident.Hash_set.t
  (** Of the [let mut]s, local and toplevel. *)
  ; embedded : Embedded.t Typed.Ident.Table.t
  (** Locals embedded by toplevel splices, at their fixed types and pre-lifting
      binding modes. *)
  ; modes : Mode.Id_source.t
  ; const_toplevels : bool
  ; compile_time_c_calls : Compile_time_c_calls.t
  ; parameter_modes : Mode.Var.t Int.Table.t
  (** Of every function, by id, until their stage is fixed: each use of a
      function not generalized raises them, also once it is checked. *)
  ; mutable run_checks : Run_check.t list
  (** The [checking_run_code]s running, innermost first. *)
  ; owner : Typed.Ident.Owner.t
  (** Of the binders the program's check makes, see [owner]. *)
  ; checking : Scc_frame.t Stack.t
  (** The frames of the toplevels being checked, innermost first. *)
  ; allocations : Typed.Allocation.t Queue.t
  ; mutable allocation_ids : int
  ; exports : Loc.t String.Table.t
  ; externals : Loc.t String.Table.t
  ; imports : Imports.t (** Of the prelude's units. *)
  ; deferred_seals : Deferred_seals.t
  ; added : (unit -> unit) Queue.t
  (** What reports the errors not attributed of each unit added, in order, which
      [isolated] keeps. *)
  ; splice_agreement : Splice_agreement.t
  ; syntax_splices : Syntax_splice.t Loc.Table.t
  (** By the splice's location: what errors found later at it, of checks
      deferred (functor applications), are in. *)
  ; late_splice_entries : Splice_seal.Late.t
  (** Reported once every include of the program is expanded. *)
  ; mutable next_self_id : int
  ; compiled_module_types : Compiled_sig.t Canonical_name.Table.t
  ; frames : Frames.t
  (** What each frame type of the program stands for, shared with [interpreter],
      which lays frames out. *)
  ; polymorphic_locals : Polymorphic_local.t Typed.Ident.Table.t
  (** Of each generalised local in scope. *)
  ; compiling_module_types : Canonical_name.Hash_set.t
  ; compiled_seals : Compiled_seal.t Module_path.Table.t
  ; compiling_seals : Typecheck_error.t Queue.t Module_path.Table.t
  (** Of the seals being elaborated, the errors of their elaboration. *)
  ; seal_module_types : Canonical_name.t list Module_path.Table.t
  ; module_types_used : Canonical_name.t Queue.t Stack.t
  ; implicit_store : Implicit_entry.Store.t
  ; implicit_specializations : Toplevel_binding.t Implicit_spec_key.Table.t
  ; pending_specializations : Toplevel_binding.t Queue.t
  ; synth_modules : Synth_entry.t Synth_key.Table.t
  ; synth_builders : Synth_builder.t Typed.Toplevel_ident.Table.t
  ; synth_instances : ([ `Free | `Copy ] * Type.ty) Module_path.Table.t
  (** The modules the checker makes as [Free] or [Copy] instances, and of what
      type. *)
  ; mutable next_synth_id : int
  ; mutable specialize_depth : int
  ; registered_implicit_modules : Module_path.Hash_set.t
  ; registering_implicit_modules : Module_path.Hash_set.t
  ; mutable ensure_module_implicits : Module_scope.t -> unit
  ; matched_seals : Module_path.Hash_set.t
  (** The modules whose seals are matched, or being matched. *)
  ; failed_seals : Error_sink.Reported.t Module_path.Table.t
  (** Of those, the ones whose match reported an error ([matching_seal]). *)
  ; module_values : Toplevel_binding.t Lazy.t Queue.t Module_path.Table.t
  (** The values each module declares, its submodules' included
      ([add_module_value]). *)
  ; mutable match_frame_seal :
      viewpoint:Module_scope.t -> Frame_id.t -> [ `Ready | `Not_ready ]
  ; frame_instances : Frames.Sealed.Instances.t Frame_id.Table.t
  (** The [Frame_template] instances of sealed frames users free or copy, made
      on their first use, maybe before their seal is matched. *)
  ; mutable evaluate_sig_splice :
      Module_scope.t
      -> Syntax.Expr.t
      -> loc:Loc.t
      -> (Syntax.Module_type.Item.t list, Typecheck_error.t) Result.t
  ; sig_splices : Sig_splice.t list Loc.Table.t
  ; mutable evaluate_sig_macro_fn :
      Module_scope.t
      -> Sig_macro_kind.t
      -> Syntax.Macro.t
      -> loc:Loc.t
      -> (Interpreter.Value.t, Typecheck_error.t) Result.t
  ; sig_macros : Sig_macro.t list Loc.Table.t
  ; functor_body_implicits :
      Functor_body_implicit_val.t Functor_body_implicit_key.Table.t
  ; implicit_body_choices : Implicit_body_choice.t Implicit_body_key.Table.t
  (** What the generic check of a toplevel's code chose for its implicit
      arguments, which its specialisations replay. *)
  ; frame_members : Held_members.t Body_site.Table.t
  (** At the [Frame_members] slot of each coroutine literal: the members of the
      implicit parameters around it its frame holds ([Frame_members.t]), as the
      generic check of its code decided. *)
  ; emission_deps : Emission_dep.t Queue.t Canonical_name.Table.t
  ; emission_owners : Canonical_name.t option Stack.t
  ; collecting_emission_deps : Emission_dep.t Queue.t Stack.t
  }

(** [type_env] is given the [t] it is in, not to be forced before it is made. *)
val create
  :  ?first_allocation_id:int
  -> type_env:(t Lazy.t -> Type_env.t)
  -> stamps:Stamp_counter.t
  -> modes:Mode.Id_source.t
  -> const_toplevels:bool
  -> compile_time_c_calls:Compile_time_c_calls.t
  -> Interpreter.t
  -> t

val mark_syntax_errors : t -> unit
val allocation_id : t -> Typed.Allocation.Id.t

(** Reports [error], or, from an instance, mutes it. A [fallback] error is shown
    only if no other of [component] is. The witness is of what reports it: this
    report, the explanation of an error not shown (that of [Already_reported],
    of an alias for [Alias_unresolvable], of the seal for an item its signature
    declares erroneously), or, muted, [Instance_code]. *)
val report
  :  ?component:Component.t
  -> ?once:Once_key.t
  -> ?fallback:bool
  -> t
  -> Typecheck_error.t
  -> Error_sink.Reported.t

(** Uses [check] and the seals of the modules it is in
    ([Seal_check.with_enclosing]): reports the errors of those of the prelude's
    units ([Imports.use_seals]), or, with the prelude checked with the program,
    has them run ([Deferred_seals]). Reporting an error a seal hides with
    ([Hidden_by_signature]) uses it, and one its signature declares erroneously
    is not shown. *)
val use_seals : t -> Seal_check.t -> unit

(** An error of a declaration, which reports it only once. *)
val report_declaration : t -> Typecheck_error.t -> Error_sink.Reported.t

(** When some errors were reported or muted, to [retract] those since. *)
module Mark : sig
  type t
end

val mark : t -> Mark.t

(** The witness of the latest error reported since [since] and kept (its
    explanation, if not shown): muted ones don't count. *)
val reported_since : t -> since:Mark.t -> Error_sink.Reported.t option

(** Drops the errors [f] holds of among those reported or muted since [since]:
    consequences of an error reported instead. *)
val retract : t -> since:Mark.t -> f:(Typecheck_error.t -> bool) -> unit

val report_by
  :  ?fallback:bool
  -> t
  -> Reporter.t
  -> ?once:Once_key.t
  -> Typecheck_error.t
  -> Error_sink.Reported.t

(** A use of a toplevel being checked, in a quote: its error is shown once,
    however many instances of the quoting code have it, and in an expansion,
    only as a fallback (see [Reporter.expansion]). The code using it did not
    check. *)
val report_use
  :  t
  -> Quoted_use.t
  -> Unification_error.t
  -> Error_sink.Reported.t

val errors : t -> Typecheck_error.t list

(** Those [muted], in order, but those not shown. *)
val muted_errors : t -> Typecheck_error.t list

(** Where a witness stood in for an error, in code not abandoned, but its report
    (through what explains it, and what replaced it) was dropped or abandoned,
    with that witness: each a bug of the checker. *)
val dangling_explanations : t -> (Loc.t * Error_sink.Reported.t) list

(** That [reported] stood in for an error (of code of [component], if it may be
    abandoned) other than by reporting it as [Already_reported]: checked by
    [dangling_explanations]. *)
val note_explained
  :  ?component:Component.t
  -> t
  -> loc:Loc.t
  -> Error_sink.Reported.t
  -> unit

(** Adds a function's parameter mode to [parameter_modes]. *)
val add_parameter_mode : t -> Mode.Var.t -> unit

(** [f], checking code [Stag.Code.run] runs, which nothing checks again:
    afterwards, forgets what is kept of the mode variables it makes (their
    [parameter_modes]) and of its type variables (see
    [Type_env.forgetting_new_variables]). *)
val checking_run_code
  :  t
  -> owner:Typed.Ident.Owner.t
  -> id:(unit -> Type.Id.t)
  -> f:(unit -> 'a)
  -> 'a

(** Of the binders the current check makes and gives infos: the innermost
    [checking_run_code]'s, whose code's binders it owns, or the program's. *)
val owner : t -> Typed.Ident.Owner.t

(** [mode], as the code [checking_run_code] checks uses it. Once the program is
    checked (when the check begins, no toplevel is being checked or unfinished),
    a mode variable made before, of the program, is used through a snapshot of
    it (one per check, see [Mode.Var.snapshot]), so that the check neither
    changes the program nor is kept alive by it; unless its bounds may still
    change, when the check must constrain it. A snapshot has the bounds of its
    variable but not its edges to others: what the program runs with is the
    least solution of its constraints, each variable at its lower bound, which
    the checked program does not change, and which satisfies whatever the check
    requires of a variable's upper bound exactly when the snapshot does; what it
    requires of a lower bound (that a value be at least a mode) it requires of
    the snapshot only, which is conservative. While the program is being checked
    (a [Stag.Code.run] in a toplevel splice), later toplevels may still
    constrain its variables, so the check constrains them directly. *)
val outer_mode : t -> Binding.t -> Binding.t

(** [ty] with each of its mode variables as [outer_mode] uses it. *)
val outer_type : t -> Type.ty -> Type.ty

(** [shape] with each of its mode variables as [outer_mode] uses it. *)
val outer_shape : t -> Mode_shape.t -> Mode_shape.t

(** Runs [f], then forgets the errors and warnings it reported but those
    [report_declaration]'s, returning the errors. The witnesses of those it
    forgets are dropped (see [dangling_explanations]). *)
val isolated : t -> f:(unit -> 'a) -> 'a * Typecheck_error.t list

(** Reports a warning, shown by [warnings] as [report_by]'s errors are by
    [errors]. *)
val warn : t -> Reporter.t -> ?once:Once_key.t -> Typecheck_error.t -> unit

val warnings : t -> Typecheck_error.t list
val fresh_ident : t -> string -> Typed.Ident.t
val fresh_toplevel_ident : t -> Canonical_name.t -> Typed.Toplevel_ident.t
val find_toplevel : t -> Canonical_name.t -> Toplevel_binding.t option
val toplevel : t -> Canonical_name.t -> Toplevel_binding.t

(** Of a toplevel's ident. *)
val toplevel_of_ident : t -> Typed.Toplevel_ident.t -> Toplevel_binding.t

(** Sets [ident]'s info. *)
val add_info : t -> Typed.Ident.t -> ty:Type.ty -> level:int -> unit

(** Generated code's binders keep their idents, made without infos, and get them
    here. *)
val bind : t -> Source.Binder.t -> Type.ty -> level:int -> Typed.Ident.t

(** Records the mode [ident], bound by a local binder, binds at. *)
val set_mode : t -> Typed.Ident.t -> Mode.Var.t -> unit

(** Records a local embedded by a toplevel splice's code, at its fixed type and
    pre-lifting binding mode. *)
val record_embedded
  :  t
  -> Typed.Ident.t
  -> ty:Type.ty
  -> mode:Mode.Const.t
  -> unit

(** Values a toplevel splice's code embedded in its code. *)
val embedded : t -> Typed.Ident.t -> Embedded.t option

val is_mutable : t -> Typed.Binder.t -> bool

(** Raised where code run at compile time by a declaration splice uses a
    toplevel whose checking was underway before the splice began, directly or
    through toplevels in its component, so it is left to be forced again. *)
exception Uses_unfinished

(** Evaluates at compile time, reflecting on the program's types as [viewpoint]
    sees them (abstract types of the seals it is outside of have no
    declaration). Why reflection failed, eg. a cycle, is the error of the
    evaluation. *)
val at_compile_time
  :  t
  -> viewpoint:Module_scope.t
  -> (reflect:Reflector.t -> ('a, Error.t) Result.t)
  -> loc:Loc.t
  -> error:(Error.t -> Typecheck_error.t)
  -> ('a, Typecheck_error.t) Result.t

(** Sets [import] here and in [type_env], and records the declarations looked up
    as used ([Imports.record_use]), reporting their errors. *)
val set_import : t -> (Module_path.t -> bool) -> unit

(** Triggers lazy import of the prelude unit owning [path], if any. *)
val import_module : t -> Module_path.t -> unit

module Replay_slice : sig
  type t
end

(** The decisions of generic checks owned by this unit, for specialisations
    checked by importers. *)
val replay_slice : t -> own:(Module_path.t -> bool) -> Replay_slice.t

(** Adds a unit of the prelude, as checked in a [t] of its own: its toplevels,
    finished, its declarations, its components, and its errors, and tells
    [interpreter] of its types and components. *)
val add_unit
  :  t
  -> name:string
  -> members:string list
  -> shared:bool
  -> toplevels:(Canonical_name.t * Toplevel_binding.t) list
  -> types:Type_env.Slice.t
  -> implicits:Implicit_entry.Slice.t
  -> replay:Replay_slice.t
  -> type_decls:(Canonical_name.t * Signature.Type_decl.t) list
  -> sccs:(Typed.Scc.t * Typed.Allocation.t list) list
  -> mutable_idents:Typed.Ident.t list
  -> uses:Imports.Uses.t
  -> unit

(** As [Imports.entry]. *)
val imported_entry : t -> Toplevel_binding.t -> Env.Entry.t -> Env.Entry.t

(** [Imports.uses], with the errors reported but those [drop]s, before [errors]
    picks those shown: a check importing them picks those it shows of them with
    its own. *)
val imported_uses : t -> drop:(Typecheck_error.t -> bool) -> Imports.Uses.t

(** Runs [f] with [muted] as [t.muted]. *)
val with_muted : t -> bool -> f:(unit -> 'a) -> 'a

(** [report], even from an instance, whose errors are muted. *)
val report_unmuted
  :  ?once:Once_key.t
  -> t
  -> Typecheck_error.t
  -> Error_sink.Reported.t

(** [Splice_agreement.record], reporting its error even from an instance. *)
val record_splice
  :  ?step:int list
  -> t
  -> viewpoint:Module_scope.t
  -> loc:Loc.t
  -> code:Syntax.Expr.t option
  -> Splice_agreement.Expansion.t
  -> unit

(** [Splice_agreement.record_failure]. *)
val record_splice_failure
  :  ?step:int list
  -> t
  -> viewpoint:Module_scope.t
  -> loc:Loc.t
  -> code:Syntax.Expr.t option
  -> Error_sink.Reported.t
  -> unit

(** [Splice_agreement.body_status]. *)
val splice_body_status
  :  ?step:int list
  -> t
  -> viewpoint:Module_scope.t
  -> loc:Loc.t
  -> code:Syntax.Expr.t option
  -> [ `Expanded | `Failed of Error_sink.Reported.t | `Unchecked ]

(** Fresh [Self] root id for compiled signatures, scoped to this check. *)
val fresh_self_id : t -> int

(** Cached compiled named module types for this check. *)
val find_compiled_module_type : t -> Canonical_name.t -> Compiled_sig.t option

val set_compiled_module_type : t -> Canonical_name.t -> Compiled_sig.t -> unit
val is_compiling_module_type : t -> Canonical_name.t -> bool
val with_compiling_module_type : t -> Canonical_name.t -> f:(unit -> 'a) -> 'a

(** Cached compiled seals for this check, keyed by sealed module path. *)
val find_compiled_seal : t -> Module_path.t -> Compiled_seal.t option

val set_compiled_seal : t -> Module_path.t -> Compiled_seal.t -> unit
val is_compiling_seal : t -> Module_path.t -> bool

(** The errors of the elaboration of the seal of [path], while it is being
    elaborated. *)
val compiling_seal_errors
  :  t
  -> Module_path.t
  -> Typecheck_error.t Queue.t option

(** [f ()], elaborating the seal of [path], whose errors are [errors]. *)
val with_compiling_seal
  :  t
  -> Module_path.t
  -> errors:Typecheck_error.t Queue.t
  -> f:(unit -> 'a)
  -> 'a

(** Declares a signature-declared value directly as a finished
    [Toplevel_binding.t] ([State.Done]) without synthesising or re-typechecking
    stub syntax. *)
val declare_compiled_val
  :  t
  -> Module_scope.t
  -> in_prelude:bool
  -> Compiled_sig.Val.t
  -> unit

(** Uses the seals of the named module type [name] ([use_seals]), which the
    signatures [collecting_module_types] elaborates use. *)
val use_module_type : t -> Canonical_name.t -> unit

(** [f ()], and the named module types it uses ([use_module_type]), in order. *)
val collecting_module_types : t -> f:(unit -> 'a) -> 'a * Canonical_name.t list

(** Records the named module types referenced by the seal or parameter signature
    of [path]. *)
val record_seal_module_types
  :  t
  -> Module_path.t
  -> Canonical_name.t list
  -> unit

(** If any named module type referenced by the seal or parameter signature of
    [path] failed to compile, returns its error witness. *)
val failed_seal_witness : t -> Module_path.t -> Error_sink.Reported.t option

(** [f ()], matching the seal of the module at [path] (or a functor instance's
    signature): recording it as failed if [f] reports an error, muted or not. *)
val matching_seal : t -> Module_path.t -> f:(unit -> 'a) -> 'a

(** An error of the seal of the module at [path], or of a module enclosing it:
    its match's ([matching_seal]), or its signature's ([failed_seal_witness]). *)
val failed_seal : t -> Module_path.t -> Error_sink.Reported.t option

(** Records [toplevel] as declared by the module at [path] (and so by the
    modules enclosing it). *)
val add_module_value : t -> Module_path.t -> Toplevel_binding.t Lazy.t -> unit

(** The values the module at [path] declares, its submodules' included. *)
val module_values : t -> Module_path.t -> Toplevel_binding.t Lazy.t list

(** The innermost check ([checking]) whose component is still being inferred. *)
val innermost_open_check : t -> Scc_frame.t option

(** Registers the callback invoked by [Implicit_env] to lazily register all
    [implicit module] declarations in a module on demand. *)
val set_ensure_module_implicits : t -> (Module_scope.t -> unit) -> unit

(** Ensures all [implicit module] declarations directly in [scope] are
    registered in [t.implicit_store]. *)
val ensure_module_implicits : t -> Module_scope.t -> unit

val set_match_frame_seal
  :  t
  -> (viewpoint:Module_scope.t -> Frame_id.t -> [ `Ready | `Not_ready ])
  -> unit

(** Matches the seal that seals [frame], if not yet matched: of the module it is
    of, or of the functor instance it is of. Its record ([Frames.find_sealed])
    is then there, unless the seal failed. [`Not_ready] if the module's values
    are not all inferred yet (some are in the recursive component being
    checked): matching it now would see types not yet generalised, so it is left
    to its turn. *)
val match_frame_seal
  :  t
  -> viewpoint:Module_scope.t
  -> Frame_id.t
  -> [ `Ready | `Not_ready ]

(** Registers the callback that evaluates a signature splice [include .~e] at
    compile time. *)
val set_evaluate_sig_splice
  :  t
  -> (Module_scope.t
      -> Syntax.Expr.t
      -> loc:Loc.t
      -> (Syntax.Module_type.Item.t list, Typecheck_error.t) Result.t)
  -> unit

(** Evaluates a signature splice [include .~expr] in [scope] at [loc], caching
    per [(expr, scope)] and detecting cycles. *)
val evaluate_sig_splice
  :  t
  -> Module_scope.t
  -> Syntax.Expr.t
  -> loc:Loc.t
  -> (Syntax.Module_type.Item.t list, Typecheck_error.t) Result.t

(** Registers the callback that evaluates a signature macro function at compile
    time. *)
val set_evaluate_sig_macro_fn
  :  t
  -> (Module_scope.t
      -> Sig_macro_kind.t
      -> Syntax.Macro.t
      -> loc:Loc.t
      -> (Interpreter.Value.t, Typecheck_error.t) Result.t)
  -> unit

(** Evaluates a signature macro function once per [(macro, kind, scope)],
    caching the resulting function value and detecting cycles. *)
val evaluate_sig_macro_fn
  :  t
  -> Module_scope.t
  -> Sig_macro_kind.t
  -> Syntax.Macro.t
  -> loc:Loc.t
  -> (Interpreter.Value.t, Typecheck_error.t) Result.t

(** Applies an evaluated signature macro function to lifted syntax, preserving
    untouched sub-node locations and recording functor splice agreement. *)
val apply_sig_macro
  :  ?step:int list
  -> t
  -> Module_scope.t
  -> Interpreter.Value.t
  -> input_kind:'a Generated_syntax.t
  -> input:'a
  -> loc:Loc.t
  -> agreement_loc:Loc.t option
  -> code:Syntax.Expr.t
  -> relocate_origin:Syntax.Module_type.Item.t list
  -> (Syntax.Module_type.Item.t list, Typecheck_error.t) Result.t

(** Registers a memoised specialised toplevel [tl] under [key] and in
    [t.toplevels] + [t.pending_specializations]. *)
val add_implicit_specialization
  :  t
  -> Implicit_spec_key.t
  -> Toplevel_binding.t
  -> unit

(** Allocates a fresh numeric id for a compiler-synthesised [Free]/[Copy] module
    name. *)
val fresh_synth_id : t -> int

(** Adds a toplevel the checker makes, checked on demand as one written. *)
val add_toplevel : t -> Toplevel_binding.t -> unit

(** Registers a compiler-synthesised toplevel and its builder in [t.toplevels]
    and [t.synth_builders]. *)
val add_synth_toplevel : t -> Toplevel_binding.t -> Synth_builder.t -> unit

(** Runs [f] with incremented [specialize_depth] (restored on exit). *)
val with_specialize_depth : t -> f:(int -> 'a) -> 'a

(** Records a functor body's resolution of an implicit parameter at [key]. *)
val record_functor_body_implicit
  :  t
  -> Functor_body_implicit_key.t
  -> Functor_body_implicit_val.resolved
  -> unit

(** Looks up a functor body's unique resolution for [key], if consistent. *)
val find_functor_body_implicit
  :  t
  -> Functor_body_implicit_key.t
  -> Functor_body_implicit_val.resolved option

(** Records what the generic check of a toplevel's code chose at [key]. *)
val record_implicit_body_choice
  :  t
  -> Implicit_body_key.t
  -> Implicit_body_choice.t
  -> unit

(** An unsuccessful choice carries its diagnostic. A missing entry means the
    generic check did not visit this site. *)
val find_implicit_body_choice
  :  t
  -> Implicit_body_key.t
  -> Implicit_body_choice.t option

(** Records the [Frame_members.t] the generic check of the code at [key]
    decided. *)
val record_frame_members : t -> Body_site.t -> Held_members.t -> unit

val find_frame_members : t -> Body_site.t -> Held_members.t option

(** Runs [f] with [owner] as the active emission owner ([Some cn] while checking
    a specialization or synthesized toplevel, [None] while checking a regular
    module declaration). *)
val with_emission_owner : t -> Canonical_name.t option -> f:(unit -> 'a) -> 'a

(** Records [dep] directly on [owner]'s emission dependency list. *)
val add_emission_dep : t -> owner:Canonical_name.t -> Emission_dep.t -> unit

(** Records [dep] on the active emission owner, or on [viewpoint] when no
    specialization/synth owner is active. *)
val demand_emission_dep
  :  t
  -> viewpoint:Module_scope.t
  -> Emission_dep.t
  -> unit

(** Runs [f] and returns its result along with all [Emission_dep.t] values
    demanded during [f], in demand order. *)
val collect_emission_deps : t -> f:(unit -> 'a) -> 'a * Emission_dep.t list

val find_emission_deps : t -> Canonical_name.t -> Emission_dep.t Queue.t option
