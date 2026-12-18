open! Import

val of_lower
  :  Eval_lower.t
  -> ?state:Runtime_state.t
  -> ?freestanding:bool
  -> ?runtime_codegen:Runtime_codegen.t
  -> toplevels:Typed.Toplevel_ident.t list
  -> ?extra_exprs:(string * Typed.Expr.t) list
  -> unit
  -> Program.t Or_error.t

(** The [main] of a binary run by the host of [stag test -compiled] or
    [stag bench -compiled], over the protocol of [c_runtime/stag_harness.c],
    instead of the program's own. *)
module Harness : sig
  module Exceptions : sig
    type t = (Canonical_name.t * [ `Integer | `Other ]) Int.Map.t
  end

  module Bench_session : sig
    type t =
      { param : (Typed.Ident.t * Typed.Expr.t) option
      (** The parameter bound in [body], and its argument. *)
      ; body : Typed.Expr.t
      }
  end

  type t =
    | Expect_tests of Typed.Expr.t list
    (** Each test, and each [[%expect]] in them, is between markers. *)
    | Bench_server of Bench_session.t list
    (** A server of sessions, each running batches of iterations of a body. *)
end

(** As [of_lower], with [harness] as the entry point, and the [[%expect]]s
    lowered, by the index their markers name, and static exception names by
    runtime id. *)
val with_harness
  :  Eval_lower.t
  -> ?state:Runtime_state.t
  -> ?runtime_codegen:Runtime_codegen.t
  -> toplevels:Typed.Toplevel_ident.t list
  -> Harness.t
  -> (Program.t * string Located.t list * Harness.Exceptions.t) Or_error.t

(** Lowering code [Stag.Code.run] runs in a program compiled with
    [runtime_codegen], each into a module linked against the program. *)
module Jit : sig
  type t

  (** What one shared object of a module defines; it names the rest. *)
  module Object : sig
    type t =
      { fns : Fn_id.Set.t
      ; statics : Static_id.Set.t
      ; globals : Global_id.Set.t
      ; first_exn : int
      ; exn_names : string array
      (** Defines the exception names [first_exn, first_exn + length exn_names). *)
      ; program : Program.t
      (** What it defines and everything that names, which it declares: never
          anything freed, so its size doesn't grow with the code run before. *)
      }
    [@@deriving sexp_of]
  end

  (** What [add] lowered, split into two objects: [run_object], the run's own
      functions and globals (those [Eval_lower] made for [add]'s [run_owner]),
      its entry and owner cell, which are unloaded once the run's owner is freed
      ([free]); and [program_object], the rest (toplevels' specialisations,
      memoised apply chains, every static, exception name and other global),
      kept for good, which names nothing of the run object. *)
  module Poly_capture = Lower_ctx.Poly_capture

  module Module : sig
    type t =
      { id : int (** Unique to the module. *)
      ; program_object : Object.t option (** [None] if it would be empty. *)
      ; run_object : Object.t
      ; entry : Fn_id.t
      (** Writes the code's result to its first argument [dst] (with its second
          argument holding the captured locals block from
          [stag_code_erase_run]). *)
      ; owner_cell : Global_id.t
      (** Of the run object: a word holding the address of its owner handle,
          which its functions hold in a shadow slot and its closures and partial
          applications in a pointer word. *)
      ; poly_captures : int list
      (** The run-owned [poly_id]s added while lowering [run_object], removed by
          [free]. *)
      ; seal_delta : string
      (** Incremental [(caller_vp_id, code_vp_id, ty_id)] entries (12 bytes
          each, little-endian) for viewpoints/types newly interned by this
          module. *)
      }
  end

  (** Lowers the program exactly as [of_lower] (or [with_harness] if [harness])
      with [runtime_codegen] did, then verifies it. *)
  val create
    :  Eval_lower.t
    -> state:Runtime_state.t
    -> toplevels:Typed.Toplevel_ident.t list
    -> ?extra_exprs:(string * Typed.Expr.t) list
    -> ?harness:Harness.t
    -> Runtime_codegen.t
    -> t Or_error.t

  (** As [of_lower] lowered it. *)
  val program : t -> Program.t

  (** Whether a previous lowering or loading failure left the session unable to
      accept further additions. *)
  val is_broken : t -> bool

  (** The type run site [site] (as passed to [Runtime_fn.Jit_run]) runs code at. *)
  val run_site_ty : t -> int -> Type.ty option

  (** The static blocks of refs, which compiled code refers to. *)
  val decl_refs : t -> (Static_id.t * Decl_ref.t) list

  (** The static blocks of annotations, which compiled code refers to. *)
  val annots : t -> (Static_id.t * Syntax.Annot.t) list

  (** The static blocks of [Stag.Type.t] values, which compiled code refers to. *)
  val type_vals : t -> (Static_id.t * Syntax.Type_expr.t) list

  (** Viewpoint path recorded for [vp_id]. *)
  val vp_path : t -> int -> Module_path.t option

  (** Sealed type recorded for [ty_id] ([Code_wire.Tags.no_sealed_ty] for none:
      [None]). *)
  val sealed_ty : t -> int -> Type.ty option

  (** Polymorphic local captured by a quote, recorded for [poly_id]. *)
  val poly_capture : t -> int -> Poly_capture.t option

  (** How many types [run_site_ty], [vp_path] and [sealed_ty] hold in all: what
      compiling code adds to them is kept for the program's life. *)
  val type_table_entries : t -> int

  module Static_bufs = Static_bufs

  module Run : sig
    type t

    val module_ : t -> Module.t
  end

  (** Lowers a module whose entry runs the given expression, given the block
      [stag_code_erase_run] returns for code of [num_refs] references. The
      static buffers its run object's call sites
      ([Compiled.Static_buf_site.Run]) have are [static_bufs]'s, which holds
      those of the code [unit_] was compiled from: empty the first time, the
      same again when the code is compiled again after its module is unloaded,
      so they live on with the program.

      Verification precedes splitting. Its input includes the host and the
      definitions of all live objects. Previously loaded program objects can be
      named directly; earlier run objects can be called only through their
      owner-holding closures, never via a link-time reference. [free] removes
      those definitions from subsequent verification.

      [check] validates the bindings before lowering. Errors before lowering
      mutates the program (such as [check] failures) abort the addition and
      leave the session ready for further additions. Only a successful [load]
      commits the addition, returning a session-bound run handle. Failure during
      lowering or loading aborts the addition and prevents further additions:
      the loader may already have registered permanent program statics. *)
  val add
    :  ?bindings:(Typed.Ident.t * Type.ty) list
    -> ?poly_bindings:Eval_lower.Poly_binding.t list
    -> ?level:int
    -> ?check:(Compiled.Expr_unit.t -> unit Or_error.t)
    -> t
    -> Typed.Expr.t
    -> num_refs:int
    -> static_bufs:Static_bufs.t
    -> load:(Module.t -> 'a Or_error.t)
    -> (Run.t * 'a) Or_error.t

  (** After successful unload, remove the run's functions and globals and
      release precisely its evaluator owner. A handle may be freed only once, in
      the session that created it. *)
  val free : t -> Run.t -> unit

  module For_testing : sig
    val not_linkable
      :  t
      -> run_fns:Fn_id.Set.t
      -> run_globals:Global_id.Set.t
      -> from:[ `Run | `Program ]
      -> Name.t
      -> bool

    val verifier_live_fns : t -> Fn_id.Set.t
    val verifier_analyses_performed : t -> int
  end
end
