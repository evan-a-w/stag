open! Import

val of_lower
  :  Eval_lower.t
  -> ?state:Runtime_state.t
  -> ?freestanding:bool
  -> ?runtime_codegen:Runtime_codegen.t
  -> toplevels:Typed.Ident.t list
  -> ?extra_exprs:(string * Typed.Expr.t) list
  -> unit
  -> Program.t Or_error.t

(** The [main] of a binary run by the host of [stag test -compiled] or
    [stag bench -compiled], over the protocol of [c_runtime/stag_harness.c],
    instead of the program's own. *)
module Harness : sig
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
    lowered, by the index their markers name. *)
val with_harness
  :  Eval_lower.t
  -> ?state:Runtime_state.t
  -> ?runtime_codegen:Runtime_codegen.t
  -> toplevels:Typed.Ident.t list
  -> Harness.t
  -> (Program.t * string Located.t list) Or_error.t

(** Lowering code [Stag.Code.run] runs in a program compiled with
    [runtime_codegen], each into a module linked against the program. *)
module Jit : sig
  type t

  (** What [add] lowered. [program] is the program's and every module's so far:
      only its functions, statics, globals and exception names from [first_fn],
      [first_static], [first_global] and [first_exn] on are new, the rest are
      defined by the program or an earlier module. *)
  module Module : sig
    type t =
      { program : Program.t
      ; first_fn : int
      ; first_static : int
      ; first_global : int
      ; first_exn : int
      ; entry : Fn_id.t
      (** Writes the code's result to its two arguments, [dst_s] and [dst_p]. *)
      ; seal_delta : string
      (** Incremental [(caller_vp_id, code_vp_id, ty_id)] entries (12 bytes
          each, little-endian) for viewpoints/types newly interned by this
          module. *)
      }
  end

  (** Lowers the program exactly as [of_lower] (or [with_harness] if [harness])
      with [runtime_codegen] did, to know the ids of what it lowered. *)
  val create
    :  Eval_lower.t
    -> state:Runtime_state.t
    -> toplevels:Typed.Ident.t list
    -> ?extra_exprs:(string * Typed.Expr.t) list
    -> ?harness:Harness.t
    -> Runtime_codegen.t
    -> t Or_error.t

  (** As [of_lower] lowered it. *)
  val program : t -> Program.t

  (** The type run site [site] (as passed to [Runtime_fn.Jit_run]) runs code at. *)
  val run_site_ty : t -> int -> Type.ty option

  (** The type of the value captured with the type id [id] (of
      [Runtime_fn.Quote_build_captured]). *)
  val capture_ty : t -> int -> (Type.ty * Stag_eval.Captures.Modes.t) option

  (** The static blocks of refs, which compiled code refers to. *)
  val decl_refs : t -> (Static_id.t * Decl_ref.t) list

  (** The static blocks of annotations, which compiled code refers to. *)
  val annots : t -> (Static_id.t * Syntax.Annot.t) list

  (** The static blocks of [Stag.Type.t] values, which compiled code refers to. *)
  val type_vals : t -> (Static_id.t * Syntax.Type_expr.t) list

  (** Viewpoint path recorded for [vp_id]. *)
  val vp_path : t -> int -> Module_path.t option

  (** Sealed type recorded for [ty_id] ([ty_id >= 1]; [0] means [None]). *)
  val sealed_ty : t -> int -> Type.ty option

  (** Lowers a module whose entry runs [unit_]. If it fails, [t] is not usable
      anymore. *)
  val add : t -> Compiled.Expr_unit.t -> Module.t Or_error.t
end
