open! Import

(** An evaluator of typed programs, as the typechecker and driver use it. Its
    errors are [Runtime_error]s: of kind [Reached_error] on code that did not
    check ([Typed.Expr.Desc.Error]). *)
module type Value = sig
  type t [@@deriving sexp_of]

  (** As stag syntax, eg. [C (1, `A)], for messages. If longer than
      [max_length], it is cut there and followed by [...]. *)
  val to_string_hum : ?max_length:int -> t -> string

  val type_id : t Type_equal.Id.t

  (** Whether [a] and [b] are the same value: immutable data (scalars, strings,
      tuples, records, constructors, boxes, types, refs) structurally, the full
      paths it holds (of constructors, record types, ...) the same by
      [same_name a_name b_name], and anything else (pointers and arrays, whose
      contents may change, functions and code) only if it is the same object.
      Functions made separately differ even when they would behave the same. *)
  val same
    :  t
    -> t
    -> same_name:(Module_path.t -> Module_path.t -> bool)
    -> bool

  (** The syntax [t] represents as a value of the [Prelude]'s type of it
      ([Stag.Expr.t] etc.), as [Syntax_value_intf.S.of_value]. *)
  val to_syntax : 'a Generated_syntax.t -> t -> loc:Loc.t -> 'a Or_error.t
end

module type S = sig
  module Value : Value

  type t

  (** Names [t], to recover it from an [Interpreter.t]. *)
  val type_id : t Type_equal.Id.t

  (** [stamps] should be the counter that made the idents of the programs
      evaluated, so idents minted while evaluating are distinct from theirs. *)
  val create : stamps:Stamp_counter.t -> unit -> t

  (** Where prims print to, stdout by default. *)
  val set_output : t -> (string -> unit) -> unit

  (** The program's arguments, without its name, as [argv ()] returns them: none
      by default. *)
  val set_argv : t -> string list -> unit

  val with_input : t -> In_channel.t -> f:(unit -> 'a) @ local -> 'a

  (** Runs [f] with prims printing to [output], then restores the previous. *)
  val with_output : t -> (string -> unit) -> f:(unit -> 'a) @ local -> 'a

  (** Evaluation from now on, until [set_limits] again, is bounded by [limits],
      counted from now: one budget shared by everything evaluated meanwhile, eg.
      every toplevel splice of every program checked with [t]. Building and
      instantiating code takes a step per node. Evaluation is unlimited until
      [set_limits] is first called.

      Toplevels are evaluated at most once, so those evaluated while one budget
      is in force are not evaluated, nor charged, again under the next. *)
  val set_limits : t -> Limits.t -> unit

  (** How [Stag.Code.run] checks the code it runs anew at the type it is run at
      and the level it runs at, as a toplevel splice's code is, so that each
      piece of code spliced into it gets its own instance. The binders of the
      code given must be fresh. *)
  val set_check_code
    :  t
    -> (Run_code.t -> ty:Type.ty option -> level:int -> Typed.Expr.t Or_error.t)
    -> unit

  (** Module-seal queries used by [Stag.Code.erase] to preserve [In_viewpoint]
      opaquely across seal boundaries. *)
  val set_viewpoint_seal : t -> Viewpoint_seal.t -> unit

  (** Source of fresh [Type.Id.t]s for synthetic types the interpreter builds
      (eg. when instantiating polymorphic captures), shared with the
      typechecker's [Fresh.t] so ids stay in [[0, Id_pair.max_id]] and disjoint
      across prelude units and the program. *)
  val set_fresh_type_id : t -> (unit -> Type.Id.t) -> unit

  (** The program's frame types ([Frames.t]), which the checker records as it
      checks coroutine literals and seals, for laying frames out. *)
  val set_frames : t -> Frames.t -> unit

  (** Registers the checked type declaration [decl] under its canonical [name]
      ([decl.name] is the short name). Builtin types ([int], [bool], [string],
      [char], [unit], [exn], [ptr], [<error>]) are not pushed. Each canonical
      name is pushed at most once, when its declaration is checked: non-splice
      declarations reachable from an SCC or evaluated expression before it runs,
      and declarations involving splices when their definitions are checked
      (which may also happen re-entrantly during [run] or [splice], eg. via
      [reflect]). *)
  val add_type_decl
    :  t
    -> name:Canonical_name.t
    -> decl:Signature.Type_decl.t
    -> unit

  (** Queues [scc], with the mode-inferred [allocations] of its sites. Its
      toplevels are evaluated by [eval_toplevel], or earlier when first used,
      eg. by a toplevel splice: each at most once, and the component's functions
      are bound when any member is. *)
  val add_scc : t -> Typed.Scc.t -> allocations:Typed.Allocation.t list -> unit

  (** Evaluates the toplevel splice [code], at [level] in an empty env, to code,
      binding the values it embeds globally. Returns that code with fresh
      binders and the free variables outside its quotes replaced by [entry].
      Instantiating takes a step per node, which stands for inferring the code
      too, so code too large to infer within the budget is an error.

      It runs at compile time: [Stag.Type.decl] is [reflect] of the canonical
      name of the type, which it is a runtime error to call otherwise. *)
  val splice
    :  t
    -> code:Typed.Expr.t
    -> owner:Typed.Ident.Owner.t
    -> level:int
    -> viewpoint:Module_path.t
    -> entry:(string -> (Typed.Var_ref.t * Syntax.Decl_name.View.t list) option)
    -> reflect:Reflector.t
    -> (Typed.Expr.t * Captures.t) Or_error.t

  (** Evaluates [expr] at compile time, as [splice], at [level] in an empty env,
      eg. a declaration splice's expression. *)
  val run
    :  t
    -> ?viewpoint:Module_path.t
    -> Typed.Expr.t
    -> level:int
    -> reflect:Reflector.t
    -> Value.t Or_error.t

  (** Applies an already-evaluated compile-time function [fn] directly to a
      lifted syntax value [input] of kind [input_kind], decoding its result as
      [output_kind], without building intermediate [Syntax.Expr.t] ASTs or
      re-typechecking per item. *)
  val apply_syntax
    :  t
    -> ?viewpoint:Module_path.t
    -> Value.t
    -> input_kind:'a Generated_syntax.t
    -> input:'a
    -> output_kind:'b Generated_syntax.t
    -> loc:Loc.t
    -> reflect:Reflector.t
    -> 'b Or_error.t

  (** Evaluates the test's body, after the program's toplevels, calling
      [on_expect] at each [[%expect]] it reaches. *)
  val run_expect_test
    :  t
    -> Typed.Expect_test.t
    -> on_expect:(string Located.t -> unit)
    -> unit Or_error.t

  (** Evaluates [expr] at runtime (level 0), after the program's toplevels, in
      an env of [bindings], eg. the body of a [let%bench]. *)
  val eval_expr
    :  ?bindings:(Typed.Ident.t * Value.t) list
    -> t
    -> Typed.Expr.t
    -> Value.t Or_error.t

  (** Evaluates the toplevel [ident], of a component queued, unless it already
      is. *)
  val eval_toplevel : t -> ident:Typed.Toplevel_ident.t -> unit Or_error.t

  (** The value of a toplevel, once evaluated. *)
  val find : t -> ident:Typed.Ident.t -> Value.t Or_error.t
end
