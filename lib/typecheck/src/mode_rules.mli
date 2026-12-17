open! Import

(** The mode rules of expressions. Each checks a subexpression against the mode
    it is expected at, and relates that to the mode its value is part of (or is
    only evaluated for). *)

(** An allocation site, of the mode given. *)
module Site : sig
  module Position : sig
    type t =
      | Here (** Its mode is relative to the current region. *)
      | Exclaved
      (** In [exclave_], so its mode is relative to the caller's region. *)
      | Caller
      (** Made by the caller of its function, as the result of the call: the
          closure of a partial application. *)
    [@@deriving sexp_of]
  end

  type t =
    { loc : Loc.t
    ; kind : Typed.Allocation.Kind.t
    ; mode : Mode.Var.t
    ; position : Position.t
    }
  [@@deriving sexp_of]
end

module Ctx : sig
  type t

  (** [holds] reports a constraint that doesn't hold, returning whether it did;
      [report], an annotation that is invalid. [allocated] is told of each
      allocation site checked, and names it if it is in run time code. [locks]
      are those the expression checked is under. *)
  val create
    :  modes:Mode.Id_source.t
    -> rank:int
    -> holds:(loc:Loc.t -> (unit, Mode.Error.t) Result.t -> bool)
    -> crossing:(Type.ty -> Mode.Crossing.t)
    -> report:(Typecheck_error.t -> unit)
    -> allocated:(Site.t -> Typed.Allocation.Id.t option)
    -> locks:Env.Lock.t list
    -> t
end

(** The mode an expression's value is checked against: what is evaluated for the
    value is at most it. It knows whether the expression is in tail position,
    and whether [stack_] applies to it. A subexpression that is the whole value
    is checked at the same [Expected.t]. *)
module Expected : sig
  type t

  (** Of a value unrelated to any other: a toplevel's, a test's, or what is only
      checked for its errors. *)
  val fresh : Ctx.t -> t

  (** The value of the body of a [let] or [match]: in tail position if it is,
      but not what [stack_] applies to. *)
  val whole : t -> t

  (** Of code in a quote, and its mode, the mode of the code type: whether it is
      in tail position is decided where it is spliced. *)
  val quoted : Ctx.t -> t * Mode.Var.t

  (** [e [@nontail]]. *)
  val nontail : t -> t

  (** What the value is at most. *)
  val mode : t -> Mode.Var.t
end

(** A mode on an arrow: of an argument, a result or a partial application. *)
val arrow_mode : Ctx.t -> Mode.Var.t

(** What the cell of a pointer of a type not yet known may hold. *)
val fresh_held : Ctx.t -> Mode_arg.t

(** Its value is at least [stage], e.g. as computing it runs code. *)
val runs
  :  Ctx.t
  -> Expected.t
  -> Mode.Stage.t
  -> loc:Loc.t
  -> why:string
  -> unit

(** A subexpression only evaluated for the value, not part of it, at a mode of
    [inner] (by default the [Ctx.t]): returns its mode. *)
val evaluate
  :  ?inner:Ctx.t
  -> Ctx.t
  -> Expected.t
  -> loc:Loc.t
  -> why:string
  -> (Expected.t -> 'a)
  -> 'a * Mode.Var.t

(** As [evaluate], with the modes of the value's components, if known: a value
    bound or matched on. *)
val evaluate_shaped
  :  ?inner:Ctx.t
  -> Ctx.t
  -> Expected.t
  -> loc:Loc.t
  -> why:string
  -> (Expected.t -> 'a)
  -> 'a * Mode_shape.t

(** A fresh mode fixed to the annotation on the axes it names. *)
val annotated
  :  ?why:(string -> string)
  -> Ctx.t
  -> Syntax.Mode_expr.t option
  -> var:(Syntax.Mode_expr.Var_name.t -> loc:Loc.t -> Mode.Var.t)
  -> Mode.Var.t

(** A fresh mode fixed to the signature modality on stage, provenance, locality
    ([Global]) and access. *)
val annotated_sig
  :  ?why:(string -> string)
  -> Ctx.t
  -> stage:Mode.Stage.t
  -> provenance:Mode.Provenance.t
  -> access:Mode.Access.t
  -> loc:Loc.t
  -> Mode.Var.t

(** [e @ annot]: with a mode, [e] is checked at a mode of its own that the
    annotation bounds, if it checks. *)
val annotated_use
  :  ?why:(string -> string)
  -> Ctx.t
  -> Expected.t
  -> annot:Syntax.Mode_expr.t option
  -> var:(Syntax.Mode_expr.Var_name.t -> loc:Loc.t -> Mode.Var.t)
  -> loc:Loc.t
  -> (Expected.t -> (Typed.Expr.t, 'e) Result.t)
  -> (Typed.Expr.t, 'e) Result.t

(** Like [annotated_use], bounding by a compiled signature's modality. *)
val annotated_sig_use
  :  ?why:(string -> string)
  -> Ctx.t
  -> Expected.t
  -> sig_mode:(Mode.Stage.t * Mode.Provenance.t * Mode.Access.t * Loc.t) option
  -> loc:Loc.t
  -> (Expected.t -> (Typed.Expr.t, 'e) Result.t)
  -> (Typed.Expr.t, 'e) Result.t

(** [value] may be stored in a [let mut] whose values are of mode [held] ([ty]
    crossing as its type does); [why] is given [name]. *)
val initializes
  :  ?ty:Type.ty
  -> ?why:(string -> string)
  -> Ctx.t
  -> value:Mode.Var.t
  -> held:Mode.Var.t
  -> name:string
  -> loc:Loc.t
  -> unit

(** A part of a block being built, held by it through the modality, of [ty] (by
    default its type). *)
val part
  :  ?ty:Type.ty
  -> Ctx.t
  -> Expected.t
  -> Modality.t
  -> (Expected.t -> Typed.Expr.t)
  -> Typed.Expr.t

(** The parts of a by-value value being built (a tuple, record or constructor
    argument), each held through a modality. Where the modes of the value's
    components are wanted, each part is at a mode of its own. *)
module Parts : sig
  type t

  val create : Ctx.t -> Expected.t -> t

  (** Of [ty] (by default its type). *)
  val part
    :  ?ty:Type.ty
    -> t
    -> Mode_shape.Step.t
    -> Modality.t
    -> (Expected.t -> Typed.Expr.t)
    -> Typed.Expr.t

  (** Once each part is checked: the value is made of them. *)
  val finish : t -> unit
end

(** The cases of a [match]: its value is one of theirs, so each of its
    components is the join of theirs. *)
module Arms : sig
  type t

  val create : Ctx.t -> Expected.t -> t

  (** Where a case's body is checked. *)
  val arm : t -> Expected.t

  (** Once each case is checked. *)
  val finish : t -> loc:Loc.t -> unit
end

(** Reads a part of a block, checked at the mode given: the value is the part,
    through the modality it returns, or the component at the step, if its mode
    is known. *)
val project
  :  Ctx.t
  -> Expected.t
  -> loc:Loc.t
  -> why:string
  -> (Expected.t -> 'a * Modality.t * Mode_shape.Step.t option)
  -> 'a

(** The mode of a variable: only these make one. *)
module Binding : sig
  type t = Binding.t [@@deriving sexp_of]

  (** As [Mode.Var.snapshot]. *)
  val snapshot : Mode.Id_source.t -> t -> t

  (** Bound by [let x @ annot = e], [e] being of [mode]: the annotation's, on
      the axes it names, else [e]'s. *)
  val value
    :  Ctx.t
    -> Mode.Var.t
    -> Syntax.Mode_expr.t option
    -> var:(Syntax.Mode_expr.Var_name.t -> loc:Loc.t -> Mode.Var.t)
    -> t

  (** A function, of its closure's mode. *)
  val closure : Mode.Var.t -> t

  (** A non-function in its own definition, being checked at [Expected.t]: at
      least its value, which isn't known yet. *)
  val defining : Ctx.t -> Expected.t -> name:string -> loc:Loc.t -> t

  (** A [let mut] initialized by a value of mode [value] ([ty] crossing as its
      type does): its cell, and the values it holds. *)
  val mutable_
    :  ?ty:Type.ty
    -> Ctx.t
    -> value:Mode.Var.t
    -> Syntax.Mode_expr.t option
    -> var:(Syntax.Mode_expr.Var_name.t -> loc:Loc.t -> Mode.Var.t)
    -> name:string
    -> loc:Loc.t
    -> t * t

  (** Bound by a pattern to the part of a block at the end of the path, or to
      any of the parts at the paths of an or-pattern's alternatives (at the join
      of their modes): with the modes of its own components, if known. *)
  val component
    :  Ctx.t
    -> Mode_shape.t
    -> Mode_shape.Path.t Nonempty_list.t
    -> loc:Loc.t
    -> t * Mode_shape.t option

  (** A local lifted into code, bound at [Mode.Const.t] where the code was made:
      [global const static], preserving its [access]. *)
  val lifted : Ctx.t -> Mode.Const.t -> name:string -> loc:Loc.t -> t

  (** A toplevel being checked, used where its mode isn't known yet. *)
  val being_checked : Ctx.t -> name:string -> loc:Loc.t -> t
end

(** Of a raised exception, matched on. *)
val raised : Ctx.t -> loc:Loc.t -> Mode.Var.t

(** Allocation sites: [stack_] applies to those the value is made of. *)
module Alloc : sig
  (** Each names the site, as [Ctx.create]'s [allocated] does. *)

  (** A closure of the mode given. *)
  val closure
    :  Ctx.t
    -> Expected.t
    -> loc:Loc.t
    -> (Mode.Var.t -> 'a)
    -> 'a * Typed.Allocation.Id.t option

  (** A first-class module package allocated at [loc], of the mode passed to
      [f]. *)
  val package
    :  Ctx.t
    -> Expected.t
    -> loc:Loc.t
    -> (Mode.Var.t -> 'a)
    -> 'a * Typed.Allocation.Id.t option

  (** A quote: the mode of its code. *)
  val code
    :  Ctx.t
    -> Expected.t
    -> loc:Loc.t
    -> Mode.Var.t * Typed.Allocation.Id.t option

  (** A [Ptr.make] or [Box.make] application, or a partial application of a
      prim, of the mode given. *)
  val pointer
    :  Ctx.t
    -> Expected.t
    -> loc:Loc.t
    -> kind:Typed.Allocation.Kind.t
    -> Mode.Var.t
    -> Typed.Allocation.Id.t option

  (** What a prim, [Ptr.make] or [Box.make] used as a value (not applied where
      it is named) makes when it is applied: on the heap, as where it is applied
      isn't known. [held] are the modes of what that heap block may hold, each
      with its type if pointer-free values cross; they must be [global]. *)
  val on_heap
    :  ?held:(Arrow_modes.Side.t * Type.ty option) list
    -> Ctx.t
    -> loc:Loc.t
    -> kind:Typed.Allocation.Kind.t
    -> Typed.Allocation.Id.t option

  (** The cell of a [let mut], of the mode given: it outlives what captures it. *)
  val cell : Ctx.t -> loc:Loc.t -> Mode.Var.t -> Typed.Allocation.Id.t option

  (** [stack_ e]: [Error] if [e] allocates nothing. *)
  val stack
    :  Ctx.t
    -> Expected.t
    -> loc:Loc.t
    -> (Expected.t -> Typed.Expr.t)
    -> (Typed.Expr.t, Typed.Expr.t) Result.t
end

module Function : sig
  (** The [curry] of the arrow of a function's last parameter: its result is a
      value it returns, not the closure of a partial application. A function
      whose body is a [fun] is one function of the parameters of both, so its
      last arrow is not one. *)
  val result_curry : Ctx.t -> loc:Loc.t -> Mode.Var.t

  (** The closures of partial applications hold what the function captures and
      the arguments given so far. Their sites, as [Typed.Expr.Made.partials]. *)
  val partial_applications
    :  Ctx.t
    -> closure:Mode.Var.t
    -> arg_modes:Mode.Var.t list
    -> partial_modes:Mode.Var.t list
    -> loc:Loc.t
    -> Typed.Allocation.Id.t list

  (** A parameter in the body, passed at [arg_mode]: the body is a region of its
      own. *)
  val param
    :  Ctx.t
    -> arg_mode:Mode.Var.t
    -> name:string
    -> loc:Loc.t
    -> Binding.t

  (** The body, of type [ty], returned at [res_mode]. *)
  val body
    :  Ctx.t
    -> res_mode:Mode.Var.t
    -> ty:Type.ty
    -> (Expected.t -> Typed.Expr.t)
    -> Typed.Expr.t
end

(** Coroutine literals, [yield] and [yield_from]. *)
module Coroutine : sig
  (** A coroutine literal's frame, of the mode given to [f], as its closure
      lock: the value is the frame, unboxed, so it is at least as local and
      nonportable as what it captures. *)
  val frame : Ctx.t -> Expected.t -> loc:Loc.t -> (Mode.Var.t -> 'a) -> 'a

  (** A literal's parameter, bound by the first resume's argument of mode
      [arg_mode]. *)
  val param : Ctx.t -> arg_mode:Mode.Var.t -> loc:Loc.t -> Mode.Var.t

  (** The body, of type [ty], returned at [res_mode] (for [=>>], yielded at the
      yield mode), [owned]. Not a tail position: the coroutine wraps its value. *)
  val body
    :  Ctx.t
    -> res_mode:Mode.Var.t
    -> ty:Type.ty
    -> loc:Loc.t
    -> (Expected.t -> Typed.Expr.t)
    -> Typed.Expr.t

  (** [yield e]: [e] is handed out [owned] at [yield_mode], ending the resume's
      region. *)
  val yielded
    :  Ctx.t
    -> Expected.t
    -> yield_mode:Mode.Var.t
    -> ty:Type.ty
    -> loc:Loc.t
    -> (Expected.t -> Typed.Expr.t)
    -> Typed.Expr.t

  (** The value of [yield e]: the next resume's argument, of mode [arg_mode]. *)
  val resumed
    :  Ctx.t
    -> Expected.t
    -> arg_mode:Mode.Var.t
    -> ty:Type.ty
    -> loc:Loc.t
    -> unit

  (** The coroutine (or pointer to it) [yield_from] runs: its mode. *)
  val child
    :  Ctx.t
    -> Expected.t
    -> loc:Loc.t
    -> (Expected.t -> 'a)
    -> 'a * Mode.Var.t

  (** The child is resumed through a pointer of [Mode.Var.t]. *)
  val through_pointer : Ctx.t -> Mode.Var.t -> loc:Loc.t -> unit

  (** The child's first argument, passed at [arg_mode]. *)
  val child_arg
    :  Ctx.t
    -> Expected.t
    -> arg_mode:Mode.Var.t
    -> ty:Type.ty
    -> loc:Loc.t
    -> (Expected.t -> Typed.Expr.t)
    -> Typed.Expr.t

  (** The enclosing coroutine (of [arg_mode] and [yield_mode]) resumes the child
      with what it is resumed with, and yields what the child yields. *)
  val forwards
    :  Ctx.t
    -> child_arg:Mode.Var.t
    -> child_yield:Mode.Var.t
    -> arg_mode:Mode.Var.t
    -> yield_mode:Mode.Var.t
    -> loc:Loc.t
    -> unit

  (** A value of mode [mode], [name], is live across the suspension at
      [suspension]: kept in the frame between two resumes, each a region of its
      own, so it may not be local to either. *)
  val live_across
    :  Ctx.t
    -> mode:Mode.Var.t
    -> ty:Type.ty
    -> name:string
    -> suspension:Loc.t
    -> unit

  (** The value of [yield_from]: the child's return value, of [ret_mode]. *)
  val returned
    :  Ctx.t
    -> Expected.t
    -> ret_mode:Mode.Var.t
    -> ty:Type.ty
    -> loc:Loc.t
    -> unit
end

(** [region_ e]: [e] is in a region of its own, which it may not return what is
    local to (but may with [exclave_]), as a function's body. *)
val region
  :  Ctx.t
  -> Expected.t
  -> loc:Loc.t
  -> (Expected.t -> Typed.Expr.t)
  -> Typed.Expr.t

(** [exclave_ e]: [None] if not in tail position of a function or [region_]. *)
val exclave
  :  Ctx.t
  -> Expected.t
  -> loc:Loc.t
  -> (Expected.t -> Typed.Expr.t)
  -> Typed.Expr.t option

(** [f x], [f] being of an arrow of those types and modes. [callee] says what
    [f x] allocates in the current region, if it is no call (eg. [Box.make]).
    With [curried], [f] is itself an application, which a tail call makes at
    once: then the result it gives further arguments is at most the [curry] of
    its arrow. *)
val apply
  :  Ctx.t
  -> Expected.t
  -> loc:Loc.t
  -> curried:bool
  -> arg_mode:Mode.Var.t
  -> res_mode:Mode.Var.t
  -> curry:Mode.Var.t
  -> arg_ty:Type.ty
  -> res_ty:Type.ty
  -> callee:(Expected.t -> Typed.Expr.t * 'allocation option)
  -> arg:(Expected.t -> Typed.Expr.t)
  -> Typed.Expr.t * Typed.Expr.t * 'allocation option

(** Assigns a [let mut] holding [held] (or a free variable of the quote, whose
    context entry mode is [held]), across the locks [crossed]. *)
val assign
  :  Ctx.t
  -> Expected.t
  -> held:Binding.t option
  -> crossed:Env.Lock.t list
  -> ty:Type.ty
  -> name:string
  -> loc:Loc.t
  -> (Expected.t -> 'a)
  -> 'a

(** Constrains [value_mode] to be assignable to [held] across [crossed]. *)
val assign_mode
  :  Ctx.t
  -> held:Binding.t
  -> crossed:Env.Lock.t list
  -> ty:Type.ty
  -> name:string
  -> loc:Loc.t
  -> Mode.Var.t
  -> unit

(** [target := value], [value] being checked at the target's type. [target]
    gives the modality of what it stores into: the cell of the pointer
    dereferenced last, then the fields stored into. *)
val store
  :  Ctx.t
  -> Expected.t
  -> loc:Loc.t
  -> target:(Expected.t -> Typed.Expr.t * Modality.t)
  -> value:(Expected.t -> ty:Type.ty -> Typed.Expr.t)
  -> Typed.Expr.t * Typed.Expr.t

val array_literal
  :  Ctx.t
  -> Expected.t
  -> loc:Loc.t
  -> elem_ty:Type.ty
  -> items:(Expected.t -> Typed.Expr.t) list
  -> Typed.Expr.t list * Typed.Allocation.Id.t option

val array_index
  :  Ctx.t
  -> Expected.t
  -> loc:Loc.t
  -> elem_ty:Type.ty
  -> arr:(Expected.t -> Typed.Expr.t)
  -> idx:(Expected.t -> Typed.Expr.t)
  -> Typed.Expr.t * Typed.Expr.t

val array_index_set
  :  Ctx.t
  -> Expected.t
  -> loc:Loc.t
  -> arr:(Expected.t -> Typed.Expr.t)
  -> idx:(Expected.t -> Typed.Expr.t)
  -> elem_ty:Type.ty
  -> value:(Expected.t -> Typed.Expr.t)
  -> Typed.Expr.t * Typed.Expr.t * Typed.Expr.t

(** Uses [entry] under [locks]: constrains its mode by the locks the use
    crosses. Toplevels are referred to by symbol, so closures and code don't
    capture or lift them into static data: portable ones keep their own mode in
    quotes, and otherwise [by_symbol] (mutable, or not embeddable) applies, when
    what the code reads is not known until it runs. A mutable's value is the one
    it holds, but closures capture its cell. [embedding] is given the
    requirement that what a quote embeds be [portable], to add once it is known
    that it may be embedded. *)
val use
  :  ?embedding:((unit -> unit) -> unit)
  -> Ctx.t
  -> Expected.t
  -> Env.Entry.t
  -> locks:Env.Lock.t list
  -> by_symbol:bool
  -> toplevel:bool
  -> name:string
  -> loc:Loc.t
  -> unit

(** [&x], of the [let mut] [entry]: a pointer of type [ty] to its cell. *)
val address
  :  ?access:Mode.Access.t
  -> Ctx.t
  -> Expected.t
  -> Env.Entry.t
  -> locks:Env.Lock.t list
  -> ty:Type.ty
  -> held_ty:Type.ty
  -> name:string
  -> loc:Loc.t
  -> unit

(** [&x], of an immutable local [entry]: a [local read_only] pointer to a cell
    holding its value. Calls [make] with the cell's [Mode_arg.t] to build the
    pointer expression and its type. *)
val address_immutable
  :  ?sealed:Mode_arg.Const.t
  -> Ctx.t
  -> Expected.t
  -> Env.Entry.t
  -> locks:Env.Lock.t list
  -> held_ty:Type.ty
  -> name:string
  -> loc:Loc.t
  -> (Mode_arg.t -> 'a * Type.ty)
  -> 'a

(** The meet of two cells' modes (or of offsets' modalities): exact, but when
    both are unknown variables, the first, constrained to be at most the second. *)
val meet_cells : Ctx.t -> Mode_arg.t -> Mode_arg.t -> loc:Loc.t -> Mode_arg.t

(** An offset's modality, through fields of [modality]: [Mode_arg.Const.top] for
    none. *)
val path_modality : Ctx.t -> Modality.t -> loc:Loc.t -> Mode_arg.t

(** What the cell of [&e] holds, [e] the part at [modality] (of fields) of a
    cell holding [held]. *)
val part_cell
  :  Ctx.t
  -> held:Mode_arg.t
  -> Modality.t
  -> loc:Loc.t
  -> Mode_arg.t

(** The locks between the enclosing quote root and the current point, inner to
    outer (after cancelling splices). *)
val inner_quote_locks : Env.Lock.t list -> Env.Lock.t list

val lock_chain : Env.Lock.t list -> Mode.Lock_chain.Lock.t list
val row_locks : Env.Lock.t list -> Mode.Lock_chain.Lock.t list

(** A free variable of the enclosing quote, provided where the code is spliced:
    its mode is unknown (used for open tails). *)
val use_free
  :  Ctx.t
  -> Expected.t
  -> locks:Env.Lock.t list
  -> loc:Loc.t
  -> why:string
  -> unit

(** A known free variable of the enclosing quote, whose context entry has mode
    [entry_mode] and type [ty]. *)
val use_free_entry
  :  Ctx.t
  -> Expected.t
  -> entry_mode:Mode.Var.t
  -> ty:Type.ty
  -> locks:Env.Lock.t list
  -> name:string
  -> loc:Loc.t
  -> unit

module Splice : sig
  (** The code a splice in a quote splices, part of the code being built, of
      mode [code]. *)
  val code : code:Mode.Var.t -> (Expected.t -> 'a) -> 'a

  (** What spliced code may use from the splice's scope: it may be part of the
      value. *)
  val captured : Expected.t -> Expected.t

  (** The expected mode of a binding provided to a context entry of mode [mode]. *)
  val entry : Mode.Var.t -> Expected.t

  (** Provides [value] (of type [ty]) to a context entry of mode [entry]. *)
  val provide_entry
    :  Ctx.t
    -> entry:Mode.Var.t
    -> value:Mode.Var.t
    -> ty:Type.ty
    -> loc:Loc.t
    -> unit

  (** Spliced code capturing a mutable variable runs at [nonportable]. *)
  val uses_mutable : Ctx.t -> Expected.t -> name:string -> loc:Loc.t -> unit

  (** The splice's value is at least [code], the mode of the spliced code's
      value, of type [ty], across all axes. *)
  val value
    :  Ctx.t
    -> Expected.t
    -> code:Mode.Var.t
    -> ty:Type.ty
    -> loc:Loc.t
    -> unit

  (** An explicit substitution, bound around the spliced code: its mode. *)
  val substitution
    :  Ctx.t
    -> Expected.t
    -> loc:Loc.t
    -> (Expected.t -> Typed.Expr.t)
    -> Typed.Expr.t * Binding.t
end

(** Whether [mode] is at most [const], reporting it if not. *)
val const : Ctx.t -> Mode.Var.t -> loc:Loc.t -> why:string -> bool

module Toplevel : sig
  type t = private
    { expected : Expected.t (** Of its value, unless a function. *)
    ; value : Mode.Var.t (** Of its value or closure. *)
    ; binding : Binding.t
    ; held : Binding.t option (** Of the values a mutable one holds. *)
    }

  (** [annot] is of its value, or of a function's result. *)
  val create
    :  Ctx.t
    -> is_function:bool
    -> mut:bool
    -> Syntax.Mode_expr.t option
    -> var:(Syntax.Mode_expr.Var_name.t -> loc:Loc.t -> Mode.Var.t)
    -> name:string
    -> loc:Loc.t
    -> t

  (** Of a value declared by a signature: its binding (of a mutable one, the
      values it holds) is of the mode [annot], its value's whatever it is. *)
  val declared
    :  Ctx.t
    -> mut:bool
    -> Syntax.Mode_expr.t
    -> var:(Syntax.Mode_expr.Var_name.t -> loc:Loc.t -> Mode.Var.t)
    -> name:string
    -> loc:Loc.t
    -> t

  (** A toplevel outlives every region. *)
  val outlives : Ctx.t -> t -> ty:Type.ty -> name:string -> loc:Loc.t -> unit
end

(** The argument and result modes of [Unsafe.assume_global]. *)
val assume_global : Ctx.t -> Mode.Var.t * Mode.Var.t

(** The argument and result modes of [Unsafe.assume_owned]. *)
val assume_owned : Ctx.t -> Mode.Var.t * Mode.Var.t

(** The argument and result modes of [Unsafe.transmute]: the result keeps the
    argument's modes. *)
val transmute : Ctx.t -> Mode.Var.t * Mode.Var.t

(** The argument and result modes of [Sys.opaque_identity]: as the identity. *)
val opaque_identity : Ctx.t -> Mode.Var.t * Mode.Var.t

(** The argument and result modes of [Ptr.make], and what its cell may hold: the
    pointer is allocated at run time, and its cell holds the argument. *)
val ptr_make : Ctx.t -> Mode.Var.t * Mode.Var.t * Mode_arg.t

(** The argument and result modes of [Box.make]: the box is allocated at run
    time, and holds the argument as a part. *)
val box_make : Ctx.t -> Mode.Var.t * Mode.Var.t

val array_length : Ctx.t -> Arrow_modes.t
val array_pop : Ctx.t -> Arrow_modes.t
val array_clear : Ctx.t -> Arrow_modes.t
val array_copy : Ctx.t -> Arrow_modes.t
val array_get : Ctx.t -> Arrow_modes.t list

(** Of [Coroutine.resume]'s two arrows, for a coroutine of [modes]: the frame is
    written through a pointer of any locality, and a step holds what is yielded
    or returned at its mode. *)
val coroutine_resume
  :  Ctx.t
  -> modes:Coroutine_modes.t
  -> Arrow_modes.t * Arrow_modes.t

val array_set : Ctx.t -> Arrow_modes.t list
val array_push : Ctx.t -> Arrow_modes.t list
val array_make : Ctx.t -> Arrow_modes.t list

(** The modes of the arrows of a prim taking arguments [args], outermost first.
    A prim only reads its arguments, so takes any, and returns a new value; a
    partial application holds the arguments so far. *)
val prim : Ctx.t -> args:Type.ty list -> Arrow_modes.t list

(** Fixes a mode argument of the type of a toplevel not generalized, once
    nothing more can constrain it. Where it occurs ([None]: in several ways):
    covariantly, at its lower bound, and contravariantly, at its upper one, the
    most a use at another type allows (its bound from the value it was made
    from); else, as what a cell holds, at [nonportable gc] on each axis it may,
    else what it must. *)
val default_mode_arg
  :  Mode.Var.t
  -> Mode_arg_position.t option
  -> name:Canonical_name.t
  -> unit

(** Where a site is made, as locally as its mode's upper bound allows: in the
    current region if [local]; in the caller's if [local] under [exclave_]
    (whose modes are the caller's) or made by the caller; else on the heap. *)
val placement : Site.t -> Typed.Allocation.Placement.t

(** Mode rules for first-class module package packing and slot access. *)
module Package : sig
  (** Checks an expression providing an immutable [val] slot of a package of
      mode [pkg_mode], with signature modalities [(stage, provenance, access)],
      propagating evaluation effects into [expected]. *)
  val pack_val
    :  Ctx.t
    -> Expected.t
    -> pkg_mode:Mode.Var.t
    -> ty:Type.ty
    -> stage:Mode.Stage.t
    -> provenance:Mode.Provenance.t
    -> access:Mode.Access.t
    -> name:string
    -> loc:Loc.t
    -> (Expected.t -> 'a)
    -> 'a

  (** Checks that an immutable value fits a signature's modality
      [(stage, provenance, access)] (for local module sealing). *)
  val check_val_modality
    :  Ctx.t
    -> ty:Type.ty
    -> stage:Mode.Stage.t
    -> provenance:Mode.Provenance.t
    -> access:Mode.Access.t
    -> name:string
    -> loc:Loc.t
    -> (Expected.t -> 'a)
    -> 'a

  (** Checks that a mutable binding's held mode [held] conforms to a signature's
      mutable modality [(stage, provenance, access)] (without crossing
      [Access]). *)
  val check_mut_modality
    :  Ctx.t
    -> held:Mode.Var.t
    -> ty:Type.ty
    -> stage:Mode.Stage.t
    -> provenance:Mode.Provenance.t
    -> access:Mode.Access.t
    -> name:string
    -> loc:Loc.t
    -> unit

  (** Wraps a use of a local/toplevel value sealed with explicit modalities
      [(stage, provenance, access)] so reads see at least those modalities. *)
  val seal_val_use
    :  Ctx.t
    -> Expected.t
    -> ty:Type.ty
    -> stage:Mode.Stage.t
    -> provenance:Mode.Provenance.t
    -> access:Mode.Access.t
    -> name:string
    -> loc:Loc.t
    -> (Expected.t -> 'a)
    -> 'a

  (** Checks a mutable cell of held mode [held] (and optional cell mode
      [cell_mode]) packed into a [val mut] slot of a package of mode [pkg_mode]. *)
  val pack_mut
    :  ?cell_mode:Mode.Var.t
    -> Ctx.t
    -> pkg_mode:Mode.Var.t
    -> held:Mode.Var.t
    -> ty:Type.ty
    -> stage:Mode.Stage.t
    -> provenance:Mode.Provenance.t
    -> access:Mode.Access.t
    -> name:string
    -> loc:Loc.t
    -> unit

  (** Checks a local [let mut] entry packed into a [val mut] slot of a package
      of mode [pkg_mode], crossing [locks] (Closure / Region / Exclave). *)
  val pack_local_mut
    :  Ctx.t
    -> Expected.t
    -> pkg_mode:Mode.Var.t
    -> entry:Env.Entry.t
    -> held:Mode.Var.t
    -> locks:Env.Lock.t list
    -> ty:Type.ty
    -> stage:Mode.Stage.t
    -> provenance:Mode.Provenance.t
    -> access:Mode.Access.t
    -> name:string
    -> loc:Loc.t
    -> unit

  (** Constrains [pkg_mode] for holding a mutable cell slot ([Nonportable],
      [Gc]). *)
  val pack_mut_pkg_mode
    :  Ctx.t
    -> pkg_mode:Mode.Var.t
    -> name:string
    -> loc:Loc.t
    -> unit

  (** Reads an immutable [val] slot from a package whose evaluated mode is
      [pkg_mode]. *)
  val get_of_mode
    :  Ctx.t
    -> Expected.t
    -> pkg_mode:Mode.Var.t
    -> ty:Type.ty
    -> stage:Mode.Stage.t
    -> provenance:Mode.Provenance.t
    -> access:Mode.Access.t
    -> name:string
    -> loc:Loc.t
    -> unit

  (** Reads a [val mut] slot from a package whose evaluated mode is [pkg_mode]. *)
  val get_mut_of_mode
    :  Ctx.t
    -> Expected.t
    -> pkg_mode:Mode.Var.t
    -> ty:Type.ty
    -> stage:Mode.Stage.t
    -> provenance:Mode.Provenance.t
    -> access:Mode.Access.t
    -> name:string
    -> loc:Loc.t
    -> unit

  (** Assigns to a [val mut] slot of a package whose evaluated mode is
      [pkg_mode]. *)
  val set_mut_of_mode
    :  Ctx.t
    -> Expected.t
    -> pkg_mode:Mode.Var.t
    -> ty:Type.ty
    -> stage:Mode.Stage.t
    -> provenance:Mode.Provenance.t
    -> access:Mode.Access.t
    -> name:string
    -> loc:Loc.t
    -> (Expected.t -> 'a)
    -> 'a

  (** Takes the read-only address of an immutable [val] slot (or a [val mut]
      slot sealed as [val]) of a package whose evaluated mode is [pkg_mode].
      When [not slot_is_mut], requires [pkg_mode] to be [global] unless
      [content_ty] crosses locality, because the resulting [ptr] cell has no
      locality axis and reading through it yields [global] values. *)
  val addr_of_mode
    :  Ctx.t
    -> Expected.t
    -> pkg_mode:Mode.Var.t
    -> slot_is_mut:bool
    -> content_ty:Type.ty
    -> ptr_ty:Type.ty
    -> name:string
    -> loc:Loc.t
    -> unit

  (** Takes the address of a [val mut] slot of a package whose evaluated mode is
      [pkg_mode]. *)
  val addr_mut_of_mode
    :  Ctx.t
    -> Expected.t
    -> pkg_mode:Mode.Var.t
    -> ptr_ty:Type.ty
    -> access:Mode.Access.t
    -> name:string
    -> loc:Loc.t
    -> unit

  (** Uses [pkg_entry] (crossing [locks]) and reads an immutable [val] slot of
      type [ty] and modality [(stage, provenance, access)]. *)
  val get
    :  ?embedding:((unit -> unit) -> unit)
    -> Ctx.t
    -> Expected.t
    -> pkg_entry:Env.Entry.t
    -> locks:Env.Lock.t list
    -> ty:Type.ty
    -> stage:Mode.Stage.t
    -> provenance:Mode.Provenance.t
    -> access:Mode.Access.t
    -> name:string
    -> loc:Loc.t
    -> unit

  (** Uses [pkg_entry] (crossing [locks]) and reads a [val mut] slot. *)
  val get_mut
    :  ?embedding:((unit -> unit) -> unit)
    -> Ctx.t
    -> Expected.t
    -> pkg_entry:Env.Entry.t
    -> locks:Env.Lock.t list
    -> ty:Type.ty
    -> stage:Mode.Stage.t
    -> provenance:Mode.Provenance.t
    -> access:Mode.Access.t
    -> name:string
    -> loc:Loc.t
    -> unit

  (** Uses [pkg_entry] (crossing [locks]) and assigns to a [val mut] slot,
      requiring writability on both the package and the slot, and global
      writable values fitting [(stage, provenance)]. *)
  val set_mut
    :  ?embedding:((unit -> unit) -> unit)
    -> Ctx.t
    -> Expected.t
    -> pkg_entry:Env.Entry.t
    -> locks:Env.Lock.t list
    -> ty:Type.ty
    -> stage:Mode.Stage.t
    -> provenance:Mode.Provenance.t
    -> access:Mode.Access.t
    -> name:string
    -> loc:Loc.t
    -> (Expected.t -> 'a)
    -> 'a

  (** Uses [pkg_entry] (crossing [locks]) and takes the read-only address of an
      immutable [val] slot (or a [val mut] slot sealed as [val]). *)
  val addr
    :  ?embedding:((unit -> unit) -> unit)
    -> Ctx.t
    -> Expected.t
    -> pkg_entry:Env.Entry.t
    -> locks:Env.Lock.t list
    -> slot_is_mut:bool
    -> content_ty:Type.ty
    -> ptr_ty:Type.ty
    -> name:string
    -> loc:Loc.t
    -> unit

  (** Uses [pkg_entry] (crossing [locks]) and takes the address of a [val mut]
      slot, returning a pointer whose mode reflects the package and slot's
      access/locality. *)
  val addr_mut
    :  ?embedding:((unit -> unit) -> unit)
    -> Ctx.t
    -> Expected.t
    -> pkg_entry:Env.Entry.t
    -> locks:Env.Lock.t list
    -> ptr_ty:Type.ty
    -> access:Mode.Access.t
    -> name:string
    -> loc:Loc.t
    -> unit
end
