open! Import

(** A checked coroutine literal's body as a control-flow graph of blocks, split
    only where it can suspend: at a [yield], in a [yield_from]'s loop, and
    around calls of the coroutine's yielding local functions (see
    [Typed.Expr.Desc.Let]'s [yielding]). Every expression a block holds is one
    that does not suspend, for the evaluators to run as they do any other, and
    the blocks run them in the body's order of evaluation.

    Each engine interprets or lowers the same plan: the typechecker checks what
    is live across each suspension with it, and a suspended coroutine's frame is
    the block it resumes at and the values live there. *)

module Block_id : sig
  type t [@@deriving compare, equal, hash, sexp_of]

  include Hashable.S_plain with type t := t

  val to_int : t -> int
end

module Stmt : sig
  module Binding : sig
    (** [let ident args = body], kept as a [let] binds it: a local function, or
        a generalised value, each use of which instantiates it. [body] runs
        where it is called (or instantiated), with [ident] and [args] bound. *)
    type t =
      { ident : Typed.Ident.t
      ; args : Typed.Ident.t list
      ; generalized : bool
      ; body : Typed.Expr.t
      ; loc : Loc.t
      ; made : Typed.Expr.Made.t
      }
    [@@deriving sexp_of]
  end

  type t =
    | Declare of Typed.Ident.t
    (** A recursive value whose initialiser suspends. *)
    | Initialise of
        { ident : Typed.Ident.t
        ; value : Typed.Expr.t
        }
    | Let of
        { ident : Typed.Ident.t
        ; value : Typed.Expr.t
        }
    | Let_mut of
        { ident : Typed.Ident.t
        ; value : Typed.Expr.t
        } (** A cell of the frame, [value] its initial contents. *)
    | Drop of Typed.Expr.t (** Evaluated for its effects. *)
    | Let_binding of Binding.t
  [@@deriving sexp_of]

  val binds : t -> Typed.Ident.t option
end

module Terminator : sig
  type t =
    | Return of Typed.Expr.t (** The body's value: the coroutine is done. *)
    | Jump of
        { target : Block_id.t
        ; args : Typed.Expr.t list
        (** All evaluated, then bound to [target]'s [params]. *)
        }
    | Match of
        { scrutinee : Typed.Expr.t
        ; cases : (Typed.Pattern.t * Block_id.t) list
        (** The first case whose pattern fits binds it and continues at its
            block. *)
        }
    | Suspend of
        { value : Typed.Expr.t (** What the resume gives out. *)
        ; resume : Block_id.t
        (** Where the next resume continues, binding its one [param] to that
            resume's argument. *)
        ; loc : Loc.t
        }
  [@@deriving sexp_of]
end

(** The [exception] cases of a [match] whose scrutinee is split: they protect
    the scrutinee's blocks, not its arms. *)
module Handler : sig
  type t = { cases : (Typed.Pattern.t * Block_id.t) list } [@@deriving sexp_of]
end

module Block : sig
  type t =
    { id : Block_id.t
    ; params : Typed.Ident.t list
    ; stmts : Stmt.t list
    ; terminator : Terminator.t
    ; handlers : Handler.t list
    (** Innermost first: what an exception raised by the block's expressions is
        matched against, in turn, before it escapes the coroutine. *)
    }
  [@@deriving sexp_of]
end

(** A suspension point: a [Suspend] terminator. *)
module Suspension : sig
  type t =
    { index : int (** In order of the blocks. *)
    ; resume : Block_id.t
    ; loc : Loc.t
    ; live : Typed.Ident.t list
    (** What the frame keeps across it, in the order they are bound: the locals,
        temporaries and cells the rest of the body (with the handlers in force
        there) refers to, but for the literal's captures, which the frame holds
        anyway. *)
    ; pending : Typed.Ident.Set.t
    (** Unfinished recursive cells and their initialisation guards. *)
    ; dependent : Typed.Ident.Set.t
    (** Live values which may refer to unfinished cells. *)
    }
  [@@deriving sexp_of]
end

type t [@@deriving sexp_of]

(** The plan of the [Coroutine] literal [id], of [arg] and [body], which must
    have checked without errors. Temporaries are fresh idents of [stamps], of
    [level], each with the type and [Made.at] mode of what it holds. A copy of
    the literal with other binders has the same plan but for its idents: the
    same blocks, and each suspension's [live] in the same order. *)
val create
  :  id:Coroutine_id.t
  -> arg:Typed.Pattern.t
  -> body:Typed.Expr.t
  -> reached:Typed.Ident.t list
  -> instances:Typed.Ident.t list
  -> unboxed_closure:bool
  -> stamps:Stamp_counter.t
  -> level:int
  -> t

val coroutine_id : t -> Coroutine_id.t
val unboxed_closure : t -> bool

(** Where a coroutine starts: its [params] are the first resume's argument. *)
val start : t -> Block_id.t

val block : t -> Block_id.t -> Block.t
val blocks : t -> Block.t list

(** Every expression of its blocks' statements and terminators, evaluated where
    the statement or terminator is (not [bindings]' bodies). *)
val exprs : t -> Typed.Expr.t list

(** Its blocks' [Let_binding]s. *)
val bindings : t -> Stmt.Binding.t list

(** What the literal captures from its context: its [instances], then what its
    body refers to, then its [reached]. *)
val captures : t -> Typed.Ident.t list

(** Whether [ident] is a [let] polymorphic in variables of its own
    ([Typed.Ident_info.polymorphic]), which each use instantiates: a frame holds
    nothing of it, but what its definition refers to. *)
val is_polymorphic : Typed.Ident.t -> bool

(** What the definition [let ident args = body] refers to. *)
val definition_reaches
  :  ident:Typed.Ident.t
  -> args:Typed.Ident.t list
  -> Typed.Expr.t
  -> Typed.Ident.t list

(** A literal's [reached] ([Typed.Expr.Desc.Coroutine]): what the polymorphic
    locals among [captures] reach, at any depth, by [reaches] of each, but for
    [captures]. *)
val reached
  :  captures:Typed.Ident.t list
  -> reaches:(Typed.Ident.t -> Typed.Ident.t list option)
  -> Typed.Ident.t list

val suspensions : t -> Suspension.t list

(** Whether the frame holds the cell shared with a closure, coroutine or quote.
    This includes recursive values whose initialisers suspend. *)
val is_shared_cell : t -> Typed.Ident.t -> bool

(** Whether the frame holds [ident] by reference, shared by its copies and freed
    by none: one of the literal's [instances], or a local [Coroutine] instance a
    [yield_from] of a user coroutine resumes it through (its resume, or what
    that is read from), made of what the coroutine captures from outside only.
    One that may close over the frame's own state is made anew at each resume,
    or held as any other value. *)
val is_instance : t -> Typed.Ident.t -> bool

(** A use of the local [ident], at the type and mode its info gives. *)
val var : Typed.Ident.t -> loc:Loc.t -> Typed.Expr.t

(** Of the [Suspend] continuing at [resume]. Raises if there is none. *)
val suspension : t -> resume:Block_id.t -> Suspension.t

(** Its shape, for tests: each block's params, statements' binders and
    terminator, and each suspension's live locals, all by name; expressions are
    elided. *)
val summary : t -> Sexp.t
