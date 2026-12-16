open! Import

(** The values a code value embeds, at their exact types where the quote
    captured them: the persistent locals its tree refers to, and, through each
    polymorphic local among them, the locals its definition refers to, as it is
    instantiated anew where the code uses it. A function or code value computed
    before the quote is opaque: what it holds was laid out when it was made. *)

module Modes : sig
  (** The modes code embedding a value checks it at: the mode it is bound at, a
      point, on every axis, of the mode variables of its type that the instance
      making the code fixed, by id ([Mode_instance.fixed]), and for a
      polymorphic capture, any tighter [(lower, upper)] bounds the instance
      implies on its still-open generic mode variables
      ([Mode_instance.bounds_fixed]). *)
  type t =
    { binding : Mode.Const.t
    ; fixed : Mode.Const.t Int.Map.t
    ; bounds : (Mode.Const.t * Mode.Const.t) Int.Map.t
    }
  [@@deriving sexp_of]

  (** Of a value computed at compile time: the least mode, its type as it is. *)
  val compile_time : t

  (** [ty] with [t.fixed] applied to its mode variables. *)
  val fix : t -> Type.ty -> id:(unit -> Type.Id.t) -> Type.ty

  (** [ty] with [t]'s points and tightened bounds. *)
  val apply
    :  t
    -> Type.ty
    -> id:(unit -> Type.Id.t)
    -> modes:Mode.Id_source.t
    -> Type.ty
end

module Entry : sig
  (** A persistent local the code embeds, as the engine holds it. *)
  type t =
    | Plain of
        { ty : Type.ty
        ; modes : Modes.t
        }
    | Polymorphic of
        { ty : Type.ty
        (** Its scheme, at the quote's instance: generic in its own variables. *)
        ; modes : Modes.t (** Fixing none the instance leaves open. *)
        ; reaches : (Typed.Ident.t * t) list
        (** The locals its definition refers to (see [free_locals]). *)
        }
  [@@deriving sexp_of]
end

module Capture : sig
  module Kind : sig
    type t =
      | Bound
      (** The tree refers to it, and it is bound around the code as a value at
          its type. *)
      | Polymorphic
      (** The tree refers to it, as a polymorphic local instantiated where it is
          used. *)
      | Reached (** A polymorphic capture's definition refers to it. *)
    [@@deriving sexp_of]
  end

  type t =
    { ident : Typed.Ident.t
    ; ty : Type.ty
    ; modes : Modes.t
    ; kind : Kind.t
    }
  [@@deriving sexp_of]
end

type t [@@deriving sexp_of]

(** The captures of code whose tree refers to [entries], in order. *)
val of_entries : (Typed.Ident.t * Entry.t) list -> t

(** Code binding plain values only. *)
val of_bound : (Typed.Ident.t * Type.ty * Modes.t) list -> t

val to_list : t -> Capture.t list

(** What the code is checked with: its [Bound] captures at their types, and its
    [Polymorphic] ones at their schemes (generic where they are polymorphic),
    each at its modes ([Modes.apply]), in order. *)
val bindings
  :  t
  -> id:(unit -> Type.Id.t)
  -> modes:Mode.Id_source.t
  -> (Typed.Ident.t * Type.ty * Mode.Const.t) list

(** The capture, of those at a type that still has unknown (weak) type
    variables, whose name is first: such code was made at another type than it
    may be used at. By name, so that each engine reports the same one. *)
val at_unknown_type : t -> Capture.t option

(** The locals [body] refers to that [in_scope] and it does not bind itself nor
    are [bound], in the order of their first reference: those a polymorphic
    local's definition [body], with parameters [bound], captures. *)
val free_locals
  :  bound:Typed.Ident.Set.t
  -> in_scope:(Typed.Ident.t -> bool)
  -> Typed.Expr.t
  -> Typed.Ident.t list

(** As [free_locals], but not of [body]'s splices (of quotes within it), which
    run when their quote is built: what [body] refers to as it runs. *)
val run_time_free_locals
  :  bound:Typed.Ident.Set.t
  -> in_scope:(Typed.Ident.t -> bool)
  -> Typed.Expr.t
  -> Typed.Ident.t list

(** What an instance of a polymorphic definition has fixed of it. *)
module Instance : sig
  type t =
    { fixes : Type.Id.t -> bool
    (** Of its generic type, row and presence variables. *)
    ; bounds : Stag_mode.Var.Node.t -> int * int
    (** The bounds of a mode node, as the instance has them. *)
    }

  (** Fixes nothing. *)
  val none : t
end

(** Whether a generalized local of type [ty], within [instance], has instances
    of its own, which both engines make anew where it is used: it is [followed]
    (allocations follow its mode), or [ty] has a generic type, row or presence
    variable [instance] does not fix, or a generic mode variable whose bounds
    allow more than one point on any axis. So what it refers to is reached by
    code embedding it. *)
val is_polymorphic : ?instance:Instance.t -> followed:bool -> Type.ty -> bool
