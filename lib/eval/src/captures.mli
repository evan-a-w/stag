open! Import

(** The values a code value embeds, at their exact types where the quote
    captured them: the persistent locals its tree refers to, and, through each
    polymorphic local among them, the locals its definition refers to, as it is
    instantiated anew where the code uses it. A function or code value computed
    before the quote is opaque: what it holds was laid out when it was made. *)

module Entry : sig
  (** A persistent local the code embeds, as the engine holds it. *)
  type t =
    | Plain of Type.ty (** A value, at its type. *)
    | Polymorphic of
        { ty : Type.ty (** Its scheme, at the quote's instance. *)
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
    ; kind : Kind.t
    }
  [@@deriving sexp_of]
end

type t [@@deriving sexp_of]

(** The captures of code whose tree refers to [entries], in order. *)
val of_entries : (Typed.Ident.t * Entry.t) list -> t

(** Code binding plain values only. *)
val of_bound : (Typed.Ident.t * Type.ty) list -> t

val to_list : t -> Capture.t list

(** The [Bound] captures, in order, at their types. *)
val bound : t -> (Typed.Ident.t * Type.ty) list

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

(** Whether a generalized local of type [ty] has instances of its own: [ty] has
    a generic type, row or presence variable, or a mode it may be both [local]
    and [global] at. Its instances may be made anew (as Runtime_eval specialises
    them), so what it refers to is reached. *)
val is_polymorphic : Type.ty -> bool
