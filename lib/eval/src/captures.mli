open! Import

(** The values a code value embeds, closed transitively: those its tree refers
    to, and those embedded within them (the environments of embedded functions,
    the captures of embedded code and of polymorphic entries). Each is at its
    exact type where the quote captured it. *)

module Capture : sig
  module Kind : sig
    type t =
      | Bound
      (** The tree refers to it, and it is bound around the code as a value at
          its type. *)
      | Polymorphic
      (** The tree refers to it, as a polymorphic entry instantiated where it is
          used. *)
      | Reached (** Embedded within another capture. *)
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

val empty : t

(** [t] with [capture] last. *)
val add : t -> Capture.t -> t

(** [a]'s, then [b]'s. *)
val append : t -> t -> t

val of_list : Capture.t list -> t
val to_list : t -> Capture.t list

(** As [Reached] captures. *)
val reached : t -> t

(** The [Bound] captures, in order, at their types. *)
val bound : t -> (Typed.Ident.t * Type.ty) list

(** The first capture at a type that still has unknown (weak) type variables:
    such code was made at another type than it may be used at. *)
val at_unknown_type : t -> Capture.t option
