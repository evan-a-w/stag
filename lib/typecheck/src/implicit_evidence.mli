open! Import

type source =
  | Static of Module_path.t
  | Binder of
      { level : int
      ; slot : int
      ; loc : Loc.t
      ; alias : Module_path.t option
      }
  | Target_companion of
      { target : string
      ; alias_depth : int
      ; member : string
      }
  | Sig_companion of
      { sig_index : int
      ; sig_name : string
      ; member : string
      }
[@@deriving equal, sexp_of]

type shape =
  | Leaf
  | Box
  | Tuple
  | Record of string list * bool
  | Variant of string list * bool
  | Recursive_self of int
[@@deriving equal, sexp_of]

type t =
  | Candidate of source * t list
  | Synthesis of Canonical_name.t * shape * t list
[@@deriving equal, sexp_of]

module Slot : sig
  type t =
    | Parameter of int
    | Row_field of int * string
    | Conditional_binding
    | Frame_members
    (** Not an implicit argument: the [Frame_members.t] of the coroutine literal
        at the site. *)
  [@@deriving compare, equal, hash, sexp_of]
end

module Decision : sig
  type proof = t [@@deriving equal, sexp_of]

  type t =
    | Selected of proof
    | Introduce of Canonical_name.t
  [@@deriving equal, sexp_of]

  (** Equal up to a consistent renaming of [Self] ids (as fresh ones from two
      checks of the same code differ). *)
  val equal_modulo_self : t -> t -> bool
end
