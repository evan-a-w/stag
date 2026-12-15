open! Import

(** Exhaustiveness and redundancy of matches, by Maranget's usefulness algorithm
    ("Warnings for pattern matching", 2007). *)

(** A value no case matches, as syntax located at [Loc.none]: constructors and
    fields by their declared names, records listing only the fields that matter. *)
module Counterexample : sig
  type t = Syntax.Pattern.t

  val to_string : t -> string

  (** As [to_string]. *)
  val sexp_of_t : t -> Sexp.t
end

module Result : sig
  type t =
    { missing : Counterexample.t option
    ; unused : int list (** The indices of the cases no value reaches. *)
    }
  [@@deriving sexp_of]
end

module Type_info : sig
  (** Instantiated nominal declarations visible at the match site. *)
  type t =
    { variant_constructors :
        Canonical_name.t
        -> Type.arg list
        -> (Typed.Constructor_ref.t * Type.ty list) list option
    ; record_fields : Canonical_name.t -> Type.arg list -> Type.ty list option
    ; expand_alias : Canonical_name.t -> Type.arg list -> Type.ty option
    }
end

(** Whether no finite value of [ty] can exist according to [type_info], aligned
    with [Layout.inhabited]. *)
val is_uninhabited : Type_info.t -> Type.ty -> bool

(** Counterexamples name constructors and fields [name] of their canonical
    names. *)
val check_match
  :  type_info:Type_info.t
  -> name:(Canonical_name.t -> string)
  -> scrutinee:Type.ty
  -> Typed.Pattern.t list
  -> Result.t

(** The indices of the redundant cases [exception p], given each [p]. *)
val check_exception_arms
  :  type_info:Type_info.t
  -> Typed.Pattern.t list
  -> int list
