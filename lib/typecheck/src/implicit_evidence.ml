open! Import

(* Addresses are relative to the obligation, never to a transient inference
   variable, stamp, or the concrete arguments of a particular instance. *)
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

module Slot = struct
  type t =
    | Parameter of int
    | Row_field of int * string
    | Conditional_binding
    | Frame_members
  [@@deriving compare, equal, hash, sexp_of]
end

module Decision = struct
  type proof = t [@@deriving equal, sexp_of]

  type t =
    | Selected of proof
    | Introduce of Canonical_name.t
  [@@deriving equal, sexp_of]
end
