open! Import

(** What a member of a module is named in: modules apart. *)
type t =
  | Value
  | Type
  | Constructor
  | Field
  | Module_type
[@@deriving sexp_of, compare, equal, hash]

(** A member's name in its namespace. *)
module Name : sig
  type nonrec t = t * string [@@deriving sexp_of, compare, equal, hash]

  include Comparable.S_plain with type t := t
end
