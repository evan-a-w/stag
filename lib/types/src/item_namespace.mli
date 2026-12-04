open! Import

(** What a signature item declares a name in: values, types, exceptions, modules
    and module types are each named apart. *)
type t =
  | Value
  | Type
  | Exception
  | Module
  | Module_type
[@@deriving sexp, compare, equal, hash, enumerate]

(** As in error messages: ["value"], ["module type"], ... *)
val to_string : t -> string

(** A name in a namespace. *)
module Name : sig
  type nonrec t = t * string [@@deriving sexp, compare, equal, hash]

  include Comparable.S with type t := t
end
