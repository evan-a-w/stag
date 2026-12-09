open! Import

module Word : sig
  type t =
    | Int64 of int64
    | Fn_addr of Fn_id.t
    | Static_addr of Static_id.t
  [@@deriving sexp_of, compare, equal]

  val iter_names : t -> f:(Name.t -> unit) -> unit
end

module Ptr_word : sig
  type t =
    | Null
    | Static_addr of Static_id.t
    | Tag of int
  [@@deriving sexp_of, compare, equal]

  val iter_names : t -> f:(Name.t -> unit) -> unit
end

module Kind : sig
  type t =
    | Bytes of string
    | Scanned of
        { scalar_words : Word.t array
        ; ptr_words : Ptr_word.t array
        }
    | C_string of string
    | Zero_buf of int
  [@@deriving sexp_of, compare, equal]
end

type t =
  { id : Static_id.t
  ; kind : Kind.t
  }
[@@deriving sexp_of, compare, equal]

val addr_space : t -> Addr_space.t

(** Whether it is storage the program writes ([Zero_buf]), which belongs to the
    code naming it: every other static is constant, so may be shared by content. *)
val is_storage : t -> bool

val iter_names : t -> f:(Name.t -> unit) -> unit
