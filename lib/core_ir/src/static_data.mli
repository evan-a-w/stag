open! Import

module Word : sig
  type t =
    | Int64 of int64
    | Fn_addr of Fn_id.t
    | Static_addr of Static_id.t
  [@@deriving sexp_of, compare, equal]
end

module Kind : sig
  type t =
    | Bytes of string
    | Scanned of
        { scalar_words : Word.t array
        ; ptr_words : Static_id.t option array
        }
    | C_string of string
  [@@deriving sexp_of, compare, equal]
end

type t =
  { id : Static_id.t
  ; kind : Kind.t
  }
[@@deriving sexp_of, compare, equal]

val addr_space : t -> Addr_space.t
