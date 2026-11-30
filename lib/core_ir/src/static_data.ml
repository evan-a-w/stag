open! Import

module Word = struct
  type t =
    | Int64 of int64
    | Fn_addr of Fn_id.t
    | Static_addr of Static_id.t
  [@@deriving sexp_of, compare, equal]
end

module Ptr_word = struct
  type t =
    | Null
    | Static_addr of Static_id.t
    | Tag of int
  [@@deriving sexp_of, compare, equal]
end

module Kind = struct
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

let addr_space t : Addr_space.t =
  match t.kind with
  | C_string _ | Zero_buf _ -> Raw
  | Bytes _ | Scanned _ -> Gc
;;
