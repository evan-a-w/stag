open! Import

module Word : sig
  type t =
    | Int64 of int64
    | Fn_addr of Fn_id.t
    | Static_addr of Static_id.t
    | Reloc of
        { static_id : Static_id.t
        ; offset : int
        }
    | Null
    | Tag of int
  [@@deriving sexp_of, compare, equal]

  val iter_names : t -> f:(Name.t -> unit) -> unit
end

module Kind : sig
  type t =
    | Bytes of string
    | Scanned of
        { words : Word.t array
        ; ptr_bitmap : Bitmap.t
        ; header_desc : Static_id.t option
        }
    | Type_desc of
        { size_words : int
        ; ptr_bitmap : Bitmap.t
        }
    | Array_desc of
        { elem_bytes : int
        ; elem_bitmap : Bitmap.t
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
val iter_names : t -> f:(Name.t -> unit) -> unit
