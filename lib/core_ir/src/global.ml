open! Import

module Init = struct
  type t =
    | Zero
    | Bytes of string
    | Words of Static_data.Word.t array
  [@@deriving sexp_of, compare, equal]
end

type t =
  { id : Global_id.t
  ; name : string
  ; scalar_bytes : int
  ; scalar_align : int
  ; ptr_words : int
  ; mutable_ : bool
  ; init : Init.t
  }
[@@deriving sexp_of, compare, equal]
