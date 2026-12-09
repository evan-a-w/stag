open! Import

module Init : sig
  type t =
    | Zero
    | Bytes of string
    | Words of Static_data.Word.t array
  [@@deriving sexp_of, compare, equal]

  val iter_names : t -> f:(Name.t -> unit) -> unit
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

val iter_names : t -> f:(Name.t -> unit) -> unit
