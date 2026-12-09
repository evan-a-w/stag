open! Import

module Word = struct
  type t =
    | Int64 of int64
    | Fn_addr of Fn_id.t
    | Static_addr of Static_id.t
  [@@deriving sexp_of, compare, equal]

  let iter_names t ~(f : Name.t -> unit) =
    match t with
    | Int64 _ -> ()
    | Fn_addr fid -> f (Fn fid)
    | Static_addr sid -> f (Static sid)
  ;;
end

module Ptr_word = struct
  type t =
    | Null
    | Static_addr of Static_id.t
    | Tag of int
  [@@deriving sexp_of, compare, equal]

  let iter_names t ~(f : Name.t -> unit) =
    match t with
    | Null | Tag _ -> ()
    | Static_addr sid -> f (Static sid)
  ;;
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

let is_storage t =
  match t.kind with
  | Zero_buf _ -> true
  | Bytes _ | Scanned _ | C_string _ -> false
;;

let iter_names t ~f =
  match t.kind with
  | Scanned { scalar_words; ptr_words } ->
    Array.iter scalar_words ~f:(Word.iter_names ~f);
    Array.iter ptr_words ~f:(Ptr_word.iter_names ~f)
  | Bytes _ | C_string _ | Zero_buf _ -> ()
;;
