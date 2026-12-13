open! Import

module Word = struct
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

  let iter_names t ~(f : Name.t -> unit) =
    match t with
    | Int64 _ | Null | Tag _ -> ()
    | Fn_addr fid -> f (Fn fid)
    | Static_addr sid | Reloc { static_id = sid; offset = _ } -> f (Static sid)
  ;;
end

module Kind = struct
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

let addr_space t : Addr_space.t =
  match t.kind with
  | C_string _ | Zero_buf _ | Type_desc _ | Array_desc _ -> Raw
  | Bytes _ | Scanned _ -> Gc
;;

let iter_names t ~f =
  match t.kind with
  | Scanned { words; ptr_bitmap = _; header_desc } ->
    Option.iter header_desc ~f:(fun sid -> f (Name.Static sid));
    Array.iter words ~f:(Word.iter_names ~f)
  | Bytes _ | Type_desc _ | Array_desc _ | C_string _ | Zero_buf _ -> ()
;;
