open! Core

module type Enum = sig
  type t [@@deriving sexp_of, equal, enumerate]

  val to_int : t -> int
  val of_int : int -> t option
end

module type Ocaml_enum_def = sig
  type t [@@deriving sexp_of, equal, compare, hash, enumerate]
end

module type Enum_def = sig
  include Ocaml_enum_def

  (** Of the C enum: [stag_<c_type>_t], its constants [<c_prefix><NAME>], each
      constructor's name in capitals. *)
  val c_type : string

  val c_prefix : string
end

module Make_ocaml (E : Ocaml_enum_def) = struct
  let by_int = Array.of_list E.all

  let to_int =
    let table = Hashtbl.create (module E) in
    Array.iteri by_int ~f:(fun i t -> Hashtbl.set table ~key:t ~data:i);
    Hashtbl.find_exn table
  ;;

  let of_int i =
    if i >= 0 && i < Array.length by_int then Some by_int.(i) else None
  ;;
end

module Make (E : Enum_def) = struct
  include Make_ocaml (E)

  let c_enum () =
    let constants =
      List.map E.all ~f:(fun t ->
        sprintf
          "  %s%s = %d"
          E.c_prefix
          (String.uppercase (Sexp.to_string (E.sexp_of_t t)))
          (to_int t))
    in
    sprintf
      "typedef enum stag_%s {\n%s\n} stag_%s_t;\n"
      E.c_type
      (String.concat ~sep:",\n" constants)
      E.c_type
  ;;
end

module Lit = struct
  module T = struct
    type t =
      | Int
      | Bool
      | String
      | Char
      | Unit
    [@@deriving sexp_of, equal, compare, hash, enumerate]

    let c_type = "lit_tag"
    let c_prefix = "STAG_LIT_"
  end

  include T
  include Make (T)
end

module Var_ref = struct
  module T = struct
    type t =
      | Bound_local
      | Persistent_local
      | Capture
      | Toplevel
      | Free
      | Prim
      | Resolved
      | Inexpressible_intrinsic
    [@@deriving sexp_of, equal, compare, hash, enumerate]

    let c_type = "var_ref_tag"
    let c_prefix = "STAG_VAR_"
  end

  include T
  include Make (T)
end

module Capture_kind = struct
  module T = struct
    type t =
      | Plain
      | Poly
    [@@deriving sexp_of, equal, compare, hash, enumerate]

    let c_type = "capture_kind_tag"
    let c_prefix = "STAG_CAPTURE_"
  end

  include T
  include Make (T)
end

module Marker = struct
  module T = struct
    type t =
      | Stack
      | Exclave
      | Region
      | Nontail
    [@@deriving sexp_of, equal, compare, hash, enumerate]

    let c_type = "marker_tag"
    let c_prefix = "STAG_MARKER_"
  end

  include T
  include Make (T)
end

module Pat_rest = struct
  module T = struct
    type t =
      | Closed
      | Open
      | Bind
    [@@deriving sexp_of, equal, compare, hash, enumerate]

    let c_type = "pat_rest_tag"
    let c_prefix = "STAG_PAT_REST_"
  end

  include T
  include Make (T)
end

module Exn_tag_ref = struct
  module T = struct
    type t =
      | Local
      | Package_slot
    [@@deriving sexp_of, equal, compare, hash, enumerate]

    let c_type = "exn_tag_ref_tag"
    let c_prefix = "STAG_EXN_TAG_"
  end

  include T
  include Make (T)
end

module Pat = struct
  module T = struct
    type t =
      | Any
      | Var
      | Lit
      | Tuple
      | Array
      | Deref
      | Construct
      | Record
      | Poly_variant
      | Poly_record
      | Or
      | Error
      | Dynamic_exception
    [@@deriving sexp_of, equal, compare, hash, enumerate]

    let c_type = "pat_tag"
    let c_prefix = "STAG_PAT_"
  end

  include T
  include Make (T)
end

module Package_slot_kind = struct
  module T = struct
    type t =
      | Val
      | Unsized_val
      | Mut
      | Unsized_mut
      | Exn
    [@@deriving sexp_of, equal, compare, hash, enumerate]

    let c_type = "package_slot_kind_tag"
    let c_prefix = "STAG_PKG_SLOT_"
  end

  include T
  include Make (T)
end

module Exn_source = struct
  module T = struct
    type t =
      | Static
      | Local
      | Package_slot
    [@@deriving sexp_of, equal, compare, hash, enumerate]

    let c_type = "exn_source_tag"
    let c_prefix = "STAG_EXN_SRC_"
  end

  include T
  include Make (T)
end

module Pack_slot = struct
  module T = struct
    type t =
      | Val
      | Mut_local
      | Mut_toplevel
      | Mut_package_slot
      | Exn_static
      | Exn_local
      | Exn_package_slot
    [@@deriving sexp_of, equal, compare, hash, enumerate]

    let c_type = "pack_slot_tag"
    let c_prefix = "STAG_PACK_SLOT_"
  end

  include T
  include Make (T)
end

module Provider = struct
  module T = struct
    type t =
      | Toplevel
      | Local
      | Outside_quote
      | Sealed
    [@@deriving sexp_of, equal, compare, hash, enumerate]

    let c_type = "provider_tag"
    let c_prefix = "STAG_PROVIDER_"
  end

  include T
  include Make (T)
end

module Subs = struct
  module T = struct
    type t =
      | Explicit
      | Implicit
    [@@deriving sexp_of, equal, compare, hash, enumerate]

    let c_type = "subs_tag"
    let c_prefix = "STAG_SUBS_"
  end

  include T
  include Make (T)
end

module Offset_step = struct
  module T = struct
    type t =
      | Field
      | Poly_field
    [@@deriving sexp_of, equal, compare, hash, enumerate]

    let c_type = "offset_step_tag"
    let c_prefix = "STAG_OFFSET_STEP_"
  end

  include T
  include Make (T)
end

module Expr = struct
  module T = struct
    type t =
      | Lit
      | Var
      | App
      | Let
      | Seq
      | Let_mut
      | Assign
      | Fun
      | Annotated
      | Marked
      | Splice
      | Quote
      | Tuple
      | Array
      | Index
      | Index_set
      | Deref
      | Construct
      | Record
      | Field
      | Record_update
      | Store
      | Match
      | Poly_record
      | Poly_field
      | Poly_extend
      | Poly_restrict
      | Poly_update
      | Poly_variant
      | Expect
      | External
      | Type
      | Error
      | Addr
      | Offset
      | Viewpoint
      | At_offset
      | Pack
      | Package_get
      | Package_get_mut
      | Package_set_mut
      | Package_addr
      | Package_addr_mut
      | Fresh_exn
      | Dynamic_exn_construct
      | Coroutine
      | Yield
      | Yield_from
    [@@deriving sexp_of, equal, compare, hash, enumerate]

    let c_type = "expr_tag"
    let c_prefix = "STAG_EXPR_"
  end

  include T
  include Make (T)
end

(* The entries of a code's type tables ([Type_table]), which only OCaml reads:
   the C runtime copies a table as it is. *)
module Ty_entry = struct
  module T = struct
    type t =
      | Con
      | Arrow
      | Tuple
      | Code
      | Record
      | Variant
      | Ty_var
      | Row_empty
      | Row_extend
      | Row_var
      | Present
      | Absent
      | Presence_var
      | Package
      | Coroutine
      | Frame
    [@@deriving sexp_of, equal, compare, hash, enumerate]
  end

  include T
  include Make_ocaml (T)
end

module Package_item = struct
  module T = struct
    type t =
      | Type
      | Val
      | Exception
      | Module
      | Module_alias
      | Module_type
    [@@deriving sexp_of, equal, compare, hash, enumerate]
  end

  include T
  include Make_ocaml (T)
end

module Package_type_kind = struct
  module T = struct
    type t =
      | Abstract
      | Alias
      | Variant
      | Record
    [@@deriving sexp_of, equal, compare, hash, enumerate]
  end

  include T
  include Make_ocaml (T)
end

module Member_modality = struct
  module T = struct
    type t =
      | Id
      | Meet
      | Param
    [@@deriving sexp_of, equal, compare, hash, enumerate]

    let c_type = "member_modality_tag"
    let c_prefix = "STAG_MEMBER_MODALITY_"
  end

  include T
  include Make (T)
end

module Path_root = struct
  module T = struct
    type t =
      | Prelude
      | Program
      | Self
      | Local
    [@@deriving sexp_of, equal, compare, hash, enumerate]
  end

  include T
  include Make_ocaml (T)
end

module Mode_side = struct
  module T = struct
    type t =
      | Fixed
      | Var
      | Var_at
    [@@deriving sexp_of, equal, compare, hash, enumerate]
  end

  include T
  include Make_ocaml (T)
end

module Ty_arg = struct
  module T = struct
    type t =
      | Ty
      | Row
      | Mode_fixed
      | Mode_var
    [@@deriving sexp_of, equal, compare, hash, enumerate]
  end

  include T
  include Make_ocaml (T)
end

module Path_segment = struct
  module T = struct
    type t =
      | Name
      | Apply
      | Struct_arg
    [@@deriving sexp_of, equal, compare, hash, enumerate]
  end

  include T
  include Make_ocaml (T)
end

let magic = "STGC"

(* v8 replaces v7's scalar-byte and pointer counts with total bytes and a
   length-prefixed bitmap for each plain capture. v9 adds the ownership axis to
   modes. *)
let version = 9
let mode_axes = 5
let initial_quote_stamp = 1 lsl 40
let no_ref = 0xFFFF_FFFF
let no_sealed_ty = 0
let no_viewpoint = 0xFFFF_FFFF

module C_header = struct
  let to_string ~intrinsics =
    String.concat
      [ "/* Generated from lib/code_wire/tags/code_wire_tags.ml by\n\
        \   lib/code_wire/gen/gen_header.exe: do not edit. The code wire\n\
        \   format is described in docs/plans.md (\"Code wire format\") and\n\
        \   the tags' payloads in code_wire_tags.mli. */\n\n\
         #ifndef STAG_CODE_WIRE_H\n\
         #define STAG_CODE_WIRE_H\n\n\
         #include <stdint.h>\n\n"
      ; sprintf "#define STAG_CODE_WIRE_MAGIC \"%s\"\n" magic
      ; sprintf "#define STAG_CODE_WIRE_MAGIC_LEN %dU\n" (String.length magic)
      ; sprintf "#define STAG_CODE_WIRE_VERSION %dU\n" version
      ; sprintf "#define STAG_MODE_AXES %d\n" mode_axes
      ; sprintf
          "#define STAG_INITIAL_QUOTE_STAMP (UINT64_C(1) << %d)\n"
          (Int.floor_log2 initial_quote_stamp)
      ; sprintf "#define STAG_STATIC_PTR_NONE ((uint32_t)0x%XU)\n" no_ref
      ; sprintf "#define STAG_NO_SEALED_TY %dU\n" no_sealed_ty
      ; sprintf "#define STAG_NO_VIEWPOINT ((uint32_t)0x%XU)\n\n" no_viewpoint
      ; sprintf "#define STAG_NUM_INTRINSICS %dU\n" (List.length intrinsics)
      ; sprintf
          "__attribute__((unused)) static const char *const \
           stag_intrinsic_names[] = {\n\
           %s\n\
           };\n\n"
          (String.concat
             ~sep:",\n"
             (List.map intrinsics ~f:(fun name -> sprintf "  %S" name)))
      ; String.concat
          ~sep:"\n"
          [ Lit.c_enum ()
          ; Var_ref.c_enum ()
          ; Capture_kind.c_enum ()
          ; Marker.c_enum ()
          ; Pat_rest.c_enum ()
          ; Exn_tag_ref.c_enum ()
          ; Member_modality.c_enum ()
          ; Pat.c_enum ()
          ; Package_slot_kind.c_enum ()
          ; Exn_source.c_enum ()
          ; Pack_slot.c_enum ()
          ; Provider.c_enum ()
          ; Subs.c_enum ()
          ; Offset_step.c_enum ()
          ; Expr.c_enum ()
          ]
      ; "\n#endif /* STAG_CODE_WIRE_H */\n"
      ]
  ;;
end
