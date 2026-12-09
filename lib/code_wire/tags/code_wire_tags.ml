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

  (** Of the C enum: [stag_<c_type>_t], its constants [<c_prefix><c_name>]. *)
  val c_type : string

  val c_prefix : string
  val c_name : t -> string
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
        sprintf "  %s%s = %d" E.c_prefix (E.c_name t) (to_int t))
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

    let c_name = function
      | Int -> "INT"
      | Bool -> "BOOL"
      | String -> "STRING"
      | Char -> "CHAR"
      | Unit -> "UNIT"
    ;;
  end

  include T
  include Make (T)
end

module Var_ref = struct
  module T = struct
    type t =
      | Bound_local
      | Persistent_local
      | Toplevel
      | Free
      | Resolved
      | Inexpressible_intrinsic
    [@@deriving sexp_of, equal, compare, hash, enumerate]

    let c_type = "var_ref_tag"
    let c_prefix = "STAG_VAR_"

    let c_name = function
      | Bound_local -> "BOUND_LOCAL"
      | Persistent_local -> "PERSISTENT_LOCAL"
      | Toplevel -> "TOPLEVEL"
      | Free -> "FREE"
      | Resolved -> "RESOLVED"
      | Inexpressible_intrinsic -> "INEXPRESSIBLE_INTRINSIC"
    ;;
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

    let c_name = function
      | Stack -> "STACK"
      | Exclave -> "EXCLAVE"
      | Region -> "REGION"
      | Nontail -> "NONTAIL"
    ;;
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

    let c_name = function
      | Closed -> "CLOSED"
      | Open -> "OPEN"
      | Bind -> "BIND"
    ;;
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
    [@@deriving sexp_of, equal, compare, hash, enumerate]

    let c_type = "pat_tag"
    let c_prefix = "STAG_PAT_"

    let c_name = function
      | Any -> "ANY"
      | Var -> "VAR"
      | Lit -> "LIT"
      | Tuple -> "TUPLE"
      | Array -> "ARRAY"
      | Deref -> "DEREF"
      | Construct -> "CONSTRUCT"
      | Record -> "RECORD"
      | Poly_variant -> "POLY_VARIANT"
      | Poly_record -> "POLY_RECORD"
      | Or -> "OR"
      | Error -> "ERROR"
    ;;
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

    let c_name = function
      | Toplevel -> "TOPLEVEL"
      | Local -> "LOCAL"
      | Outside_quote -> "OUTSIDE_QUOTE"
      | Sealed -> "SEALED"
    ;;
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

    let c_name = function
      | Explicit -> "EXPLICIT"
      | Implicit -> "IMPLICIT"
    ;;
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

    let c_name = function
      | Field -> "FIELD"
      | Poly_field -> "POLY_FIELD"
    ;;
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
    [@@deriving sexp_of, equal, compare, hash, enumerate]

    let c_type = "expr_tag"
    let c_prefix = "STAG_EXPR_"

    let c_name = function
      | Lit -> "LIT"
      | Var -> "VAR"
      | App -> "APP"
      | Let -> "LET"
      | Seq -> "SEQ"
      | Let_mut -> "LET_MUT"
      | Assign -> "ASSIGN"
      | Fun -> "FUN"
      | Annotated -> "ANNOTATED"
      | Marked -> "MARKED"
      | Splice -> "SPLICE"
      | Quote -> "QUOTE"
      | Tuple -> "TUPLE"
      | Array -> "ARRAY"
      | Index -> "INDEX"
      | Index_set -> "INDEX_SET"
      | Deref -> "DEREF"
      | Construct -> "CONSTRUCT"
      | Record -> "RECORD"
      | Field -> "FIELD"
      | Record_update -> "RECORD_UPDATE"
      | Store -> "STORE"
      | Match -> "MATCH"
      | Poly_record -> "POLY_RECORD"
      | Poly_field -> "POLY_FIELD"
      | Poly_extend -> "POLY_EXTEND"
      | Poly_restrict -> "POLY_RESTRICT"
      | Poly_update -> "POLY_UPDATE"
      | Poly_variant -> "POLY_VARIANT"
      | Expect -> "EXPECT"
      | External -> "EXTERNAL"
      | Type -> "TYPE"
      | Error -> "ERROR"
      | Addr -> "ADDR"
      | Offset -> "OFFSET"
      | Viewpoint -> "VIEWPOINT"
      | At_offset -> "AT_OFFSET"
    ;;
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
      | Sig_stub
    [@@deriving sexp_of, equal, compare, hash, enumerate]
  end

  include T
  include Make_ocaml (T)
end

let magic = "STGC"
let version = 2
let initial_quote_stamp = 1 lsl 40
let no_ref = 0xFFFF_FFFF

module C_header = struct
  let to_string () =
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
      ; sprintf
          "#define STAG_INITIAL_QUOTE_STAMP (UINT64_C(1) << %d)\n"
          (Int.floor_log2 initial_quote_stamp)
      ; sprintf "#define STAG_STATIC_PTR_NONE ((uint32_t)0x%XU)\n\n" no_ref
      ; String.concat
          ~sep:"\n"
          [ Lit.c_enum ()
          ; Var_ref.c_enum ()
          ; Marker.c_enum ()
          ; Pat_rest.c_enum ()
          ; Pat.c_enum ()
          ; Provider.c_enum ()
          ; Subs.c_enum ()
          ; Offset_step.c_enum ()
          ; Expr.c_enum ()
          ]
      ; "\n#endif /* STAG_CODE_WIRE_H */\n"
      ]
  ;;
end
