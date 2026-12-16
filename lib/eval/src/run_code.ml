open! Import

module Capture_box = struct
  type t =
    { bytes : int
    ; ptr_bitmap : int64 array
    }
  [@@deriving equal, sexp_of]
end

module Decoded = struct
  module Recorded = struct
    type t =
      { instance : int
      ; entry : int
      }
    [@@deriving sexp_of]
  end

  module Package_slot = struct
    type kind =
      | Val of Recorded.t
      | Unsized_val of Recorded.t
      | Mut of Recorded.t
      | Unsized_mut of Recorded.t
      | Exn
    [@@deriving sexp_of]

    type t =
      { path : string list
      ; kind : kind
      }
    [@@deriving sexp_of]
  end

  module Var_ref = struct
    type t =
      | Local of Typed.Ident.t
      | Persistent_local of Typed.Ident.t
      | Toplevel of Syntax.Decl_name.t
      | Free of string
      | Prim of Prim.t
      | Intrinsic of Intrinsic.t
    [@@deriving sexp_of]
  end

  module Provider = struct
    type t =
      | Local of Typed.Ident.t
      | Toplevel of Canonical_name.t
      | Outside_quote
      | Sealed
    [@@deriving sexp_of]
  end

  module Exn_tag_ref = struct
    type t =
      | Local of Var_ref.t
      | Package_slot of
          { pkg : Var_ref.t
          ; index : int
          ; slot_kinds : Package_slot.t list
          }
    [@@deriving sexp_of]
  end

  module Pattern = struct
    type t =
      { desc : desc
      ; ty : Recorded.t
      }

    and desc =
      | Any
      | Var of Typed.Ident.t
      | Lit of Syntax.Lit.t
      | Tuple of t list
      | Array of
          { items : t list
          ; open_ : bool
          }
      | Deref of t
      | Construct of Syntax.Decl_name.t * t list
      | Record of (Syntax.Decl_name.t * t) list
      | Poly_variant of string * t option
      | Poly_record of
          { fields : (string * t) list
          ; rest : Typed.Pattern.Rest.t
          }
      | Dynamic_exception of
          { tag : Exn_tag_ref.t
          ; arg_tys : Recorded.t list
          ; modalities : Member_modality.t list
          ; args : t list
          }
      | Or of t * t
    [@@deriving sexp_of]
  end

  module Mut_target = struct
    type 'e t =
      | Local of Typed.Ident.t
      | Toplevel of Syntax.Decl_name.t
      | Package_slot of
          { pkg : 'e
          ; index : int
          ; slot_kinds : Package_slot.t list
          ; content_ty : Recorded.t
          }
    [@@deriving sexp_of]
  end

  module Exn_source = struct
    type 'e t =
      | Static of Canonical_name.t
      | Local of Var_ref.t
      | Package_slot of
          { pkg : 'e
          ; index : int
          ; slot_kinds : Package_slot.t list
          }
    [@@deriving sexp_of]
  end

  module Pack_slot = struct
    type 'e t =
      | Val of 'e
      | Mut of 'e Mut_target.t
      | Exn of 'e Exn_source.t
    [@@deriving sexp_of]
  end

  module Offset_step = struct
    type t =
      | Field of Syntax.Decl_name.t
      | Poly_field of string
    [@@deriving sexp_of]
  end

  module Subs = struct
    type 'e t =
      | Explicit of (string * 'e) list
      | Implicit of Provider.t String.Map.t
    [@@deriving sexp_of]
  end

  module Expr = struct
    type t =
      { desc : desc
      ; ty : Recorded.t
      }

    and desc =
      | Lit of Syntax.Lit.t
      | Var of Var_ref.t
      | App of t * t
      | Annotated of t * Syntax.Annot.t
      | Marked of Typed.Marker.t * t
      | Let of
          { ident : Typed.Ident.t
          ; args : Typed.Ident.t list
          ; annots : (Typed.Ident.t * Syntax.Annot.t) list
          ; result_annot : Syntax.Type_expr.t option
          ; mode : Syntax.Mode_expr.t option
          ; body : t
          ; in_ : t
          }
      | Let_mut of
          { ident : Typed.Ident.t
          ; annot : Syntax.Type_expr.t option
          ; mode : Syntax.Mode_expr.t option
          ; body : t
          ; in_ : t
          }
      | Seq of t * t
      | Assign of Var_ref.t * t
      | Store of t * t
      | Fun of
          { args : Typed.Ident.t Nonempty_list.t
          ; annots : (Typed.Ident.t * Syntax.Annot.t) list
          ; body : t
          }
      | Splice of
          { code : t
          ; subs : t Subs.t
          }
      | Quote of
          { body : t
          ; viewpoint : Module_path.t
          }
      | In_viewpoint of
          { viewpoint : Module_path.t
          ; sealed_ty : Type.ty option
          ; expr : t
          }
      | Tuple of t list
      | Array of t list
      | Index of t * t
      | Index_set of t * t * t
      | Deref of t
      | Addr of t
      | Offset of Offset_step.t list
      | At_offset of t * t
      | Construct of Syntax.Decl_name.t * t list
      | Record of (Syntax.Decl_name.t * t) list
      | Field of t * Syntax.Decl_name.t
      | Record_update of
          { expr : t
          ; fields : (Syntax.Decl_name.t * t) list
          }
      | Match of
          { scrutinee : t
          ; cases : (Pattern.t * t) list
          ; exception_cases : (Pattern.t * t) list
          }
      | Poly_record of (string * t) list
      | Poly_field of t * string
      | Poly_extend of (string * t) list * t
      | Poly_restrict of t * string
      | Poly_update of t * (string * t) list
      | Poly_variant of string * t option
      | Pack of
          { slots : t Pack_slot.t list
          ; slot_kinds : Package_slot.t list
          }
      | Package_get of
          { pkg : t
          ; index : int
          ; slot_kinds : Package_slot.t list
          }
      | Package_get_mut of
          { pkg : t
          ; index : int
          ; slot_kinds : Package_slot.t list
          ; content_ty : Recorded.t
          }
      | Package_set_mut of
          { pkg : t
          ; index : int
          ; slot_kinds : Package_slot.t list
          ; content_ty : Recorded.t
          ; value : t
          }
      | Package_addr of
          { pkg : t
          ; index : int
          ; slot_kinds : Package_slot.t list
          ; content_ty : Recorded.t
          }
      | Package_addr_mut of
          { pkg : t
          ; index : int
          ; slot_kinds : Package_slot.t list
          ; content_ty : Recorded.t
          }
      | Fresh_exn of { name : Canonical_name.t }
      | Dynamic_exn_construct of
          { source : t Exn_source.t
          ; modalities : Member_modality.t list
          ; args : t list
          }
      | Coroutine of
          { literal : Coroutine_id.t
          (** The literal it is a copy of, as the types of the code name its
              frame. *)
          ; arg : Pattern.t
          ; arg_annot : Syntax.Annot.t
          ; ret_annot : Syntax.Type_expr.t option
          ; unboxed_closure : bool
          ; body : t
          }
      | Yield of t
      | Yield_from of t * t
      | Expect of string Located.t
      | Type of Syntax.Type_expr.t
    [@@deriving sexp_of]
  end

  module Capture = struct
    module Kind = struct
      type t =
        | Plain of
            { ty : Recorded.t
            ; binding : Mode.Const.t
            ; box : Capture_box.t
            }
        | Poly of
            { poly_id : int
            ; sub_captures : int list
            }
      [@@deriving sexp_of]
    end

    type t =
      { ident : Typed.Ident.t
      ; direct : bool
      ; kind : Kind.t
      }
    [@@deriving sexp_of]
  end

  module Code = struct
    type t =
      { viewpoint : Module_path.t option
      ; loc : Loc.t
      ; expr : Expr.t
      ; instances : Type_table.t array
      ; captures : Capture.t list
      }
    [@@deriving sexp_of]
  end
end

module Expr = struct
  type t =
    | Typed of
        { expr : Typed.Expr.t
        ; captures : Captures.t
        }
    | Decoded of
        { code : Decoded.Code.t
        ; poly_captures : (Type.ty * Captures.Modes.t) Int.Map.t
        }

  let loc = function
    | Typed { expr; captures = _ } -> expr.loc
    | Decoded { code; poly_captures = _ } -> code.loc
  ;;
end

type t =
  { expr : Expr.t
  ; owner : Typed.Ident.Owner.t
  }
