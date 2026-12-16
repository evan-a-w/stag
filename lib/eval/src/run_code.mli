open! Import

(** The box a capture of code is passed to its run in: its total byte size and
    normalized word-level pointer bitmap (matching [Bitmap.to_words]). *)
module Capture_box : sig
  type t =
    { bytes : int
    ; ptr_bitmap : int64 array
    }
  [@@deriving equal, sexp_of]
end

(** Pre-recheck AST decoded from a serialized runtime quote (under
    [-runtime-codegen]), carrying only what re-checking consumes: no inferred
    types, allocation sites, record layouts, or constructor/field indices, and
    structured [Syntax.Decl_name.t] / [Canonical_name.t] for references to
    declarations. *)
module Decoded : sig
  (** A node's type, as the code recorded it: entry [entry] of the code's
      instance [instance] ([Code.instances]). *)
  module Recorded : sig
    type t =
      { instance : int
      ; entry : int
      }
    [@@deriving sexp_of]
  end

  module Package_slot : sig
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

  module Var_ref : sig
    type t =
      | Local of Typed.Ident.t
      | Persistent_local of Typed.Ident.t
      | Toplevel of Syntax.Decl_name.t
      | Free of string
      | Prim of Prim.t
      | Intrinsic of Intrinsic.t
    [@@deriving sexp_of]
  end

  module Provider : sig
    type t =
      | Local of Typed.Ident.t
      | Toplevel of Canonical_name.t
      | Outside_quote
      | Sealed
    [@@deriving sexp_of]
  end

  module Exn_tag_ref : sig
    type t =
      | Local of Var_ref.t
      | Package_slot of
          { pkg : Var_ref.t
          ; index : int
          ; slot_kinds : Package_slot.t list
          }
    [@@deriving sexp_of]
  end

  module Pattern : sig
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

  module Mut_target : sig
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

  module Exn_source : sig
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

  module Pack_slot : sig
    type 'e t =
      | Val of 'e
      | Mut of 'e Mut_target.t
      | Exn of 'e Exn_source.t
    [@@deriving sexp_of]
  end

  module Offset_step : sig
    type t =
      | Field of Syntax.Decl_name.t
      | Poly_field of string
    [@@deriving sexp_of]
  end

  module Subs : sig
    type 'e t =
      | Explicit of (string * 'e) list
      | Implicit of Provider.t String.Map.t
    [@@deriving sexp_of]
  end

  module Expr : sig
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
          } (** Its [ty] is as seen from outside [viewpoint]. *)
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

  module Capture : sig
    module Kind : sig
      type t =
        | Plain of
            { ty : Recorded.t
            ; binding : Mode.Const.t
            ; box : Capture_box.t
            (** As the code was built: the run must lay the capture out so. *)
            }
        | Poly of
            { poly_id : int
            ; sub_captures : int list
            (** Indices into [Code.captures] (each strictly less than this
                capture's index). *)
            }
      [@@deriving sexp_of]
    end

    type t =
      { ident : Typed.Ident.t
      ; direct : bool
      (** Whether the code's body refers to this capture directly (rather than
          only reaching it through a [Poly] capture's [sub_captures]). *)
      ; kind : Kind.t
      }
    [@@deriving sexp_of]
  end

  module Code : sig
    (** [expr] is typed as [viewpoint], where the code was built, sees it; [loc]
        is where it was built. *)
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

module Expr : sig
  type t =
    | Typed of
        { expr : Typed.Expr.t
        ; captures : Captures.t
        (** Its [Bound] captures are bound around it, and none may be at an
            unknown type. *)
        }
    | Decoded of
        { code : Decoded.Code.t
        ; poly_captures : (Type.ty * Captures.Modes.t) Int.Map.t
        (** By [poly_id], the instantiated scheme and modes of each [Poly]
            capture in [code.captures]. *)
        }
    (** Its captures are bound around it, at their recorded types or schemes,
        none of which may have a weak variable: each node is checked at its
        recorded type. *)

  val loc : t -> Loc.t
end

(** Code [Stag.Code.run] checks anew: as the interpreters hold it, or as
    compiled code holds it, decoded. *)
type t =
  { expr : Expr.t
  ; owner : Typed.Ident.Owner.t
  (** Of the binders [expr] binds and of its [Bound] and [Polymorphic] captures,
      which the check gives their infos and modes, and which nothing else uses. *)
  }
