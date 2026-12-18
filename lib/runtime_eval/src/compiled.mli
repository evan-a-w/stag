open! Import

(** Monomorphised, layout-lowered IR produced by [Lower].

    {1 Evaluation & GC invariants}

    - {b Destination-rooting}: every expression evaluates into a caller-provided
      destination whose pointer words are already rooted (a frame [Slot.t] on
      the unified shadow frame stack, a global's rooted storage, or a newly
      allocated block).
    - {b Frame & global zeroing}: all words of a frame are zeroed on frame
      entry, and global storage starts zeroed.
    - {b Region pointer clearing}:
      [Region { body; clear_words = (first, count) }] records the contiguous
      range of 8-byte words allocated inside [body] (word-aligned at entry and
      exit). Immediately after exiting the region's [Data_stack] frame, the
      evaluator must zero those [count] words starting at [first] so no stale
      pointers into freed region memory remain visible to the GC.
    - {b Match exception handlers}: value arms of a [Match] may carry
      [tail = true] even when [exception_cases] is non-empty; the evaluator must
      uninstall the exception handler once [scrutinee] succeeds and before
      entering the matched value arm. *)

module Fn_id : sig
  type t [@@deriving compare, equal, hash, sexp_of]

  include Comparable.S_plain with type t := t
  include Hashable.S_plain with type t := t

  val of_int : int -> t
  val to_int : t -> int
end

module Global_id : sig
  type t [@@deriving compare, equal, hash, sexp_of]

  include Comparable.S_plain with type t := t
  include Hashable.S_plain with type t := t

  val of_int : int -> t
  val to_int : t -> int
end

module Placement : sig
  type t =
    | Heap
    | Region
    | Caller_region
  [@@deriving sexp_of, compare, equal, hash]

  val of_allocation : Typed.Allocation.Placement.t -> t
end

(** Fast-path specialized saturated primitives. *)
module Prim_op : sig
  type t =
    | Int_add
    | Int_sub
    | Int_mul
    | Int_div
    | Int_rem
    | Int_neg
    | Int_equal
    | Int_compare
    | Int_lt
    | Int_le
    | Int_gt
    | Int_ge
    | Int_band
    | Int_bor
    | Int_bxor
    | Int_bnot
    | Int_ult
    | Int_ule
    | Int_ugt
    | Int_uge
    | Bool_not
    | Bool_equal
    | Char_equal
    | Char_code
    | Char_of_code
    | String_equal
    | String_compare
    | String_length
    | String_get
  [@@deriving sexp_of, compare, equal]

  module Slow : sig
    type t =
      | Print_string
      | Print_endline
      | Print_int
      | Print_char
      | Prerr_string
      | Prerr_endline
      | Flush
      | Read_line
      | Read_all_stdin
      | Read_file
      | Write_file
      | Argv
      | Int_to_string
      | Int_of_string_exn
      | String_concat
      | String_append
      | String_sub
      | Char_to_string
    [@@deriving sexp_of, compare, equal]
  end

  module Classification : sig
    type fast := t

    type t =
      | Fast of fast
      | Slow of Slow.t
    [@@deriving sexp_of, compare, equal]
  end

  val classify : Prim.t -> Classification.t
  val of_prim : Prim.t -> t option
end

module Capture_src : sig
  type t =
    | Local of Slot.t
    | Outer_capture of Layout.Place.t
    | Self_closure
  [@@deriving sexp_of]
end

module Capture : sig
  type t =
    { src : Capture_src.t
    ; dst : Layout.Place.t
    }
  [@@deriving sexp_of]
end

module Quote_capture : sig
  type t =
    { ident : Typed.Ident.t
    ; kind : kind
    }

  and kind =
    | Value of
        { src : Capture_src.t
        ; is_cell : bool
        ; ty : Mono_type.Mono_ty.t
        ; capture_ty : Mono_type.Mono_ty.t
        ; capture_modes : Captures.Modes.t
        }
    | Fn of
        { fn_id : Fn_id.t
        ; ty : Mono_type.Mono_ty.t
        ; capture_ty : Mono_type.Mono_ty.t
        ; capture_modes : Captures.Modes.t
        }
    | Generic_fn of
        { self : Typed.Ident.t
        ; params : Typed.Ident.t list
        ; body : Typed.Expr.t
        ; partials : Typed.Allocation.Id.t list
        ; made : Typed.Allocation.Id.t option
        ; scheme : Mono_type.Mono_ty.t
        ; mode : Mode.Const.t
        ; owner : Typed.Allocation.Owner.t option
        ; viewpoint : Module_path.t option
        ; captures : t array
        ; parent_subst : Mono_type.Subst.t
        ; parent_default_poly : bool
        }
    | Generic_value of
        { body : Typed.Expr.t
        ; scheme : Mono_type.Mono_ty.t
        ; mode : Mode.Const.t
        ; owner : Typed.Allocation.Owner.t option
        ; viewpoint : Module_path.t option
        ; captures : t array
        ; parent_subst : Mono_type.Subst.t
        ; parent_default_poly : bool
        }
    | Persistent_value of
        { persistent_ident : Typed.Ident.t
        ; global : Global_id.t
        ; capture_ty : Mono_type.Mono_ty.t
        ; capture_modes : Captures.Modes.t
        } (** A value made at compile time, which [global] holds. *)
  [@@deriving sexp_of]

  module Kind : sig
    type capture := t

    type t = kind =
      | Value of
          { src : Capture_src.t
          ; is_cell : bool
          ; ty : Mono_type.Mono_ty.t
          ; capture_ty : Mono_type.Mono_ty.t
          ; capture_modes : Captures.Modes.t
          }
      | Fn of
          { fn_id : Fn_id.t
          ; ty : Mono_type.Mono_ty.t
          ; capture_ty : Mono_type.Mono_ty.t
          ; capture_modes : Captures.Modes.t
          }
      | Generic_fn of
          { self : Typed.Ident.t
          ; params : Typed.Ident.t list
          ; body : Typed.Expr.t
          ; partials : Typed.Allocation.Id.t list
          ; made : Typed.Allocation.Id.t option
          ; scheme : Mono_type.Mono_ty.t
          ; mode : Mode.Const.t
          ; owner : Typed.Allocation.Owner.t option
          ; viewpoint : Module_path.t option
          ; captures : capture array
          ; parent_subst : Mono_type.Subst.t
          ; parent_default_poly : bool
          }
      | Generic_value of
          { body : Typed.Expr.t
          ; scheme : Mono_type.Mono_ty.t
          ; mode : Mode.Const.t
          ; owner : Typed.Allocation.Owner.t option
          ; viewpoint : Module_path.t option
          ; captures : capture array
          ; parent_subst : Mono_type.Subst.t
          ; parent_default_poly : bool
          }
      | Persistent_value of
          { persistent_ident : Typed.Ident.t
          ; global : Global_id.t
          ; capture_ty : Mono_type.Mono_ty.t
          ; capture_modes : Captures.Modes.t
          }
    [@@deriving sexp_of]
  end
end

module Array_pop_plan : sig
  type t =
    { none_plan : Layout.Write_plan.t
    ; some_plan : (Layout.Write_plan.t * Layout.Place.t) option
    }
  [@@deriving sexp_of, compare, equal, hash]
end

module Array_info : sig
  type t =
    { elem_layout : Layout.t
    ; pop_plan : Array_pop_plan.t option
    }
  [@@deriving sexp_of, compare, equal, hash]
end

(** A call of [Unsafe.Raw_ptr.static_buf] in one instance of the code around it
    by its types: each gets a buffer of its own, as an instance of a function
    lowered for another type is another function, while instances that differ
    only in their modes share it. *)
module Static_buf_site : sig
  type t =
    | Program of int (** In the program's own code: unique in it. *)
    | Run of int
    (** In the code of a run, which owns it: numbered in the order [Lower] first
        reaches each when it lowers the run, which the code and the types of its
        captures alone decide (its instances are made where lowering first uses
        them, and are its own), so lowering the same code again numbers it
        alike. *)
  [@@deriving sexp_of, compare, equal, hash]
end

(** What an intrinsic needs of the types it is applied at. *)
module Intrinsic_info : sig
  type t =
    | Array of Array_info.t
    | Run of { result_ty : Mono_type.Mono_ty.t }
    (** The type the code is run at, with its weak variables. *)
    | Erase of
        { inner_ty : Mono_type.Mono_ty.t option
        ; caller_viewpoint : Module_path.t option
        }
    (** The unexpanded inner code type and caller viewpoint at
        [Stag.Code.erase]. *)
    | Static_buf of Static_buf_site.t
    | Cell of Mono_type.Mono_ty.t
    (** Concrete element type for first-class [Ptr_make]/[Box_make]. *)
    | Size_of of int
    (** Folded byte size [Layout.bytes] for [Stag.Layout.size_of]. *)
  [@@deriving sexp_of, compare, equal, hash]
end

module Pkg_ref : sig
  type t =
    | Local of Slot.t
    | Outer_capture of Layout.Place.t
    | Global of
        { id : Global_id.t
        ; loc : Loc.t
        }
  [@@deriving sexp_of]
end

module Pattern : sig
  module Variant_remap : sig
    type t =
      { src_case : int
      ; src_payload : Layout.Place.t
      ; dst_write_plan : Layout.Write_plan.t option
      ; dst_payload : Layout.Place.t
      }
    [@@deriving sexp_of]
  end

  type t =
    | Any
    | Never
    (** Unmatchable in this monomorphic instantiation (eg. an absent polymorphic
        variant tag or an unstored uninhabited case). *)
    | Bind of Slot.t
    | Bind_variant_narrow of
        { slot : Slot.t
        ; src_discriminant : Layout.Discriminant.t
        ; cases : Variant_remap.t array
        }
    (** Binds a catch-all variable whose polymorphic variant type was narrowed
        by earlier arms, remapping active cases from the scrutinee's union
        layout into [slot]'s narrower union layout. *)
    | Lit of Syntax.Lit.t
    | Tuple of (Layout.Place.t * t) array
    | Array of
        { elem_layout : Layout.t
        ; items : t array
        ; open_ : bool
        }
    | Deref of
        { content_layout : Layout.t
        ; inner : t
        }
    | Construct of
        { discriminant : Layout.Discriminant.t
        ; case : int
        ; args : (Layout.Place.t * t) array
        }
    | Construct_exn of
        { name : Canonical_name.t
        ; payload_layout : Layout.t
        ; args : (Layout.Place.t * t) array
        }
    | Dynamic_exception of
        { tag : exn_tag_ref
        ; payload_layout : Layout.t
        ; args : (Layout.Place.t * t) array
        }
    | Record of (Layout.Place.t * t) array
    | Poly_record_rest of
        { fields : (Layout.Place.t * t) array
        ; rest_slot : Slot.t
        ; rest_copy : (Layout.Place.t * Layout.Place.t) array
        (** [(src_in_scrutinee, dst_in_rest)] *)
        }
    | Or of t * t
    | Error of Loc.t

  and exn_tag_ref =
    | Local of Pkg_ref.t
    | Package_slot of
        { pkg : Pkg_ref.t
        ; place : Layout.Place.t
        }
  [@@deriving sexp_of]
end

module Expr : sig
  type t =
    | Lit of Syntax.Lit.t
    | Local of Slot.t
    | Capture of Layout.Place.t
    | Self_closure
    | Global of
        { id : Global_id.t
        ; loc : Loc.t
        }
    | Free_var of
        { name : string
        ; loc : Loc.t
        }
    | Make_closure of
        { fn : Fn_id.t
        ; placement : Placement.t
        ; env_layout : Layout.t
        ; captures : Capture.t array
        }
    | Call_direct of
        { fn : Fn_id.t
        ; args : t array
        ; arg_slots : Slot.t array
        ; tail : bool
        ; loc : Loc.t
        }
    | Call_indirect of
        { fn : t
        ; fn_slot : Slot.t
        ; arg : t
        ; arg_slot : Slot.t
        ; tail : bool
        ; loc : Loc.t
        }
    | Prim_op of
        { op : Prim_op.t
        ; args : t array
        ; arg_slots : Slot.t array
        ; loc : Loc.t
        }
    | Prim_call of
        { prim : Prim.t
        ; args : t array
        ; arg_slots : Slot.t array
        ; loc : Loc.t
        }
    | Prim_partial of
        { prim : Prim.t
        ; args : t array
        ; arg_slots : Slot.t array
        ; placement : Placement.t
        ; loc : Loc.t
        }
    | Prim_val of
        { prim : Prim.t
        ; placement : Placement.t
        }
    | Ptr_make of
        { value : t
        ; value_slot : Slot.t
        ; content_layout : Layout.t
        ; content_ty : Type.ty
        ; placement : Placement.t
        }
    | Box_make of
        { value : t
        ; value_slot : Slot.t
        ; content_layout : Layout.t
        ; content_ty : Type.ty
        ; placement : Placement.t
        }
    | Intrinsic_call of
        { intrinsic : Intrinsic.t
        ; args : t array
        ; arg_slots : Slot.t array
        ; intrinsic_info : Intrinsic_info.t option
        ; placement : Placement.t
        ; loc : Loc.t
        }
    | Intrinsic_partial of
        { intrinsic : Intrinsic.t
        ; args : t array
        ; arg_slots : Slot.t array
        ; intrinsic_info : Intrinsic_info.t option
        ; param_layouts : Layout.t array
        ; result_layout : Layout.t
        ; placement : Placement.t
        ; loc : Loc.t
        }
    | Intrinsic_val of
        { intrinsic : Intrinsic.t
        ; intrinsic_info : Intrinsic_info.t option
        ; param_layouts : Layout.t array
        ; result_layout : Layout.t
        ; placement : Placement.t
        ; loc : Loc.t
        }
    | External_call of
        { symbol : string
        ; kind : External_kind.t
        ; args : t array
        ; arg_slots : Slot.t array
        ; loc : Loc.t
        }
    | External_val of
        { symbol : string
        ; kind : External_kind.t
        ; loc : Loc.t
        }
    | Tuple of (Layout.Place.t * t) array
    | Array of
        { elem_layout : Layout.t
        ; items : t array
        ; item_slots : Slot.t array
        ; placement : Placement.t
        ; loc : Loc.t
        }
    | Array_index of
        { arr : t
        ; arr_slot : Slot.t
        ; idx : t
        ; idx_slot : Slot.t
        ; elem_layout : Layout.t
        ; loc : Loc.t
        }
    | Element_addr of
        { arr : t
        ; arr_slot : Slot.t
        ; idx : t
        ; idx_slot : Slot.t
        ; elem_layout : Layout.t
        ; loc : Loc.t
        }
    | Interior of
        { base : t (** A pointer. *)
        ; base_slot : Slot.t
        ; offset : int
        }
    | Interior_at of
        { base : t (** A pointer. *)
        ; base_slot : Slot.t
        ; offset : t (** An [offset]: a byte offset. *)
        ; offset_slot : Slot.t
        }
    | Array_index_set of
        { arr : t
        ; arr_slot : Slot.t
        ; idx : t
        ; idx_slot : Slot.t
        ; value : t
        ; value_slot : Slot.t
        ; elem_layout : Layout.t
        ; loc : Loc.t
        }
    | Record of (Layout.Place.t * t) array
    | Record_update of
        { base : t
        ; base_slot : Slot.t
        ; copy_fields : (Layout.Place.t * Layout.Place.t) array
        (** [(src_in_base, dst_in_result)] for unchanged fields. *)
        ; updates : (Layout.Place.t * t) array
        (** [(dst_in_result, expr)] for updated fields. *)
        }
    | Poly_extend of
        { added : (Layout.Place.t * Slot.t * t) array
        ; base : t
        ; base_slot : Slot.t
        ; copy_fields : (Layout.Place.t * Layout.Place.t) array
        (** [(src_in_base, dst_in_result)] *)
        }
    | Poly_restrict of
        { base : t
        ; base_slot : Slot.t
        ; copy_fields : (Layout.Place.t * Layout.Place.t) array
        (** [(src_in_base, dst_in_result)] *)
        }
    | Field of
        { expr : t
        ; expr_slot : Slot.t
        ; place : Layout.Place.t
        }
    | Construct of
        { case : int
        ; write_plan : Layout.Write_plan.t option
        (** [None] if the case is uninhabited and never stored. *)
        ; args : (Layout.Place.t * Slot.t * t) array
        }
    | Construct_exn of
        { name : Canonical_name.t
        ; payload_layout : Layout.t
        ; args : (Layout.Place.t * Slot.t * t) array
        ; arg_tys : Mono_type.Mono_ty.t array
        }
    | Deref of
        { ptr : t
        ; ptr_slot : Slot.t
        ; content_layout : Layout.t
        }
    | Store of
        { ptr : t
        ; ptr_slot : Slot.t
        ; place : Layout.Place.t
        ; value : t
        ; value_slot : Slot.t
        }
    | Let of
        { slot : Slot.t
        ; body : t
        ; in_ : t
        }
    | Let_mut of
        { slot : Slot.t
        ; body : t
        ; in_ : t
        }
    | Let_mut_cell of
        { slot : Slot.t
        ; value_slot : Slot.t
        ; content_layout : Layout.t
        ; content_ty : Type.ty
        ; placement : Placement.t
        ; recursive : bool
        (** The cell is made (zeroed) before [body] is evaluated, which refers
            to it, and [body]'s value is stored in it: a value referring to
            itself within its closures. *)
        ; body : t
        ; in_ : t
        }
    | Assign_local of
        { slot : Slot.t
        ; value : t
        ; value_slot : Slot.t
        }
    | Assign_global of
        { global : Global_id.t
        ; value : t
        ; value_slot : Slot.t
        ; loc : Loc.t
        }
    | Seq of
        { first : t
        ; first_slot : Slot.t
        ; second : t
        }
    | Region of
        { body : t
        ; clear_words : int * int
        (** [(first_word, count)] of 8-byte frame words allocated inside [body]
            to zero immediately after exiting the region. *)
        }
    | Exclave of t
    | Machine of
        { entry : t
        ; blocks : t array
        ; loc : Loc.t (** Of the coroutine: each [Goto] is a step of it. *)
        }
    (** A coroutine's resume: runs [entry], then each block a [Goto] names, in
        turn, until one ends without a [Goto]: its value is the last one's. *)
    | Goto of int
    (** Only in tail position of [Machine]'s [entry] or a block, outside any
        [Match]'s scrutinee: continues at that block. *)
    | Match of
        { scrutinee : t
        ; scrutinee_slot : Slot.t
        ; scrutinee_ty : Mono_type.Mono_ty.t
        ; cases : match_case array
        ; exception_cases : match_case array
        ; loc : Loc.t
        }
    | Quote of
        { body : Typed.Expr.t
        ; viewpoint : Module_path.t
        ; types : Instance_types.t
        (** Of [body]'s nodes, as the instance making the code has them. *)
        ; splices : (t * Slot.t * Type.ty) array
        ; captures : Quote_capture.t array
        ; placement : Placement.t
        ; level : int
        }
    | Type_val of Syntax.Type_expr.t
    | Expect of string Located.t
    | Error of Loc.t
    | Pack of
        { placement : Placement.t
        ; pkg_layout : Layout.t
        ; slots : (Layout.Place.t * pack_slot) array
        ; meta : package_meta
        }
    | Package_get of
        { pkg : t
        ; pkg_slot : Slot.t
        ; place : Layout.Place.t
        }
    | Package_get_mut of
        { pkg : t
        ; pkg_slot : Slot.t
        ; place : Layout.Place.t
        ; content_layout : Layout.t
        }
    | Package_set_mut of
        { pkg : t
        ; pkg_slot : Slot.t
        ; place : Layout.Place.t
        ; content_layout : Layout.t
        ; value : t
        ; value_slot : Slot.t
        }
    | Package_addr_inline of
        { pkg : t
        ; pkg_slot : Slot.t
        ; offset : int
        }
    | Package_addr_ptr of
        { pkg : t
        ; pkg_slot : Slot.t
        ; place : Layout.Place.t
        }
    | Fresh_exn of { name : Canonical_name.t }
    | Dynamic_exn_construct of
        { source : exn_source
        ; payload_layout : Layout.t
        ; args : (Layout.Place.t * Slot.t * t) array
        ; arg_tys : Mono_type.Mono_ty.t array
        }

  and exn_source =
    | Static of Canonical_name.t
    | Tag_expr of
        { expr : t
        ; slot : Slot.t
        }
    | Pkg_slot of
        { pkg : t
        ; pkg_slot : Slot.t
        ; place : Layout.Place.t
        }

  and pack_slot =
    | Val of
        { expr : t
        ; slot : Slot.t
        }
    | Unsized_val_inline of
        { expr : t
        ; slot : Slot.t
        ; trail_place : Layout.Place.t
        ; trail_addr_offset : int
        }
    | Unsized_val_pkg_slot of
        { pkg : t
        ; pkg_slot : Slot.t
        ; place : Layout.Place.t
        }
    | Mut_local of Slot.t
    | Mut_local_inline of
        { slot : Slot.t
        ; trail_place : Layout.Place.t
        ; trail_addr_offset : int
        }
    | Mut_capture of Layout.Place.t
    | Mut_global of
        { global : Global_id.t
        ; loc : Loc.t
        }
    | Mut_pkg_slot of
        { pkg : t
        ; pkg_slot : Slot.t
        ; place : Layout.Place.t
        }
    | Exn_static of Canonical_name.t
    | Exn_tag_expr of
        { expr : t
        ; slot : Slot.t
        }
    | Exn_pkg_slot of
        { pkg : t
        ; pkg_slot : Slot.t
        ; place : Layout.Place.t
        }

  and package_meta_slot =
    | Meta_val of
        { place : Layout.Place.t
        ; ty : Mono_type.Mono_ty.t
        ; from_pkg_slot : (Slot.t * int) option
        }
    | Meta_unsized_val_inline of
        { ptr_place : Layout.Place.t
        ; trail_place : Layout.Place.t
        ; trail_addr_offset : int
        ; ty : Mono_type.Mono_ty.t
        }
    | Meta_unsized_val_pkg_slot of
        { ptr_place : Layout.Place.t
        ; pkg_slot : Slot.t
        ; src_index : int
        ; ty : Mono_type.Mono_ty.t
        }
    | Meta_mut_ptr of
        { ptr_place : Layout.Place.t
        ; ty : Mono_type.Mono_ty.t
        ; from_pkg_slot : (Slot.t * int) option
        }
    | Meta_mut_inline of
        { ptr_place : Layout.Place.t
        ; trail_place : Layout.Place.t
        ; trail_addr_offset : int
        ; ty : Mono_type.Mono_ty.t
        }
    | Meta_exn of { place : Layout.Place.t }

  and package_meta =
    { layout : Layout.t
    ; slots : package_meta_slot array
    }

  and match_case =
    { pattern : Pattern.t
    ; body : t
    }
  [@@deriving sexp_of]
end

(** A [Machine], checked: each [Goto] is in tail position of [entry] or a block
    (not in a [Region], an [Exclave], a [Match]'s scrutinee or a non-final part
    of anything), and names one of [blocks]. A nested [Machine] is checked when
    it is made. *)
val machine
  :  entry:Expr.t
  -> blocks:Expr.t array
  -> loc:Loc.t
  -> Expr.t Or_error.t

module Match_case : sig
  type t = Expr.match_case =
    { pattern : Pattern.t
    ; body : Expr.t
    }
  [@@deriving sexp_of]
end

module Fn : sig
  type t =
    { id : Fn_id.t
    ; name : string
    ; params : Slot.t array
    ; param_tys : Mono_type.Mono_ty.t array
    ; frame : Frame_layout.t
    ; env_layout : Layout.t
    ; env_fields : (Mono_type.Mono_ty.t * bool) array
    ; partials : Placement.t array
    ; body : Expr.t
    ; result_layout : Layout.t
    ; result_ty : Mono_type.Mono_ty.t
    ; export : (string * C_signature.t) option
    ; owner_slot : Slot.t option
    (** Of a run's function: the frame slot holding its owner's handle while it
        runs ([Run_owner]). *)
    }
  [@@deriving sexp_of]
end

module Global : sig
  module Kind : sig
    type t =
      | Value of
          { init : Expr.t
          ; frame : Frame_layout.t
          ; mutable_ : bool
          ; loc : Loc.t
          }
      | Function of Fn_id.t
      | Persistent of Typed.Ident.t
    [@@deriving sexp_of]
  end

  type t =
    { id : Global_id.t
    ; name : string
    ; ident : Typed.Ident.t
    ; layout : Layout.t
    ; ty : Mono_type.Mono_ty.t
    ; kind : Kind.t
    }
  [@@deriving sexp_of]
end

module Expr_unit : sig
  type t =
    { bindings : (Typed.Ident.t * Slot.t) array
    ; frame : Frame_layout.t
    ; body : Expr.t
    ; result_layout : Layout.t
    ; result_ty : Mono_type.Mono_ty.t
    }
  [@@deriving sexp_of]
end
