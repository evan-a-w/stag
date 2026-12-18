open! Import

module Fn_id = struct
  include Int

  let of_int = Fn.id
  let to_int = Fn.id
end

module Global_id = struct
  include Int

  let of_int = Fn.id
  let to_int = Fn.id
end

module Placement = struct
  type t =
    | Heap
    | Region
    | Caller_region
  [@@deriving sexp_of, compare, equal, hash]

  let of_allocation : Typed.Allocation.Placement.t -> t = function
    | Heap -> Heap
    | Region -> Region
    | Caller_region -> Caller_region
  ;;
end

module Prim_op = struct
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

  module Slow = struct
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

  module Classification = struct
    type fast = t [@@deriving sexp_of, compare, equal]

    type t =
      | Fast of fast
      | Slow of Slow.t
    [@@deriving sexp_of, compare, equal]
  end

  let classify prim : Classification.t =
    match Prim.kind prim with
    | Int_add -> Fast Int_add
    | Int_sub -> Fast Int_sub
    | Int_mul -> Fast Int_mul
    | Int_div -> Fast Int_div
    | Int_rem -> Fast Int_rem
    | Int_neg -> Fast Int_neg
    | Int_equal -> Fast Int_equal
    | Int_compare -> Fast Int_compare
    | Int_lt -> Fast Int_lt
    | Int_le -> Fast Int_le
    | Int_gt -> Fast Int_gt
    | Int_ge -> Fast Int_ge
    | Int_band -> Fast Int_band
    | Int_bor -> Fast Int_bor
    | Int_bxor -> Fast Int_bxor
    | Int_bnot -> Fast Int_bnot
    | Int_ult -> Fast Int_ult
    | Int_ule -> Fast Int_ule
    | Int_ugt -> Fast Int_ugt
    | Int_uge -> Fast Int_uge
    | Bool_not -> Fast Bool_not
    | Bool_equal -> Fast Bool_equal
    | Char_equal -> Fast Char_equal
    | Char_code -> Fast Char_code
    | Char_of_code -> Fast Char_of_code
    | String_equal -> Fast String_equal
    | String_compare -> Fast String_compare
    | String_length -> Fast String_length
    | String_get -> Fast String_get
    | Print_string -> Slow Print_string
    | Print_endline -> Slow Print_endline
    | Print_int -> Slow Print_int
    | Print_char -> Slow Print_char
    | Prerr_string -> Slow Prerr_string
    | Prerr_endline -> Slow Prerr_endline
    | Flush -> Slow Flush
    | Read_line -> Slow Read_line
    | Read_all_stdin -> Slow Read_all_stdin
    | Read_file -> Slow Read_file
    | Write_file -> Slow Write_file
    | Argv -> Slow Argv
    | Int_to_string -> Slow Int_to_string
    | Int_of_string_exn -> Slow Int_of_string_exn
    | String_concat -> Slow String_concat
    | String_append -> Slow String_append
    | String_sub -> Slow String_sub
    | Char_to_string -> Slow Char_to_string
  ;;

  let of_prim prim =
    match classify prim with
    | Fast op -> Some op
    | Slow _ -> None
  ;;
end

module Capture_src = struct
  type t =
    | Local of Slot.t
    | Outer_capture of Layout.Place.t
    | Self_closure
  [@@deriving sexp_of]
end

module Capture = struct
  type t =
    { src : Capture_src.t
    ; dst : Layout.Place.t
    }
  [@@deriving sexp_of]
end

module Quote_capture = struct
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
        }
  [@@deriving sexp_of]

  module Kind = struct
    type capture = t [@@deriving sexp_of]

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

module Array_pop_plan = struct
  type t =
    { none_plan : Layout.Write_plan.t
    ; some_plan : (Layout.Write_plan.t * Layout.Place.t) option
    }
  [@@deriving sexp_of, compare, equal, hash]
end

module Array_info = struct
  type t =
    { elem_layout : Layout.t
    ; pop_plan : Array_pop_plan.t option
    }
  [@@deriving sexp_of, compare, equal, hash]
end

module Static_buf_site = struct
  type t =
    | Program of int
    | Run of int
  [@@deriving sexp_of, compare, equal, hash]
end

module Intrinsic_info = struct
  type t =
    | Array of Array_info.t
    | Run of { result_ty : Mono_type.Mono_ty.t }
    | Erase of
        { inner_ty : Mono_type.Mono_ty.t option
        ; caller_viewpoint : Module_path.t option
        }
    | Static_buf of Static_buf_site.t
    | Cell of Mono_type.Mono_ty.t
    | Size_of of int
  [@@deriving sexp_of, compare, equal, hash]
end

module Pkg_ref = struct
  type t =
    | Local of Slot.t
    | Outer_capture of Layout.Place.t
    | Global of
        { id : Global_id.t
        ; loc : Loc.t
        }
  [@@deriving sexp_of]
end

module Pattern = struct
  module Variant_remap = struct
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
    | Bind of Slot.t
    | Bind_variant_narrow of
        { slot : Slot.t
        ; src_discriminant : Layout.Discriminant.t
        ; cases : Variant_remap.t array
        }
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

module Expr = struct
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
        ; elem_layout : Layout.t (** Pointer-free. *)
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
        ; updates : (Layout.Place.t * t) array
        }
    | Poly_extend of
        { added : (Layout.Place.t * Slot.t * t) array
        ; base : t
        ; base_slot : Slot.t
        ; copy_fields : (Layout.Place.t * Layout.Place.t) array
        }
    | Poly_restrict of
        { base : t
        ; base_slot : Slot.t
        ; copy_fields : (Layout.Place.t * Layout.Place.t) array
        }
    | Field of
        { expr : t
        ; expr_slot : Slot.t
        ; place : Layout.Place.t
        }
    | Construct of
        { case : int
        ; write_plan : Layout.Write_plan.t option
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
        }
    | Exclave of t
    | Machine of
        { entry : t
        ; blocks : t array
        ; loc : Loc.t
        }
    | Goto of int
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

module Expr_children = struct
  let iter (t : Expr.t) ~(f : tail:bool -> Expr.t -> unit) =
    let sub e = f ~tail:false e in
    let subs es = Array.iter es ~f:sub in
    let placed items = Array.iter items ~f:(fun (_, e) -> sub e) in
    let placed_slot items = Array.iter items ~f:(fun (_, _, e) -> sub e) in
    let cases (cs : Expr.match_case array) =
      Array.iter cs ~f:(fun (c : Expr.match_case) -> f ~tail:true c.body)
    in
    match t with
    | Lit _
    | Local _
    | Capture _
    | Self_closure
    | Global _
    | Free_var _
    | Make_closure _
    | Prim_val _
    | Intrinsic_val _
    | External_val _
    | Goto _
    | Type_val _
    | Expect _
    | Error _
    | Fresh_exn _ -> ()
    | Call_direct { args; _ }
    | Prim_op { args; _ }
    | Prim_call { args; _ }
    | Prim_partial { args; _ }
    | Intrinsic_call { args; _ }
    | Intrinsic_partial { args; _ }
    | External_call { args; _ } -> subs args
    | Array { items; _ } -> subs items
    | Call_indirect { fn; arg; _ } ->
      sub fn;
      sub arg
    | Ptr_make { value; _ }
    | Box_make { value; _ }
    | Assign_local { value; _ }
    | Assign_global { value; _ } -> sub value
    | Tuple items | Record items -> placed items
    | Array_index { arr; idx; _ } | Element_addr { arr; idx; _ } ->
      sub arr;
      sub idx
    | Interior { base; _ } | Poly_restrict { base; _ } -> sub base
    | Interior_at { base; offset; _ } ->
      sub base;
      sub offset
    | Array_index_set { arr; idx; value; _ } ->
      sub arr;
      sub idx;
      sub value
    | Record_update { base; updates; _ } ->
      sub base;
      placed updates
    | Poly_extend { added; base; _ } ->
      placed_slot added;
      sub base
    | Field { expr; _ } -> sub expr
    | Construct { args; _ }
    | Construct_exn { args; _ }
    | Dynamic_exn_construct { source = Static _; args; _ } -> placed_slot args
    | Dynamic_exn_construct
        { source = Tag_expr { expr = source; _ } | Pkg_slot { pkg = source; _ }
        ; args
        ; _
        } ->
      sub source;
      placed_slot args
    | Deref { ptr; _ } -> sub ptr
    | Store { ptr; value; _ } ->
      sub ptr;
      sub value
    | Let { body; in_; _ }
    | Let_mut { body; in_; _ }
    | Let_mut_cell { body; in_; _ } ->
      sub body;
      f ~tail:true in_
    | Seq { first; second; _ } ->
      sub first;
      f ~tail:true second
    | Region { body; _ } | Exclave body -> sub body
    | Machine { entry; blocks; loc = _ } ->
      sub entry;
      subs blocks
    | Match { scrutinee; cases = normal; exception_cases; _ } ->
      sub scrutinee;
      cases normal;
      cases exception_cases
    | Quote { splices; _ } -> Array.iter splices ~f:(fun (e, _, _) -> sub e)
    | Pack { slots; _ } ->
      Array.iter slots ~f:(fun (_, (slot : Expr.pack_slot)) ->
        match slot with
        | Val { expr; _ }
        | Unsized_val_inline { expr; _ }
        | Exn_tag_expr { expr; _ } -> sub expr
        | Unsized_val_pkg_slot { pkg; _ }
        | Mut_pkg_slot { pkg; _ }
        | Exn_pkg_slot { pkg; _ } -> sub pkg
        | Mut_local _
        | Mut_local_inline _
        | Mut_capture _
        | Mut_global _
        | Exn_static _ -> ())
    | Package_get { pkg; _ }
    | Package_get_mut { pkg; _ }
    | Package_addr_inline { pkg; _ }
    | Package_addr_ptr { pkg; _ } -> sub pkg
    | Package_set_mut { pkg; value; _ } ->
      sub pkg;
      sub value
  ;;
end

let machine ~entry ~blocks ~loc =
  let errors = Queue.create () in
  let rec check ~tail (e : Expr.t) =
    match e with
    | Goto block ->
      if not tail
      then
        Queue.enqueue
          errors
          [%message "a Goto not in tail position" (block : int)]
      else if block < 0 || block >= Array.length blocks
      then Queue.enqueue errors [%message "a Goto to no block" (block : int)]
    | Machine _ -> ()
    | e ->
      Expr_children.iter e ~f:(fun ~tail:child_tail child ->
        check ~tail:(tail && child_tail) child)
  in
  check ~tail:true entry;
  Array.iter blocks ~f:(check ~tail:true);
  if Queue.is_empty errors
  then Ok (Expr.Machine { entry; blocks; loc })
  else
    Or_error.error_s
      [%message
        "Compiled.machine: an ill-formed machine"
          ~_:(Queue.to_list errors : Sexp.t list)]
;;

module Match_case = struct
  type t = Expr.match_case =
    { pattern : Pattern.t
    ; body : Expr.t
    }
  [@@deriving sexp_of]
end

module Fn = struct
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
    ; export : (string * C_signature.t) option [@sexp.option]
    ; owner_slot : Slot.t option [@sexp.option]
    }
  [@@deriving sexp_of]
end

module Global = struct
  module Kind = struct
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

module Expr_unit = struct
  type t =
    { bindings : (Typed.Ident.t * Slot.t) array
    ; frame : Frame_layout.t
    ; body : Expr.t
    ; result_layout : Layout.t
    ; result_ty : Mono_type.Mono_ty.t
    }
  [@@deriving sexp_of]
end
