open! Import
open Or_error.Let_syntax

let round_up_word n = (n + 7) land lnot 7

let header_scanned_i64 ~size_words ~scalar_words =
  let h = Header.scanned ~size_words ~scalar_words Unmarked in
  Int64_u.to_int64 (Header.to_int64 h)
;;

module Global_init_state = struct
  let uninitialized = 0
  let evaluating = 1
  let evaluated = 2
  let failed = 3
end

module Global_entry = struct
  type t =
    | Static_fn of Static_id.t option
    | Const_scalar of
        { data_g : Global_id.t
        ; layout : Layout.t
        }
    | Value of
        { data_g : Global_id.t
        ; state_g : Global_id.t
        ; init_fn : Fn_id.t
        ; force_fn : Fn_id.t option
        ; layout : Layout.t
        }
end

module Fn_info = struct
  type t =
    { direct_id : Fn_id.t
    ; apply_ids : Fn_id.t array
    ; static_closure : Static_id.t option
    ; has_env : bool
    ; needs_region : bool
    ; uses_caller_region : bool
    }
end

module Viewpoint_entry = struct
  type t =
    { viewpoint : Module_path.t
    ; sealed_ty : Type.ty option
    }
end

module Extern_key = struct
  module T = struct
    type t =
      { symbol : string
      ; signature : C_signature.t
      }
    [@@deriving compare, equal, hash, sexp_of]
  end

  include T
  include Hashable.Make_plain (T)
end

module Intrinsic_apply_key = struct
  module T = struct
    type t =
      { intrinsic : Intrinsic.t
      ; loc : string
      ; intrinsic_info : Compiled.Intrinsic_info.t option
      ; param_layouts : Layout.t list
      ; result_layout : Layout.t
      ; placement : Compiled.Placement.t
      }
    [@@deriving compare, equal, hash, sexp_of]
  end

  include T
  include Hashable.Make_plain (T)
end

module Prog_ctx = struct
  type t =
    { eval_lower : Eval_lower.t
    ; freestanding : bool
    ; mutable statics : Static_data.t option array
    ; mutable next_static_id : int
    ; bytes_memo : Static_id.t String.Table.t
    ; cstr_memo : Static_id.t String.Table.t
    ; globals : Global.t Queue.t
    ; eval_global_map : Global_entry.t Compiled.Global_id.Table.t
    ; exn_names : string Queue.t
    ; exn_id_map : int String.Table.t
    ; externs : Extern_decl.t Queue.t
    ; extern_memo : Extern_id.t Extern_key.Table.t
    ; mutable fns : Func.t option array
    ; mutable next_fn_id : int
    ; eval_fn_map : Fn_info.t Compiled.Fn_id.Table.t
    ; prim_apply_memo : (Fn_id.t array * Static_id.t) Prim.Kind.Table.t
    ; intrinsic_apply_memo :
        (Fn_id.t array * Static_id.t) Intrinsic_apply_key.Table.t
    ; extern_apply_memo : (Fn_id.t array * Static_id.t) Extern_key.Table.t
    ; expect_points : string Located.t Queue.t option
    (** With a test harness, the [[%expect]]s lowered, by the index their
        markers name. *)
    ; runtime_codegen : Runtime_codegen.t option
    ; run_sites : Type.ty Queue.t
    (** The type each [Stag.Code.run] lowered runs at, by the index it passes
        [Runtime_fn.Jit_run]. *)
    ; capture_tys : Type.ty Queue.t
    (** The type of each value code captures, by the index it passes
        [Runtime_fn.Quote_build_captured]. *)
    ; viewpoints : Viewpoint_entry.t Queue.t
    ; viewpoint_no_ty_memo : int Module_path.Table.t
    ; seal_ids : int Module_path.Table.t
    }

  let create
    ?(freestanding = false)
    ?(expect_points = false)
    ?runtime_codegen
    eval_lower
    =
    let exn_names = Queue.create () in
    let exn_id_map = String.Table.create () in
    let register_builtin idx short_name =
      Queue.enqueue exn_names short_name;
      Hashtbl.set exn_id_map ~key:(Prelude_path.canonical short_name) ~data:idx;
      Hashtbl.set exn_id_map ~key:short_name ~data:idx
    in
    if not freestanding
    then (
      register_builtin 0 "Division_by_zero";
      register_builtin 1 "Invalid_argument";
      register_builtin 2 "Failure";
      register_builtin 3 "Sys_error");
    { eval_lower
    ; freestanding
    ; statics = Array.create ~len:32 None
    ; next_static_id = 0
    ; bytes_memo = String.Table.create ()
    ; cstr_memo = String.Table.create ()
    ; globals = Queue.create ()
    ; eval_global_map = Compiled.Global_id.Table.create ()
    ; exn_names
    ; exn_id_map
    ; externs = Queue.create ()
    ; extern_memo = Extern_key.Table.create ()
    ; fns = Array.create ~len:32 None
    ; next_fn_id = 0
    ; eval_fn_map = Compiled.Fn_id.Table.create ()
    ; prim_apply_memo = Prim.Kind.Table.create ()
    ; intrinsic_apply_memo = Intrinsic_apply_key.Table.create ()
    ; extern_apply_memo = Extern_key.Table.create ()
    ; expect_points = Option.some_if expect_points (Queue.create ())
    ; runtime_codegen
    ; run_sites = Queue.create ()
    ; capture_tys = Queue.create ()
    ; viewpoints = Queue.create ()
    ; viewpoint_no_ty_memo = Module_path.Table.create ()
    ; seal_ids = Module_path.Table.create ()
    }
  ;;

  let viewpoint_seal t = Eval_lower.viewpoint_seal t.eval_lower

  let intern_viewpoint t (entry : Viewpoint_entry.t) =
    match entry.sealed_ty with
    | None ->
      Hashtbl.find_or_add
        t.viewpoint_no_ty_memo
        entry.viewpoint
        ~default:(fun () ->
          let idx = Queue.length t.viewpoints in
          Queue.enqueue t.viewpoints entry;
          idx)
    | Some _ ->
      let idx = Queue.length t.viewpoints in
      Queue.enqueue t.viewpoints entry;
      idx
  ;;

  let intern_seal_path t path =
    Hashtbl.find_or_add t.seal_ids path ~default:(fun () ->
      Hashtbl.length t.seal_ids + 1)
  ;;

  let seal_id_of_viewpoint t vp =
    match viewpoint_seal t with
    | None -> 0
    | Some seal ->
      (match List.last (seal.enclosing_seals vp) with
       | None -> 0
       | Some innermost -> intern_seal_path t innermost)
  ;;

  let caller_seal_ids t caller_vp =
    match viewpoint_seal t, caller_vp with
    | Some seal, Some vp ->
      List.map (seal.enclosing_seals vp) ~f:(intern_seal_path t)
    | None, _ | Some _, None -> []
  ;;

  let reserve_static_id t =
    let idx = t.next_static_id in
    t.next_static_id <- idx + 1;
    if idx >= Array.length t.statics
    then (
      let new_len = Int.max (idx + 1) (Array.length t.statics * 2) in
      let next = Array.create ~len:new_len None in
      Array.blit
        ~src:t.statics
        ~src_pos:0
        ~dst:next
        ~dst_pos:0
        ~len:(Array.length t.statics);
      t.statics <- next);
    Static_id.of_int idx
  ;;

  let define_static t id kind =
    let idx = Static_id.to_int id in
    t.statics.(idx) <- Some { Static_data.id; kind }
  ;;

  let add_static t kind =
    let id = reserve_static_id t in
    define_static t id kind;
    id
  ;;

  let intern_bytes t s =
    Hashtbl.find_or_add t.bytes_memo s ~default:(fun () ->
      add_static t (Static_data.Kind.Bytes s))
  ;;

  let intern_cstr t s =
    Hashtbl.find_or_add t.cstr_memo s ~default:(fun () ->
      add_static t (Static_data.Kind.C_string s))
  ;;

  let add_static_scanned t ~scalar_words ~ptr_words =
    add_static t (Static_data.Kind.Scanned { scalar_words; ptr_words })
  ;;

  let add_global_with_init
    t
    ~init
    ~name
    ~scalar_bytes
    ~scalar_align
    ~ptr_words
    ~mutable_
    =
    let id = Global_id.of_int (Queue.length t.globals) in
    let scalar_align = Int.max 1 scalar_align in
    Queue.enqueue
      t.globals
      { Global.id; name; scalar_bytes; scalar_align; ptr_words; mutable_; init };
    id
  ;;

  let add_global t ~name ~scalar_bytes ~scalar_align ~ptr_words ~mutable_ =
    add_global_with_init
      t
      ~init:Zero
      ~name
      ~scalar_bytes
      ~scalar_align
      ~ptr_words
      ~mutable_
  ;;

  let intern_exn t name =
    Hashtbl.find_or_add t.exn_id_map name ~default:(fun () ->
      let id = Queue.length t.exn_names in
      let display = Option.value (Prelude_path.relative name) ~default:name in
      Queue.enqueue t.exn_names display;
      id)
  ;;

  let intern_extern t ~symbol ~(signature : C_signature.t) =
    let key = { Extern_key.symbol; signature } in
    Hashtbl.find_or_add t.extern_memo key ~default:(fun () ->
      let id = Extern_id.of_int (Queue.length t.externs) in
      Queue.enqueue t.externs (Extern_decl.create ~id ~symbol ~signature);
      id)
  ;;

  let reserve_fn_id t =
    let idx = t.next_fn_id in
    t.next_fn_id <- idx + 1;
    if idx >= Array.length t.fns
    then (
      let new_len = Int.max (idx + 1) (Array.length t.fns * 2) in
      let next = Array.create ~len:new_len None in
      Array.blit
        ~src:t.fns
        ~src_pos:0
        ~dst:next
        ~dst_pos:0
        ~len:(Array.length t.fns);
      t.fns <- next);
    Fn_id.of_int idx
  ;;

  let define_fn t (fn : Func.t) =
    let idx = Fn_id.to_int fn.id in
    t.fns.(idx) <- Some fn
  ;;

  let finalize_program t ~init_fns ~entry_fn : Program.t =
    let statics =
      Array.init t.next_static_id ~f:(fun i ->
        match t.statics.(i) with
        | Some s -> s
        | None ->
          raise_s
            [%message
              "Core_ir.Lower: reserved static was never defined" (i : int)])
    in
    let functions =
      Array.init t.next_fn_id ~f:(fun i ->
        match t.fns.(i) with
        | Some fn -> fn
        | None ->
          raise_s
            [%message
              "Core_ir.Lower: reserved function was never defined" (i : int)])
    in
    { Program.statics
    ; globals = Queue.to_array t.globals
    ; exn_names = Queue.to_array t.exn_names
    ; externs = Queue.to_array t.externs
    ; functions
    ; init_fns
    ; entry_fn
    }
  ;;
end

module Fn_ctx = struct
  type t =
    { prog : Prog_ctx.t
    ; b : Builder.t
    ; current_eval_fn : Compiled.Fn_id.t option
    ; loop_header : Block_id.t option
    ; frame_scalar_slot : Scalar_slot.t option
    ; frame_shadow_base : Shadow_slot.t
    ; frame_ptr_words : int
    ; env_scalar_slot : Scalar_slot.t option
    ; env_shadow_base : Shadow_slot.t option
    ; env_layout : Layout.t
    ; param_slots : Eval_slot.t array
    ; fn_region_slot : Scalar_slot.t option
    ; inner_regions : Scalar_slot.t list ref
    ; ret_layout : Layout.t
    ; ret_out : (Vreg.t * Vreg.t) option
    ; ret_dst_s_slot : Scalar_slot.t option
    ; ret_dst_p_slot : Shadow_slot.t option
    ; opaque_constants : bool
    }

  let slot_s t (slot : Eval_slot.t) =
    if Layout.scalar_bytes slot.layout = 0
    then Builder.null_ptr t.b Raw
    else (
      let base =
        Builder.emit_val
          t.b
          (Ptr Raw)
          (Scalar_slot_addr (Option.value_exn t.frame_scalar_slot))
      in
      Builder.ptr_add_const t.b Raw base slot.scalar_offset)
  ;;

  let slot_p t (slot : Eval_slot.t) =
    if Layout.ptr_words slot.layout = 0
    then Builder.null_ptr t.b Raw
    else (
      let sh =
        Shadow_slot.of_int
          (Shadow_slot.to_int t.frame_shadow_base + slot.ptr_index)
      in
      Builder.emit_val t.b (Ptr Raw) (Shadow_slot_addr sh))
  ;;

  let env_s t =
    match t.env_scalar_slot with
    | None -> Builder.null_ptr t.b Raw
    | Some s -> Builder.emit_val t.b (Ptr Raw) (Scalar_slot_addr s)
  ;;

  let env_p t =
    match t.env_shadow_base with
    | None -> Builder.null_ptr t.b Raw
    | Some s -> Builder.emit_val t.b (Ptr Raw) (Shadow_slot_addr s)
  ;;

  let ret_dst t =
    match t.ret_out with
    | Some pair -> pair
    | None ->
      let dst_s =
        match t.ret_dst_s_slot with
        | Some s -> Builder.emit_val t.b (Ptr Raw) (Scalar_slot_addr s)
        | None -> Builder.null_ptr t.b Raw
      in
      let dst_p =
        match t.ret_dst_p_slot with
        | Some s -> Builder.emit_val t.b (Ptr Raw) (Shadow_slot_addr s)
        | None -> Builder.null_ptr t.b Raw
      in
      dst_s, dst_p
  ;;

  let alloc_with_header t ~(placement : Compiled.Placement.t) header =
    match placement with
    | Heap -> Builder.emit_val t.b (Ptr Gc) (Gc_alloc { header })
    | Region | Caller_region ->
      Builder.emit_val t.b (Ptr Gc) (Region_alloc { header })
  ;;

  let alloc_layout_block t ~placement layout =
    let sw = round_up_word (Layout.scalar_bytes layout) / 8 in
    let pw = Layout.ptr_words layout in
    let hdr =
      Builder.const_i64
        t.b
        (header_scanned_i64 ~size_words:(sw + pw) ~scalar_words:sw)
    in
    alloc_with_header t ~placement hdr
  ;;

  let exit_fn_region t =
    match t.fn_region_slot with
    | None -> ()
    | Some slot ->
      let slot_addr = Builder.emit_val t.b (Ptr Raw) (Scalar_slot_addr slot) in
      let mark = Builder.load t.b ~ptr:slot_addr ~offset:0 I64 in
      let zero = Builder.const_i64 t.b 0L in
      let active = Builder.icmp t.b Ne mark zero in
      let exit_bb, _ = Builder.new_block t.b () in
      let done_bb, _ = Builder.new_block t.b () in
      Builder.terminate
        t.b
        (Branch
           { cond = active
           ; then_ = exit_bb
           ; then_args = []
           ; else_ = done_bb
           ; else_args = []
           });
      Builder.switch_to t.b exit_bb;
      Builder.emit_void t.b (Region_exit mark);
      Builder.store t.b ~ptr:slot_addr ~offset:0 ~value:zero I64;
      Builder.terminate t.b (Jump { target = done_bb; args = [] });
      Builder.switch_to t.b done_bb
  ;;

  let clear_dead_region_ptrs t =
    Builder.emit_void t.b Clear_all_dead_region_ptrs
  ;;

  let raise_exn_unit t ~exn_id =
    let id_v = Builder.const_int t.b exn_id in
    let exn =
      Builder.emit_val
        t.b
        (Ptr Gc)
        (Runtime_call { fn = Alloc_exn_unit; args = [ id_v ] })
    in
    Builder.terminate t.b (Raise exn)
  ;;

  let raise_exn_string t ~exn_id ~msg =
    let id_v = Builder.const_int t.b exn_id in
    let cstr_id = Prog_ctx.intern_cstr t.prog msg in
    let cstr_ptr = Builder.emit_val t.b (Ptr Raw) (Static_addr cstr_id) in
    let exn =
      Builder.emit_val
        t.b
        (Ptr Gc)
        (Runtime_call { fn = Alloc_exn_string; args = [ id_v; cstr_ptr ] })
    in
    Builder.terminate t.b (Raise exn)
  ;;

  let emit_return_from_dst t ~dst_s ~dst_p =
    exit_fn_region t;
    match Calling_conv.classify t.ret_layout with
    | Unit | Indirect -> Builder.terminate t.b (Return None)
    | Scalar ty ->
      let v = Builder.load t.b ~ptr:dst_s ~offset:0 ty in
      Builder.terminate t.b (Return (Some v))
    | Ptr ->
      let v = Builder.load t.b ~ptr:dst_p ~offset:0 (Ptr Gc) in
      Builder.terminate t.b (Return (Some v))
  ;;

  let load_scalar_u64 t (scalar : Shape.Scalar.t) ~ptr ~offset =
    let%map ty = Ty.of_shape_scalar scalar in
    match ty with
    | I8 ->
      let v = Builder.load t.b ~ptr ~offset I8 in
      Builder.emit_val t.b I64 (Zext { value = v; to_ = I64 })
    | I16 ->
      let v = Builder.load t.b ~ptr ~offset I16 in
      Builder.emit_val t.b I64 (Zext { value = v; to_ = I64 })
    | I32 ->
      let v = Builder.load t.b ~ptr ~offset I32 in
      Builder.emit_val t.b I64 (Zext { value = v; to_ = I64 })
    | I64 -> Builder.load t.b ~ptr ~offset I64
    | Ptr Raw ->
      let p = Builder.load t.b ~ptr ~offset (Ptr Raw) in
      Builder.emit_val t.b I64 (Ptr_to_int p)
    | F64 | Ptr Gc ->
      raise_s
        [%message
          "Core_ir.Lower: non-integer scalar in discriminant" (ty : Ty.t)]
  ;;

  let store_scalar_int t (scalar : Shape.Scalar.t) ~ptr ~offset value =
    let%map ty = Ty.of_shape_scalar scalar in
    match ty with
    | I8 ->
      let v = Builder.const_i8 t.b (value land 0xff) in
      Builder.store t.b ~ptr ~offset ~value:v I8
    | I16 ->
      let v = Builder.const_i16 t.b (value land 0xffff) in
      Builder.store t.b ~ptr ~offset ~value:v I16
    | I32 ->
      let v = Builder.const_i32 t.b (Int32.of_int_trunc value) in
      Builder.store t.b ~ptr ~offset ~value:v I32
    | I64 ->
      let v = Builder.const_int t.b value in
      Builder.store t.b ~ptr ~offset ~value:v I64
    | Ptr Raw ->
      let n = Builder.const_int t.b value in
      let p =
        Builder.emit_val
          t.b
          (Ptr Raw)
          (Int_to_ptr { value = n; addr_space = Raw })
      in
      Builder.store t.b ~ptr ~offset ~value:p (Ptr Raw)
    | F64 | Ptr Gc ->
      raise_s
        [%message "Core_ir.Lower: non-integer scalar in write_plan" (ty : Ty.t)]
  ;;

  let read_discriminant t (disc : Layout.Discriminant.t) ~src_s ~src_p =
    match disc with
    | Uninhabited ->
      Builder.terminate t.b Unreachable;
      Ok None
    | Single { case } -> Ok (Some (Builder.const_int t.b case))
    | Tag (Scalar { scalar_offset; scalar }) ->
      let%map v = load_scalar_u64 t scalar ~ptr:src_s ~offset:scalar_offset in
      Some v
    | Tag (Ptr { ptr_index }) ->
      let p = Builder.load t.b ~ptr:src_p ~offset:(ptr_index * 8) (Ptr Gc) in
      Ok (Some (Builder.emit_val t.b I64 (Ptr_to_int p)))
    | Niche { leaf; untagged; first; last; start } ->
      let range_len = Int64.of_int (last - first) in
      let untagged_v = Builder.const_int t.b untagged in
      (match leaf with
       | Ptr { ptr_index } ->
         let p = Builder.load t.b ~ptr:src_p ~offset:(ptr_index * 8) (Ptr Gc) in
         let w = Builder.emit_val t.b I64 (Ptr_to_int p) in
         let limit = Builder.const_i64 t.b 4096L in
         let is_non_ptr = Builder.icmp t.b Ult w limit in
         let check_bb, _ = Builder.new_block t.b () in
         let tagged_bb, _ = Builder.new_block t.b () in
         let join_bb, join_params = Builder.new_block t.b ~params:[ I64 ] () in
         Builder.terminate
           t.b
           (Branch
              { cond = is_non_ptr
              ; then_ = check_bb
              ; then_args = []
              ; else_ = join_bb
              ; else_args = [ untagged_v ]
              });
         Builder.switch_to t.b check_bb;
         let start_v = Builder.const_int t.b start in
         let delta = Builder.binop t.b I64 Sub w start_v in
         let max_d = Builder.const_i64 t.b range_len in
         let in_range = Builder.icmp t.b Ule delta max_d in
         Builder.terminate
           t.b
           (Branch
              { cond = in_range
              ; then_ = tagged_bb
              ; then_args = []
              ; else_ = join_bb
              ; else_args = [ untagged_v ]
              });
         Builder.switch_to t.b tagged_bb;
         let first_v = Builder.const_int t.b first in
         let c = Builder.binop t.b I64 Add first_v delta in
         Builder.terminate t.b (Jump { target = join_bb; args = [ c ] });
         Builder.switch_to t.b join_bb;
         Ok (Some (List.hd_exn join_params))
       | Scalar { scalar_offset; scalar } ->
         let%map v =
           load_scalar_u64 t scalar ~ptr:src_s ~offset:scalar_offset
         in
         let start_v = Builder.const_int t.b start in
         let raw_delta = Builder.binop t.b I64 Sub v start_v in
         let delta =
           match scalar with
           | I8 ->
             Builder.binop t.b I64 And raw_delta (Builder.const_i64 t.b 0xffL)
           | I16 ->
             Builder.binop t.b I64 And raw_delta (Builder.const_i64 t.b 0xffffL)
           | I32 ->
             Builder.binop
               t.b
               I64
               And
               raw_delta
               (Builder.const_i64 t.b 0xffff_ffffL)
           | I64 | Code | F32 | F64 -> raw_delta
         in
         let max_d = Builder.const_i64 t.b range_len in
         let in_range = Builder.icmp t.b Ule delta max_d in
         let tagged_bb, _ = Builder.new_block t.b () in
         let join_bb, join_params = Builder.new_block t.b ~params:[ I64 ] () in
         Builder.terminate
           t.b
           (Branch
              { cond = in_range
              ; then_ = tagged_bb
              ; then_args = []
              ; else_ = join_bb
              ; else_args = [ untagged_v ]
              });
         Builder.switch_to t.b tagged_bb;
         let first_v = Builder.const_int t.b first in
         let c = Builder.binop t.b I64 Add first_v delta in
         Builder.terminate t.b (Jump { target = join_bb; args = [ c ] });
         Builder.switch_to t.b join_bb;
         Some (List.hd_exn join_params))
  ;;

  let write_plan_zero_ptrs
    t
    ({ ptr_index; ptr_words; _ } : Layout.Write_plan.t)
    ~dst_p
    =
    if ptr_words > 0
    then (
      let p = Builder.ptr_add_const t.b Raw dst_p (ptr_index * 8) in
      Builder.memzero_ptrs_const t.b ~dst:p ~count:ptr_words)
  ;;

  let write_plan_tag t ({ discriminant; _ } : Layout.Write_plan.t) ~dst_s ~dst_p
    =
    match discriminant with
    | None -> Ok ()
    | Some (Scalar { scalar_offset; scalar }, value) ->
      store_scalar_int t scalar ~ptr:dst_s ~offset:scalar_offset value
    | Some (Ptr { ptr_index }, value) ->
      let n = Builder.const_int t.b value in
      let p =
        Builder.emit_val
          t.b
          (Ptr Gc)
          (Int_to_ptr { value = n; addr_space = Gc })
      in
      Builder.store t.b ~ptr:dst_p ~offset:(ptr_index * 8) ~value:p (Ptr Gc);
      Ok ()
  ;;

  let write_discriminant t plan ~dst_s ~dst_p =
    write_plan_zero_ptrs t plan ~dst_p;
    write_plan_tag t plan ~dst_s ~dst_p
  ;;

  let emit_arg_values t layout ~src_s ~src_p =
    match Calling_conv.classify layout with
    | Unit -> []
    | Scalar ty -> [ Builder.load t.b ~ptr:src_s ~offset:0 ty ]
    | Ptr -> [ Builder.load t.b ~ptr:src_p ~offset:0 (Ptr Gc) ]
    | Indirect -> [ src_s; src_p ]
  ;;

  let store_call_result t layout ~result ~dst_s ~dst_p =
    match Calling_conv.classify layout, result with
    | (Unit | Indirect), None -> ()
    | Scalar ty, Some v -> Builder.store t.b ~ptr:dst_s ~offset:0 ~value:v ty
    | Ptr, Some v -> Builder.store t.b ~ptr:dst_p ~offset:0 ~value:v (Ptr Gc)
    | _ -> raise_s [%message "Core_ir.Lower: call result mismatch with layout"]
  ;;
end
