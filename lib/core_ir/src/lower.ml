open! Import
open Or_error.Let_syntax
open Lower_ctx

let is_layout_empty layout =
  Layout.scalar_bytes layout = 0 && Layout.ptr_words layout = 0
;;

module Region_summary = struct
  type t =
    { uses_caller_region : bool Compiled.Fn_id.Table.t
    ; needs_region : bool Compiled.Fn_id.Table.t
    }

  let placement_is_caller = function
    | Compiled.Placement.Caller_region -> true
    | Heap | Region -> false
  ;;

  let placement_is_region = function
    | Compiled.Placement.Region -> true
    | Heap | Caller_region -> false
  ;;

  let scan_expr ?(has_env_ptrs = false) (expr : Compiled.Expr.t) =
    let direct_caller_region = ref false in
    let direct_needs_region = ref false in
    let tail_callees = Compiled.Fn_id.Hash_set.create () in
    let non_tail_callees = Compiled.Fn_id.Hash_set.create () in
    let note_placement ~region_depth ~exited_fn_region placement =
      if placement_is_region placement || placement_is_caller placement
      then
        if region_depth = 0
        then
          if exited_fn_region
          then direct_caller_region := true
          else direct_needs_region := true
    in
    let rec go ~region_depth ~exited_fn_region (e : Compiled.Expr.t) =
      match e with
      | Lit _
      | Local _
      | Capture _
      | Global _
      | Free_var _
      | Prim_val _
      | Intrinsic_val _
      | External_val _
      | Type_val _
      | Expect _
      | Error _ -> ()
      | Self_closure ->
        if region_depth = 0 && has_env_ptrs
        then
          if exited_fn_region
          then direct_caller_region := true
          else direct_needs_region := true
      | Make_closure { placement; captures; _ } ->
        note_placement ~region_depth ~exited_fn_region placement;
        if region_depth = 0
           && has_env_ptrs
           && Array.exists captures ~f:(fun cap ->
             match cap.src with
             | Self_closure -> true
             | Local _ | Outer_capture _ -> false)
        then
          if exited_fn_region
          then direct_caller_region := true
          else direct_needs_region := true
      | Call_direct { fn; args; tail; _ } ->
        Array.iter args ~f:(go ~region_depth ~exited_fn_region);
        if region_depth = 0
        then
          if tail || exited_fn_region
          then Hash_set.add tail_callees fn
          else Hash_set.add non_tail_callees fn
      | Call_indirect { fn; arg; tail; _ } ->
        go ~region_depth ~exited_fn_region fn;
        go ~region_depth ~exited_fn_region arg;
        if region_depth = 0
        then
          if tail || exited_fn_region
          then direct_caller_region := true
          else direct_needs_region := true
      | Prim_op { args; _ } | Prim_call { args; _ } | External_call { args; _ }
        -> Array.iter args ~f:(go ~region_depth ~exited_fn_region)
      | Prim_partial { args; placement; _ }
      | Intrinsic_call { args; placement; _ }
      | Intrinsic_partial { args; placement; _ } ->
        note_placement ~region_depth ~exited_fn_region placement;
        Array.iter args ~f:(go ~region_depth ~exited_fn_region)
      | Ptr_make { value; placement; _ } | Box_make { value; placement; _ } ->
        note_placement ~region_depth ~exited_fn_region placement;
        go ~region_depth ~exited_fn_region value
      | Tuple items | Record items ->
        Array.iter items ~f:(fun (_, sub) ->
          go ~region_depth ~exited_fn_region sub)
      | Array { items; placement; _ } ->
        note_placement ~region_depth ~exited_fn_region placement;
        Array.iter items ~f:(go ~region_depth ~exited_fn_region)
      | Array_index { arr; idx; _ } ->
        go ~region_depth ~exited_fn_region arr;
        go ~region_depth ~exited_fn_region idx
      | Array_index_set { arr; idx; value; _ } ->
        go ~region_depth ~exited_fn_region arr;
        go ~region_depth ~exited_fn_region idx;
        go ~region_depth ~exited_fn_region value
      | Record_update { base; updates; _ } ->
        go ~region_depth ~exited_fn_region base;
        Array.iter updates ~f:(fun (_, sub) ->
          go ~region_depth ~exited_fn_region sub)
      | Poly_extend { added; base; _ } ->
        Array.iter added ~f:(fun (_, _, sub) ->
          go ~region_depth ~exited_fn_region sub);
        go ~region_depth ~exited_fn_region base
      | Poly_restrict { base; _ } | Field { expr = base; _ } ->
        go ~region_depth ~exited_fn_region base
      | Construct { args; _ } | Construct_exn { args; _ } ->
        Array.iter args ~f:(fun (_, _, sub) ->
          go ~region_depth ~exited_fn_region sub)
      | Deref { ptr; _ } -> go ~region_depth ~exited_fn_region ptr
      | Store { ptr; value; _ } ->
        go ~region_depth ~exited_fn_region ptr;
        go ~region_depth ~exited_fn_region value
      | Let { body; in_; _ } | Let_mut { body; in_; _ } ->
        go ~region_depth ~exited_fn_region body;
        go ~region_depth ~exited_fn_region in_
      | Let_mut_cell { body; in_; placement; _ } ->
        note_placement ~region_depth ~exited_fn_region placement;
        go ~region_depth ~exited_fn_region body;
        go ~region_depth ~exited_fn_region in_
      | Assign_local { value; _ } | Assign_global { value; _ } ->
        go ~region_depth ~exited_fn_region value
      | Seq { first; second; _ } ->
        go ~region_depth ~exited_fn_region first;
        go ~region_depth ~exited_fn_region second
      | Region { body; _ } ->
        go ~region_depth:(region_depth + 1) ~exited_fn_region body
      | Exclave inner ->
        if region_depth = 0
        then (
          direct_caller_region := true;
          direct_needs_region := true;
          go ~region_depth:0 ~exited_fn_region:true inner)
        else if region_depth = 1
        then (
          if exited_fn_region
          then direct_caller_region := true
          else direct_needs_region := true;
          go ~region_depth:0 ~exited_fn_region inner)
        else go ~region_depth:(region_depth - 1) ~exited_fn_region inner
      | Match { scrutinee; cases; exception_cases; _ } ->
        go ~region_depth ~exited_fn_region scrutinee;
        Array.iter cases ~f:(fun (c : Compiled.Match_case.t) ->
          go ~region_depth ~exited_fn_region c.body);
        Array.iter exception_cases ~f:(fun (c : Compiled.Match_case.t) ->
          go ~region_depth ~exited_fn_region c.body)
      | Quote { splices; _ } ->
        Array.iter splices ~f:(fun (sub, _) ->
          go ~region_depth ~exited_fn_region sub)
    in
    go ~region_depth:0 ~exited_fn_region:false expr;
    ( !direct_caller_region
    , !direct_needs_region
    , Hash_set.to_list tail_callees
    , Hash_set.to_list non_tail_callees )
  ;;

  let compute (fns : Compiled.Fn.t list) =
    let uses_caller_region = Compiled.Fn_id.Table.create () in
    let needs_region = Compiled.Fn_id.Table.create () in
    let scanned =
      List.map fns ~f:(fun fn ->
        let has_env_ptrs = Layout.ptr_words fn.env_layout > 0 in
        let cr, nr, tail_callees, non_tail_callees =
          scan_expr ~has_env_ptrs fn.body
        in
        Hashtbl.set uses_caller_region ~key:fn.id ~data:cr;
        Hashtbl.set needs_region ~key:fn.id ~data:nr;
        fn.id, tail_callees, non_tail_callees)
    in
    let changed = ref true in
    while !changed do
      changed := false;
      List.iter scanned ~f:(fun (id, tail_callees, non_tail_callees) ->
        if not (Hashtbl.find_exn uses_caller_region id)
        then
          if List.exists tail_callees ~f:(fun c ->
               Hashtbl.find uses_caller_region c |> Option.value ~default:false)
          then (
            Hashtbl.set uses_caller_region ~key:id ~data:true;
            changed := true);
        if not (Hashtbl.find_exn needs_region id)
        then
          if List.exists non_tail_callees ~f:(fun c ->
               Hashtbl.find uses_caller_region c |> Option.value ~default:false)
          then (
            Hashtbl.set needs_region ~key:id ~data:true;
            changed := true))
    done;
    { uses_caller_region; needs_region }
  ;;
end

let partial_payload_layout ~env_layout (arg_layouts : Layout.t array) =
  let fb = Frame_layout.Builder.create () in
  let env_slot = Frame_layout.Builder.alloc fb env_layout in
  let arg_slots =
    Array.map arg_layouts ~f:(fun layout ->
      Frame_layout.Builder.alloc fb layout)
  in
  let frame = Frame_layout.Builder.finalize fb in
  env_slot, arg_slots, frame
;;

let lower_intrinsic_saturated
  (ctx : Fn_ctx.t)
  ~(static_lift : Static_lift.t)
  ~(loc : string)
  ~(intrinsic : Intrinsic.t)
  ~(args : Lower_prim.Arg_loc.t array)
  ~(array_info : Compiled.Array_info.t option)
  ~(placement : Compiled.Placement.t)
  ~dst_s
  ~dst_p
  : unit Or_error.t
  =
  let b = ctx.b in
  let require_array_info () =
    match array_info with
    | Some info -> Ok info
    | None ->
      Or_error.error_s
        [%message
          "Core_ir.Lower: missing array_info for intrinsic"
            (intrinsic : Intrinsic.t)]
  in
  match intrinsic with
  | Type_expr ->
    let tv = Builder.load b ~ptr:args.(0).p ~offset:0 (Ptr Gc) in
    let tv_raw = Builder.as_raw b tv in
    let ty_expr_layout = Static_lift.type_expr_layout static_lift in
    let src_p =
      Builder.ptr_add_const
        b
        Raw
        tv_raw
        (round_up_word (Layout.scalar_bytes ty_expr_layout))
    in
    Builder.copy_layout b ty_expr_layout ~src_s:tv_raw ~src_p ~dst_s ~dst_p;
    Ok ()
  | Type_ref_name | Constructor_ref_name | Field_ref_name | Value_ref_name ->
    let ref_blk = Builder.load b ~ptr:args.(0).p ~offset:0 (Ptr Gc) in
    let ref_raw = Builder.as_raw b ref_blk in
    let str = Builder.load b ~ptr:ref_raw ~offset:0 (Ptr Gc) in
    Builder.store b ~ptr:dst_p ~offset:0 ~value:str (Ptr Gc);
    Ok ()
  | Type_ref_path ->
    let ref_blk = Builder.load b ~ptr:args.(0).p ~offset:0 (Ptr Gc) in
    let ref_raw = Builder.as_raw b ref_blk in
    let path_box = Builder.load b ~ptr:ref_raw ~offset:8 (Ptr Gc) in
    let box_raw = Builder.as_raw b path_box in
    let path_layout = Static_lift.type_ref_path_layout static_lift in
    let src_p =
      Builder.ptr_add_const
        b
        Raw
        box_raw
        (round_up_word (Layout.scalar_bytes path_layout))
    in
    Builder.copy_layout b path_layout ~src_s:box_raw ~src_p ~dst_s ~dst_p;
    Ok ()
  | Type_decl ->
    let loc_cstr = Prog_ctx.intern_cstr ctx.prog loc in
    let msg_cstr =
      Prog_ctx.intern_cstr
        ctx.prog
        "Stag.Type.decl is only available at compile time"
    in
    let loc_ptr = Builder.emit_val b (Ptr Raw) (Static_addr loc_cstr) in
    let msg_ptr = Builder.emit_val b (Ptr Raw) (Static_addr msg_cstr) in
    Builder.emit_void
      b
      (Runtime_call { fn = Runtime_error; args = [ loc_ptr; msg_ptr ] });
    Builder.terminate b Unreachable;
    Ok ()
  | Erase ->
    let%map layout_desc_sid, layout_desc_len, layout_static_ptrs_sid =
      Static_lift.emit_erase_layout_desc static_lift
    in
    let code_ptr = Builder.load b ~ptr:args.(0).p ~offset:0 (Ptr Gc) in
    let desc_ptr = Builder.emit_val b (Ptr Gc) (Static_addr layout_desc_sid) in
    let desc_len_v = Builder.const_int b layout_desc_len in
    let lsp_ptr =
      Builder.emit_val b (Ptr Gc) (Static_addr layout_static_ptrs_sid)
    in
    let loc_cstr = Prog_ctx.intern_cstr ctx.prog loc in
    let loc_ptr = Builder.emit_val b (Ptr Raw) (Static_addr loc_cstr) in
    Builder.emit_void
      b
      (Runtime_call
         { fn = Code_erase
         ; args =
             [ code_ptr; desc_ptr; desc_len_v; lsp_ptr; loc_ptr; dst_s; dst_p ]
         })
  | Raise ->
    let exn = Builder.load b ~ptr:args.(0).p ~offset:0 (Ptr Gc) in
    Builder.terminate b (Raise exn);
    Ok ()
  | Exit ->
    let code = Builder.load b ~ptr:args.(0).s ~offset:0 I64 in
    Builder.emit_void b (Runtime_call { fn = Exit; args = [ code ] });
    Builder.terminate b Unreachable;
    Ok ()
  | Ptr_make | Box_make ->
    let a = args.(0) in
    let blk = Fn_ctx.alloc_layout_block ctx ~placement a.layout in
    Builder.store b ~ptr:dst_p ~offset:0 ~value:blk (Ptr Gc);
    let blk_raw = Builder.as_raw b blk in
    let blk_p =
      Builder.ptr_add_const
        b
        Raw
        blk_raw
        (round_up_word (Layout.scalar_bytes a.layout))
    in
    Builder.copy_layout
      b
      a.layout
      ~src_s:a.s
      ~src_p:a.p
      ~dst_s:blk_raw
      ~dst_p:blk_p;
    Ok ()
  | Assume_global ->
    let a = args.(0) in
    Builder.copy_layout b a.layout ~src_s:a.s ~src_p:a.p ~dst_s ~dst_p;
    Ok ()
  | Array_length ->
    Lower_array.lower_length ctx ~arr_p:args.(0).p ~dst_s;
    Ok ()
  | Array_get ->
    let%map info = require_array_info () in
    Lower_array.lower_get
      ctx
      ~elem_layout:info.elem_layout
      ~arr_p:args.(0).p
      ~idx_s:args.(1).s
      ~dst_s
      ~dst_p
  | Array_set ->
    let%map info = require_array_info () in
    Lower_array.lower_set
      ctx
      ~elem_layout:info.elem_layout
      ~arr_p:args.(0).p
      ~idx_s:args.(1).s
      ~val_s:args.(2).s
      ~val_p:args.(2).p
  | Array_make ->
    let%map info = require_array_info () in
    Lower_array.lower_make
      ctx
      ~placement
      ~elem_layout:info.elem_layout
      ~len_s:args.(0).s
      ~val_s:args.(1).s
      ~val_p:args.(1).p
      ~dst_p
  | Array_push ->
    let%map info = require_array_info () in
    Lower_array.lower_push
      ctx
      ~elem_layout:info.elem_layout
      ~arr_p:args.(0).p
      ~val_s:args.(1).s
      ~val_p:args.(1).p
  | Array_pop ->
    let%bind info = require_array_info () in
    let%bind pop_plan =
      match info.pop_plan with
      | Some p -> Ok p
      | None ->
        Or_error.error_s [%message "Core_ir.Lower: Array_pop missing pop_plan"]
    in
    Lower_array.lower_pop
      ctx
      ~elem_layout:info.elem_layout
      ~pop_plan
      ~arr_p:args.(0).p
      ~dst_s
      ~dst_p
  | Array_clear ->
    let%map info = require_array_info () in
    Lower_array.lower_clear ctx ~elem_layout:info.elem_layout ~arr_p:args.(0).p
  | Array_copy ->
    let%map info = require_array_info () in
    Lower_array.lower_copy
      ctx
      ~placement
      ~elem_layout:info.elem_layout
      ~arr_p:args.(0).p
      ~dst_p
;;

let add_calling_conv_params b layout =
  match Calling_conv.classify layout with
  | Unit -> `Unit
  | Scalar ty -> `Scalar (Builder.add_param b ty, ty)
  | Ptr -> `Ptr (Builder.add_param b (Ptr Gc))
  | Indirect ->
    let s = Builder.add_param b (Ptr Raw) in
    let p = Builder.add_param b (Ptr Raw) in
    `Indirect (s, p)
;;

let materialize_arg_to_loc b layout param =
  match param with
  | `Unit ->
    { Lower_prim.Arg_loc.layout
    ; s = Builder.null_ptr b Raw
    ; p = Builder.null_ptr b Raw
    }
  | `Scalar (v, ty) ->
    let slot = Builder.alloc_scalar_slot b ~bytes:8 ~align:8 in
    let addr = Builder.emit_val b (Ptr Raw) (Scalar_slot_addr slot) in
    Builder.store b ~ptr:addr ~offset:0 ~value:v ty;
    { Lower_prim.Arg_loc.layout; s = addr; p = Builder.null_ptr b Raw }
  | `Ptr v ->
    let sh = Builder.alloc_shadow_slots b 1 in
    Builder.emit_void b (Shadow_store { slot = sh; value = v });
    let addr = Builder.emit_val b (Ptr Raw) (Shadow_slot_addr sh) in
    { Lower_prim.Arg_loc.layout; s = Builder.null_ptr b Raw; p = addr }
  | `Indirect (s, p) -> { Lower_prim.Arg_loc.layout; s; p }
;;

let make_simple_fn_ctx ~prog ~b ~ret_layout ~ret_out ~alloc_ret_dst : Fn_ctx.t =
  let ret_dst_s_slot, ret_dst_p_slot =
    if not alloc_ret_dst
    then None, None
    else (
      match Calling_conv.classify ret_layout with
      | Unit | Indirect -> None, None
      | Scalar _ -> Some (Builder.alloc_scalar_slot b ~bytes:8 ~align:8), None
      | Ptr -> None, Some (Builder.alloc_shadow_slots b 1))
  in
  { Fn_ctx.prog
  ; b
  ; current_eval_fn = None
  ; loop_header = None
  ; frame_scalar_slot = None
  ; frame_shadow_base = Shadow_slot.of_int 0
  ; frame_ptr_words = 0
  ; env_scalar_slot = None
  ; env_shadow_base = None
  ; env_layout = Eval_slot.unit_layout
  ; param_slots = [||]
  ; fn_region_slot = None
  ; inner_regions = ref []
  ; ret_layout
  ; ret_out
  ; ret_dst_s_slot
  ; ret_dst_p_slot
  }
;;

let alloc_checked_for_ds_ptrs
  (b : Builder.t)
  ~(placement : Compiled.Placement.t)
  ~hdr
  ~(ptr_ranges : (Vreg.t * int) list)
  : Vreg.t
  =
  let non_empty_ranges =
    List.filter ptr_ranges ~f:(fun (_, count) -> count > 0)
  in
  match placement with
  | Region | Caller_region ->
    Builder.emit_val b (Ptr Gc) (Region_alloc { header = hdr })
  | Heap ->
    if List.is_empty non_empty_ranges
    then Builder.emit_val b (Ptr Gc) (Gc_alloc { header = hdr })
    else (
      let region_bb, _ = Builder.new_block b () in
      let heap_bb, _ = Builder.new_block b () in
      let done_bb, done_params = Builder.new_block b ~params:[ Ptr Gc ] () in
      let result = List.hd_exn done_params in
      let zero = Builder.const_i8 b 0 in
      let checks =
        List.concat_map non_empty_ranges ~f:(fun (base, count) ->
          List.init count ~f:(fun i -> base, i * 8))
      in
      let rec emit_checks = function
        | [] -> Builder.terminate b (Jump { target = heap_bb; args = [] })
        | (base, off) :: rest ->
          let p = Builder.load b ~ptr:base ~offset:off (Ptr Gc) in
          let in_ds =
            Builder.emit_val
              b
              I8
              (Runtime_call { fn = Data_stack_contains; args = [ p ] })
          in
          let is_ds = Builder.icmp b Ne in_ds zero in
          let next_bb =
            if List.is_empty rest
            then heap_bb
            else (
              let bb, _ = Builder.new_block b () in
              bb)
          in
          Builder.terminate
            b
            (Branch
               { cond = is_ds
               ; then_ = region_bb
               ; then_args = []
               ; else_ = next_bb
               ; else_args = []
               });
          if not (List.is_empty rest)
          then (
            Builder.switch_to b next_bb;
            emit_checks rest)
      in
      emit_checks checks;
      Builder.switch_to b region_bb;
      let reg_blk =
        Builder.emit_val b (Ptr Gc) (Region_alloc { header = hdr })
      in
      Builder.terminate b (Jump { target = done_bb; args = [ reg_blk ] });
      Builder.switch_to b heap_bb;
      let gc_blk = Builder.emit_val b (Ptr Gc) (Gc_alloc { header = hdr }) in
      Builder.terminate b (Jump { target = done_bb; args = [ gc_blk ] });
      Builder.switch_to b done_bb;
      result)
;;

let build_callable_apply_chain
  (prog : Prog_ctx.t)
  ~name_prefix
  ~(param_layouts : Layout.t array)
  ~(result_layout : Layout.t)
  ~emit_saturated
  : (Fn_id.t array * Static_id.t) Or_error.t
  =
  let arity = Array.length param_layouts in
  let apply_ids = Array.init arity ~f:(fun _ -> Prog_ctx.reserve_fn_id prog) in
  let static_closure =
    Prog_ctx.add_static_scanned
      prog
      ~scalar_words:[| Static_data.Word.Fn_addr apply_ids.(0) |]
      ~ptr_words:[||]
  in
  let%map () =
    Array.foldi apply_ids ~init:(Ok ()) ~f:(fun k acc fid ->
      let%bind () = acc in
      let is_last = k = arity - 1 in
      let step_ret_layout =
        if is_last then result_layout else Eval_slot.ptr_layout
      in
      let ret = Calling_conv.ret_ty step_ret_layout in
      let b =
        Builder.create ~id:fid ~name:(sprintf "%s_apply_%d" name_prefix k) ~ret
      in
      let env_param = Builder.add_param b (Ptr Gc) in
      let arg_param = add_calling_conv_params b param_layouts.(k) in
      let ret_out =
        match Calling_conv.classify step_ret_layout with
        | Indirect ->
          let rs = Builder.add_param b (Ptr Raw) in
          let rp = Builder.add_param b (Ptr Raw) in
          Some (rs, rp)
        | Unit | Scalar _ | Ptr -> None
      in
      let entry, _ = Builder.new_block b () in
      Builder.switch_to b entry;
      let env_sh = Builder.alloc_shadow_slots b 1 in
      Builder.emit_void b (Shadow_store { slot = env_sh; value = env_param });
      let arg_loc = materialize_arg_to_loc b param_layouts.(k) arg_param in
      if not is_last
      then (
        let prev_layouts = Array.sub param_layouts ~pos:0 ~len:k in
        let _, prev_slots, prev_frame =
          partial_payload_layout ~env_layout:Eval_slot.unit_layout prev_layouts
        in
        let next_layouts = Array.sub param_layouts ~pos:0 ~len:(k + 1) in
        let _, next_slots, next_frame =
          partial_payload_layout ~env_layout:Eval_slot.unit_layout next_layouts
        in
        let next_sw = next_frame.scalar_bytes / 8 in
        let next_pw = next_frame.ptr_words in
        let hdr =
          Builder.const_i64
            b
            (header_scanned_i64
               ~size_words:(1 + next_sw + next_pw)
               ~scalar_words:(1 + next_sw))
        in
        let ptr_ranges =
          let prev_ranges =
            if k > 0 && prev_frame.ptr_words > 0
            then (
              let prev_env = Builder.emit_val b (Ptr Gc) (Shadow_load env_sh) in
              let prev_raw = Builder.as_raw b prev_env in
              let prev_sw = prev_frame.scalar_bytes / 8 in
              let src_p_base =
                Builder.ptr_add_const b Raw prev_raw ((1 + prev_sw) * 8)
              in
              [ src_p_base, prev_frame.ptr_words ])
            else []
          in
          let arg_pw = Layout.ptr_words arg_loc.layout in
          let arg_ranges = if arg_pw > 0 then [ arg_loc.p, arg_pw ] else [] in
          prev_ranges @ arg_ranges
        in
        let blk =
          alloc_checked_for_ds_ptrs b ~placement:Heap ~hdr ~ptr_ranges
        in
        let blk_raw = Builder.as_raw b blk in
        let next_fn_ptr =
          Builder.emit_val b (Ptr Raw) (Fn_addr apply_ids.(k + 1))
        in
        Builder.store b ~ptr:blk_raw ~offset:0 ~value:next_fn_ptr (Ptr Raw);
        let dst_s_base = Builder.ptr_add_const b Raw blk_raw 8 in
        let dst_p_base =
          Builder.ptr_add_const b Raw blk_raw ((1 + next_sw) * 8)
        in
        if k > 0
        then (
          let prev_env = Builder.emit_val b (Ptr Gc) (Shadow_load env_sh) in
          let prev_raw = Builder.as_raw b prev_env in
          let prev_sw = prev_frame.scalar_bytes / 8 in
          let src_s_base = Builder.ptr_add_const b Raw prev_raw 8 in
          let src_p_base =
            Builder.ptr_add_const b Raw prev_raw ((1 + prev_sw) * 8)
          in
          for i = 0 to k - 1 do
            let ps = prev_slots.(i) in
            let ns = next_slots.(i) in
            Builder.copy_layout
              b
              ps.layout
              ~src_s:(Builder.ptr_add_const b Raw src_s_base ps.scalar_offset)
              ~src_p:(Builder.ptr_add_const b Raw src_p_base (ps.ptr_index * 8))
              ~dst_s:(Builder.ptr_add_const b Raw dst_s_base ns.scalar_offset)
              ~dst_p:(Builder.ptr_add_const b Raw dst_p_base (ns.ptr_index * 8))
          done);
        let last_slot = next_slots.(k) in
        Builder.copy_layout
          b
          arg_loc.layout
          ~src_s:arg_loc.s
          ~src_p:arg_loc.p
          ~dst_s:
            (Builder.ptr_add_const b Raw dst_s_base last_slot.scalar_offset)
          ~dst_p:
            (Builder.ptr_add_const b Raw dst_p_base (last_slot.ptr_index * 8));
        Builder.terminate b (Return (Some blk));
        Prog_ctx.define_fn prog (Builder.finalize b ~entry);
        Ok ())
      else (
        let prev_layouts = Array.sub param_layouts ~pos:0 ~len:k in
        let _, prev_slots, prev_frame =
          partial_payload_layout ~env_layout:Eval_slot.unit_layout prev_layouts
        in
        let prev_env = Builder.emit_val b (Ptr Gc) (Shadow_load env_sh) in
        let prev_raw = Builder.as_raw b prev_env in
        let prev_sw = prev_frame.scalar_bytes / 8 in
        let prev_s_base = Builder.ptr_add_const b Raw prev_raw 8 in
        let prev_p_base =
          Builder.ptr_add_const b Raw prev_raw ((1 + prev_sw) * 8)
        in
        let all_args =
          Array.init arity ~f:(fun i ->
            if i < k
            then (
              let ps = prev_slots.(i) in
              let sb = Layout.scalar_bytes ps.layout in
              let pw = Layout.ptr_words ps.layout in
              let dst_s =
                if sb = 0
                then Builder.null_ptr b Raw
                else (
                  let slot =
                    Builder.alloc_scalar_slot
                      b
                      ~bytes:(round_up_word sb)
                      ~align:(Int.max 8 (Layout.scalar_align ps.layout))
                  in
                  Builder.emit_val b (Ptr Raw) (Scalar_slot_addr slot))
              in
              let dst_p =
                if pw = 0
                then Builder.null_ptr b Raw
                else (
                  let sh = Builder.alloc_shadow_slots b pw in
                  Builder.emit_val b (Ptr Raw) (Shadow_slot_addr sh))
              in
              Builder.copy_layout
                b
                ps.layout
                ~src_s:
                  (Builder.ptr_add_const b Raw prev_s_base ps.scalar_offset)
                ~src_p:
                  (Builder.ptr_add_const b Raw prev_p_base (ps.ptr_index * 8))
                ~dst_s
                ~dst_p;
              { Lower_prim.Arg_loc.layout = ps.layout; s = dst_s; p = dst_p })
            else arg_loc)
        in
        let fn_ctx =
          make_simple_fn_ctx
            ~prog
            ~b
            ~ret_layout:result_layout
            ~ret_out
            ~alloc_ret_dst:true
        in
        let dst_s, dst_p = Fn_ctx.ret_dst fn_ctx in
        let%map () = emit_saturated fn_ctx ~args:all_args ~dst_s ~dst_p in
        if not (Builder.is_terminated b)
        then Fn_ctx.emit_return_from_dst fn_ctx ~dst_s ~dst_p;
        Prog_ctx.define_fn prog (Builder.finalize b ~entry)))
  in
  apply_ids, static_closure
;;

let get_prim_apply_chain (prog : Prog_ctx.t) prim =
  let key = Prim.name prim in
  match Hashtbl.find prog.prim_apply_memo key with
  | Some v -> Ok v
  | None ->
    let param_layouts = Lower_prim.prim_param_layouts prim in
    let result_layout = Lower_prim.prim_result_layout prim in
    let%map res =
      build_callable_apply_chain
        prog
        ~name_prefix:(sprintf "prim_%s" key)
        ~param_layouts
        ~result_layout
        ~emit_saturated:(fun ctx ~args ~dst_s ~dst_p ->
          Lower_prim.lower_prim ctx prim ~args ~dst_s ~dst_p)
    in
    Hashtbl.set prog.prim_apply_memo ~key ~data:res;
    res
;;

let get_intrinsic_apply_chain
  (prog : Prog_ctx.t)
  ~(static_lift : Static_lift.t)
  ~intrinsic
  ~array_info
  ~param_layouts
  ~result_layout
  ~placement
  =
  let key =
    Sexp.to_string_mach
      [%message
        (intrinsic : Intrinsic.t)
          (array_info : Compiled.Array_info.t option)
          (param_layouts : Layout.t array)
          (result_layout : Layout.t)
          (placement : Compiled.Placement.t)]
  in
  match Hashtbl.find prog.intrinsic_apply_memo key with
  | Some v -> Ok v
  | None ->
    let%map res =
      build_callable_apply_chain
        prog
        ~name_prefix:(sprintf "intrinsic_%s" (Intrinsic.public_name intrinsic))
        ~param_layouts
        ~result_layout
        ~emit_saturated:(fun ctx ~args ~dst_s ~dst_p ->
          lower_intrinsic_saturated
            ctx
            ~static_lift
            ~loc:""
            ~intrinsic
            ~args
            ~array_info
            ~placement
            ~dst_s
            ~dst_p)
    in
    Hashtbl.set prog.intrinsic_apply_memo ~key ~data:res;
    res
;;

let get_extern_apply_chain (prog : Prog_ctx.t) ~symbol ~signature =
  let key =
    Sexp.to_string_mach [%message (symbol : string) (signature : C_signature.t)]
  in
  match Hashtbl.find prog.extern_apply_memo key with
  | Some v -> Ok v
  | None ->
    let param_layouts = Lower_prim.extern_param_layouts signature in
    let result_layout = Lower_prim.extern_result_layout signature in
    let%map res =
      build_callable_apply_chain
        prog
        ~name_prefix:(sprintf "extern_%s" symbol)
        ~param_layouts
        ~result_layout
        ~emit_saturated:(fun ctx ~args ~dst_s ~dst_p ->
          Lower_prim.lower_extern_call
            ctx
            ~symbol
            ~signature
            ~args
            ~dst_s
            ~dst_p;
          Ok ())
    in
    Hashtbl.set prog.extern_apply_memo ~key ~data:res;
    res
;;

let alloc_partial_block_from_slots
  (ctx : Fn_ctx.t)
  ~apply_fn_id
  ~placement
  ~(arg_slots : Eval_slot.t array)
  ~dst_p
  =
  let b = ctx.b in
  let arg_layouts =
    Array.map arg_slots ~f:(fun (s : Eval_slot.t) -> s.layout)
  in
  let _, dst_slots, payload_frame =
    partial_payload_layout ~env_layout:Eval_slot.unit_layout arg_layouts
  in
  let sw = payload_frame.scalar_bytes / 8 in
  let pw = payload_frame.ptr_words in
  let hdr =
    Builder.const_i64
      b
      (header_scanned_i64 ~size_words:(1 + sw + pw) ~scalar_words:(1 + sw))
  in
  let blk = Fn_ctx.alloc_with_header ctx ~placement hdr in
  Builder.store b ~ptr:dst_p ~offset:0 ~value:blk (Ptr Gc);
  let blk_raw = Builder.as_raw b blk in
  let fn_ptr = Builder.emit_val b (Ptr Raw) (Fn_addr apply_fn_id) in
  Builder.store b ~ptr:blk_raw ~offset:0 ~value:fn_ptr (Ptr Raw);
  let dst_s_base = Builder.ptr_add_const b Raw blk_raw 8 in
  let dst_p_base = Builder.ptr_add_const b Raw blk_raw ((1 + sw) * 8) in
  Array.iteri arg_slots ~f:(fun i src_slot ->
    let ds = dst_slots.(i) in
    Builder.copy_layout
      b
      src_slot.layout
      ~src_s:(Fn_ctx.slot_s ctx src_slot)
      ~src_p:(Fn_ctx.slot_p ctx src_slot)
      ~dst_s:(Builder.ptr_add_const b Raw dst_s_base ds.scalar_offset)
      ~dst_p:(Builder.ptr_add_const b Raw dst_p_base (ds.ptr_index * 8)))
;;

let ensure_global_initialized (ctx : Fn_ctx.t) ~state_g ~init_fn =
  let b = ctx.b in
  let state_addr = Builder.emit_val b (Ptr Raw) (Global_scalar_addr state_g) in
  let state = Builder.load b ~ptr:state_addr ~offset:0 I8 in
  let is_ready = Builder.icmp b Eq state (Builder.const_i8 b 2) in
  let slow_bb, _ = Builder.new_block b () in
  let ready_bb, _ = Builder.new_block b () in
  Builder.terminate
    b
    (Branch
       { cond = is_ready
       ; then_ = ready_bb
       ; then_args = []
       ; else_ = slow_bb
       ; else_args = []
       });
  Builder.switch_to b slow_bb;
  Builder.emit_void b (Direct_call { callee = init_fn; args = [] });
  Builder.terminate b (Jump { target = ready_bb; args = [] });
  Builder.switch_to b ready_bb
;;

let materialize_self_closure (ctx : Fn_ctx.t) ~placement ~dst_p =
  let b = ctx.b in
  let eval_fn_id = Option.value_exn ctx.current_eval_fn in
  let info = Hashtbl.find_exn ctx.prog.eval_fn_map eval_fn_id in
  match info.static_closure with
  | Some sid ->
    let p = Builder.emit_val b (Ptr Gc) (Static_addr sid) in
    Builder.store b ~ptr:dst_p ~offset:0 ~value:p (Ptr Gc)
  | None ->
    let env_sw = round_up_word (Layout.scalar_bytes ctx.env_layout) / 8 in
    let env_pw = Layout.ptr_words ctx.env_layout in
    let hdr =
      Builder.const_i64
        b
        (header_scanned_i64
           ~size_words:(1 + env_sw + env_pw)
           ~scalar_words:(1 + env_sw))
    in
    let ptr_ranges = if env_pw > 0 then [ Fn_ctx.env_p ctx, env_pw ] else [] in
    let blk = alloc_checked_for_ds_ptrs b ~placement ~hdr ~ptr_ranges in
    Builder.store b ~ptr:dst_p ~offset:0 ~value:blk (Ptr Gc);
    let blk_raw = Builder.as_raw b blk in
    let fn_ptr = Builder.emit_val b (Ptr Raw) (Fn_addr info.apply_ids.(0)) in
    Builder.store b ~ptr:blk_raw ~offset:0 ~value:fn_ptr (Ptr Raw);
    let dst_s = Builder.ptr_add_const b Raw blk_raw 8 in
    let dst_p_env = Builder.ptr_add_const b Raw blk_raw ((1 + env_sw) * 8) in
    Builder.copy_layout
      b
      ctx.env_layout
      ~src_s:(Fn_ctx.env_s ctx)
      ~src_p:(Fn_ctx.env_p ctx)
      ~dst_s
      ~dst_p:dst_p_env
;;

let lower_expr
  (ctx : Fn_ctx.t)
  ~(static_lift : Static_lift.t)
  (expr : Compiled.Expr.t)
  ~tail
  ~dst_layout
  ~dst_s
  ~dst_p
  : unit Or_error.t
  =
  let rec lower_expr
    (ctx : Fn_ctx.t)
    (expr : Compiled.Expr.t)
    ~tail
    ~dst_layout
    ~dst_s
    ~dst_p
    : unit Or_error.t
    =
    let b = ctx.b in
    if Builder.is_terminated b
    then Ok ()
    else (
      let if_live f = if Builder.is_terminated b then Ok () else f () in
      let lower_into_slot sub (slot : Eval_slot.t) =
        if_live (fun () ->
          lower_expr
            ctx
            sub
            ~tail:false
            ~dst_layout:slot.layout
            ~dst_s:(Fn_ctx.slot_s ctx slot)
            ~dst_p:(Fn_ctx.slot_p ctx slot))
      in
      let lower_args args slots =
        Array.foldi args ~init:(Ok ()) ~f:(fun i acc arg ->
          let%bind () = acc in
          lower_into_slot arg slots.(i))
      in
      match expr with
      | Lit lit ->
        (match lit with
         | Unit -> ()
         | Int n ->
           Builder.store
             b
             ~ptr:dst_s
             ~offset:0
             ~value:(Builder.const_int b n)
             I64
         | Bool bv ->
           Builder.store
             b
             ~ptr:dst_s
             ~offset:0
             ~value:(Builder.const_i8 b (if bv then 1 else 0))
             I8
         | Char c ->
           Builder.store
             b
             ~ptr:dst_s
             ~offset:0
             ~value:(Builder.const_i8 b (Char.to_int c))
             I8
         | String s ->
           let sid = Prog_ctx.intern_bytes ctx.prog s in
           let ptr = Builder.emit_val b (Ptr Gc) (Static_addr sid) in
           Builder.store b ~ptr:dst_p ~offset:0 ~value:ptr (Ptr Gc));
        Ok ()
      | Local slot ->
        Builder.copy_layout
          b
          slot.layout
          ~src_s:(Fn_ctx.slot_s ctx slot)
          ~src_p:(Fn_ctx.slot_p ctx slot)
          ~dst_s
          ~dst_p;
        Ok ()
      | Capture place ->
        let src_s =
          Builder.ptr_add_const b Raw (Fn_ctx.env_s ctx) place.scalar_offset
        in
        let src_p =
          Builder.ptr_add_const b Raw (Fn_ctx.env_p ctx) (place.ptr_index * 8)
        in
        Builder.copy_layout b place.layout ~src_s ~src_p ~dst_s ~dst_p;
        Ok ()
      | Self_closure ->
        materialize_self_closure ctx ~placement:Heap ~dst_p;
        Ok ()
      | Global { id; loc = _ } ->
        (match Hashtbl.find_exn ctx.prog.eval_global_map id with
         | Static_fn sid ->
           let ptr = Builder.emit_val b (Ptr Gc) (Static_addr sid) in
           Builder.store b ~ptr:dst_p ~offset:0 ~value:ptr (Ptr Gc);
           Ok ()
         | Value { data_g; state_g; init_fn; layout } ->
           ensure_global_initialized ctx ~state_g ~init_fn;
           let src_s =
             if Layout.scalar_bytes layout = 0
             then Builder.null_ptr b Raw
             else Builder.emit_val b (Ptr Raw) (Global_scalar_addr data_g)
           in
           let src_p =
             if Layout.ptr_words layout = 0
             then Builder.null_ptr b Raw
             else Builder.emit_val b (Ptr Raw) (Global_ptr_addr data_g)
           in
           Builder.copy_layout b layout ~src_s ~src_p ~dst_s ~dst_p;
           Ok ())
      | Free_var { name; loc } ->
        let loc_cstr = Prog_ctx.intern_cstr ctx.prog (Loc.to_string loc) in
        let msg_cstr =
          Prog_ctx.intern_cstr
            ctx.prog
            ("Free variable of code evaluated: " ^ name)
        in
        let loc_ptr = Builder.emit_val b (Ptr Raw) (Static_addr loc_cstr) in
        let msg_ptr = Builder.emit_val b (Ptr Raw) (Static_addr msg_cstr) in
        Builder.emit_void
          b
          (Runtime_call { fn = Runtime_error; args = [ loc_ptr; msg_ptr ] });
        Builder.terminate b Unreachable;
        Ok ()
      | Make_closure { fn; placement; env_layout; captures } ->
        let info = Hashtbl.find_exn ctx.prog.eval_fn_map fn in
        (match info.static_closure with
         | Some sid when Array.is_empty captures ->
           let p = Builder.emit_val b (Ptr Gc) (Static_addr sid) in
           Builder.store b ~ptr:dst_p ~offset:0 ~value:p (Ptr Gc);
           Ok ()
         | _ ->
           let env_sw = round_up_word (Layout.scalar_bytes env_layout) / 8 in
           let env_pw = Layout.ptr_words env_layout in
           let hdr =
             Builder.const_i64
               b
               (header_scanned_i64
                  ~size_words:(1 + env_sw + env_pw)
                  ~scalar_words:(1 + env_sw))
           in
           let blk = Fn_ctx.alloc_with_header ctx ~placement hdr in
           Builder.store b ~ptr:dst_p ~offset:0 ~value:blk (Ptr Gc);
           let blk_raw = Builder.as_raw b blk in
           let fn_ptr =
             Builder.emit_val b (Ptr Raw) (Fn_addr info.apply_ids.(0))
           in
           Builder.store b ~ptr:blk_raw ~offset:0 ~value:fn_ptr (Ptr Raw);
           let dst_env_s = ref (Builder.ptr_add_const b Raw blk_raw 8) in
           let dst_env_p =
             ref (Builder.ptr_add_const b Raw blk_raw ((1 + env_sw) * 8))
           in
           let has_self_capture =
             Array.exists captures ~f:(fun cap ->
               match cap.src with
               | Self_closure -> true
               | Local _ | Outer_capture _ -> false)
           in
           if has_self_capture && env_pw > 0
           then Builder.memzero_ptrs_const b ~dst:!dst_env_p ~count:env_pw;
           Array.iter captures ~f:(fun cap ->
             let dst_c_s =
               Builder.ptr_add_const b Raw !dst_env_s cap.dst.scalar_offset
             in
             let dst_c_p =
               Builder.ptr_add_const b Raw !dst_env_p (cap.dst.ptr_index * 8)
             in
             match cap.src with
             | Local slot ->
               Builder.copy_layout
                 b
                 cap.dst.layout
                 ~src_s:(Fn_ctx.slot_s ctx slot)
                 ~src_p:(Fn_ctx.slot_p ctx slot)
                 ~dst_s:dst_c_s
                 ~dst_p:dst_c_p
             | Outer_capture place ->
               Builder.copy_layout
                 b
                 cap.dst.layout
                 ~src_s:
                   (Builder.ptr_add_const
                      b
                      Raw
                      (Fn_ctx.env_s ctx)
                      place.scalar_offset)
                 ~src_p:
                   (Builder.ptr_add_const
                      b
                      Raw
                      (Fn_ctx.env_p ctx)
                      (place.ptr_index * 8))
                 ~dst_s:dst_c_s
                 ~dst_p:dst_c_p
             | Self_closure ->
               let tmp_sh = Builder.alloc_shadow_slots b 1 in
               let tmp_p =
                 Builder.emit_val b (Ptr Raw) (Shadow_slot_addr tmp_sh)
               in
               materialize_self_closure ctx ~placement ~dst_p:tmp_p;
               let self_ptr =
                 Builder.emit_val b (Ptr Gc) (Shadow_load tmp_sh)
               in
               Builder.emit_void
                 b
                 (Shadow_store { slot = tmp_sh; value = Builder.null_ptr b Gc });
               let blk2 = Builder.load b ~ptr:dst_p ~offset:0 (Ptr Gc) in
               let blk2_raw = Builder.as_raw b blk2 in
               dst_env_s := Builder.ptr_add_const b Raw blk2_raw 8;
               dst_env_p
               := Builder.ptr_add_const b Raw blk2_raw ((1 + env_sw) * 8);
               Builder.store
                 b
                 ~ptr:!dst_env_p
                 ~offset:(cap.dst.ptr_index * 8)
                 ~value:self_ptr
                 (Ptr Gc));
           Ok ())
      | Call_direct { fn; args; arg_slots; tail = call_tail; loc = _ } ->
        let%bind () = lower_args args arg_slots in
        if_live (fun () ->
          let callee = Eval_lower.fn ctx.prog.eval_lower fn in
          let info = Hashtbl.find_exn ctx.prog.eval_fn_map fn in
          let is_tail = tail && call_tail in
          let is_self_tail =
            is_tail
            && Option.equal Compiled.Fn_id.equal ctx.current_eval_fn (Some fn)
            && Option.is_some ctx.loop_header
            && List.is_empty !(ctx.inner_regions)
          in
          if is_self_tail
          then (
            Array.iteri arg_slots ~f:(fun i src_slot ->
              let dst_slot = ctx.param_slots.(i) in
              Builder.copy_layout
                b
                dst_slot.layout
                ~src_s:(Fn_ctx.slot_s ctx src_slot)
                ~src_p:(Fn_ctx.slot_p ctx src_slot)
                ~dst_s:(Fn_ctx.slot_s ctx dst_slot)
                ~dst_p:(Fn_ctx.slot_p ctx dst_slot));
            if Option.is_some ctx.fn_region_slot
            then (
              Fn_ctx.exit_fn_region ctx;
              Fn_ctx.clear_dead_region_ptrs ctx);
            Builder.terminate
              b
              (Jump { target = Option.value_exn ctx.loop_header; args = [] });
            Ok ())
          else (
            let has_indirect_arg =
              Array.exists callee.params ~f:(fun (s : Eval_slot.t) ->
                Calling_conv.is_indirect s.layout)
            in
            let exit_before_call =
              is_tail && List.is_empty !(ctx.inner_regions)
            in
            let can_tail_call = exit_before_call && not has_indirect_arg in
            let call_args =
              (Array.to_list arg_slots
               |> List.concat_map ~f:(fun slot ->
                 Fn_ctx.emit_arg_values
                   ctx
                   slot.layout
                   ~src_s:(Fn_ctx.slot_s ctx slot)
                   ~src_p:(Fn_ctx.slot_p ctx slot)))
              @
              match Calling_conv.classify callee.result_layout with
              | Indirect -> [ dst_s; dst_p ]
              | Unit | Scalar _ | Ptr -> []
            in
            if exit_before_call
            then (
              Fn_ctx.exit_fn_region ctx;
              if Option.is_some ctx.fn_region_slot && not can_tail_call
              then Fn_ctx.clear_dead_region_ptrs ctx);
            if can_tail_call
            then (
              Builder.terminate
                b
                (Tail_call { callee = Direct info.direct_id; args = call_args });
              Ok ())
            else (
              let res =
                match Calling_conv.ret_ty callee.result_layout with
                | None ->
                  Builder.emit_void
                    b
                    (Direct_call { callee = info.direct_id; args = call_args });
                  None
                | Some ty ->
                  Some
                    (Builder.emit_val
                       b
                       ty
                       (Direct_call
                          { callee = info.direct_id; args = call_args }))
              in
              Fn_ctx.store_call_result
                ctx
                callee.result_layout
                ~result:res
                ~dst_s
                ~dst_p;
              Ok ())))
      | Call_indirect { fn; fn_slot; arg; arg_slot; tail = call_tail; loc = _ }
        ->
        let%bind () = lower_into_slot fn fn_slot in
        let%bind () = lower_into_slot arg arg_slot in
        if_live (fun () ->
          let closure_ptr =
            Builder.load b ~ptr:(Fn_ctx.slot_p ctx fn_slot) ~offset:0 (Ptr Gc)
          in
          let fn_ptr =
            Builder.load
              b
              ~ptr:(Builder.as_raw b closure_ptr)
              ~offset:0
              (Ptr Raw)
          in
          let arg_vals =
            Fn_ctx.emit_arg_values
              ctx
              arg_slot.layout
              ~src_s:(Fn_ctx.slot_s ctx arg_slot)
              ~src_p:(Fn_ctx.slot_p ctx arg_slot)
          in
          let ret_out_vals =
            match Calling_conv.classify dst_layout with
            | Indirect -> [ dst_s; dst_p ]
            | Unit | Scalar _ | Ptr -> []
          in
          let all_args = (closure_ptr :: arg_vals) @ ret_out_vals in
          let ret_ty = Calling_conv.ret_ty dst_layout in
          let exit_before_call =
            tail && call_tail && List.is_empty !(ctx.inner_regions)
          in
          let can_tail_call =
            exit_before_call && not (Calling_conv.is_indirect arg_slot.layout)
          in
          if exit_before_call
          then (
            Fn_ctx.exit_fn_region ctx;
            if Option.is_some ctx.fn_region_slot && not can_tail_call
            then Fn_ctx.clear_dead_region_ptrs ctx);
          if can_tail_call
          then (
            Builder.terminate
              b
              (Tail_call
                 { callee = Indirect { fn_ptr; ret_ty }; args = all_args });
            Ok ())
          else (
            let res =
              match ret_ty with
              | None ->
                Builder.emit_void
                  b
                  (Indirect_call { fn_ptr; args = all_args; ret_ty = None });
                None
              | Some ty ->
                Some
                  (Builder.emit_val
                     b
                     ty
                     (Indirect_call { fn_ptr; args = all_args; ret_ty }))
            in
            Fn_ctx.store_call_result ctx dst_layout ~result:res ~dst_s ~dst_p;
            Ok ()))
      | Prim_op { op; args; arg_slots; loc = _ } ->
        let%bind () = lower_args args arg_slots in
        if_live (fun () ->
          let arg_locs =
            Array.map arg_slots ~f:(fun slot ->
              { Lower_prim.Arg_loc.layout = slot.layout
              ; s = Fn_ctx.slot_s ctx slot
              ; p = Fn_ctx.slot_p ctx slot
              })
          in
          Lower_prim.lower_prim_op ctx op ~args:arg_locs ~dst_s ~dst_p;
          Ok ())
      | Prim_call { prim; args; arg_slots; loc = _ } ->
        let%bind () = lower_args args arg_slots in
        if_live (fun () ->
          let arg_locs =
            Array.map arg_slots ~f:(fun slot ->
              { Lower_prim.Arg_loc.layout = slot.layout
              ; s = Fn_ctx.slot_s ctx slot
              ; p = Fn_ctx.slot_p ctx slot
              })
          in
          Lower_prim.lower_prim ctx prim ~args:arg_locs ~dst_s ~dst_p)
      | Prim_val { prim; placement = _ } ->
        let%map _apply_ids, static_id = get_prim_apply_chain ctx.prog prim in
        let p = Builder.emit_val b (Ptr Gc) (Static_addr static_id) in
        Builder.store b ~ptr:dst_p ~offset:0 ~value:p (Ptr Gc)
      | Prim_partial { prim; args; arg_slots; placement; loc = _ } ->
        let%bind () = lower_args args arg_slots in
        if_live (fun () ->
          let%map apply_ids, _static_id = get_prim_apply_chain ctx.prog prim in
          let k = Array.length arg_slots in
          alloc_partial_block_from_slots
            ctx
            ~apply_fn_id:apply_ids.(k)
            ~placement
            ~arg_slots
            ~dst_p)
      | Ptr_make { value; value_slot; content_layout; placement }
      | Box_make { value; value_slot; content_layout; placement } ->
        let%bind () = lower_into_slot value value_slot in
        if_live (fun () ->
          let blk = Fn_ctx.alloc_layout_block ctx ~placement content_layout in
          Builder.store b ~ptr:dst_p ~offset:0 ~value:blk (Ptr Gc);
          let blk_raw = Builder.as_raw b blk in
          let blk_p =
            Builder.ptr_add_const
              b
              Raw
              blk_raw
              (round_up_word (Layout.scalar_bytes content_layout))
          in
          Builder.copy_layout
            b
            content_layout
            ~src_s:(Fn_ctx.slot_s ctx value_slot)
            ~src_p:(Fn_ctx.slot_p ctx value_slot)
            ~dst_s:blk_raw
            ~dst_p:blk_p;
          Ok ())
      | Intrinsic_call
          { intrinsic; args; arg_slots; array_info; placement; loc } ->
        let%bind () = lower_args args arg_slots in
        if_live (fun () ->
          let arg_locs =
            Array.map arg_slots ~f:(fun slot ->
              { Lower_prim.Arg_loc.layout = slot.layout
              ; s = Fn_ctx.slot_s ctx slot
              ; p = Fn_ctx.slot_p ctx slot
              })
          in
          lower_intrinsic_saturated
            ctx
            ~static_lift
            ~loc:(Loc.to_string loc)
            ~intrinsic
            ~args:arg_locs
            ~array_info
            ~placement
            ~dst_s
            ~dst_p)
      | Intrinsic_val
          { intrinsic; array_info; param_layouts; result_layout; placement = _ }
        ->
        let%map _apply_ids, static_id =
          get_intrinsic_apply_chain
            ctx.prog
            ~static_lift
            ~intrinsic
            ~array_info
            ~param_layouts
            ~result_layout
            ~placement:Heap
        in
        let p = Builder.emit_val b (Ptr Gc) (Static_addr static_id) in
        Builder.store b ~ptr:dst_p ~offset:0 ~value:p (Ptr Gc)
      | Intrinsic_partial
          { intrinsic
          ; args
          ; arg_slots
          ; array_info
          ; param_layouts
          ; result_layout
          ; placement
          ; loc = _
          } ->
        let%bind () = lower_args args arg_slots in
        if_live (fun () ->
          let%map apply_ids, _static_id =
            get_intrinsic_apply_chain
              ctx.prog
              ~static_lift
              ~intrinsic
              ~array_info
              ~param_layouts
              ~result_layout
              ~placement:Heap
          in
          let k = Array.length arg_slots in
          alloc_partial_block_from_slots
            ctx
            ~apply_fn_id:apply_ids.(k)
            ~placement
            ~arg_slots
            ~dst_p)
      | External_call
          { symbol; signature; at_compile_time = _; args; arg_slots; loc = _ }
        ->
        let%bind () = lower_args args arg_slots in
        if_live (fun () ->
          let arg_locs =
            Array.map arg_slots ~f:(fun slot ->
              { Lower_prim.Arg_loc.layout = slot.layout
              ; s = Fn_ctx.slot_s ctx slot
              ; p = Fn_ctx.slot_p ctx slot
              })
          in
          Lower_prim.lower_extern_call
            ctx
            ~symbol
            ~signature
            ~args:arg_locs
            ~dst_s
            ~dst_p;
          Ok ())
      | External_val { symbol; signature; at_compile_time = _ } ->
        let%map _apply_ids, static_id =
          get_extern_apply_chain ctx.prog ~symbol ~signature
        in
        let p = Builder.emit_val b (Ptr Gc) (Static_addr static_id) in
        Builder.store b ~ptr:dst_p ~offset:0 ~value:p (Ptr Gc)
      | Tuple items | Record items ->
        Array.fold items ~init:(Ok ()) ~f:(fun acc (place, sub) ->
          let%bind () = acc in
          if_live (fun () ->
            lower_expr
              ctx
              sub
              ~tail:false
              ~dst_layout:place.layout
              ~dst_s:(Builder.ptr_add_const b Raw dst_s place.scalar_offset)
              ~dst_p:(Builder.ptr_add_const b Raw dst_p (place.ptr_index * 8))))
      | Array { elem_layout; items; item_slots; placement; loc = _ } ->
        let%bind () = lower_args items item_slots in
        if_live (fun () ->
          Lower_array.lower_literal
            ctx
            ~elem_layout
            ~item_slots
            ~placement
            ~dst_p;
          Ok ())
      | Array_index { arr; arr_slot; idx; idx_slot; elem_layout; loc = _ } ->
        let%bind () = lower_into_slot arr arr_slot in
        let%bind () = lower_into_slot idx idx_slot in
        if_live (fun () ->
          Lower_array.lower_get
            ctx
            ~elem_layout
            ~arr_p:(Fn_ctx.slot_p ctx arr_slot)
            ~idx_s:(Fn_ctx.slot_s ctx idx_slot)
            ~dst_s
            ~dst_p;
          Ok ())
      | Array_index_set
          { arr
          ; arr_slot
          ; idx
          ; idx_slot
          ; value
          ; value_slot
          ; elem_layout
          ; loc = _
          } ->
        let%bind () = lower_into_slot arr arr_slot in
        let%bind () = lower_into_slot idx idx_slot in
        let%bind () = lower_into_slot value value_slot in
        if_live (fun () ->
          Lower_array.lower_set
            ctx
            ~elem_layout
            ~arr_p:(Fn_ctx.slot_p ctx arr_slot)
            ~idx_s:(Fn_ctx.slot_s ctx idx_slot)
            ~val_s:(Fn_ctx.slot_s ctx value_slot)
            ~val_p:(Fn_ctx.slot_p ctx value_slot);
          Ok ())
      | Record_update { base; base_slot; copy_fields; updates } ->
        let%bind () = lower_into_slot base base_slot in
        if_live (fun () ->
          let base_s = Fn_ctx.slot_s ctx base_slot in
          let base_p = Fn_ctx.slot_p ctx base_slot in
          Array.iter copy_fields ~f:(fun (src_place, dst_place) ->
            Builder.copy_layout
              b
              src_place.layout
              ~src_s:
                (Builder.ptr_add_const b Raw base_s src_place.scalar_offset)
              ~src_p:
                (Builder.ptr_add_const b Raw base_p (src_place.ptr_index * 8))
              ~dst_s:(Builder.ptr_add_const b Raw dst_s dst_place.scalar_offset)
              ~dst_p:
                (Builder.ptr_add_const b Raw dst_p (dst_place.ptr_index * 8)));
          Array.fold updates ~init:(Ok ()) ~f:(fun acc (dst_place, sub) ->
            let%bind () = acc in
            if_live (fun () ->
              lower_expr
                ctx
                sub
                ~tail:false
                ~dst_layout:dst_place.layout
                ~dst_s:
                  (Builder.ptr_add_const b Raw dst_s dst_place.scalar_offset)
                ~dst_p:
                  (Builder.ptr_add_const b Raw dst_p (dst_place.ptr_index * 8)))))
      | Poly_extend { added; base; base_slot; copy_fields } ->
        let%bind () =
          Array.fold added ~init:(Ok ()) ~f:(fun acc (_, slot, sub) ->
            let%bind () = acc in
            lower_into_slot sub slot)
        in
        let%bind () = lower_into_slot base base_slot in
        if_live (fun () ->
          let base_s = Fn_ctx.slot_s ctx base_slot in
          let base_p = Fn_ctx.slot_p ctx base_slot in
          Array.iter copy_fields ~f:(fun (src_place, dst_place) ->
            Builder.copy_layout
              b
              src_place.layout
              ~src_s:
                (Builder.ptr_add_const b Raw base_s src_place.scalar_offset)
              ~src_p:
                (Builder.ptr_add_const b Raw base_p (src_place.ptr_index * 8))
              ~dst_s:(Builder.ptr_add_const b Raw dst_s dst_place.scalar_offset)
              ~dst_p:
                (Builder.ptr_add_const b Raw dst_p (dst_place.ptr_index * 8)));
          Array.iter added ~f:(fun (dst_place, slot, _) ->
            Builder.copy_layout
              b
              dst_place.layout
              ~src_s:(Fn_ctx.slot_s ctx slot)
              ~src_p:(Fn_ctx.slot_p ctx slot)
              ~dst_s:(Builder.ptr_add_const b Raw dst_s dst_place.scalar_offset)
              ~dst_p:
                (Builder.ptr_add_const b Raw dst_p (dst_place.ptr_index * 8)));
          Ok ())
      | Poly_restrict { base; base_slot; copy_fields } ->
        let%bind () = lower_into_slot base base_slot in
        if_live (fun () ->
          let base_s = Fn_ctx.slot_s ctx base_slot in
          let base_p = Fn_ctx.slot_p ctx base_slot in
          Array.iter copy_fields ~f:(fun (src_place, dst_place) ->
            Builder.copy_layout
              b
              src_place.layout
              ~src_s:
                (Builder.ptr_add_const b Raw base_s src_place.scalar_offset)
              ~src_p:
                (Builder.ptr_add_const b Raw base_p (src_place.ptr_index * 8))
              ~dst_s:(Builder.ptr_add_const b Raw dst_s dst_place.scalar_offset)
              ~dst_p:
                (Builder.ptr_add_const b Raw dst_p (dst_place.ptr_index * 8)));
          Ok ())
      | Field { expr = inner; expr_slot; place } ->
        let%bind () = lower_into_slot inner expr_slot in
        if_live (fun () ->
          Builder.copy_layout
            b
            place.layout
            ~src_s:
              (Builder.ptr_add_const
                 b
                 Raw
                 (Fn_ctx.slot_s ctx expr_slot)
                 place.scalar_offset)
            ~src_p:
              (Builder.ptr_add_const
                 b
                 Raw
                 (Fn_ctx.slot_p ctx expr_slot)
                 (place.ptr_index * 8))
            ~dst_s
            ~dst_p;
          Ok ())
      | Construct { case = _; write_plan; args } ->
        let%bind () =
          Array.fold args ~init:(Ok ()) ~f:(fun acc (_, slot, sub) ->
            let%bind () = acc in
            lower_into_slot sub slot)
        in
        if_live (fun () ->
          match write_plan with
          | None -> Ok ()
          | Some plan ->
            Fn_ctx.write_plan_zero_ptrs ctx plan ~dst_p;
            Array.iter args ~f:(fun (place, slot, _) ->
              Builder.copy_layout
                b
                place.layout
                ~src_s:(Fn_ctx.slot_s ctx slot)
                ~src_p:(Fn_ctx.slot_p ctx slot)
                ~dst_s:(Builder.ptr_add_const b Raw dst_s place.scalar_offset)
                ~dst_p:(Builder.ptr_add_const b Raw dst_p (place.ptr_index * 8)));
            Fn_ctx.write_plan_tag ctx plan ~dst_s ~dst_p)
      | Construct_exn { name; payload_layout; args; arg_tys = _ } ->
        let%bind () =
          Array.fold args ~init:(Ok ()) ~f:(fun acc (_, slot, sub) ->
            let%bind () = acc in
            lower_into_slot sub slot)
        in
        if_live (fun () ->
          let exn_id = Prog_ctx.intern_exn ctx.prog name in
          let payload_sw =
            round_up_word (Layout.scalar_bytes payload_layout) / 8
          in
          let payload_pw = Layout.ptr_words payload_layout in
          let hdr =
            Builder.const_i64
              b
              (header_scanned_i64
                 ~size_words:(1 + payload_sw + payload_pw)
                 ~scalar_words:(1 + payload_sw))
          in
          let blk = Builder.emit_val b (Ptr Gc) (Gc_alloc { header = hdr }) in
          Builder.store b ~ptr:dst_p ~offset:0 ~value:blk (Ptr Gc);
          let blk_raw = Builder.as_raw b blk in
          Builder.store
            b
            ~ptr:blk_raw
            ~offset:0
            ~value:(Builder.const_int b exn_id)
            I64;
          let p_s = Builder.ptr_add_const b Raw blk_raw 8 in
          let p_p =
            Builder.ptr_add_const b Raw blk_raw ((1 + payload_sw) * 8)
          in
          Array.iter args ~f:(fun (place, slot, _) ->
            Builder.copy_layout
              b
              place.layout
              ~src_s:(Fn_ctx.slot_s ctx slot)
              ~src_p:(Fn_ctx.slot_p ctx slot)
              ~dst_s:(Builder.ptr_add_const b Raw p_s place.scalar_offset)
              ~dst_p:(Builder.ptr_add_const b Raw p_p (place.ptr_index * 8)));
          Ok ())
      | Deref { ptr; ptr_slot; content_layout } ->
        let%bind () = lower_into_slot ptr ptr_slot in
        if_live (fun () ->
          let blk =
            Builder.load b ~ptr:(Fn_ctx.slot_p ctx ptr_slot) ~offset:0 (Ptr Gc)
          in
          let blk_raw = Builder.as_raw b blk in
          let blk_p =
            Builder.ptr_add_const
              b
              Raw
              blk_raw
              (round_up_word (Layout.scalar_bytes content_layout))
          in
          Builder.copy_layout
            b
            content_layout
            ~src_s:blk_raw
            ~src_p:blk_p
            ~dst_s
            ~dst_p;
          Ok ())
      | Store { ptr; ptr_slot; place; value; value_slot } ->
        let%bind () = lower_into_slot ptr ptr_slot in
        let%bind () = lower_into_slot value value_slot in
        if_live (fun () ->
          let blk =
            Builder.load b ~ptr:(Fn_ctx.slot_p ctx ptr_slot) ~offset:0 (Ptr Gc)
          in
          let blk_raw = Builder.as_raw b blk in
          let target_s =
            Builder.ptr_add_const b Raw blk_raw place.scalar_offset
          in
          let target_p =
            if Layout.ptr_words place.layout = 0
            then Builder.null_ptr b Raw
            else (
              let hdr = Builder.load b ~ptr:blk_raw ~offset:(-8) I64 in
              let shifted =
                Builder.binop b I64 Lshr hdr (Builder.const_i64 b 8L)
              in
              let sw =
                Builder.binop
                  b
                  I64
                  And
                  shifted
                  (Builder.const_i64 b 0x00FF_FFFFL)
              in
              let sw_bytes =
                Builder.binop b I64 Shl sw (Builder.const_i64 b 3L)
              in
              let ptr_base = Builder.ptr_add b Raw blk_raw sw_bytes in
              Builder.ptr_add_const b Raw ptr_base (place.ptr_index * 8))
          in
          Builder.copy_layout
            b
            place.layout
            ~src_s:(Fn_ctx.slot_s ctx value_slot)
            ~src_p:(Fn_ctx.slot_p ctx value_slot)
            ~dst_s:target_s
            ~dst_p:target_p;
          Ok ())
      | Let { slot; body; in_ } | Let_mut { slot; body; in_ } ->
        let%bind () = lower_into_slot body slot in
        lower_expr ctx in_ ~tail ~dst_layout ~dst_s ~dst_p
      | Let_mut_cell { slot; value_slot; content_layout; placement; body; in_ }
        ->
        let%bind () = lower_into_slot body value_slot in
        if_live (fun () ->
          let blk = Fn_ctx.alloc_layout_block ctx ~placement content_layout in
          Builder.store
            b
            ~ptr:(Fn_ctx.slot_p ctx slot)
            ~offset:0
            ~value:blk
            (Ptr Gc);
          let blk_raw = Builder.as_raw b blk in
          let blk_p =
            Builder.ptr_add_const
              b
              Raw
              blk_raw
              (round_up_word (Layout.scalar_bytes content_layout))
          in
          Builder.copy_layout
            b
            content_layout
            ~src_s:(Fn_ctx.slot_s ctx value_slot)
            ~src_p:(Fn_ctx.slot_p ctx value_slot)
            ~dst_s:blk_raw
            ~dst_p:blk_p;
          lower_expr ctx in_ ~tail ~dst_layout ~dst_s ~dst_p)
      | Assign_local { slot; value; value_slot } ->
        let%bind () = lower_into_slot value value_slot in
        if_live (fun () ->
          Builder.copy_layout
            b
            slot.layout
            ~src_s:(Fn_ctx.slot_s ctx value_slot)
            ~src_p:(Fn_ctx.slot_p ctx value_slot)
            ~dst_s:(Fn_ctx.slot_s ctx slot)
            ~dst_p:(Fn_ctx.slot_p ctx slot);
          Ok ())
      | Assign_global { global; value; value_slot; loc = _ } ->
        let%bind () = lower_into_slot value value_slot in
        if_live (fun () ->
          match Hashtbl.find_exn ctx.prog.eval_global_map global with
          | Static_fn _ ->
            Or_error.error_s
              [%message "Core_ir.Lower: cannot assign function global"]
          | Value { data_g; state_g; init_fn; layout } ->
            ensure_global_initialized ctx ~state_g ~init_fn;
            let g_s =
              if Layout.scalar_bytes layout = 0
              then Builder.null_ptr b Raw
              else Builder.emit_val b (Ptr Raw) (Global_scalar_addr data_g)
            in
            let g_p =
              if Layout.ptr_words layout = 0
              then Builder.null_ptr b Raw
              else Builder.emit_val b (Ptr Raw) (Global_ptr_addr data_g)
            in
            Builder.copy_layout
              b
              layout
              ~src_s:(Fn_ctx.slot_s ctx value_slot)
              ~src_p:(Fn_ctx.slot_p ctx value_slot)
              ~dst_s:g_s
              ~dst_p:g_p;
            Ok ())
      | Seq { first; first_slot; second } ->
        let%bind () = lower_into_slot first first_slot in
        lower_expr ctx second ~tail ~dst_layout ~dst_s ~dst_p
      | Region { body; clear_ptrs = first_ptr, count } ->
        let mark_slot = Builder.alloc_scalar_slot b ~bytes:8 ~align:8 in
        let mark = Builder.emit_val b I64 Region_enter in
        let mark_addr =
          Builder.emit_val b (Ptr Raw) (Scalar_slot_addr mark_slot)
        in
        Builder.store b ~ptr:mark_addr ~offset:0 ~value:mark I64;
        let saved_regions = !(ctx.inner_regions) in
        ctx.inner_regions := mark_slot :: saved_regions;
        let%map () =
          lower_expr ctx body ~tail:false ~dst_layout ~dst_s ~dst_p
        in
        ctx.inner_regions := saved_regions;
        if not (Builder.is_terminated b)
        then (
          let cur_mark_addr =
            Builder.emit_val b (Ptr Raw) (Scalar_slot_addr mark_slot)
          in
          let cur_mark = Builder.load b ~ptr:cur_mark_addr ~offset:0 I64 in
          let zero = Builder.const_i64 b 0L in
          let active = Builder.icmp b Ne cur_mark zero in
          let exit_bb, _ = Builder.new_block b () in
          let done_bb, _ = Builder.new_block b () in
          Builder.terminate
            b
            (Branch
               { cond = active
               ; then_ = exit_bb
               ; then_args = []
               ; else_ = done_bb
               ; else_args = []
               });
          Builder.switch_to b exit_bb;
          Builder.emit_void b (Region_exit cur_mark);
          Builder.store b ~ptr:cur_mark_addr ~offset:0 ~value:zero I64;
          Builder.terminate b (Jump { target = done_bb; args = [] });
          Builder.switch_to b done_bb;
          if count > 0
          then (
            let first =
              Shadow_slot.of_int
                (Shadow_slot.to_int ctx.frame_shadow_base + first_ptr)
            in
            Builder.emit_void b (Clear_region_ptrs { first; count })))
      | Exclave inner ->
        (match !(ctx.inner_regions) with
         | mark_slot :: rest ->
           ctx.inner_regions := rest;
           let mark_addr =
             Builder.emit_val b (Ptr Raw) (Scalar_slot_addr mark_slot)
           in
           let mark = Builder.load b ~ptr:mark_addr ~offset:0 I64 in
           let zero = Builder.const_i64 b 0L in
           let active = Builder.icmp b Ne mark zero in
           let exit_bb, _ = Builder.new_block b () in
           let done_bb, _ = Builder.new_block b () in
           Builder.terminate
             b
             (Branch
                { cond = active
                ; then_ = exit_bb
                ; then_args = []
                ; else_ = done_bb
                ; else_args = []
                });
           Builder.switch_to b exit_bb;
           Builder.emit_void b (Region_exit mark);
           Builder.store b ~ptr:mark_addr ~offset:0 ~value:zero I64;
           Fn_ctx.clear_dead_region_ptrs ctx;
           Builder.terminate b (Jump { target = done_bb; args = [] });
           Builder.switch_to b done_bb
         | [] ->
           Fn_ctx.exit_fn_region ctx;
           if Option.is_some ctx.fn_region_slot
           then Fn_ctx.clear_dead_region_ptrs ctx);
        lower_expr ctx inner ~tail ~dst_layout ~dst_s ~dst_p
      | Match
          { scrutinee
          ; scrutinee_slot
          ; scrutinee_ty = _
          ; cases
          ; exception_cases
          ; loc
          } ->
        let lower_cases ~src_s ~src_p ~cases ~on_no_match ~join_bb_ref =
          let saved_regions = !(ctx.inner_regions) in
          let%bind () =
            Array.foldi
              cases
              ~init:(Ok ())
              ~f:(fun _ acc (case : Compiled.Match_case.t) ->
                let%bind () = acc in
                let next_case_bb, _ = Builder.new_block b () in
                let%bind () =
                  Lower_pattern.lower_pattern
                    ctx
                    ~src_s
                    ~src_p
                    ~on_fail:next_case_bb
                    case.pattern
                in
                let%map () =
                  if Builder.is_terminated b
                  then Ok ()
                  else (
                    ctx.inner_regions := saved_regions;
                    let%map () =
                      lower_expr ctx case.body ~tail ~dst_layout ~dst_s ~dst_p
                    in
                    if not (Builder.is_terminated b)
                    then (
                      let join_bb =
                        match !join_bb_ref with
                        | Some bb -> bb
                        | None ->
                          let bb, _ = Builder.new_block b () in
                          join_bb_ref := Some bb;
                          bb
                      in
                      Builder.terminate b (Jump { target = join_bb; args = [] })))
                in
                Builder.switch_to b next_case_bb)
          in
          ctx.inner_regions := saved_regions;
          on_no_match ();
          Ok ()
        in
        let join_bb_ref = ref None in
        let match_failure () =
          let cstr = Prog_ctx.intern_cstr ctx.prog (Loc.to_string loc) in
          let ptr = Builder.emit_val b (Ptr Raw) (Static_addr cstr) in
          Builder.emit_void
            b
            (Runtime_call { fn = Match_failure; args = [ ptr ] });
          Builder.terminate b Unreachable
        in
        if Array.is_empty exception_cases
        then (
          let%bind () = lower_into_slot scrutinee scrutinee_slot in
          if_live (fun () ->
            let%map () =
              lower_cases
                ~src_s:(Fn_ctx.slot_s ctx scrutinee_slot)
                ~src_p:(Fn_ctx.slot_p ctx scrutinee_slot)
                ~cases
                ~on_no_match:match_failure
                ~join_bb_ref
            in
            Option.iter !join_bb_ref ~f:(Builder.switch_to b)))
        else (
          let exn_slot = Builder.alloc_exn_slot b in
          let caught_sh = Builder.alloc_shadow_slots b 1 in
          Builder.emit_void b (Exn_push exn_slot);
          let sj = Builder.emit_val b I32 (Exn_setjmp exn_slot) in
          let is_normal = Builder.icmp b Eq sj (Builder.const_i32 b 0l) in
          let try_bb, _ = Builder.new_block b () in
          let catch_bb, _ = Builder.new_block b () in
          Builder.terminate
            b
            (Branch
               { cond = is_normal
               ; then_ = try_bb
               ; then_args = []
               ; else_ = catch_bb
               ; else_args = []
               });
          Builder.switch_to b try_bb;
          let%bind () = lower_into_slot scrutinee scrutinee_slot in
          if not (Builder.is_terminated b)
          then Builder.emit_void b (Exn_pop exn_slot);
          let%bind () =
            if Builder.is_terminated b
            then Ok ()
            else
              lower_cases
                ~src_s:(Fn_ctx.slot_s ctx scrutinee_slot)
                ~src_p:(Fn_ctx.slot_p ctx scrutinee_slot)
                ~cases
                ~on_no_match:match_failure
                ~join_bb_ref
          in
          Builder.switch_to b catch_bb;
          let exn_ptr =
            Builder.emit_val
              b
              (Ptr Gc)
              (Runtime_call { fn = Take_pending_exn; args = [] })
          in
          Builder.emit_void
            b
            (Shadow_store { slot = caught_sh; value = exn_ptr });
          let caught_p =
            Builder.emit_val b (Ptr Raw) (Shadow_slot_addr caught_sh)
          in
          let reraise () =
            let p = Builder.emit_val b (Ptr Gc) (Shadow_load caught_sh) in
            Builder.terminate b (Raise p)
          in
          let%map () =
            lower_cases
              ~src_s:(Builder.null_ptr b Raw)
              ~src_p:caught_p
              ~cases:exception_cases
              ~on_no_match:reraise
              ~join_bb_ref
          in
          Option.iter !join_bb_ref ~f:(Builder.switch_to b))
      | Quote { body; splices; captures = _; placement = _; level } ->
        let k = Array.length splices in
        let%bind () =
          Array.fold splices ~init:(Ok ()) ~f:(fun acc (sub, slot) ->
            let%bind () = acc in
            lower_into_slot sub slot)
        in
        if_live (fun () ->
          let%map tmpl_sid, tmpl_len, static_ptrs_opt =
            Static_lift.emit_quote_template
              static_lift
              ~for_quote:true
              ~expected_splices:k
              body
          in
          let tmpl_ptr = Builder.emit_val b (Ptr Gc) (Static_addr tmpl_sid) in
          let tmpl_len_v = Builder.const_int b tmpl_len in
          let static_ptrs_v =
            match static_ptrs_opt with
            | None -> Builder.null_ptr b Gc
            | Some sid -> Builder.emit_val b (Ptr Gc) (Static_addr sid)
          in
          let splices_ptr =
            if k = 0
            then Builder.null_ptr b Raw
            else (
              let arr_slot =
                Builder.alloc_scalar_slot b ~bytes:(k * 8) ~align:8
              in
              let arr_ptr =
                Builder.emit_val b (Ptr Raw) (Scalar_slot_addr arr_slot)
              in
              for i = 0 to k - 1 do
                let _, slot = splices.(i) in
                let h =
                  Builder.load
                    b
                    ~ptr:(Fn_ctx.slot_p ctx slot)
                    ~offset:0
                    (Ptr Gc)
                in
                let h_raw = Builder.as_raw b h in
                Builder.store
                  b
                  ~ptr:arr_ptr
                  ~offset:(i * 8)
                  ~value:h_raw
                  (Ptr Raw)
              done;
              arr_ptr)
          in
          let handle =
            Builder.emit_val
              b
              (Ptr Gc)
              (Runtime_call
                 { fn = Quote_build
                 ; args =
                     [ tmpl_ptr
                     ; tmpl_len_v
                     ; static_ptrs_v
                     ; splices_ptr
                     ; Builder.const_int b k
                     ; Builder.const_int b level
                     ]
                 })
          in
          Builder.store b ~ptr:dst_p ~offset:0 ~value:handle (Ptr Gc))
      | Type_val ty_expr ->
        let sid = Static_lift.emit_type_val static_lift ty_expr in
        let p = Builder.emit_val b (Ptr Gc) (Static_addr sid) in
        Builder.store b ~ptr:dst_p ~offset:0 ~value:p (Ptr Gc);
        Ok ()
      | Expect _ -> Ok ()
      | Error loc ->
        let cstr = Prog_ctx.intern_cstr ctx.prog (Loc.to_string loc) in
        let ptr = Builder.emit_val b (Ptr Raw) (Static_addr cstr) in
        Builder.emit_void
          b
          (Runtime_call { fn = Reached_error; args = [ ptr ] });
        Builder.terminate b Unreachable;
        Ok ())
  in
  lower_expr ctx expr ~tail ~dst_layout ~dst_s ~dst_p
;;

let lower_user_fn
  (prog : Prog_ctx.t)
  ~(static_lift : Static_lift.t)
  (fn : Compiled.Fn.t)
  : unit Or_error.t
  =
  let info = Hashtbl.find_exn prog.eval_fn_map fn.id in
  let ret = Calling_conv.ret_ty fn.result_layout in
  let b = Builder.create ~id:info.direct_id ~name:fn.name ~ret in
  let env_params =
    if info.has_env
    then (
      let es = Builder.add_param b (Ptr Raw) in
      let ep = Builder.add_param b (Ptr Raw) in
      Some (es, ep))
    else None
  in
  let param_vals =
    Array.map fn.params ~f:(fun slot -> add_calling_conv_params b slot.layout)
  in
  let ret_out =
    match Calling_conv.classify fn.result_layout with
    | Indirect ->
      let rs = Builder.add_param b (Ptr Raw) in
      let rp = Builder.add_param b (Ptr Raw) in
      Some (rs, rp)
    | Unit | Scalar _ | Ptr -> None
  in
  let frame_scalar_slot =
    if fn.frame.scalar_bytes > 0
    then
      Some (Builder.alloc_scalar_slot b ~bytes:fn.frame.scalar_bytes ~align:8)
    else None
  in
  let frame_shadow_base = Builder.alloc_shadow_slots b fn.frame.ptr_words in
  let env_scalar_slot =
    let sb = Layout.scalar_bytes fn.env_layout in
    if sb > 0
    then
      Some
        (Builder.alloc_scalar_slot
           b
           ~bytes:(round_up_word sb)
           ~align:(Int.max 8 (Layout.scalar_align fn.env_layout)))
    else None
  in
  let env_shadow_base =
    let pw = Layout.ptr_words fn.env_layout in
    if pw > 0 then Some (Builder.alloc_shadow_slots b pw) else None
  in
  let fn_region_slot =
    if info.needs_region
    then Some (Builder.alloc_scalar_slot b ~bytes:8 ~align:8)
    else None
  in
  let ret_dst_s_slot, ret_dst_p_slot =
    match Calling_conv.classify fn.result_layout with
    | Unit | Indirect -> None, None
    | Scalar _ -> Some (Builder.alloc_scalar_slot b ~bytes:8 ~align:8), None
    | Ptr -> None, Some (Builder.alloc_shadow_slots b 1)
  in
  let entry_bb, _ = Builder.new_block b () in
  let loop_header_bb, _ = Builder.new_block b () in
  let ctx : Fn_ctx.t =
    { prog
    ; b
    ; current_eval_fn = Some fn.id
    ; loop_header = Some loop_header_bb
    ; frame_scalar_slot
    ; frame_shadow_base
    ; frame_ptr_words = fn.frame.ptr_words
    ; env_scalar_slot
    ; env_shadow_base
    ; env_layout = fn.env_layout
    ; param_slots = fn.params
    ; fn_region_slot
    ; inner_regions = ref []
    ; ret_layout = fn.result_layout
    ; ret_out
    ; ret_dst_s_slot
    ; ret_dst_p_slot
    }
  in
  Builder.switch_to b entry_bb;
  Option.iter env_params ~f:(fun (in_es, in_ep) ->
    Builder.copy_layout
      b
      fn.env_layout
      ~src_s:in_es
      ~src_p:in_ep
      ~dst_s:(Fn_ctx.env_s ctx)
      ~dst_p:(Fn_ctx.env_p ctx));
  Array.iteri fn.params ~f:(fun i slot ->
    match param_vals.(i) with
    | `Unit -> ()
    | `Scalar (v, ty) ->
      Builder.store b ~ptr:(Fn_ctx.slot_s ctx slot) ~offset:0 ~value:v ty
    | `Ptr v ->
      Builder.store b ~ptr:(Fn_ctx.slot_p ctx slot) ~offset:0 ~value:v (Ptr Gc)
    | `Indirect (ps, pp) ->
      Builder.copy_layout
        b
        slot.layout
        ~src_s:ps
        ~src_p:pp
        ~dst_s:(Fn_ctx.slot_s ctx slot)
        ~dst_p:(Fn_ctx.slot_p ctx slot));
  Builder.terminate b (Jump { target = loop_header_bb; args = [] });
  Builder.switch_to b loop_header_bb;
  Option.iter fn_region_slot ~f:(fun slot ->
    let mark = Builder.emit_val b I64 Region_enter in
    let addr = Builder.emit_val b (Ptr Raw) (Scalar_slot_addr slot) in
    Builder.store b ~ptr:addr ~offset:0 ~value:mark I64);
  let dst_s, dst_p = Fn_ctx.ret_dst ctx in
  let%map () =
    lower_expr
      ctx
      ~static_lift
      fn.body
      ~tail:true
      ~dst_layout:fn.result_layout
      ~dst_s
      ~dst_p
  in
  if not (Builder.is_terminated b)
  then Fn_ctx.emit_return_from_dst ctx ~dst_s ~dst_p;
  Prog_ctx.define_fn prog (Builder.finalize b ~entry:entry_bb)
;;

let lower_user_fn_apply_wrappers (prog : Prog_ctx.t) (fn : Compiled.Fn.t) =
  let info = Hashtbl.find_exn prog.eval_fn_map fn.id in
  let arity = Array.length fn.params in
  let param_layouts =
    Array.map fn.params ~f:(fun (s : Eval_slot.t) -> s.layout)
  in
  Array.iteri info.apply_ids ~f:(fun k fid ->
    let is_last = k = arity - 1 in
    let step_ret_layout =
      if is_last then fn.result_layout else Eval_slot.ptr_layout
    in
    let ret = Calling_conv.ret_ty step_ret_layout in
    let b =
      Builder.create ~id:fid ~name:(sprintf "%s_apply_%d" fn.name k) ~ret
    in
    let env_param = Builder.add_param b (Ptr Gc) in
    let arg_param = add_calling_conv_params b param_layouts.(k) in
    let ret_out =
      match Calling_conv.classify step_ret_layout with
      | Indirect ->
        let rs = Builder.add_param b (Ptr Raw) in
        let rp = Builder.add_param b (Ptr Raw) in
        Some (rs, rp)
      | Unit | Scalar _ | Ptr -> None
    in
    let entry, _ = Builder.new_block b () in
    Builder.switch_to b entry;
    if is_last
       && k = 0
       && (not info.has_env)
       && not (Calling_conv.is_indirect param_layouts.(0))
    then (
      let arg_vals =
        match arg_param with
        | `Unit -> []
        | `Scalar (v, _) | `Ptr v -> [ v ]
        | `Indirect (s, p) -> [ s; p ]
      in
      let ret_vals =
        match ret_out with
        | None -> []
        | Some (rs, rp) -> [ rs; rp ]
      in
      Builder.terminate
        b
        (Tail_call
           { callee = Direct info.direct_id; args = arg_vals @ ret_vals });
      Prog_ctx.define_fn prog (Builder.finalize b ~entry))
    else (
      let env_sh = Builder.alloc_shadow_slots b 1 in
      Builder.emit_void b (Shadow_store { slot = env_sh; value = env_param });
      let arg_loc = materialize_arg_to_loc b param_layouts.(k) arg_param in
      let fn_ctx =
        make_simple_fn_ctx
          ~prog
          ~b
          ~ret_layout:step_ret_layout
          ~ret_out
          ~alloc_ret_dst:false
      in
      let get_prev_env_and_args () =
        let prev_blk = Builder.emit_val b (Ptr Gc) (Shadow_load env_sh) in
        let prev_raw = Builder.as_raw b prev_blk in
        if k = 0
        then (
          let env_sw = round_up_word (Layout.scalar_bytes fn.env_layout) / 8 in
          let es = Builder.ptr_add_const b Raw prev_raw 8 in
          let ep = Builder.ptr_add_const b Raw prev_raw ((1 + env_sw) * 8) in
          es, ep, [||])
        else (
          let prev_layouts = Array.sub param_layouts ~pos:0 ~len:k in
          let prev_env_slot, prev_arg_slots, prev_frame =
            partial_payload_layout ~env_layout:fn.env_layout prev_layouts
          in
          let prev_sw = prev_frame.scalar_bytes / 8 in
          let s_base = Builder.ptr_add_const b Raw prev_raw 8 in
          let p_base =
            Builder.ptr_add_const b Raw prev_raw ((1 + prev_sw) * 8)
          in
          let es =
            Builder.ptr_add_const b Raw s_base prev_env_slot.scalar_offset
          in
          let ep =
            Builder.ptr_add_const b Raw p_base (prev_env_slot.ptr_index * 8)
          in
          let prev_args =
            Array.map prev_arg_slots ~f:(fun ps ->
              { Lower_prim.Arg_loc.layout = ps.layout
              ; s = Builder.ptr_add_const b Raw s_base ps.scalar_offset
              ; p = Builder.ptr_add_const b Raw p_base (ps.ptr_index * 8)
              })
          in
          es, ep, prev_args)
      in
      if not is_last
      then (
        let placement =
          if k < Array.length fn.partials
          then fn.partials.(k)
          else Compiled.Placement.Heap
        in
        let next_layouts = Array.sub param_layouts ~pos:0 ~len:(k + 1) in
        let next_env_slot, next_arg_slots, next_frame =
          partial_payload_layout ~env_layout:fn.env_layout next_layouts
        in
        let next_sw = next_frame.scalar_bytes / 8 in
        let next_pw = next_frame.ptr_words in
        let hdr =
          Builder.const_i64
            b
            (header_scanned_i64
               ~size_words:(1 + next_sw + next_pw)
               ~scalar_words:(1 + next_sw))
        in
        let is_region =
          match placement with
          | Region -> true
          | Heap | Caller_region -> false
        in
        let has_any_ptrs =
          Layout.ptr_words fn.env_layout > 0
          || Array.exists next_layouts ~f:(fun l -> Layout.ptr_words l > 0)
        in
        let blk =
          if is_region
          then Fn_ctx.alloc_with_header fn_ctx ~placement:Region hdr
          else if not has_any_ptrs
          then Fn_ctx.alloc_with_header fn_ctx ~placement:Heap hdr
          else (
            let _check_es, check_ep, check_prev_args =
              get_prev_env_and_args ()
            in
            let ptr_ranges =
              ((check_ep, Layout.ptr_words fn.env_layout)
               :: (Array.to_list check_prev_args
                   |> List.map ~f:(fun (pa : Lower_prim.Arg_loc.t) ->
                     pa.p, Layout.ptr_words pa.layout)))
              @ [ arg_loc.p, Layout.ptr_words arg_loc.layout ]
            in
            alloc_checked_for_ds_ptrs b ~placement:Heap ~hdr ~ptr_ranges)
        in
        let blk_raw = Builder.as_raw b blk in
        let next_fn_ptr =
          Builder.emit_val b (Ptr Raw) (Fn_addr info.apply_ids.(k + 1))
        in
        Builder.store b ~ptr:blk_raw ~offset:0 ~value:next_fn_ptr (Ptr Raw);
        let dst_s_base = Builder.ptr_add_const b Raw blk_raw 8 in
        let dst_p_base =
          Builder.ptr_add_const b Raw blk_raw ((1 + next_sw) * 8)
        in
        let src_es, src_ep, prev_args = get_prev_env_and_args () in
        Builder.copy_layout
          b
          fn.env_layout
          ~src_s:src_es
          ~src_p:src_ep
          ~dst_s:
            (Builder.ptr_add_const b Raw dst_s_base next_env_slot.scalar_offset)
          ~dst_p:
            (Builder.ptr_add_const
               b
               Raw
               dst_p_base
               (next_env_slot.ptr_index * 8));
        Array.iteri prev_args ~f:(fun i pa ->
          let ns = next_arg_slots.(i) in
          Builder.copy_layout
            b
            pa.layout
            ~src_s:pa.s
            ~src_p:pa.p
            ~dst_s:(Builder.ptr_add_const b Raw dst_s_base ns.scalar_offset)
            ~dst_p:(Builder.ptr_add_const b Raw dst_p_base (ns.ptr_index * 8)));
        let last_ns = next_arg_slots.(k) in
        Builder.copy_layout
          b
          arg_loc.layout
          ~src_s:arg_loc.s
          ~src_p:arg_loc.p
          ~dst_s:(Builder.ptr_add_const b Raw dst_s_base last_ns.scalar_offset)
          ~dst_p:
            (Builder.ptr_add_const b Raw dst_p_base (last_ns.ptr_index * 8));
        Builder.terminate b (Return (Some blk));
        Prog_ctx.define_fn prog (Builder.finalize b ~entry))
      else (
        let src_es, src_ep, prev_args = get_prev_env_and_args () in
        let env_call_args = if info.has_env then [ src_es; src_ep ] else [] in
        let prev_call_args =
          Array.to_list prev_args
          |> List.concat_map ~f:(fun (pa : Lower_prim.Arg_loc.t) ->
            Fn_ctx.emit_arg_values fn_ctx pa.layout ~src_s:pa.s ~src_p:pa.p)
        in
        let last_call_args =
          Fn_ctx.emit_arg_values
            fn_ctx
            arg_loc.layout
            ~src_s:arg_loc.s
            ~src_p:arg_loc.p
        in
        let ret_vals =
          match ret_out with
          | None -> []
          | Some (rs, rp) -> [ rs; rp ]
        in
        let call_args =
          env_call_args @ prev_call_args @ last_call_args @ ret_vals
        in
        Builder.terminate
          b
          (Tail_call { callee = Direct info.direct_id; args = call_args });
        Prog_ctx.define_fn prog (Builder.finalize b ~entry))))
;;

let lower_global_init
  (prog : Prog_ctx.t)
  ~(static_lift : Static_lift.t)
  ~(region_summary : Region_summary.t)
  (g : Compiled.Global.t)
  ~data_g
  ~state_g
  ~init_fn
  ~init_expr
  ~(frame : Frame_layout.t)
  =
  let b =
    Builder.create
      ~id:init_fn
      ~name:
        (sprintf "init_global_%s_%d" g.name (Compiled.Global_id.to_int g.id))
      ~ret:None
  in
  let frame_scalar_slot =
    if frame.scalar_bytes > 0
    then Some (Builder.alloc_scalar_slot b ~bytes:frame.scalar_bytes ~align:8)
    else None
  in
  let frame_shadow_base = Builder.alloc_shadow_slots b frame.ptr_words in
  let direct_caller_region, direct_needs_region, tail_callees, non_tail_callees =
    Region_summary.scan_expr init_expr
  in
  let needs_region =
    direct_caller_region
    || direct_needs_region
    || List.exists (tail_callees @ non_tail_callees) ~f:(fun c ->
      Hashtbl.find region_summary.uses_caller_region c
      |> Option.value ~default:false)
  in
  let fn_region_slot =
    if needs_region
    then Some (Builder.alloc_scalar_slot b ~bytes:8 ~align:8)
    else None
  in
  let entry_bb, _ = Builder.new_block b () in
  let ctx : Fn_ctx.t =
    { prog
    ; b
    ; current_eval_fn = None
    ; loop_header = None
    ; frame_scalar_slot
    ; frame_shadow_base
    ; frame_ptr_words = frame.ptr_words
    ; env_scalar_slot = None
    ; env_shadow_base = None
    ; env_layout = Eval_slot.unit_layout
    ; param_slots = [||]
    ; fn_region_slot
    ; inner_regions = ref []
    ; ret_layout = Eval_slot.unit_layout
    ; ret_out = None
    ; ret_dst_s_slot = None
    ; ret_dst_p_slot = None
    }
  in
  Builder.switch_to b entry_bb;
  let state_addr = Builder.emit_val b (Ptr Raw) (Global_scalar_addr state_g) in
  let state = Builder.load b ~ptr:state_addr ~offset:0 I8 in
  let done_bb, _ = Builder.new_block b () in
  let cycle_bb, _ = Builder.new_block b () in
  let run_bb, _ = Builder.new_block b () in
  Builder.terminate
    b
    (Switch
       { scrutinee = state
       ; cases = [ 2L, done_bb, []; 1L, cycle_bb, [] ]
       ; default = run_bb
       ; default_args = []
       });
  Builder.switch_to b cycle_bb;
  Fn_ctx.raise_exn_string
    ctx
    ~exn_id:2
    ~msg:(sprintf "%s is used before its value is defined" g.name);
  Builder.switch_to b run_bb;
  Builder.store b ~ptr:state_addr ~offset:0 ~value:(Builder.const_i8 b 1) I8;
  Option.iter fn_region_slot ~f:(fun slot ->
    let mark = Builder.emit_val b I64 Region_enter in
    let addr = Builder.emit_val b (Ptr Raw) (Scalar_slot_addr slot) in
    Builder.store b ~ptr:addr ~offset:0 ~value:mark I64);
  let dst_s =
    if Layout.scalar_bytes g.layout = 0
    then Builder.null_ptr b Raw
    else Builder.emit_val b (Ptr Raw) (Global_scalar_addr data_g)
  in
  let dst_p =
    if Layout.ptr_words g.layout = 0
    then Builder.null_ptr b Raw
    else Builder.emit_val b (Ptr Raw) (Global_ptr_addr data_g)
  in
  let%map () =
    lower_expr
      ctx
      ~static_lift
      init_expr
      ~tail:false
      ~dst_layout:g.layout
      ~dst_s
      ~dst_p
  in
  if not (Builder.is_terminated b)
  then (
    Fn_ctx.exit_fn_region ctx;
    Builder.store b ~ptr:state_addr ~offset:0 ~value:(Builder.const_i8 b 2) I8;
    Builder.terminate b (Jump { target = done_bb; args = [] }));
  Builder.switch_to b done_bb;
  Builder.terminate b (Return None);
  Prog_ctx.define_fn prog (Builder.finalize b ~entry:entry_bb)
;;

let lower_extra_unit
  (prog : Prog_ctx.t)
  ~(static_lift : Static_lift.t)
  ~(region_summary : Region_summary.t)
  ~name
  (unit_ : Compiled.Expr_unit.t)
  : Fn_id.t Or_error.t
  =
  let fid = Prog_ctx.reserve_fn_id prog in
  let b = Builder.create ~id:fid ~name ~ret:None in
  let frame_scalar_slot =
    if unit_.frame.scalar_bytes > 0
    then
      Some
        (Builder.alloc_scalar_slot b ~bytes:unit_.frame.scalar_bytes ~align:8)
    else None
  in
  let frame_shadow_base = Builder.alloc_shadow_slots b unit_.frame.ptr_words in
  let direct_caller_region, direct_needs_region, tail_callees, non_tail_callees =
    Region_summary.scan_expr unit_.body
  in
  let needs_region =
    direct_caller_region
    || direct_needs_region
    || List.exists (tail_callees @ non_tail_callees) ~f:(fun c ->
      Hashtbl.find region_summary.uses_caller_region c
      |> Option.value ~default:false)
  in
  let fn_region_slot =
    if needs_region
    then Some (Builder.alloc_scalar_slot b ~bytes:8 ~align:8)
    else None
  in
  let res_s_slot =
    let sb = Layout.scalar_bytes unit_.result_layout in
    if sb > 0
    then
      Some
        (Builder.alloc_scalar_slot
           b
           ~bytes:(round_up_word sb)
           ~align:(Int.max 8 (Layout.scalar_align unit_.result_layout)))
    else None
  in
  let res_p_slot =
    let pw = Layout.ptr_words unit_.result_layout in
    if pw > 0 then Some (Builder.alloc_shadow_slots b pw) else None
  in
  let entry_bb, _ = Builder.new_block b () in
  let ctx : Fn_ctx.t =
    { prog
    ; b
    ; current_eval_fn = None
    ; loop_header = None
    ; frame_scalar_slot
    ; frame_shadow_base
    ; frame_ptr_words = unit_.frame.ptr_words
    ; env_scalar_slot = None
    ; env_shadow_base = None
    ; env_layout = Eval_slot.unit_layout
    ; param_slots = [||]
    ; fn_region_slot
    ; inner_regions = ref []
    ; ret_layout = Eval_slot.unit_layout
    ; ret_out = None
    ; ret_dst_s_slot = None
    ; ret_dst_p_slot = None
    }
  in
  Builder.switch_to b entry_bb;
  Option.iter fn_region_slot ~f:(fun slot ->
    let mark = Builder.emit_val b I64 Region_enter in
    let addr = Builder.emit_val b (Ptr Raw) (Scalar_slot_addr slot) in
    Builder.store b ~ptr:addr ~offset:0 ~value:mark I64);
  let dst_s =
    match res_s_slot with
    | Some s -> Builder.emit_val b (Ptr Raw) (Scalar_slot_addr s)
    | None -> Builder.null_ptr b Raw
  in
  let dst_p =
    match res_p_slot with
    | Some s -> Builder.emit_val b (Ptr Raw) (Shadow_slot_addr s)
    | None -> Builder.null_ptr b Raw
  in
  let%map () =
    lower_expr
      ctx
      ~static_lift
      unit_.body
      ~tail:false
      ~dst_layout:unit_.result_layout
      ~dst_s
      ~dst_p
  in
  if not (Builder.is_terminated b)
  then (
    Fn_ctx.exit_fn_region ctx;
    Builder.terminate b (Return None));
  Prog_ctx.define_fn prog (Builder.finalize b ~entry:entry_bb);
  fid
;;

let collect_reachable
  (eval_lower : Eval_lower.t)
  ~(persistent_lift : Persistent_lift.t)
  ~root_globals
  ~(extra_units : (string * Compiled.Expr_unit.t) list)
  : (Compiled.Fn.t list * Compiled.Global.t list) Or_error.t
  =
  let visited_fns = Compiled.Fn_id.Hash_set.create () in
  let visited_globals = Compiled.Global_id.Hash_set.create () in
  let fn_queue = Queue.create () in
  let global_queue = Queue.create () in
  let mark_fn fid =
    if not (Hash_set.mem visited_fns fid)
    then (
      Hash_set.add visited_fns fid;
      Queue.enqueue fn_queue fid)
  in
  let mark_global gid =
    if not (Hash_set.mem visited_globals gid)
    then (
      Hash_set.add visited_globals gid;
      Queue.enqueue global_queue gid)
  in
  let rec scan_expr (e : Compiled.Expr.t) =
    match e with
    | Lit _
    | Local _
    | Capture _
    | Self_closure
    | Free_var _
    | Prim_val _
    | Intrinsic_val _
    | External_val _
    | Type_val _
    | Expect _
    | Error _ -> ()
    | Global { id; _ } -> mark_global id
    | Make_closure { fn; _ } -> mark_fn fn
    | Call_direct { fn; args; _ } ->
      mark_fn fn;
      Array.iter args ~f:scan_expr
    | Call_indirect { fn; arg; _ } ->
      scan_expr fn;
      scan_expr arg
    | Prim_op { args; _ }
    | Prim_call { args; _ }
    | Prim_partial { args; _ }
    | Intrinsic_call { args; _ }
    | Intrinsic_partial { args; _ }
    | External_call { args; _ } -> Array.iter args ~f:scan_expr
    | Ptr_make { value; _ } | Box_make { value; _ } -> scan_expr value
    | Tuple items | Record items ->
      Array.iter items ~f:(fun (_, sub) -> scan_expr sub)
    | Array { items; _ } -> Array.iter items ~f:scan_expr
    | Array_index { arr; idx; _ } ->
      scan_expr arr;
      scan_expr idx
    | Array_index_set { arr; idx; value; _ } ->
      scan_expr arr;
      scan_expr idx;
      scan_expr value
    | Record_update { base; updates; _ } ->
      scan_expr base;
      Array.iter updates ~f:(fun (_, sub) -> scan_expr sub)
    | Poly_extend { added; base; _ } ->
      Array.iter added ~f:(fun (_, _, sub) -> scan_expr sub);
      scan_expr base
    | Poly_restrict { base; _ } | Field { expr = base; _ } -> scan_expr base
    | Construct { args; _ } | Construct_exn { args; _ } ->
      Array.iter args ~f:(fun (_, _, sub) -> scan_expr sub)
    | Deref { ptr; _ } -> scan_expr ptr
    | Store { ptr; value; _ } ->
      scan_expr ptr;
      scan_expr value
    | Let { body; in_; _ }
    | Let_mut { body; in_; _ }
    | Let_mut_cell { body; in_; _ } ->
      scan_expr body;
      scan_expr in_
    | Assign_local { value; _ } -> scan_expr value
    | Assign_global { global; value; _ } ->
      mark_global global;
      scan_expr value
    | Seq { first; second; _ } ->
      scan_expr first;
      scan_expr second
    | Region { body; _ } | Exclave body -> scan_expr body
    | Match { scrutinee; cases; exception_cases; _ } ->
      scan_expr scrutinee;
      Array.iter cases ~f:(fun (c : Compiled.Match_case.t) -> scan_expr c.body);
      Array.iter exception_cases ~f:(fun (c : Compiled.Match_case.t) ->
        scan_expr c.body)
    | Quote { splices; _ } ->
      Array.iter splices ~f:(fun (sub, _) -> scan_expr sub)
  in
  List.iter root_globals ~f:mark_global;
  List.iter extra_units ~f:(fun (_, (u : Compiled.Expr_unit.t)) ->
    scan_expr u.body);
  let rec drain () =
    if Queue.is_empty fn_queue && Queue.is_empty global_queue
    then Ok ()
    else (
      let%bind () =
        let rec drain_globals () =
          match Queue.dequeue global_queue with
          | None -> Ok ()
          | Some gid ->
            let g = Eval_lower.global eval_lower gid in
            let%bind () =
              match g.kind with
              | Function fid ->
                mark_fn fid;
                Ok ()
              | Value { init; _ } ->
                scan_expr init;
                Ok ()
              | Persistent ident ->
                Persistent_lift.collect_reachable_fns
                  persistent_lift
                  g
                  ~ident
                  ~mark_fn
            in
            drain_globals ()
        in
        drain_globals ()
      in
      while not (Queue.is_empty fn_queue) do
        let fid = Queue.dequeue_exn fn_queue in
        let fn = Eval_lower.fn eval_lower fid in
        scan_expr fn.body
      done;
      drain ())
  in
  let%map () = drain () in
  let fns =
    Hash_set.to_list visited_fns
    |> List.sort ~compare:Compiled.Fn_id.compare
    |> List.map ~f:(Eval_lower.fn eval_lower)
  in
  let globals =
    Hash_set.to_list visited_globals
    |> List.sort ~compare:Compiled.Global_id.compare
    |> List.map ~f:(Eval_lower.global eval_lower)
  in
  fns, globals
;;

let of_lower
  (eval_lower : Eval_lower.t)
  ?(state : Runtime_state.t option)
  ~(toplevels : Typed.Ident.t list)
  ?(extra_exprs = [])
  ()
  : Program.t Or_error.t
  =
  let persistent_lift = Persistent_lift.create ~eval_lower ~state in
  Exn.protect
    ~finally:(fun () -> Persistent_lift.cleanup persistent_lift)
    ~f:(fun () ->
      let%bind toplevel_gids =
        List.fold_result toplevels ~init:[] ~f:(fun acc ident ->
          let%map gid = Eval_lower.specialize_toplevel eval_lower ~ident () in
          gid :: acc)
        >>| List.rev
      in
      let%bind extra_units =
        List.fold_result extra_exprs ~init:[] ~f:(fun acc (name, expr) ->
          let%map u = Eval_lower.compile_expr eval_lower expr in
          (name, u) :: acc)
        >>| List.rev
      in
      let prog = Prog_ctx.create eval_lower in
      let static_lift = Static_lift.create prog in
      let%bind compiled_fns, compiled_globals =
        collect_reachable
          eval_lower
          ~persistent_lift
          ~root_globals:toplevel_gids
          ~extra_units
      in
      let region_summary = Region_summary.compute compiled_fns in
      (* Pass 1: reserve Core IR Fn_ids, apply wrappers, and static zero-capture
         closures. *)
      List.iter compiled_fns ~f:(fun (fn : Compiled.Fn.t) ->
        let direct_id = Prog_ctx.reserve_fn_id prog in
        let arity = Array.length fn.params in
        let apply_ids =
          Array.init arity ~f:(fun _ -> Prog_ctx.reserve_fn_id prog)
        in
        let has_env = not (is_layout_empty fn.env_layout) in
        let static_closure =
          if has_env
          then None
          else
            Some
              (Prog_ctx.add_static_scanned
                 prog
                 ~scalar_words:[| Static_data.Word.Fn_addr apply_ids.(0) |]
                 ~ptr_words:[||])
        in
        let needs_region =
          Hashtbl.find region_summary.needs_region fn.id
          |> Option.value ~default:false
        in
        let uses_caller_region =
          Hashtbl.find region_summary.uses_caller_region fn.id
          |> Option.value ~default:false
        in
        Hashtbl.set
          prog.eval_fn_map
          ~key:fn.id
          ~data:
            { Fn_info.direct_id
            ; apply_ids
            ; static_closure
            ; has_env
            ; needs_region
            ; uses_caller_region
            });
      (* Reserve Core IR Globals and global init functions. *)
      let%bind () =
        List.fold_result
          compiled_globals
          ~init:()
          ~f:(fun () (g : Compiled.Global.t) ->
            match g.kind with
            | Function fn_id ->
              let info = Hashtbl.find_exn prog.eval_fn_map fn_id in
              let sid = Option.value_exn info.static_closure in
              Hashtbl.set prog.eval_global_map ~key:g.id ~data:(Static_fn sid);
              Ok ()
            | Value { mutable_; _ } ->
              let data_g =
                Prog_ctx.add_global
                  prog
                  ~name:g.name
                  ~scalar_bytes:(Layout.scalar_bytes g.layout)
                  ~scalar_align:(Layout.scalar_align g.layout)
                  ~ptr_words:(Layout.ptr_words g.layout)
                  ~mutable_
              in
              let state_g =
                Prog_ctx.add_global
                  prog
                  ~name:(sprintf "%s__init_state" g.name)
                  ~scalar_bytes:1
                  ~scalar_align:1
                  ~ptr_words:0
                  ~mutable_:true
              in
              let init_fn = Prog_ctx.reserve_fn_id prog in
              Hashtbl.set
                prog.eval_global_map
                ~key:g.id
                ~data:(Value { data_g; state_g; init_fn; layout = g.layout });
              Ok ()
            | Persistent _ ->
              let data_g =
                Prog_ctx.add_global
                  prog
                  ~name:g.name
                  ~scalar_bytes:(Layout.scalar_bytes g.layout)
                  ~scalar_align:(Layout.scalar_align g.layout)
                  ~ptr_words:(Layout.ptr_words g.layout)
                  ~mutable_:false
              in
              let state_g =
                Prog_ctx.add_global
                  prog
                  ~name:(sprintf "%s__init_state" g.name)
                  ~scalar_bytes:1
                  ~scalar_align:1
                  ~ptr_words:0
                  ~mutable_:true
              in
              let init_fn = Prog_ctx.reserve_fn_id prog in
              Hashtbl.set
                prog.eval_global_map
                ~key:g.id
                ~data:(Value { data_g; state_g; init_fn; layout = g.layout });
              Ok ())
      in
      (* Pass 2: lower all user functions and their apply wrappers. *)
      let%bind () =
        List.fold_result compiled_fns ~init:() ~f:(fun () fn ->
          let%map () = lower_user_fn prog ~static_lift fn in
          lower_user_fn_apply_wrappers prog fn)
      in
      let callable_chains : Persistent_lift.Callable_chains.t =
        { prim = get_prim_apply_chain prog
        ; intrinsic =
            (fun ~intrinsic ~array_info ~param_layouts ~result_layout ->
              get_intrinsic_apply_chain
                prog
                ~static_lift
                ~intrinsic
                ~array_info
                ~param_layouts
                ~result_layout
                ~placement:Heap)
        ; extern = get_extern_apply_chain prog
        }
      in
      (* Pass 3: lower all global initializers. *)
      let%bind () =
        List.fold_result
          compiled_globals
          ~init:()
          ~f:(fun () (g : Compiled.Global.t) ->
            match g.kind, Hashtbl.find_exn prog.eval_global_map g.id with
            | Function _, Static_fn _ -> Ok ()
            | ( Value { init; frame; _ }
              , Value { data_g; state_g; init_fn; layout = _ } ) ->
              lower_global_init
                prog
                ~static_lift
                ~region_summary
                g
                ~data_g
                ~state_g
                ~init_fn
                ~init_expr:init
                ~frame
            | Persistent ident, Value { data_g; state_g; init_fn; layout = _ }
              ->
              Persistent_lift.lower_persistent_global
                persistent_lift
                ~prog
                ~static_lift
                ~callable_chains
                g
                ~ident
                ~data_g
                ~state_g
                ~init_fn
            | _ -> assert false)
      in
      (* Pass 4: lower any extra expression units. *)
      let%map extra_fn_ids =
        List.fold_result extra_units ~init:[] ~f:(fun acc (name, u) ->
          let%map fid =
            lower_extra_unit prog ~static_lift ~region_summary ~name u
          in
          fid :: acc)
        >>| List.rev
      in
      let init_fns =
        List.filter_map toplevel_gids ~f:(fun gid ->
          match Hashtbl.find prog.eval_global_map gid with
          | Some (Value { init_fn; _ }) -> Some init_fn
          | Some (Static_fn _) | None -> None)
      in
      let entry_fn = Prog_ctx.reserve_fn_id prog in
      let b = Builder.create ~id:entry_fn ~name:"stag_main" ~ret:None in
      let entry_bb, _ = Builder.new_block b () in
      Builder.switch_to b entry_bb;
      List.iter init_fns ~f:(fun fid ->
        Builder.emit_void b (Direct_call { callee = fid; args = [] }));
      List.iter extra_fn_ids ~f:(fun fid ->
        Builder.emit_void b (Direct_call { callee = fid; args = [] }));
      Builder.terminate b (Return None);
      Prog_ctx.define_fn prog (Builder.finalize b ~entry:entry_bb);
      Prog_ctx.finalize_program prog ~init_fns ~entry_fn)
;;
