open! Import
open Or_error.Let_syntax
open Lower_ctx

let invalid_arg_exn_id = 1
let max_scalar_words = Int64.of_int Header.max_scalar_words
let max_size_words = Int64.of_int Header.max_size_words

let alloc_header (ctx : Fn_ctx.t) ~placement ~len ~cap =
  let b = ctx.b in
  let hdr_word =
    Builder.const_i64 b (header_scanned_i64 ~size_words:3 ~scalar_words:2)
  in
  let hdr = Fn_ctx.alloc_with_header ctx ~placement hdr_word in
  let hdr_raw = Builder.as_raw b hdr in
  Builder.store b ~ptr:hdr_raw ~offset:0 ~value:len I64;
  Builder.store b ~ptr:hdr_raw ~offset:8 ~value:cap I64;
  Builder.store
    b
    ~ptr:hdr_raw
    ~offset:16
    ~value:(Builder.null_ptr b Gc)
    (Ptr Gc);
  hdr
;;

let emit_buf_scalar_words (ctx : Fn_ctx.t) ~elem_layout ~cap =
  let b = ctx.b in
  let scalar_stride = Layout.scalar_bytes elem_layout in
  if scalar_stride = 0
  then Builder.const_i64 b 0L
  else (
    let bytes =
      Builder.binop b I64 Mul cap (Builder.const_int b scalar_stride)
    in
    let plus7 = Builder.binop b I64 Add bytes (Builder.const_i64 b 7L) in
    Builder.binop b I64 Lshr plus7 (Builder.const_i64 b 3L))
;;

let emit_checked_buf_words (ctx : Fn_ctx.t) ~elem_layout ~cap ~on_overflow
  : Vreg.t * Vreg.t * Vreg.t
  =
  let b = ctx.b in
  let cap_neg = Builder.icmp b Slt cap (Builder.const_i64 b 0L) in
  let ok_nonneg_bb, _ = Builder.new_block b () in
  Builder.terminate
    b
    (Branch
       { cond = cap_neg
       ; then_ = on_overflow
       ; then_args = []
       ; else_ = ok_nonneg_bb
       ; else_args = []
       });
  Builder.switch_to b ok_nonneg_bb;
  let scalar_stride = Layout.scalar_bytes elem_layout in
  let ptr_stride = Layout.ptr_words elem_layout in
  if scalar_stride = 0 && ptr_stride = 0
  then Builder.const_i64 b 0L, Builder.const_i64 b 0L, Builder.const_i64 b 0L
  else (
    let buf_sw =
      if scalar_stride = 0
      then Builder.const_i64 b 0L
      else (
        let max_cap_s =
          Int64.(max_scalar_words * 8L / Int64.of_int scalar_stride)
        in
        let too_big_s =
          Builder.icmp b Ugt cap (Builder.const_i64 b max_cap_s)
        in
        let ok_s_bb, _ = Builder.new_block b () in
        Builder.terminate
          b
          (Branch
             { cond = too_big_s
             ; then_ = on_overflow
             ; then_args = []
             ; else_ = ok_s_bb
             ; else_args = []
             });
        Builder.switch_to b ok_s_bb;
        let sw = emit_buf_scalar_words ctx ~elem_layout ~cap in
        let sw_bad =
          Builder.icmp b Ugt sw (Builder.const_i64 b max_scalar_words)
        in
        let ok_sw_bb, _ = Builder.new_block b () in
        Builder.terminate
          b
          (Branch
             { cond = sw_bad
             ; then_ = on_overflow
             ; then_args = []
             ; else_ = ok_sw_bb
             ; else_args = []
             });
        Builder.switch_to b ok_sw_bb;
        sw)
    in
    let buf_pw =
      if ptr_stride = 0
      then Builder.const_i64 b 0L
      else (
        let max_cap_p = Int64.(max_size_words / Int64.of_int ptr_stride) in
        let too_big_p =
          Builder.icmp b Ugt cap (Builder.const_i64 b max_cap_p)
        in
        let ok_p_bb, _ = Builder.new_block b () in
        Builder.terminate
          b
          (Branch
             { cond = too_big_p
             ; then_ = on_overflow
             ; then_args = []
             ; else_ = ok_p_bb
             ; else_args = []
             });
        Builder.switch_to b ok_p_bb;
        Builder.binop b I64 Mul cap (Builder.const_int b ptr_stride))
    in
    let buf_size = Builder.binop b I64 Add buf_sw buf_pw in
    let size_bad =
      Builder.icmp b Ugt buf_size (Builder.const_i64 b max_size_words)
    in
    let ok_size_bb, _ = Builder.new_block b () in
    Builder.terminate
      b
      (Branch
         { cond = size_bad
         ; then_ = on_overflow
         ; then_args = []
         ; else_ = ok_size_bb
         ; else_args = []
         });
    Builder.switch_to b ok_size_bb;
    buf_sw, buf_pw, buf_size)
;;

let emit_scanned_header_dynamic (ctx : Fn_ctx.t) ~size_words ~scalar_words =
  let b = ctx.b in
  let hi = Builder.binop b I64 Shl size_words (Builder.const_i64 b 32L) in
  let mid = Builder.binop b I64 Shl scalar_words (Builder.const_i64 b 8L) in
  Builder.binop b I64 Or hi mid
;;

let emit_elem_addrs (ctx : Fn_ctx.t) ~elem_layout ~cap ~buf_raw ~idx =
  let b = ctx.b in
  let scalar_stride = Layout.scalar_bytes elem_layout in
  let ptr_stride = Layout.ptr_words elem_layout in
  let elem_s =
    if scalar_stride = 0
    then Builder.null_ptr b Raw
    else (
      let off =
        Builder.binop b I64 Mul idx (Builder.const_int b scalar_stride)
      in
      Builder.ptr_add b Raw buf_raw off)
  in
  let elem_p =
    if ptr_stride = 0
    then Builder.null_ptr b Raw
    else (
      let buf_sw = emit_buf_scalar_words ctx ~elem_layout ~cap in
      let idx_pw =
        Builder.binop b I64 Mul idx (Builder.const_int b ptr_stride)
      in
      let total_w = Builder.binop b I64 Add buf_sw idx_pw in
      let byte_off = Builder.binop b I64 Shl total_w (Builder.const_i64 b 3L) in
      Builder.ptr_add b Raw buf_raw byte_off)
  in
  elem_s, elem_p
;;

let lower_literal (ctx : Fn_ctx.t) ~elem_layout ~item_slots ~placement ~dst_p =
  let b = ctx.b in
  let n = Array.length item_slots in
  let scalar_stride = Layout.scalar_bytes elem_layout in
  let ptr_stride = Layout.ptr_words elem_layout in
  let buf_sw = ((n * scalar_stride) + 7) / 8 in
  let buf_pw = n * ptr_stride in
  let buf_size = buf_sw + buf_pw in
  let n_v = Builder.const_int b n in
  let hdr = alloc_header ctx ~placement ~len:n_v ~cap:n_v in
  Builder.store b ~ptr:dst_p ~offset:0 ~value:hdr (Ptr Gc);
  if n > 0 && buf_size > 0
  then (
    let buf_hdr =
      Builder.const_i64
        b
        (header_scanned_i64 ~size_words:buf_size ~scalar_words:buf_sw)
    in
    let buf = Fn_ctx.alloc_with_header ctx ~placement buf_hdr in
    let hdr_reloaded = Builder.load b ~ptr:dst_p ~offset:0 (Ptr Gc) in
    let hdr_raw = Builder.as_raw b hdr_reloaded in
    Builder.store b ~ptr:hdr_raw ~offset:16 ~value:buf (Ptr Gc);
    let buf_raw = Builder.as_raw b buf in
    let ptr_base = Builder.ptr_add_const b Raw buf_raw (buf_sw * 8) in
    Array.iteri item_slots ~f:(fun i slot ->
      Builder.copy_layout
        b
        elem_layout
        ~src_s:(Fn_ctx.slot_s ctx slot)
        ~src_p:(Fn_ctx.slot_p ctx slot)
        ~dst_s:(Builder.ptr_add_const b Raw buf_raw (i * scalar_stride))
        ~dst_p:(Builder.ptr_add_const b Raw ptr_base (i * ptr_stride * 8))))
;;

let lower_length (ctx : Fn_ctx.t) ~arr_p ~dst_s =
  let b = ctx.b in
  let hdr = Builder.load b ~ptr:arr_p ~offset:0 (Ptr Gc) in
  let hdr_raw = Builder.as_raw b hdr in
  let len = Builder.load b ~ptr:hdr_raw ~offset:0 I64 in
  Builder.store b ~ptr:dst_s ~offset:0 ~value:len I64
;;

let lower_get (ctx : Fn_ctx.t) ~elem_layout ~arr_p ~idx_s ~dst_s ~dst_p =
  let b = ctx.b in
  let hdr = Builder.load b ~ptr:arr_p ~offset:0 (Ptr Gc) in
  let hdr_raw = Builder.as_raw b hdr in
  let len = Builder.load b ~ptr:hdr_raw ~offset:0 I64 in
  let idx = Builder.load b ~ptr:idx_s ~offset:0 I64 in
  let in_bounds = Builder.icmp b Ult idx len in
  let ok_bb, _ = Builder.new_block b () in
  let oob_bb, _ = Builder.new_block b () in
  Builder.terminate
    b
    (Branch
       { cond = in_bounds
       ; then_ = ok_bb
       ; then_args = []
       ; else_ = oob_bb
       ; else_args = []
       });
  Builder.switch_to b oob_bb;
  Fn_ctx.raise_exn_string
    ctx
    ~exn_id:invalid_arg_exn_id
    ~msg:"index out of bounds";
  Builder.switch_to b ok_bb;
  let cap = Builder.load b ~ptr:hdr_raw ~offset:8 I64 in
  let buf = Builder.load b ~ptr:hdr_raw ~offset:16 (Ptr Gc) in
  let buf_raw = Builder.as_raw b buf in
  let elem_s, elem_p = emit_elem_addrs ctx ~elem_layout ~cap ~buf_raw ~idx in
  Builder.copy_layout b elem_layout ~src_s:elem_s ~src_p:elem_p ~dst_s ~dst_p
;;

let lower_set (ctx : Fn_ctx.t) ~elem_layout ~arr_p ~idx_s ~val_s ~val_p =
  let b = ctx.b in
  let hdr = Builder.load b ~ptr:arr_p ~offset:0 (Ptr Gc) in
  let hdr_raw = Builder.as_raw b hdr in
  let len = Builder.load b ~ptr:hdr_raw ~offset:0 I64 in
  let idx = Builder.load b ~ptr:idx_s ~offset:0 I64 in
  let in_bounds = Builder.icmp b Ult idx len in
  let ok_bb, _ = Builder.new_block b () in
  let oob_bb, _ = Builder.new_block b () in
  Builder.terminate
    b
    (Branch
       { cond = in_bounds
       ; then_ = ok_bb
       ; then_args = []
       ; else_ = oob_bb
       ; else_args = []
       });
  Builder.switch_to b oob_bb;
  Fn_ctx.raise_exn_string
    ctx
    ~exn_id:invalid_arg_exn_id
    ~msg:"index out of bounds";
  Builder.switch_to b ok_bb;
  let cap = Builder.load b ~ptr:hdr_raw ~offset:8 I64 in
  let buf = Builder.load b ~ptr:hdr_raw ~offset:16 (Ptr Gc) in
  let buf_raw = Builder.as_raw b buf in
  let elem_s, elem_p = emit_elem_addrs ctx ~elem_layout ~cap ~buf_raw ~idx in
  Builder.copy_layout
    b
    elem_layout
    ~src_s:val_s
    ~src_p:val_p
    ~dst_s:elem_s
    ~dst_p:elem_p
;;

let lower_make
  (ctx : Fn_ctx.t)
  ~placement
  ~elem_layout
  ~len_s
  ~val_s
  ~val_p
  ~dst_p
  =
  let b = ctx.b in
  let len = Builder.load b ~ptr:len_s ~offset:0 I64 in
  let bad_bb, _ = Builder.new_block b () in
  let buf_sw, _buf_pw, buf_size =
    emit_checked_buf_words ctx ~elem_layout ~cap:len ~on_overflow:bad_bb
  in
  let hdr = alloc_header ctx ~placement ~len ~cap:len in
  Builder.store b ~ptr:dst_p ~offset:0 ~value:hdr (Ptr Gc);
  let scalar_stride = Layout.scalar_bytes elem_layout in
  let ptr_stride = Layout.ptr_words elem_layout in
  let done_bb, _ = Builder.new_block b () in
  if scalar_stride > 0 || ptr_stride > 0
  then (
    let has_items = Builder.icmp b Sgt len (Builder.const_i64 b 0L) in
    let alloc_bb, _ = Builder.new_block b () in
    Builder.terminate
      b
      (Branch
         { cond = has_items
         ; then_ = alloc_bb
         ; then_args = []
         ; else_ = done_bb
         ; else_args = []
         });
    Builder.switch_to b alloc_bb;
    let buf_hdr =
      emit_scanned_header_dynamic ctx ~size_words:buf_size ~scalar_words:buf_sw
    in
    let buf = Fn_ctx.alloc_with_header ctx ~placement buf_hdr in
    let hdr_reloaded = Builder.load b ~ptr:dst_p ~offset:0 (Ptr Gc) in
    let hdr_raw = Builder.as_raw b hdr_reloaded in
    Builder.store b ~ptr:hdr_raw ~offset:16 ~value:buf (Ptr Gc);
    let buf_raw = Builder.as_raw b buf in
    let loop_bb, loop_params = Builder.new_block b ~params:[ I64 ] () in
    let body_bb, _ = Builder.new_block b () in
    Builder.terminate
      b
      (Jump { target = loop_bb; args = [ Builder.const_i64 b 0L ] });
    Builder.switch_to b loop_bb;
    let i = List.hd_exn loop_params in
    let cond = Builder.icmp b Slt i len in
    Builder.terminate
      b
      (Branch
         { cond
         ; then_ = body_bb
         ; then_args = []
         ; else_ = done_bb
         ; else_args = []
         });
    Builder.switch_to b body_bb;
    let elem_s, elem_p =
      emit_elem_addrs ctx ~elem_layout ~cap:len ~buf_raw ~idx:i
    in
    Builder.copy_layout
      b
      elem_layout
      ~src_s:val_s
      ~src_p:val_p
      ~dst_s:elem_s
      ~dst_p:elem_p;
    let next_i = Builder.binop b I64 Add i (Builder.const_i64 b 1L) in
    Builder.terminate b (Jump { target = loop_bb; args = [ next_i ] }))
  else Builder.terminate b (Jump { target = done_bb; args = [] });
  Builder.switch_to b bad_bb;
  Fn_ctx.raise_exn_string ctx ~exn_id:invalid_arg_exn_id ~msg:"Array.make";
  Builder.switch_to b done_bb
;;

let lower_push (ctx : Fn_ctx.t) ~elem_layout ~arr_p ~val_s ~val_p =
  let b = ctx.b in
  let hdr = Builder.load b ~ptr:arr_p ~offset:0 (Ptr Gc) in
  let hdr_raw = Builder.as_raw b hdr in
  let len = Builder.load b ~ptr:hdr_raw ~offset:0 I64 in
  let cap = Builder.load b ~ptr:hdr_raw ~offset:8 I64 in
  let has_space = Builder.icmp b Slt len cap in
  let fast_bb, _ = Builder.new_block b () in
  let grow_bb, _ = Builder.new_block b () in
  let done_bb, _ = Builder.new_block b () in
  Builder.terminate
    b
    (Branch
       { cond = has_space
       ; then_ = fast_bb
       ; then_args = []
       ; else_ = grow_bb
       ; else_args = []
       });
  Builder.switch_to b fast_bb;
  let buf = Builder.load b ~ptr:hdr_raw ~offset:16 (Ptr Gc) in
  let buf_raw = Builder.as_raw b buf in
  let elem_s, elem_p =
    emit_elem_addrs ctx ~elem_layout ~cap ~buf_raw ~idx:len
  in
  Builder.copy_layout
    b
    elem_layout
    ~src_s:val_s
    ~src_p:val_p
    ~dst_s:elem_s
    ~dst_p:elem_p;
  let len1 = Builder.binop b I64 Add len (Builder.const_i64 b 1L) in
  Builder.store b ~ptr:hdr_raw ~offset:0 ~value:len1 I64;
  Builder.terminate b (Jump { target = done_bb; args = [] });
  Builder.switch_to b grow_bb;
  let overflow_bb, _ = Builder.new_block b () in
  let cap_is_zero = Builder.icmp b Eq cap (Builder.const_i64 b 0L) in
  let double_bb, _ = Builder.new_block b () in
  let have_cap_bb, cap_params = Builder.new_block b ~params:[ I64 ] () in
  Builder.terminate
    b
    (Branch
       { cond = cap_is_zero
       ; then_ = have_cap_bb
       ; then_args = [ Builder.const_i64 b 4L ]
       ; else_ = double_bb
       ; else_args = []
       });
  Builder.switch_to b double_bb;
  let half_max = Builder.const_i64 b Int64.(max_value / 2L) in
  let cap_ovf = Builder.icmp b Sgt cap half_max in
  let doubled_bb, _ = Builder.new_block b () in
  Builder.terminate
    b
    (Branch
       { cond = cap_ovf
       ; then_ = overflow_bb
       ; then_args = []
       ; else_ = doubled_bb
       ; else_args = []
       });
  Builder.switch_to b doubled_bb;
  let cap2 = Builder.binop b I64 Shl cap (Builder.const_i64 b 1L) in
  Builder.terminate b (Jump { target = have_cap_bb; args = [ cap2 ] });
  Builder.switch_to b have_cap_bb;
  let new_cap = List.hd_exn cap_params in
  let new_sw, new_pw, new_size =
    emit_checked_buf_words
      ctx
      ~elem_layout
      ~cap:new_cap
      ~on_overflow:overflow_bb
  in
  let scalar_stride = Layout.scalar_bytes elem_layout in
  let ptr_stride = Layout.ptr_words elem_layout in
  let new_len = Builder.binop b I64 Add len (Builder.const_i64 b 1L) in
  if scalar_stride = 0 && ptr_stride = 0
  then (
    Builder.store b ~ptr:hdr_raw ~offset:0 ~value:new_len I64;
    Builder.store b ~ptr:hdr_raw ~offset:8 ~value:new_cap I64;
    Builder.terminate b (Jump { target = done_bb; args = [] }))
  else (
    let new_buf_hdr =
      emit_scanned_header_dynamic ctx ~size_words:new_size ~scalar_words:new_sw
    in
    let new_buf = Fn_ctx.alloc_with_header ctx ~placement:Heap new_buf_hdr in
    let new_buf_raw = Builder.as_raw b new_buf in
    let new_p_base_opt =
      if ptr_stride > 0
      then (
        let new_p_off =
          Builder.binop b I64 Shl new_sw (Builder.const_i64 b 3L)
        in
        let new_p_base = Builder.ptr_add b Raw new_buf_raw new_p_off in
        Builder.emit_void b (Memzero_ptrs { dst = new_p_base; count = new_pw });
        Some new_p_base)
      else None
    in
    let hdr_reloaded = Builder.load b ~ptr:arr_p ~offset:0 (Ptr Gc) in
    let hdr_r = Builder.as_raw b hdr_reloaded in
    let old_buf = Builder.load b ~ptr:hdr_r ~offset:16 (Ptr Gc) in
    let old_buf_raw = Builder.as_raw b old_buf in
    let has_old = Builder.icmp b Sgt len (Builder.const_i64 b 0L) in
    let copy_old_bb, _ = Builder.new_block b () in
    let store_new_bb, _ = Builder.new_block b () in
    Builder.terminate
      b
      (Branch
         { cond = has_old
         ; then_ = copy_old_bb
         ; then_args = []
         ; else_ = store_new_bb
         ; else_args = []
         });
    Builder.switch_to b copy_old_bb;
    if scalar_stride > 0
    then (
      let s_bytes =
        Builder.binop b I64 Mul len (Builder.const_int b scalar_stride)
      in
      Builder.emit_void
        b
        (Memcpy { dst = new_buf_raw; src = old_buf_raw; bytes = s_bytes }));
    (match new_p_base_opt with
     | Some new_p_base ->
       let old_sw = emit_buf_scalar_words ctx ~elem_layout ~cap in
       let old_p_off =
         Builder.binop b I64 Shl old_sw (Builder.const_i64 b 3L)
       in
       let old_p_base = Builder.ptr_add b Raw old_buf_raw old_p_off in
       let p_bytes =
         Builder.binop b I64 Mul len (Builder.const_int b (ptr_stride * 8))
       in
       Builder.emit_void
         b
         (Memcpy { dst = new_p_base; src = old_p_base; bytes = p_bytes })
     | None -> ());
    Builder.terminate b (Jump { target = store_new_bb; args = [] });
    Builder.switch_to b store_new_bb;
    let dst_s, dst_p =
      emit_elem_addrs
        ctx
        ~elem_layout
        ~cap:new_cap
        ~buf_raw:new_buf_raw
        ~idx:len
    in
    Builder.copy_layout b elem_layout ~src_s:val_s ~src_p:val_p ~dst_s ~dst_p;
    Builder.store b ~ptr:hdr_r ~offset:0 ~value:new_len I64;
    Builder.store b ~ptr:hdr_r ~offset:8 ~value:new_cap I64;
    Builder.store b ~ptr:hdr_r ~offset:16 ~value:new_buf (Ptr Gc);
    Builder.terminate b (Jump { target = done_bb; args = [] }));
  Builder.switch_to b overflow_bb;
  Fn_ctx.raise_exn_string
    ctx
    ~exn_id:invalid_arg_exn_id
    ~msg:"Array.push: capacity overflow";
  Builder.switch_to b done_bb
;;

let lower_pop
  (ctx : Fn_ctx.t)
  ~elem_layout
  ~(pop_plan : Compiled.Array_pop_plan.t)
  ~arr_p
  ~dst_s
  ~dst_p
  =
  let b = ctx.b in
  let hdr = Builder.load b ~ptr:arr_p ~offset:0 (Ptr Gc) in
  let hdr_raw = Builder.as_raw b hdr in
  let len = Builder.load b ~ptr:hdr_raw ~offset:0 I64 in
  let is_empty = Builder.icmp b Eq len (Builder.const_i64 b 0L) in
  let empty_bb, _ = Builder.new_block b () in
  let nonempty_bb, _ = Builder.new_block b () in
  let done_bb, _ = Builder.new_block b () in
  Builder.terminate
    b
    (Branch
       { cond = is_empty
       ; then_ = empty_bb
       ; then_args = []
       ; else_ = nonempty_bb
       ; else_args = []
       });
  Builder.switch_to b empty_bb;
  let%bind () =
    Fn_ctx.write_discriminant ctx pop_plan.none_plan ~dst_s ~dst_p
  in
  Builder.terminate b (Jump { target = done_bb; args = [] });
  Builder.switch_to b nonempty_bb;
  let%map () =
    match pop_plan.some_plan with
    | None ->
      Builder.terminate b Unreachable;
      Ok ()
    | Some (some_plan, some_payload) ->
      let new_len = Builder.binop b I64 Sub len (Builder.const_i64 b 1L) in
      let cap = Builder.load b ~ptr:hdr_raw ~offset:8 I64 in
      let buf = Builder.load b ~ptr:hdr_raw ~offset:16 (Ptr Gc) in
      let buf_raw = Builder.as_raw b buf in
      let elem_s, elem_p =
        emit_elem_addrs ctx ~elem_layout ~cap ~buf_raw ~idx:new_len
      in
      Fn_ctx.write_plan_zero_ptrs ctx some_plan ~dst_p;
      let target_s =
        Builder.ptr_add_const b Raw dst_s some_payload.scalar_offset
      in
      let target_p =
        Builder.ptr_add_const b Raw dst_p (some_payload.ptr_index * 8)
      in
      Builder.copy_layout
        b
        elem_layout
        ~src_s:elem_s
        ~src_p:elem_p
        ~dst_s:target_s
        ~dst_p:target_p;
      let%map () = Fn_ctx.write_plan_tag ctx some_plan ~dst_s ~dst_p in
      let ptr_stride = Layout.ptr_words elem_layout in
      if ptr_stride > 0
      then Builder.memzero_ptrs_const b ~dst:elem_p ~count:ptr_stride;
      Builder.store b ~ptr:hdr_raw ~offset:0 ~value:new_len I64;
      Builder.terminate b (Jump { target = done_bb; args = [] })
  in
  Builder.switch_to b done_bb
;;

let lower_clear (ctx : Fn_ctx.t) ~elem_layout ~arr_p =
  let b = ctx.b in
  let hdr = Builder.load b ~ptr:arr_p ~offset:0 (Ptr Gc) in
  let hdr_raw = Builder.as_raw b hdr in
  let ptr_stride = Layout.ptr_words elem_layout in
  if ptr_stride > 0
  then (
    let len = Builder.load b ~ptr:hdr_raw ~offset:0 I64 in
    let has_elems = Builder.icmp b Sgt len (Builder.const_i64 b 0L) in
    let zero_bb, _ = Builder.new_block b () in
    let done_bb, _ = Builder.new_block b () in
    Builder.terminate
      b
      (Branch
         { cond = has_elems
         ; then_ = zero_bb
         ; then_args = []
         ; else_ = done_bb
         ; else_args = []
         });
    Builder.switch_to b zero_bb;
    let cap = Builder.load b ~ptr:hdr_raw ~offset:8 I64 in
    let buf = Builder.load b ~ptr:hdr_raw ~offset:16 (Ptr Gc) in
    let buf_raw = Builder.as_raw b buf in
    let buf_sw = emit_buf_scalar_words ctx ~elem_layout ~cap in
    let ptr_off = Builder.binop b I64 Shl buf_sw (Builder.const_i64 b 3L) in
    let ptr_base = Builder.ptr_add b Raw buf_raw ptr_off in
    let count = Builder.binop b I64 Mul len (Builder.const_int b ptr_stride) in
    Builder.emit_void b (Memzero_ptrs { dst = ptr_base; count });
    Builder.terminate b (Jump { target = done_bb; args = [] });
    Builder.switch_to b done_bb);
  Builder.store b ~ptr:hdr_raw ~offset:0 ~value:(Builder.const_i64 b 0L) I64
;;

let lower_copy (ctx : Fn_ctx.t) ~placement ~elem_layout ~arr_p ~dst_p =
  let b = ctx.b in
  let src_hdr = Builder.load b ~ptr:arr_p ~offset:0 (Ptr Gc) in
  let src_hdr_raw = Builder.as_raw b src_hdr in
  let len = Builder.load b ~ptr:src_hdr_raw ~offset:0 I64 in
  let dst_hdr = alloc_header ctx ~placement ~len ~cap:len in
  Builder.store b ~ptr:dst_p ~offset:0 ~value:dst_hdr (Ptr Gc);
  let scalar_stride = Layout.scalar_bytes elem_layout in
  let ptr_stride = Layout.ptr_words elem_layout in
  if scalar_stride > 0 || ptr_stride > 0
  then (
    let has_elems = Builder.icmp b Sgt len (Builder.const_i64 b 0L) in
    let copy_bb, _ = Builder.new_block b () in
    let done_bb, _ = Builder.new_block b () in
    Builder.terminate
      b
      (Branch
         { cond = has_elems
         ; then_ = copy_bb
         ; then_args = []
         ; else_ = done_bb
         ; else_args = []
         });
    Builder.switch_to b copy_bb;
    let dst_sw = emit_buf_scalar_words ctx ~elem_layout ~cap:len in
    let dst_pw =
      if ptr_stride = 0
      then Builder.const_i64 b 0L
      else Builder.binop b I64 Mul len (Builder.const_int b ptr_stride)
    in
    let dst_size = Builder.binop b I64 Add dst_sw dst_pw in
    let buf_hdr =
      emit_scanned_header_dynamic ctx ~size_words:dst_size ~scalar_words:dst_sw
    in
    let dst_buf = Fn_ctx.alloc_with_header ctx ~placement buf_hdr in
    let dst_buf_raw = Builder.as_raw b dst_buf in
    let src_hdr2 = Builder.load b ~ptr:arr_p ~offset:0 (Ptr Gc) in
    let src_hdr2_raw = Builder.as_raw b src_hdr2 in
    let src_cap = Builder.load b ~ptr:src_hdr2_raw ~offset:8 I64 in
    let src_buf = Builder.load b ~ptr:src_hdr2_raw ~offset:16 (Ptr Gc) in
    let src_buf_raw = Builder.as_raw b src_buf in
    if scalar_stride > 0
    then (
      let s_bytes =
        Builder.binop b I64 Mul len (Builder.const_int b scalar_stride)
      in
      Builder.emit_void
        b
        (Memcpy { dst = dst_buf_raw; src = src_buf_raw; bytes = s_bytes }));
    if ptr_stride > 0
    then (
      let src_sw = emit_buf_scalar_words ctx ~elem_layout ~cap:src_cap in
      let src_p_off = Builder.binop b I64 Shl src_sw (Builder.const_i64 b 3L) in
      let dst_p_off = Builder.binop b I64 Shl dst_sw (Builder.const_i64 b 3L) in
      let src_p_base = Builder.ptr_add b Raw src_buf_raw src_p_off in
      let dst_p_base = Builder.ptr_add b Raw dst_buf_raw dst_p_off in
      let p_bytes =
        Builder.binop b I64 Mul len (Builder.const_int b (ptr_stride * 8))
      in
      Builder.emit_void
        b
        (Memcpy { dst = dst_p_base; src = src_p_base; bytes = p_bytes }));
    let dst_hdr2 = Builder.load b ~ptr:dst_p ~offset:0 (Ptr Gc) in
    let dst_hdr2_raw = Builder.as_raw b dst_hdr2 in
    Builder.store b ~ptr:dst_hdr2_raw ~offset:16 ~value:dst_buf (Ptr Gc);
    Builder.terminate b (Jump { target = done_bb; args = [] });
    Builder.switch_to b done_bb)
;;
