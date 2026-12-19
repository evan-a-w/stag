open! Import
open Or_error.Let_syntax
open Lower_ctx
module Array_header = Runtime_block.Array_header

let invalid_arg_exn_id = 1

let elem_base_raw b ~elem_layout buf_raw =
  let off = Runtime_block.array_elements_offset elem_layout in
  if off = 0 then buf_raw else Builder.ptr_add_const b Raw buf_raw off
;;

let elem_addr_raw b ~elem_layout ~buf_raw idx =
  let stride = Layout.bytes elem_layout in
  if stride = 0
  then Builder.null_ptr b Raw
  else (
    let base = elem_base_raw b ~elem_layout buf_raw in
    let off = Builder.binop b I64 Mul idx (Builder.const_int b stride) in
    Builder.ptr_add b Raw base off)
;;

let alloc_header (ctx : Fn_ctx.t) ~placement ~len ~cap =
  let b = ctx.b in
  let hdr_word =
    Builder.const_i64
      b
      (Array_header.header Unmarked |> Header.to_int64 |> Int64_u.to_int64)
  in
  let hdr = Fn_ctx.alloc_with_header ctx ~placement hdr_word in
  let hdr_raw = Builder.as_raw b hdr in
  Builder.store b ~ptr:hdr_raw ~offset:Array_header.length_offset ~value:len I64;
  Builder.store
    b
    ~ptr:hdr_raw
    ~offset:Array_header.capacity_offset
    ~value:cap
    I64;
  Builder.store
    b
    ~ptr:hdr_raw
    ~offset:Array_header.data_offset
    ~value:(Builder.null_ptr b Gc)
    (Ptr Gc);
  hdr
;;

let check_capacity (ctx : Fn_ctx.t) ~elem_layout ~cap ~on_overflow =
  let b = ctx.b in
  (* Unsigned comparison rejects negative lengths too. *)
  let limit =
    Builder.const_int b (Runtime_block.max_array_capacity elem_layout)
  in
  let too_big = Builder.icmp b Ugt cap limit in
  let ok_bb, _ = Builder.new_block b () in
  Builder.terminate
    b
    (Branch
       { cond = too_big
       ; then_ = on_overflow
       ; then_args = []
       ; else_ = ok_bb
       ; else_args = []
       });
  Builder.switch_to b ok_bb
;;

let alloc_buffer (ctx : Fn_ctx.t) ~placement ~elem_layout ~cap =
  let b = ctx.b in
  let stride = Layout.bytes elem_layout in
  if not (Layout.has_ptrs elem_layout)
  then (
    let total_bytes =
      Builder.binop b I64 Mul cap (Builder.const_int b stride)
    in
    let shifted =
      Builder.binop
        b
        I64
        Shl
        total_bytes
        (Builder.const_int b Stag_runtime.Abi.header_upper_shift)
    in
    let hdr =
      Builder.binop
        b
        I64
        Or
        shifted
        (Builder.const_i64
           b
           (Int64.of_int (Header.low_byte ~kind:Bytes Unmarked)))
    in
    Fn_ctx.alloc_with_header ctx ~placement hdr)
  else if Layout.is_ptr_only elem_layout
  then (
    let words_per_elem = stride / 8 in
    let total_words =
      Builder.binop b I64 Mul cap (Builder.const_int b words_per_elem)
    in
    let shifted =
      Builder.binop
        b
        I64
        Shl
        total_words
        (Builder.const_int b Stag_runtime.Abi.header_upper_shift)
    in
    let low = Header.low_byte ~kind:Ptr_only Unmarked in
    let hdr =
      if low = 0
      then shifted
      else
        Builder.binop b I64 Or shifted (Builder.const_i64 b (Int64.of_int low))
    in
    Fn_ctx.alloc_with_header ctx ~placement hdr)
  else (
    let desc_sid =
      Prog_ctx.intern_array_desc
        ctx.prog
        ~elem_bytes:stride
        ~elem_bitmap:(Layout.ptr_bitmap elem_layout)
    in
    let desc = Builder.emit_val b (Ptr Raw) (Static_addr desc_sid) in
    Fn_ctx.alloc_array_block ctx ~placement ~desc ~capacity:cap)
;;

let lower_literal (ctx : Fn_ctx.t) ~elem_layout ~item_slots ~placement ~dst =
  let b = ctx.b in
  let n = Array.length item_slots in
  if not (Runtime_block.array_capacity_fits elem_layout ~length:n)
  then
    Fn_ctx.raise_exn_string
      ctx
      ~exn_id:invalid_arg_exn_id
      ~msg:"array literal overflow"
  else (
    let stride = Layout.bytes elem_layout in
    let n_v = Builder.const_int b n in
    let hdr = alloc_header ctx ~placement ~len:n_v ~cap:n_v in
    Builder.store b ~ptr:dst ~offset:0 ~value:hdr (Ptr Gc);
    if n > 0 && stride > 0
    then (
      let buf = alloc_buffer ctx ~placement ~elem_layout ~cap:n_v in
      let hdr_reloaded = Builder.load b ~ptr:dst ~offset:0 (Ptr Gc) in
      let hdr_raw = Builder.as_raw b hdr_reloaded in
      Builder.store
        b
        ~ptr:hdr_raw
        ~offset:Array_header.data_offset
        ~value:buf
        (Ptr Gc);
      let base = elem_base_raw b ~elem_layout (Builder.as_raw b buf) in
      Array.iteri item_slots ~f:(fun i slot ->
        Builder.copy_layout
          b
          elem_layout
          ~src:(Fn_ctx.slot_addr ctx slot)
          ~dst:(Builder.ptr_add_const b Raw base (i * stride)))))
;;

let lower_length (ctx : Fn_ctx.t) ~arr ~dst =
  let b = ctx.b in
  let hdr = Builder.load b ~ptr:arr ~offset:0 (Ptr Gc) in
  let hdr_raw = Builder.as_raw b hdr in
  let len =
    Builder.load b ~ptr:hdr_raw ~offset:Array_header.length_offset I64
  in
  Builder.store b ~ptr:dst ~offset:0 ~value:len I64
;;

let lower_capacity (ctx : Fn_ctx.t) ~arr ~dst =
  let b = ctx.b in
  let hdr = Builder.load b ~ptr:arr ~offset:0 (Ptr Gc) in
  let hdr_raw = Builder.as_raw b hdr in
  let cap =
    Builder.load b ~ptr:hdr_raw ~offset:Array_header.capacity_offset I64
  in
  Builder.store b ~ptr:dst ~offset:0 ~value:cap I64
;;

let checked_index (ctx : Fn_ctx.t) ~arr ~idx =
  let b = ctx.b in
  let hdr = Builder.load b ~ptr:arr ~offset:0 (Ptr Gc) in
  let hdr_raw = Builder.as_raw b hdr in
  let len =
    Builder.load b ~ptr:hdr_raw ~offset:Array_header.length_offset I64
  in
  let idx_v = Builder.load b ~ptr:idx ~offset:0 I64 in
  let in_bounds = Builder.icmp b Ult idx_v len in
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
  hdr, hdr_raw, idx_v
;;

let lower_get (ctx : Fn_ctx.t) ~elem_layout ~arr ~idx ~dst =
  let b = ctx.b in
  let _, hdr_raw, idx_v = checked_index ctx ~arr ~idx in
  if Layout.bytes elem_layout > 0
  then (
    let buf =
      Builder.load b ~ptr:hdr_raw ~offset:Array_header.data_offset (Ptr Gc)
    in
    let src =
      elem_addr_raw b ~elem_layout ~buf_raw:(Builder.as_raw b buf) idx_v
    in
    Builder.copy_layout b elem_layout ~src ~dst)
;;

let lower_set (ctx : Fn_ctx.t) ~elem_layout ~arr ~idx ~value =
  let b = ctx.b in
  let _, hdr_raw, idx_v = checked_index ctx ~arr ~idx in
  if Layout.bytes elem_layout > 0
  then (
    let buf =
      Builder.load b ~ptr:hdr_raw ~offset:Array_header.data_offset (Ptr Gc)
    in
    let dst =
      elem_addr_raw b ~elem_layout ~buf_raw:(Builder.as_raw b buf) idx_v
    in
    Builder.copy_layout b elem_layout ~src:value ~dst)
;;

let lower_element_addr (ctx : Fn_ctx.t) ~elem_layout ~arr ~idx ~dst =
  let b = ctx.b in
  let hdr, hdr_raw, idx_v = checked_index ctx ~arr ~idx in
  let addr =
    match Layout.bytes elem_layout with
    | 0 -> hdr
    | stride ->
      let buf =
        Builder.load b ~ptr:hdr_raw ~offset:Array_header.data_offset (Ptr Gc)
      in
      let off = Runtime_block.array_elements_offset elem_layout in
      let base = if off = 0 then buf else Builder.ptr_add_const b Gc buf off in
      Builder.ptr_add
        b
        Gc
        base
        (Builder.binop b I64 Mul idx_v (Builder.const_int b stride))
  in
  Builder.store b ~ptr:dst ~offset:0 ~value:addr (Ptr Gc)
;;

let lower_make (ctx : Fn_ctx.t) ~placement ~elem_layout ~len ~value ~dst =
  let b = ctx.b in
  let len_v = Builder.load b ~ptr:len ~offset:0 I64 in
  let bad_bb, _ = Builder.new_block b () in
  check_capacity ctx ~elem_layout ~cap:len_v ~on_overflow:bad_bb;
  let hdr = alloc_header ctx ~placement ~len:len_v ~cap:len_v in
  Builder.store b ~ptr:dst ~offset:0 ~value:hdr (Ptr Gc);
  let stride = Layout.bytes elem_layout in
  let done_bb, _ = Builder.new_block b () in
  if stride > 0
  then (
    let has_items = Builder.icmp b Sgt len_v (Builder.const_i64 b 0L) in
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
    let buf = alloc_buffer ctx ~placement ~elem_layout ~cap:len_v in
    let hdr_reloaded = Builder.load b ~ptr:dst ~offset:0 (Ptr Gc) in
    let hdr_raw = Builder.as_raw b hdr_reloaded in
    Builder.store
      b
      ~ptr:hdr_raw
      ~offset:Array_header.data_offset
      ~value:buf
      (Ptr Gc);
    let buf_raw = Builder.as_raw b buf in
    let loop_bb, loop_params = Builder.new_block b ~params:[ I64 ] () in
    let body_bb, _ = Builder.new_block b () in
    Builder.terminate
      b
      (Jump { target = loop_bb; args = [ Builder.const_i64 b 0L ] });
    Builder.switch_to b loop_bb;
    let i = List.hd_exn loop_params in
    let more = Builder.icmp b Slt i len_v in
    Builder.terminate
      b
      (Branch
         { cond = more
         ; then_ = body_bb
         ; then_args = []
         ; else_ = done_bb
         ; else_args = []
         });
    Builder.switch_to b body_bb;
    let el = elem_addr_raw b ~elem_layout ~buf_raw i in
    Builder.copy_layout b elem_layout ~src:value ~dst:el;
    let next_i = Builder.binop b I64 Add i (Builder.const_i64 b 1L) in
    Builder.terminate b (Jump { target = loop_bb; args = [ next_i ] }))
  else Builder.terminate b (Jump { target = done_bb; args = [] });
  Builder.switch_to b bad_bb;
  Fn_ctx.raise_exn_string ctx ~exn_id:invalid_arg_exn_id ~msg:"Array.make";
  Builder.switch_to b done_bb
;;

let lower_push (ctx : Fn_ctx.t) ~elem_layout ~arr ~value =
  let b = ctx.b in
  let hdr = Builder.load b ~ptr:arr ~offset:0 (Ptr Gc) in
  let hdr_raw = Builder.as_raw b hdr in
  let len =
    Builder.load b ~ptr:hdr_raw ~offset:Array_header.length_offset I64
  in
  let cap =
    Builder.load b ~ptr:hdr_raw ~offset:Array_header.capacity_offset I64
  in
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
  let stride = Layout.bytes elem_layout in
  if stride > 0
  then (
    let buf =
      Builder.load b ~ptr:hdr_raw ~offset:Array_header.data_offset (Ptr Gc)
    in
    let el = elem_addr_raw b ~elem_layout ~buf_raw:(Builder.as_raw b buf) len in
    Builder.copy_layout b elem_layout ~src:value ~dst:el);
  let len1 = Builder.binop b I64 Add len (Builder.const_i64 b 1L) in
  Builder.store
    b
    ~ptr:hdr_raw
    ~offset:Array_header.length_offset
    ~value:len1
    I64;
  Builder.terminate b (Jump { target = done_bb; args = [] });
  Builder.switch_to b grow_bb;
  let overflow_bb, _ = Builder.new_block b () in
  let limit_int = Runtime_block.max_array_capacity elem_layout in
  let limit = Builder.const_int b limit_int in
  let at_limit = Builder.icmp b Uge cap limit in
  let can_grow_bb, _ = Builder.new_block b () in
  Builder.terminate
    b
    (Branch
       { cond = at_limit
       ; then_ = overflow_bb
       ; then_args = []
       ; else_ = can_grow_bb
       ; else_args = []
       });
  Builder.switch_to b can_grow_bb;
  let cap_is_zero = Builder.icmp b Eq cap (Builder.const_i64 b 0L) in
  let double_bb, _ = Builder.new_block b () in
  let have_cap_bb, cap_params = Builder.new_block b ~params:[ I64 ] () in
  Builder.terminate
    b
    (Branch
       { cond = cap_is_zero
       ; then_ = have_cap_bb
       ; then_args =
           [ Builder.const_int b (Int.min Array_capacity.initial limit_int) ]
       ; else_ = double_bb
       ; else_args = []
       });
  Builder.switch_to b double_bb;
  (* Valid capacities satisfy [cap < limit <= 2^62 - 1], so doubling fits in i64
     before clamping to [limit]. *)
  let cap2 =
    Builder.binop
      b
      I64
      Mul
      cap
      (Builder.const_int b Array_capacity.growth_factor)
  in
  let exceeds_limit = Builder.icmp b Ugt cap2 limit in
  Builder.terminate
    b
    (Branch
       { cond = exceeds_limit
       ; then_ = have_cap_bb
       ; then_args = [ limit ]
       ; else_ = have_cap_bb
       ; else_args = [ cap2 ]
       });
  Builder.switch_to b have_cap_bb;
  let new_cap = List.hd_exn cap_params in
  let new_len = Builder.binop b I64 Add len (Builder.const_i64 b 1L) in
  if stride = 0
  then (
    Builder.store
      b
      ~ptr:hdr_raw
      ~offset:Array_header.length_offset
      ~value:new_len
      I64;
    Builder.store
      b
      ~ptr:hdr_raw
      ~offset:Array_header.capacity_offset
      ~value:new_cap
      I64;
    Builder.terminate b (Jump { target = done_bb; args = [] }))
  else (
    (* Growth allocates on Heap: gc_alloc/gc_alloc_array zeroes the buffer. *)
    let new_buf = alloc_buffer ctx ~placement:Heap ~elem_layout ~cap:new_cap in
    let new_buf_raw = Builder.as_raw b new_buf in
    let hdr_reloaded = Builder.load b ~ptr:arr ~offset:0 (Ptr Gc) in
    let hdr_r = Builder.as_raw b hdr_reloaded in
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
    let new_base = elem_base_raw b ~elem_layout new_buf_raw in
    let old_buf =
      Builder.load b ~ptr:hdr_r ~offset:Array_header.data_offset (Ptr Gc)
    in
    let old_base = elem_base_raw b ~elem_layout (Builder.as_raw b old_buf) in
    let copy_bytes = Builder.binop b I64 Mul len (Builder.const_int b stride) in
    Builder.emit_void
      b
      (Memcpy { dst = new_base; src = old_base; bytes = copy_bytes });
    Builder.terminate b (Jump { target = store_new_bb; args = [] });
    Builder.switch_to b store_new_bb;
    let dst_el = elem_addr_raw b ~elem_layout ~buf_raw:new_buf_raw len in
    Builder.copy_layout b elem_layout ~src:value ~dst:dst_el;
    Builder.store
      b
      ~ptr:hdr_r
      ~offset:Array_header.length_offset
      ~value:new_len
      I64;
    Builder.store
      b
      ~ptr:hdr_r
      ~offset:Array_header.capacity_offset
      ~value:new_cap
      I64;
    Builder.store
      b
      ~ptr:hdr_r
      ~offset:Array_header.data_offset
      ~value:new_buf
      (Ptr Gc);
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
  ~arr
  ~dst
  =
  let b = ctx.b in
  let hdr = Builder.load b ~ptr:arr ~offset:0 (Ptr Gc) in
  let hdr_raw = Builder.as_raw b hdr in
  let len =
    Builder.load b ~ptr:hdr_raw ~offset:Array_header.length_offset I64
  in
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
  let%bind () = Fn_ctx.write_discriminant ctx pop_plan.none_plan ~dst in
  Builder.terminate b (Jump { target = done_bb; args = [] });
  Builder.switch_to b nonempty_bb;
  let%map () =
    match pop_plan.some_plan with
    | None ->
      Builder.terminate b Unreachable;
      Ok ()
    | Some (some_plan, some_payload) ->
      let new_len = Builder.binop b I64 Sub len (Builder.const_i64 b 1L) in
      Fn_ctx.write_plan_zero_ptrs ctx some_plan ~dst;
      let stride = Layout.bytes elem_layout in
      if stride > 0
      then (
        let buf =
          Builder.load b ~ptr:hdr_raw ~offset:Array_header.data_offset (Ptr Gc)
        in
        let el =
          elem_addr_raw b ~elem_layout ~buf_raw:(Builder.as_raw b buf) new_len
        in
        let target = Builder.ptr_add_const b Raw dst some_payload.offset in
        Builder.copy_layout b elem_layout ~src:el ~dst:target;
        if Layout.has_ptrs elem_layout
        then Builder.memzero_const b ~dst:el ~bytes:stride);
      let%map () = Fn_ctx.write_plan_tag ctx some_plan ~dst in
      Builder.store
        b
        ~ptr:hdr_raw
        ~offset:Array_header.length_offset
        ~value:new_len
        I64;
      Builder.terminate b (Jump { target = done_bb; args = [] })
  in
  Builder.switch_to b done_bb
;;

let lower_clear (ctx : Fn_ctx.t) ~elem_layout ~arr =
  let b = ctx.b in
  let hdr = Builder.load b ~ptr:arr ~offset:0 (Ptr Gc) in
  let hdr_raw = Builder.as_raw b hdr in
  let stride = Layout.bytes elem_layout in
  if stride > 0 && Layout.has_ptrs elem_layout
  then (
    let len =
      Builder.load b ~ptr:hdr_raw ~offset:Array_header.length_offset I64
    in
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
    let buf =
      Builder.load b ~ptr:hdr_raw ~offset:Array_header.data_offset (Ptr Gc)
    in
    let base = elem_base_raw b ~elem_layout (Builder.as_raw b buf) in
    let bytes = Builder.binop b I64 Mul len (Builder.const_int b stride) in
    Builder.emit_void b (Memzero { dst = base; bytes });
    Builder.terminate b (Jump { target = done_bb; args = [] });
    Builder.switch_to b done_bb);
  Builder.store
    b
    ~ptr:hdr_raw
    ~offset:Array_header.length_offset
    ~value:(Builder.const_i64 b 0L)
    I64
;;

let lower_copy (ctx : Fn_ctx.t) ~placement ~elem_layout ~arr ~dst =
  let b = ctx.b in
  let src_hdr = Builder.load b ~ptr:arr ~offset:0 (Ptr Gc) in
  let src_hdr_raw = Builder.as_raw b src_hdr in
  let len =
    Builder.load b ~ptr:src_hdr_raw ~offset:Array_header.length_offset I64
  in
  let dst_hdr = alloc_header ctx ~placement ~len ~cap:len in
  Builder.store b ~ptr:dst ~offset:0 ~value:dst_hdr (Ptr Gc);
  let stride = Layout.bytes elem_layout in
  if stride > 0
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
    let dst_buf = alloc_buffer ctx ~placement ~elem_layout ~cap:len in
    let dst_base = elem_base_raw b ~elem_layout (Builder.as_raw b dst_buf) in
    let src_hdr2 = Builder.load b ~ptr:arr ~offset:0 (Ptr Gc) in
    let src_buf =
      Builder.load
        b
        ~ptr:(Builder.as_raw b src_hdr2)
        ~offset:Array_header.data_offset
        (Ptr Gc)
    in
    let src_base = elem_base_raw b ~elem_layout (Builder.as_raw b src_buf) in
    let copy_bytes = Builder.binop b I64 Mul len (Builder.const_int b stride) in
    Builder.emit_void
      b
      (Memcpy { dst = dst_base; src = src_base; bytes = copy_bytes });
    let dst_hdr2 = Builder.load b ~ptr:dst ~offset:0 (Ptr Gc) in
    let dst_hdr2_raw = Builder.as_raw b dst_hdr2 in
    Builder.store
      b
      ~ptr:dst_hdr2_raw
      ~offset:Array_header.data_offset
      ~value:dst_buf
      (Ptr Gc);
    Builder.terminate b (Jump { target = done_bb; args = [] });
    Builder.switch_to b done_bb)
;;
