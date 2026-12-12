open! Import
module Addr = Memory.Addr

let[@inline] [@zero_alloc] length hdr = Int64_u.to_int (Memory.load_64 hdr)

let[@inline] [@zero_alloc] capacity hdr =
  Int64_u.to_int (Memory.load_64 (Addr.add hdr 8))
;;

let data_ptr_offset = 16

let[@inline] [@zero_alloc] data_ptr hdr =
  Memory.load_addr (Addr.add hdr data_ptr_offset)
;;

let[@inline] is_mixed elem_layout =
  Layout.has_ptrs elem_layout && not (Layout.is_ptr_only elem_layout)
;;

let[@inline] elem_base ~elem_layout buf =
  if is_mixed elem_layout then Addr.add buf 8 else buf
;;

let[@inline] elem_addr ~elem_layout ~buf i =
  Addr.add (elem_base ~elem_layout buf) (i * Layout.bytes elem_layout)
;;

let check_capacity ~elem_layout ~cap =
  if cap < 0
  then false
  else if cap = 0
  then true
  else (
    let stride = Layout.bytes elem_layout in
    if stride = 0
    then true
    else if not (Layout.has_ptrs elem_layout)
    then cap <= Header.max_length / stride
    else if Layout.is_ptr_only elem_layout
    then cap <= Header.max_ptr_only_words / (stride / 8)
    else cap <= (Header.max_length - 8) / stride)
;;

let alloc_header state ~placement ~len ~cap =
  let header = Header.inline_bitmap ~size_words:3 ~bitmap:#0b100L Unmarked in
  let hdr = Runtime_state.alloc_with_header state ~placement header in
  Memory.store_64 hdr (Int64_u.of_int len);
  Memory.store_64 (Addr.add hdr 8) (Int64_u.of_int cap);
  Memory.store_addr (Addr.add hdr data_ptr_offset) (Addr.null ());
  hdr
;;

let alloc_buffer state ~placement ~elem_layout ~cap =
  let stride = Layout.bytes elem_layout in
  if not (Layout.has_ptrs elem_layout)
  then (
    let header = Header.bytes ~length:(cap * stride) Unmarked in
    Runtime_state.alloc_with_header state ~placement header)
  else if Layout.is_ptr_only elem_layout
  then (
    let header = Header.ptr_only ~size_words:(cap * (stride / 8)) Unmarked in
    Runtime_state.alloc_with_header state ~placement header)
  else (
    let desc = Runtime_state.array_desc_of_layout state elem_layout in
    Runtime_state.alloc_array_block state ~placement ~desc ~capacity:cap)
;;

let of_slots state ~placement ~elem_layout ~frame ~item_slots ~dst =
  let n = Array.length item_slots in
  if not (check_capacity ~elem_layout ~cap:n)
  then Error `Overflow
  else (
    let hdr = alloc_header state ~placement ~len:n ~cap:n in
    (* Store [hdr] in the already-rooted [dst] before allocating [buf]. *)
    Memory.store_addr dst hdr;
    let stride = Layout.bytes elem_layout in
    if n > 0 && stride > 0
    then (
      let buf = alloc_buffer state ~placement ~elem_layout ~cap:n in
      let hdr = Memory.load_addr dst in
      Memory.store_addr (Addr.add hdr data_ptr_offset) buf;
      let base = elem_base ~elem_layout buf in
      for i = 0 to n - 1 do
        let (slot : Slot.t) = item_slots.(i) in
        Layout_mem.copy
          elem_layout
          ~src:(Addr.add frame slot.offset)
          ~dst:(Addr.add base (i * stride))
      done);
    Ok ())
;;

let make state ~placement ~elem_layout ~len:len_64 ~value ~dst =
  if Int64_u.compare len_64 #0L < 0
     || Int64_u.compare len_64 (Int64_u.of_int Int.max_value) > 0
  then Error `Invalid_length
  else (
    let len = Int64_u.to_int len_64 in
    if not (check_capacity ~elem_layout ~cap:len)
    then Error `Invalid_length
    else (
      let hdr = alloc_header state ~placement ~len ~cap:len in
      Memory.store_addr dst hdr;
      let stride = Layout.bytes elem_layout in
      if len > 0 && stride > 0
      then (
        let buf = alloc_buffer state ~placement ~elem_layout ~cap:len in
        let hdr = Memory.load_addr dst in
        Memory.store_addr (Addr.add hdr data_ptr_offset) buf;
        let base = elem_base ~elem_layout buf in
        for i = 0 to len - 1 do
          Layout_mem.copy
            elem_layout
            ~src:value
            ~dst:(Addr.add base (i * stride))
        done);
      Ok ()))
;;

let get ~elem_layout ~arr ~idx:idx_64 ~dst =
  let hdr = Memory.load_addr arr in
  let len = length hdr in
  if Int64_u.compare idx_64 #0L < 0
     || Int64_u.compare idx_64 (Int64_u.of_int len) >= 0
  then false
  else (
    let idx = Int64_u.to_int idx_64 in
    if Layout.bytes elem_layout > 0
    then (
      let buf = data_ptr hdr in
      Layout_mem.copy elem_layout ~src:(elem_addr ~elem_layout ~buf idx) ~dst);
    true)
;;

let set ~elem_layout ~arr ~idx:idx_64 ~value =
  let hdr = Memory.load_addr arr in
  let len = length hdr in
  if Int64_u.compare idx_64 #0L < 0
     || Int64_u.compare idx_64 (Int64_u.of_int len) >= 0
  then false
  else (
    let idx = Int64_u.to_int idx_64 in
    if Layout.bytes elem_layout > 0
    then (
      let buf = data_ptr hdr in
      Layout_mem.copy
        elem_layout
        ~src:value
        ~dst:(elem_addr ~elem_layout ~buf idx));
    true)
;;

let push state ~elem_layout ~arr ~value =
  let hdr = Memory.load_addr arr in
  let len = length hdr in
  let cap = capacity hdr in
  let stride = Layout.bytes elem_layout in
  if len < cap
  then (
    if stride > 0
    then (
      let buf = data_ptr hdr in
      Layout_mem.copy
        elem_layout
        ~src:value
        ~dst:(elem_addr ~elem_layout ~buf len));
    Memory.store_64 hdr (Int64_u.of_int (len + 1));
    Ok ())
  else (
    let new_cap =
      if cap = 0 then 4 else if cap > Int.max_value / 2 then -1 else cap * 2
    in
    if not (check_capacity ~elem_layout ~cap:new_cap)
    then Error `Overflow
    else if stride = 0
    then (
      Memory.store_64 hdr (Int64_u.of_int (len + 1));
      Memory.store_64 (Addr.add hdr 8) (Int64_u.of_int new_cap);
      Ok ())
    else (
      (* Growth always allocates on the GC heap: safe even for region-allocated
         headers since elements are global. [arr] roots [hdr] and its old
         buffer, and [value] is rooted in the caller's frame across
         [alloc_buffer]. *)
      let new_buf =
        alloc_buffer state ~placement:Heap ~elem_layout ~cap:new_cap
      in
      let hdr = Memory.load_addr arr in
      let old_buf = data_ptr hdr in
      let new_base = elem_base ~elem_layout new_buf in
      if len > 0
      then
        Memory.copy
          ~src:(elem_base ~elem_layout old_buf)
          ~dst:new_base
          ~bytes:(len * stride);
      Layout_mem.copy
        elem_layout
        ~src:value
        ~dst:(Addr.add new_base (len * stride));
      Memory.store_64 hdr (Int64_u.of_int (len + 1));
      Memory.store_64 (Addr.add hdr 8) (Int64_u.of_int new_cap);
      Memory.store_addr (Addr.add hdr data_ptr_offset) new_buf;
      Ok ()))
;;

let pop ~elem_layout ~(pop_plan : Compiled.Array_pop_plan.t) ~arr ~dst =
  let hdr = Memory.load_addr arr in
  let len = length hdr in
  if len = 0
  then Layout_mem.write_discriminant pop_plan.none_plan ~dst
  else (
    let new_len = len - 1 in
    let some_plan, some_payload = Option.value_exn pop_plan.some_plan in
    Layout_mem.zero_plan_ptrs some_plan ~dst;
    if Layout.bytes elem_layout > 0
    then (
      let buf = data_ptr hdr in
      let elem = elem_addr ~elem_layout ~buf new_len in
      Layout_mem.copy
        elem_layout
        ~src:elem
        ~dst:(Addr.add dst some_payload.offset);
      if Layout.has_ptrs elem_layout
      then Layout_mem.zero_ptrs (Layout.ptr_bitmap elem_layout) ~dst:elem);
    Layout_mem.write_plan_tag some_plan ~dst;
    Memory.store_64 hdr (Int64_u.of_int new_len))
;;

let clear ~elem_layout ~arr =
  let hdr = Memory.load_addr arr in
  let len = length hdr in
  let stride = Layout.bytes elem_layout in
  if len > 0 && stride > 0 && Layout.has_ptrs elem_layout
  then (
    let buf = data_ptr hdr in
    Memory.fill_zero (elem_base ~elem_layout buf) ~bytes:(len * stride));
  Memory.store_64 hdr (Int64_u.of_int 0)
;;

let copy state ~placement ~elem_layout ~arr ~dst =
  let src_hdr = Memory.load_addr arr in
  let len = length src_hdr in
  let dst_hdr = alloc_header state ~placement ~len ~cap:len in
  Memory.store_addr dst dst_hdr;
  let stride = Layout.bytes elem_layout in
  if len > 0 && stride > 0
  then (
    let dst_buf = alloc_buffer state ~placement ~elem_layout ~cap:len in
    let src_hdr = Memory.load_addr arr in
    let src_buf = data_ptr src_hdr in
    Memory.copy
      ~src:(elem_base ~elem_layout src_buf)
      ~dst:(elem_base ~elem_layout dst_buf)
      ~bytes:(len * stride);
    let dst_hdr = Memory.load_addr dst in
    Memory.store_addr (Addr.add dst_hdr data_ptr_offset) dst_buf)
;;

let element_addr ~elem_layout ~arr ~idx:idx_64 =
  let hdr = Memory.load_addr arr in
  if Int64_u.compare idx_64 #0L < 0
     || Int64_u.compare idx_64 (Int64_u.of_int (length hdr)) >= 0
  then Addr.null ()
  else if Layout.bytes elem_layout = 0
  then hdr
  else elem_addr ~elem_layout ~buf:(data_ptr hdr) (Int64_u.to_int idx_64)
;;
