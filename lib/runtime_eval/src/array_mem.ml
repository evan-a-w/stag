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

let[@inline] buf_scalar_words ~elem_layout ~cap =
  ((cap * Layout.scalar_bytes elem_layout) + 7) / 8
;;

let[@inline] elem_scalars ~elem_layout ~data_ptr i =
  Addr.add data_ptr (i * Layout.scalar_bytes elem_layout)
;;

let[@inline] elem_ptrs ~elem_layout ~cap ~data_ptr i =
  let buf_sw = buf_scalar_words ~elem_layout ~cap in
  Addr.add data_ptr ((buf_sw + (i * Layout.ptr_words elem_layout)) * 8)
;;

let buffer_words ~elem_layout ~cap =
  if cap < 0
  then None
  else if cap = 0
  then Some (0, 0, 0)
  else (
    let scalar_stride = Layout.scalar_bytes elem_layout in
    let ptr_stride = Layout.ptr_words elem_layout in
    if scalar_stride = 0 && ptr_stride = 0
    then Some (0, 0, 0)
    else if scalar_stride > 0 && cap > (Int.max_value - 7) / scalar_stride
    then None
    else (
      let buf_sw = ((cap * scalar_stride) + 7) / 8 in
      if buf_sw > Header.max_scalar_words
      then None
      else if ptr_stride > 0 && cap > Header.max_size_words / ptr_stride
      then None
      else (
        let buf_pw = cap * ptr_stride in
        let buf_size = buf_sw + buf_pw in
        if buf_size > Header.max_size_words
        then None
        else Some (buf_sw, buf_pw, buf_size))))
;;

let alloc_header state ~placement ~len ~cap =
  let header = Header.scanned ~size_words:3 ~scalar_words:2 Unmarked in
  let hdr = Runtime_state.alloc_with_header state ~placement header in
  Memory.store_64 hdr (Int64_u.of_int len);
  Memory.store_64 (Addr.add hdr 8) (Int64_u.of_int cap);
  Memory.store_addr (Addr.add hdr 16) (Addr.null ());
  hdr
;;

let alloc_buffer state ~placement ~buf_sw ~buf_pw ~buf_size =
  let header =
    Header.scanned ~size_words:buf_size ~scalar_words:buf_sw Unmarked
  in
  let buf = Runtime_state.alloc_with_header state ~placement header in
  Layout_mem.zero_ptrs (Addr.add buf (buf_sw * 8)) ~count:buf_pw;
  buf
;;

let of_slots state ~placement ~elem_layout ~frame_s ~frame_p ~item_slots ~dst_p =
  let n = Array.length item_slots in
  match buffer_words ~elem_layout ~cap:n with
  | None -> Error `Overflow
  | Some (buf_sw, buf_pw, buf_size) ->
    let hdr = alloc_header state ~placement ~len:n ~cap:n in
    (* Store [hdr] in the already-rooted [dst_p] before allocating [buf]. *)
    Memory.store_addr dst_p hdr;
    if n > 0 && buf_size > 0
    then (
      let buf = alloc_buffer state ~placement ~buf_sw ~buf_pw ~buf_size in
      let hdr = Memory.load_addr dst_p in
      Memory.store_addr (Addr.add hdr 16) buf;
      let scalar_stride = Layout.scalar_bytes elem_layout in
      let ptr_stride = Layout.ptr_words elem_layout in
      let ptr_base = Addr.add buf (buf_sw * 8) in
      for i = 0 to n - 1 do
        let (slot : Slot.t) = item_slots.(i) in
        Layout_mem.copy
          elem_layout
          ~src_s:(Addr.add frame_s slot.scalar_offset)
          ~src_p:(Addr.add frame_p (slot.ptr_index * 8))
          ~dst_s:(Addr.add buf (i * scalar_stride))
          ~dst_p:(Addr.add ptr_base (i * ptr_stride * 8))
      done);
    Ok ()
;;

let make state ~placement ~elem_layout ~len:len_64 ~val_s ~val_p ~dst_p =
  if Int64_u.compare len_64 #0L < 0
     || Int64_u.compare len_64 (Int64_u.of_int Int.max_value) > 0
  then Error `Invalid_length
  else (
    let len = Int64_u.to_int len_64 in
    match buffer_words ~elem_layout ~cap:len with
    | None -> Error `Invalid_length
    | Some (buf_sw, buf_pw, buf_size) ->
      let hdr = alloc_header state ~placement ~len ~cap:len in
      Memory.store_addr dst_p hdr;
      if len > 0 && buf_size > 0
      then (
        let buf = alloc_buffer state ~placement ~buf_sw ~buf_pw ~buf_size in
        let hdr = Memory.load_addr dst_p in
        Memory.store_addr (Addr.add hdr 16) buf;
        let scalar_stride = Layout.scalar_bytes elem_layout in
        let ptr_stride = Layout.ptr_words elem_layout in
        let ptr_base = Addr.add buf (buf_sw * 8) in
        for i = 0 to len - 1 do
          Layout_mem.copy
            elem_layout
            ~src_s:val_s
            ~src_p:val_p
            ~dst_s:(Addr.add buf (i * scalar_stride))
            ~dst_p:(Addr.add ptr_base (i * ptr_stride * 8))
        done);
      Ok ())
;;

let get ~elem_layout ~arr_p ~idx:idx_64 ~dst_s ~dst_p =
  let hdr = Memory.load_addr arr_p in
  let len = length hdr in
  if Int64_u.compare idx_64 #0L < 0
     || Int64_u.compare idx_64 (Int64_u.of_int len) >= 0
  then false
  else (
    let idx = Int64_u.to_int idx_64 in
    let cap = capacity hdr in
    let buf = data_ptr hdr in
    Layout_mem.copy
      elem_layout
      ~src_s:(elem_scalars ~elem_layout ~data_ptr:buf idx)
      ~src_p:(elem_ptrs ~elem_layout ~cap ~data_ptr:buf idx)
      ~dst_s
      ~dst_p;
    true)
;;

let set ~elem_layout ~arr_p ~idx:idx_64 ~val_s ~val_p =
  let hdr = Memory.load_addr arr_p in
  let len = length hdr in
  if Int64_u.compare idx_64 #0L < 0
     || Int64_u.compare idx_64 (Int64_u.of_int len) >= 0
  then false
  else (
    let idx = Int64_u.to_int idx_64 in
    let cap = capacity hdr in
    let buf = data_ptr hdr in
    Layout_mem.copy
      elem_layout
      ~src_s:val_s
      ~src_p:val_p
      ~dst_s:(elem_scalars ~elem_layout ~data_ptr:buf idx)
      ~dst_p:(elem_ptrs ~elem_layout ~cap ~data_ptr:buf idx);
    true)
;;

let push state ~elem_layout ~arr_p ~val_s ~val_p =
  let hdr = Memory.load_addr arr_p in
  let len = length hdr in
  let cap = capacity hdr in
  if len < cap
  then (
    let buf = data_ptr hdr in
    Layout_mem.copy
      elem_layout
      ~src_s:val_s
      ~src_p:val_p
      ~dst_s:(elem_scalars ~elem_layout ~data_ptr:buf len)
      ~dst_p:(elem_ptrs ~elem_layout ~cap ~data_ptr:buf len);
    Memory.store_64 hdr (Int64_u.of_int (len + 1));
    Ok ())
  else (
    let new_cap =
      if cap = 0 then 4 else if cap > Int.max_value / 2 then -1 else cap * 2
    in
    match buffer_words ~elem_layout ~cap:new_cap with
    | None -> Error `Overflow
    | Some (new_buf_sw, new_buf_pw, new_buf_size) ->
      if new_buf_size = 0
      then (
        Memory.store_64 hdr (Int64_u.of_int (len + 1));
        Memory.store_64 (Addr.add hdr 8) (Int64_u.of_int new_cap);
        Ok ())
      else (
        (* Growth always allocates on the GC heap: safe even for
           region-allocated headers since elements are global. [arr_p] roots
           [hdr] and its old buffer, and [val_p] roots the new element across
           [alloc_buffer]. *)
        let new_buf =
          alloc_buffer
            state
            ~placement:Heap
            ~buf_sw:new_buf_sw
            ~buf_pw:new_buf_pw
            ~buf_size:new_buf_size
        in
        let hdr = Memory.load_addr arr_p in
        let old_buf = data_ptr hdr in
        let scalar_stride = Layout.scalar_bytes elem_layout in
        let ptr_stride = Layout.ptr_words elem_layout in
        if len > 0 && scalar_stride > 0
        then Memory.copy ~src:old_buf ~dst:new_buf ~bytes:(len * scalar_stride);
        if len > 0 && ptr_stride > 0
        then (
          let old_buf_sw = buf_scalar_words ~elem_layout ~cap in
          Memory.copy
            ~src:(Addr.add old_buf (old_buf_sw * 8))
            ~dst:(Addr.add new_buf (new_buf_sw * 8))
            ~bytes:(len * ptr_stride * 8));
        Layout_mem.copy
          elem_layout
          ~src_s:val_s
          ~src_p:val_p
          ~dst_s:(Addr.add new_buf (len * scalar_stride))
          ~dst_p:(Addr.add new_buf ((new_buf_sw + (len * ptr_stride)) * 8));
        Memory.store_64 hdr (Int64_u.of_int (len + 1));
        Memory.store_64 (Addr.add hdr 8) (Int64_u.of_int new_cap);
        Memory.store_addr (Addr.add hdr 16) new_buf;
        Ok ()))
;;

let pop
  ~elem_layout
  ~(pop_plan : Compiled.Array_pop_plan.t)
  ~arr_p
  ~dst_s
  ~dst_p
  =
  let hdr = Memory.load_addr arr_p in
  let len = length hdr in
  if len = 0
  then Layout_mem.write_discriminant pop_plan.none_plan ~dst_s ~dst_p
  else (
    let new_len = len - 1 in
    let some_plan, some_payload = Option.value_exn pop_plan.some_plan in
    let cap = capacity hdr in
    let buf = data_ptr hdr in
    let elem_s = elem_scalars ~elem_layout ~data_ptr:buf new_len in
    let elem_p = elem_ptrs ~elem_layout ~cap ~data_ptr:buf new_len in
    Layout_mem.zero_plan_ptrs some_plan ~dst_p;
    Layout_mem.copy
      elem_layout
      ~src_s:elem_s
      ~src_p:elem_p
      ~dst_s:(Addr.add dst_s some_payload.scalar_offset)
      ~dst_p:(Addr.add dst_p (some_payload.ptr_index * 8));
    Layout_mem.write_plan_tag some_plan ~dst_s ~dst_p;
    Layout_mem.zero_ptrs elem_p ~count:(Layout.ptr_words elem_layout);
    Memory.store_64 hdr (Int64_u.of_int new_len))
;;

let clear ~elem_layout ~arr_p =
  let hdr = Memory.load_addr arr_p in
  let len = length hdr in
  let ptr_stride = Layout.ptr_words elem_layout in
  if len > 0 && ptr_stride > 0
  then (
    let cap = capacity hdr in
    let buf = data_ptr hdr in
    let buf_sw = buf_scalar_words ~elem_layout ~cap in
    Layout_mem.zero_ptrs (Addr.add buf (buf_sw * 8)) ~count:(len * ptr_stride));
  Memory.store_64 hdr (Int64_u.of_int 0)
;;

let copy state ~placement ~elem_layout ~arr_p ~dst_p =
  let src_hdr = Memory.load_addr arr_p in
  let len = length src_hdr in
  let buf_sw, buf_pw, buf_size =
    Option.value_exn (buffer_words ~elem_layout ~cap:len)
  in
  let dst_hdr = alloc_header state ~placement ~len ~cap:len in
  Memory.store_addr dst_p dst_hdr;
  if len > 0 && buf_size > 0
  then (
    let dst_buf = alloc_buffer state ~placement ~buf_sw ~buf_pw ~buf_size in
    let src_hdr = Memory.load_addr arr_p in
    let src_cap = capacity src_hdr in
    let src_buf = data_ptr src_hdr in
    let scalar_stride = Layout.scalar_bytes elem_layout in
    let ptr_stride = Layout.ptr_words elem_layout in
    if scalar_stride > 0
    then Memory.copy ~src:src_buf ~dst:dst_buf ~bytes:(len * scalar_stride);
    if ptr_stride > 0
    then (
      let src_sw = buf_scalar_words ~elem_layout ~cap:src_cap in
      Memory.copy
        ~src:(Addr.add src_buf (src_sw * 8))
        ~dst:(Addr.add dst_buf (buf_sw * 8))
        ~bytes:(len * ptr_stride * 8));
    let dst_hdr = Memory.load_addr dst_p in
    Memory.store_addr (Addr.add dst_hdr 16) dst_buf)
;;

let element_addr ~elem_layout ~arr_p ~idx:idx_64 =
  let hdr = Memory.load_addr arr_p in
  if Int64_u.compare idx_64 #0L < 0
     || Int64_u.compare idx_64 (Int64_u.of_int (length hdr)) >= 0
  then Addr.null ()
  else if Layout.scalar_bytes elem_layout = 0
  then hdr
  else
    elem_scalars ~elem_layout ~data_ptr:(data_ptr hdr) (Int64_u.to_int idx_64)
;;
