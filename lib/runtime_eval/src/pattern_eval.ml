open! Import
module Addr = Memory.Addr

let[@inline] slot_s frame_s (slot : Slot.t) =
  Addr.add frame_s slot.scalar_offset
;;

let[@inline] slot_p frame_p (slot : Slot.t) =
  Addr.add frame_p (slot.ptr_index * 8)
;;

let string_equal_mem addr expected =
  let len = String.length expected in
  if Header.length (Header.load addr) <> len
  then false
  else (
    let mutable i = 0 in
    let mutable eq = true in
    while i < len && eq do
      let b = Int8_u.to_int (Memory.load_8 (Addr.add addr i)) land 0xff in
      if b <> Char.to_int (String.unsafe_get expected i) then eq <- false;
      i <- i + 1
    done;
    eq)
;;

let match_lit (lit : Syntax.Lit.t) ~src_s ~src_p =
  match lit with
  | Int expected ->
    Int64_u.equal (Memory.load_64 src_s) (Int64_u.of_int64 expected)
  | Bool expected ->
    Bool.equal (Layout_mem.load_scalar_int I8 src_s <> 0) expected
  | Char expected ->
    Int.equal (Layout_mem.load_scalar_int I8 src_s) (Char.to_int expected)
  | String expected -> string_equal_mem (Memory.load_addr src_p) expected
  | Unit -> true
;;

let rec match_pattern
  ~state
  ~frame_s
  ~frame_p
  ~src_s
  ~src_p
  (pattern : Compiled.Pattern.t)
  : bool Or_error.t
  =
  match pattern with
  | Any -> Ok true
  | Never -> Ok false
  | Error loc ->
    Error (Runtime_error.to_error { Runtime_error.loc; kind = Reached_error })
  | Bind slot ->
    Layout_mem.copy
      slot.layout
      ~src_s
      ~src_p
      ~dst_s:(slot_s frame_s slot)
      ~dst_p:(slot_p frame_p slot);
    Ok true
  | Bind_variant_narrow { slot; src_discriminant; cases } ->
    let tag = Layout_mem.read_discriminant src_discriminant ~src_s ~src_p in
    let n = Array.length cases in
    let mutable i = 0 in
    let mutable found = -1 in
    while i < n && found < 0 do
      if Int.equal cases.(i).src_case tag then found <- i;
      i <- i + 1
    done;
    if found < 0
    then Ok false
    else (
      let remap = cases.(found) in
      match remap.dst_write_plan with
      | None -> Ok false
      | Some plan ->
        let dst_s = slot_s frame_s slot in
        let dst_p = slot_p frame_p slot in
        Layout_mem.zero_plan_ptrs plan ~dst_p;
        Layout_mem.copy
          remap.src_payload.layout
          ~src_s:(Addr.add src_s remap.src_payload.scalar_offset)
          ~src_p:(Addr.add src_p (remap.src_payload.ptr_index * 8))
          ~dst_s:(Addr.add dst_s remap.dst_payload.scalar_offset)
          ~dst_p:(Addr.add dst_p (remap.dst_payload.ptr_index * 8));
        Layout_mem.write_plan_tag plan ~dst_s ~dst_p;
        Ok true)
  | Lit lit -> Ok (match_lit lit ~src_s ~src_p)
  | Tuple items | Record items ->
    match_places ~state ~frame_s ~frame_p ~src_s ~src_p items
  | Array { elem_layout; items; open_ } ->
    let hdr = Memory.load_addr src_p in
    let len = Array_mem.length hdr in
    let n = Array.length items in
    if if open_ then len < n else len <> n
    then Ok false
    else if n = 0
    then Ok true
    else (
      let cap = Array_mem.capacity hdr in
      let data_ptr = Array_mem.data_ptr hdr in
      let rec loop i =
        if i >= n
        then Ok true
        else (
          let elem_s = Array_mem.elem_scalars ~elem_layout ~data_ptr i in
          let elem_p = Array_mem.elem_ptrs ~elem_layout ~cap ~data_ptr i in
          match
            match_pattern
              ~state
              ~frame_s
              ~frame_p
              ~src_s:elem_s
              ~src_p:elem_p
              items.(i)
          with
          | Ok true -> loop (i + 1)
          | (Ok false | Error _) as result -> result)
      in
      loop 0)
  | Deref { content_layout; inner } ->
    let blk = Memory.load_addr src_p in
    match_pattern
      ~state
      ~frame_s
      ~frame_p
      ~src_s:blk
      ~src_p:(Layout_mem.block_ptrs content_layout blk)
      inner
  | Construct { discriminant; case; args } ->
    let tag = Layout_mem.read_discriminant discriminant ~src_s ~src_p in
    if Int.equal tag case
    then match_places ~state ~frame_s ~frame_p ~src_s ~src_p args
    else Ok false
  | Construct_exn { name; payload_layout; args } ->
    let blk = Memory.load_addr src_p in
    let id = Runtime_objects.exn_id blk in
    let desc =
      Runtime_objects.Exn_table.find (Runtime_state.exn_table state) id
    in
    if not (Canonical_name.equal desc.name name)
    then Ok false
    else (
      let p_s = Runtime_objects.exn_payload_scalars blk in
      let p_p = Runtime_objects.exn_payload_ptrs payload_layout blk in
      match_places ~state ~frame_s ~frame_p ~src_s:p_s ~src_p:p_p args)
  | Poly_record_rest { fields; rest_slot; rest_copy } ->
    (match match_places ~state ~frame_s ~frame_p ~src_s ~src_p fields with
     | Ok true ->
       let rest_s = slot_s frame_s rest_slot in
       let rest_p = slot_p frame_p rest_slot in
       for i = 0 to Array.length rest_copy - 1 do
         let src_place, dst_place = rest_copy.(i) in
         Layout_mem.copy
           src_place.layout
           ~src_s:(Addr.add src_s src_place.scalar_offset)
           ~src_p:(Addr.add src_p (src_place.ptr_index * 8))
           ~dst_s:(Addr.add rest_s dst_place.scalar_offset)
           ~dst_p:(Addr.add rest_p (dst_place.ptr_index * 8))
       done;
       Ok true
     | (Ok false | Error _) as result -> result)
  | Or (left, right) ->
    (match match_pattern ~state ~frame_s ~frame_p ~src_s ~src_p left with
     | Ok true -> Ok true
     | Ok false -> match_pattern ~state ~frame_s ~frame_p ~src_s ~src_p right
     | Error _ as error -> error)

and match_places ~state ~frame_s ~frame_p ~src_s ~src_p items =
  let n = Array.length items in
  let rec loop i =
    if i >= n
    then Ok true
    else (
      let (place : Layout.Place.t), sub = items.(i) in
      match
        match_pattern
          ~state
          ~frame_s
          ~frame_p
          ~src_s:(Addr.add src_s place.scalar_offset)
          ~src_p:(Addr.add src_p (place.ptr_index * 8))
          sub
      with
      | Ok true -> loop (i + 1)
      | (Ok false | Error _) as result -> result)
  in
  loop 0
;;
