open! Import
module Addr = Memory.Addr

let[@inline] slot_addr frame (slot : Slot.t) = Addr.add frame slot.offset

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

let match_lit (lit : Syntax.Lit.t) ~src =
  match lit with
  | Int expected ->
    Int64_u.equal (Memory.load_64 src) (Int64_u.of_int64 expected)
  | Bool expected ->
    Bool.equal (Layout_mem.load_scalar_int I8 src <> 0) expected
  | Char expected ->
    Int.equal (Layout_mem.load_scalar_int I8 src) (Char.to_int expected)
  | String expected -> string_equal_mem (Memory.load_addr src) expected
  | Unit -> true
;;

let rec match_pattern
  ~state
  ~frame
  ~env
  ~load_global_ptr
  ~load_global_i64
  ~src
  (pattern : Compiled.Pattern.t)
  : bool Or_error.t
  =
  let sub =
    match_pattern ~state ~frame ~env ~load_global_ptr ~load_global_i64
  in
  let places =
    match_places ~state ~frame ~env ~load_global_ptr ~load_global_i64
  in
  match pattern with
  | Any -> Ok true
  | Never -> Ok false
  | Error loc ->
    Error (Runtime_error.to_error { Runtime_error.loc; kind = Reached_error })
  | Bind slot ->
    Layout_mem.copy slot.layout ~src ~dst:(slot_addr frame slot);
    Ok true
  | Bind_variant_narrow { slot; src_discriminant; cases } ->
    let tag = Layout_mem.read_discriminant src_discriminant ~src in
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
        let dst = slot_addr frame slot in
        Layout_mem.zero_plan_ptrs plan ~dst;
        Layout_mem.copy
          remap.src_payload.layout
          ~src:(Addr.add src remap.src_payload.offset)
          ~dst:(Addr.add dst remap.dst_payload.offset);
        Layout_mem.write_plan_tag plan ~dst;
        Ok true)
  | Lit lit -> Ok (match_lit lit ~src)
  | Tuple items | Record items -> places ~src items
  | Array { elem_layout; items; open_ } ->
    let hdr = Memory.load_addr src in
    let len = Array_mem.length hdr in
    let n = Array.length items in
    if if open_ then len < n else len <> n
    then Ok false
    else if n = 0
    then Ok true
    else (
      let buf = Array_mem.data_ptr hdr in
      let rec loop i =
        if i >= n
        then Ok true
        else (
          let elem = Array_mem.elem_addr ~elem_layout ~buf i in
          match sub ~src:elem items.(i) with
          | Ok true -> loop (i + 1)
          | (Ok false | Error _) as result -> result)
      in
      loop 0)
  | Deref { content_layout = _; inner } ->
    let blk = Memory.load_addr src in
    sub ~src:blk inner
  | Construct { discriminant; case; args } ->
    let tag = Layout_mem.read_discriminant discriminant ~src in
    if Int.equal tag case then places ~src args else Ok false
  | Construct_exn { name; payload_layout = _; args } ->
    let blk = Memory.load_addr src in
    let id = Runtime_objects.exn_id blk in
    if Runtime_objects.is_generative_exn_id id
    then Ok false
    else (
      let desc =
        Runtime_objects.Exn_table.find (Runtime_state.exn_table state) id
      in
      if not (Canonical_name.equal desc.name name)
      then Ok false
      else places ~src:(Runtime_objects.exn_payload blk) args)
  | Dynamic_exception { tag; payload_layout = _; args } ->
    let expected_tag_id =
      match tag with
      | Local (Local slot) ->
        Int64_u.to_int (Memory.load_64 (slot_addr frame slot))
      | Local (Outer_capture cap_place) ->
        Int64_u.to_int (Memory.load_64 (Addr.add env cap_place.offset))
      | Local (Global { id; loc }) -> load_global_i64 id ~loc
      | Package_slot { pkg; place } ->
        let pkg_blk =
          match pkg with
          | Local slot -> Memory.load_addr (slot_addr frame slot)
          | Outer_capture cap_place ->
            Memory.load_addr (Addr.add env cap_place.offset)
          | Global { id; loc } -> load_global_ptr id ~loc
        in
        Int64_u.to_int (Memory.load_64 (Addr.add pkg_blk place.offset))
    in
    let blk = Memory.load_addr src in
    let actual_id = Runtime_objects.exn_id blk in
    let matched =
      if Runtime_objects.is_generative_exn_id expected_tag_id
         || Runtime_objects.is_generative_exn_id actual_id
      then Int.equal actual_id expected_tag_id
      else (
        let exn_table = Runtime_state.exn_table state in
        let expected_name =
          (Runtime_objects.Exn_table.find exn_table expected_tag_id).name
        in
        let actual_name =
          (Runtime_objects.Exn_table.find exn_table actual_id).name
        in
        Canonical_name.equal actual_name expected_name)
    in
    if not matched
    then Ok false
    else places ~src:(Runtime_objects.exn_payload blk) args
  | Poly_record_rest { fields; rest_slot; rest_copy } ->
    (match places ~src fields with
     | Ok true ->
       let rest = slot_addr frame rest_slot in
       for i = 0 to Array.length rest_copy - 1 do
         let src_place, dst_place = rest_copy.(i) in
         Layout_mem.copy
           src_place.layout
           ~src:(Addr.add src src_place.offset)
           ~dst:(Addr.add rest dst_place.offset)
       done;
       Ok true
     | (Ok false | Error _) as result -> result)
  | Or (left, right) ->
    (match sub ~src left with
     | Ok true -> Ok true
     | Ok false -> sub ~src right
     | Error _ as error -> error)

and match_places ~state ~frame ~env ~load_global_ptr ~load_global_i64 ~src items
  =
  let n = Array.length items in
  let rec loop i =
    if i >= n
    then Ok true
    else (
      let (place : Layout.Place.t), sub_pat = items.(i) in
      match
        match_pattern
          ~state
          ~frame
          ~env
          ~load_global_ptr
          ~load_global_i64
          ~src:(Addr.add src place.offset)
          sub_pat
      with
      | Ok true -> loop (i + 1)
      | (Ok false | Error _) as result -> result)
  in
  loop 0
;;
