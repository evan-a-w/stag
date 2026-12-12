open! Import
module Addr = Memory.Addr
module Layout_table = Hashtbl.Make_plain (Layout)

type t =
  { rt : Rt.t
  ; root_table : Root_table.t
  ; exn_table : Runtime_objects.Exn_table.t
  ; partial_table : Runtime_objects.Partial_table.t
  ; static_strings : Nativeint.t String.Table.t
  ; layout_headers : Int64.t Layout_table.t
  ; frame_descs : Int64.t Frame_layout.Table.t
  ; array_descs : Nativeint.t Layout_table.t
  ; mutable allocated_globals : Rt.Global.t list
  ; mutable global_count : int
  ; mutable removed_globals : int
  ; mutable fn_owner : Compiled.Fn_id.t -> Run_owner.t option
  ; mutable destroyed : bool
  }

let destroy t =
  if not t.destroyed
  then (
    t.destroyed <- true;
    Root_table.drain_deferred t.root_table;
    List.iter t.allocated_globals ~f:(fun g ->
      if not (Rt.Global.removed g) then Rt.remove_global t.rt g);
    t.allocated_globals <- [];
    Hashtbl.clear t.static_strings;
    Hashtbl.clear t.layout_headers;
    Hashtbl.clear t.frame_descs;
    Hashtbl.clear t.array_descs;
    Root_table.destroy t.root_table;
    Rt.destroy t.rt)
;;

let create ?(gc_config = Rt.Gc_config.default) () =
  let rt = Rt.create ~gc_config () in
  let root_table = Root_table.create rt in
  let t =
    { rt
    ; root_table
    ; exn_table = Runtime_objects.Exn_table.create ()
    ; partial_table = Runtime_objects.Partial_table.create ()
    ; static_strings = String.Table.create ()
    ; layout_headers = Layout_table.create ()
    ; frame_descs = Frame_layout.Table.create ()
    ; array_descs = Layout_table.create ()
    ; allocated_globals = []
    ; global_count = 0
    ; removed_globals = 0
    ; fn_owner = (fun _ -> None)
    ; destroyed = false
    }
  in
  Stdlib.Gc.finalise destroy t;
  t
;;

let rt t = t.rt
let root_table t = t.root_table
let exn_table t = t.exn_table
let partial_table t = t.partial_table
let check_invariants t = Rt.check_invariants t.rt

let collect t =
  Root_table.drain_deferred t.root_table;
  Rt.gc_collect t.rt
;;

let header_of_words_and_bitmap t ~size_words ~ptr_bitmap =
  let key : Frame_layout.t = { bytes = size_words * 8; ptr_bitmap } in
  match Hashtbl.find t.frame_descs key with
  | Some bits -> Header.of_int64 (Int64_u.of_int64 bits)
  | None ->
    let hdr =
      if Bitmap.is_empty ptr_bitmap
      then Header.bytes ~length:(size_words * 8) Unmarked
      else if Bitmap.is_all_ones ptr_bitmap ~size_words
      then Header.ptr_only ~size_words Unmarked
      else if Bitmap.fits_inline ptr_bitmap ~size_words
      then
        Header.inline_bitmap
          ~size_words
          ~bitmap:(Int64_u.of_int64 (Bitmap.inline_bits ptr_bitmap))
          Unmarked
      else (
        let desc = Rt.alloc_type_desc t.rt ~size_words ~ptr_bitmap in
        Header.desc_fixed ~desc Unmarked)
    in
    Hashtbl.add_exn
      t.frame_descs
      ~key
      ~data:(Int64_u.to_int64 (Header.to_int64 hdr));
    hdr
;;

let header_of_layout t layout =
  match Hashtbl.find t.layout_headers layout with
  | Some bits -> Header.of_int64 (Int64_u.of_int64 bits)
  | None ->
    let hdr = Rt.header_of_layout t.rt layout Unmarked in
    Hashtbl.add_exn
      t.layout_headers
      ~key:layout
      ~data:(Int64_u.to_int64 (Header.to_int64 hdr));
    hdr
;;

let frame_desc_of_layout t (fl : Frame_layout.t) =
  header_of_words_and_bitmap
    t
    ~size_words:(Frame_layout.size_words fl)
    ~ptr_bitmap:fl.ptr_bitmap
;;

let array_desc_of_layout t elem_layout =
  match Hashtbl.find t.array_descs elem_layout with
  | Some word -> Addr.of_word (Nativeint_u.of_nativeint word)
  | None ->
    let desc =
      Rt.alloc_array_desc
        t.rt
        ~elem_bytes:(Layout.bytes elem_layout)
        ~elem_bitmap:(Layout.ptr_bitmap elem_layout)
    in
    Hashtbl.add_exn
      t.array_descs
      ~key:elem_layout
      ~data:(Nativeint_u.to_nativeint (Addr.to_word desc));
    desc
;;

let alloc_heap_block t layout =
  Root_table.drain_deferred t.root_table;
  Rt.gc_alloc t.rt (header_of_layout t layout)
;;

let alloc_region_block t layout =
  Rt.region_alloc t.rt (header_of_layout t layout)
;;

let alloc_with_header t ~(placement : Compiled.Placement.t) header =
  match placement with
  | Heap ->
    Root_table.drain_deferred t.root_table;
    Rt.gc_alloc t.rt header
  | Region | Caller_region -> Rt.region_alloc t.rt header
;;

let alloc_array_block t ~(placement : Compiled.Placement.t) ~desc ~capacity =
  match placement with
  | Heap ->
    Root_table.drain_deferred t.root_table;
    Rt.gc_alloc_array t.rt ~desc ~capacity
  | Region | Caller_region -> Rt.region_alloc_array t.rt ~desc ~capacity
;;

let alloc_block t ~placement layout =
  alloc_with_header t ~placement (header_of_layout t layout)
;;

let set_fn_owner t f = t.fn_owner <- f

(* A closure or partial application of a run's function holds the run's owner in
   a pointer word after its payload. *)
let store_owner t fn_id addr ~words =
  match t.fn_owner fn_id with
  | None -> ()
  | Some owner ->
    Memory.store_addr (Addr.add addr (words * 8)) (Run_owner.handle owner)
;;

let alloc_closure_block t ~placement ~fn_id ~env_layout =
  let env_words = Layout_mem.round_up_word (Layout.bytes env_layout) / 8 in
  let has_owner = Option.is_some (t.fn_owner fn_id) in
  let size_words = 1 + env_words + if has_owner then 1 else 0 in
  let shifted = Bitmap.shift (Layout.ptr_bitmap env_layout) ~words:1 in
  let ptr_bitmap =
    if has_owner
    then Bitmap.union shifted (Bitmap.single (1 + env_words))
    else shifted
  in
  let header = header_of_words_and_bitmap t ~size_words ~ptr_bitmap in
  let addr = alloc_with_header t ~placement header in
  Memory.store_64 addr (Int64_u.of_int (Compiled.Fn_id.to_int fn_id));
  store_owner t fn_id addr ~words:(1 + env_words);
  addr
;;

let alloc_immortal_closure_block t ~fn_id =
  let header = Header.bytes ~length:8 Immortal in
  let addr = Rt.static_alloc t.rt header in
  Memory.store_64 addr (Int64_u.of_int (Compiled.Fn_id.to_int fn_id));
  addr
;;

let alloc_partial_block t ~placement (desc : Runtime_objects.Partial_desc.t) =
  let payload_words = Frame_layout.size_words desc.payload_layout in
  let has_owner = Option.is_some (t.fn_owner desc.fn_id) in
  let size_words = 1 + payload_words + if has_owner then 1 else 0 in
  let shifted = Bitmap.shift desc.payload_layout.ptr_bitmap ~words:1 in
  let ptr_bitmap =
    if has_owner
    then Bitmap.union shifted (Bitmap.single (1 + payload_words))
    else shifted
  in
  let header = header_of_words_and_bitmap t ~size_words ~ptr_bitmap in
  let addr = alloc_with_header t ~placement header in
  Memory.store_64
    addr
    (Int64_u.of_int (Runtime_objects.Partial_desc.tag_word desc));
  store_owner t desc.fn_id addr ~words:(1 + payload_words);
  addr
;;

let alloc_intrinsic_partial_block
  t
  ~placement
  (desc : Runtime_objects.Intrinsic_partial_desc.t)
  =
  let payload_words = Frame_layout.size_words desc.payload_layout in
  let size_words = 1 + payload_words in
  let ptr_bitmap = Bitmap.shift desc.payload_layout.ptr_bitmap ~words:1 in
  let header = header_of_words_and_bitmap t ~size_words ~ptr_bitmap in
  let addr = alloc_with_header t ~placement header in
  Memory.store_64
    addr
    (Int64_u.of_int (Runtime_objects.Intrinsic_partial_desc.tag_word desc));
  addr
;;

let alloc_exn_block t ~exn_id ~payload_layout =
  let payload_words =
    Layout_mem.round_up_word (Layout.bytes payload_layout) / 8
  in
  let size_words = 1 + payload_words in
  let ptr_bitmap = Bitmap.shift (Layout.ptr_bitmap payload_layout) ~words:1 in
  let header = header_of_words_and_bitmap t ~size_words ~ptr_bitmap in
  Root_table.drain_deferred t.root_table;
  let addr = Rt.gc_alloc t.rt header in
  Memory.store_64 addr (Int64_u.of_int exn_id);
  addr
;;

let write_string_bytes s ~dst =
  Layout_mem.write_bytes (Bytes.unsafe_of_string_promise_no_mutation s) ~dst
;;

let alloc_string t s =
  let len = String.length s in
  if len = 0
  then Rt.empty_bytes ()
  else (
    Root_table.drain_deferred t.root_table;
    let addr = Rt.gc_alloc t.rt (Header.bytes ~length:len Unmarked) in
    write_string_bytes s ~dst:addr;
    addr)
;;

let alloc_static_string t s =
  let len = String.length s in
  if len = 0
  then Rt.empty_bytes ()
  else (
    match Hashtbl.find t.static_strings s with
    | Some word -> Addr.of_word (Nativeint_u.of_nativeint word)
    | None ->
      let addr = Rt.static_alloc t.rt (Header.bytes ~length:len Immortal) in
      write_string_bytes s ~dst:addr;
      Hashtbl.add_exn
        t.static_strings
        ~key:s
        ~data:(Nativeint_u.to_nativeint (Addr.to_word addr));
      addr)
;;

let read_string addr =
  let len = Header.length (Header.load addr) in
  if len = 0
  then ""
  else
    Bytes.unsafe_to_string
      ~no_mutation_while_string_reachable:(Layout_mem.read_bytes addr ~len)
;;

let alloc_handle t kind payload =
  Root_table.drain_deferred t.root_table;
  Rt.alloc_handle t.rt kind payload
;;

let get_handle t kind addr = Rt.get_handle t.rt kind addr

let alloc_global t layout =
  let g = Rt.alloc_global t.rt layout in
  t.allocated_globals <- g :: t.allocated_globals;
  t.global_count <- t.global_count + 1;
  g
;;

let free_global t g =
  if not t.destroyed
  then (
    Rt.remove_global t.rt g;
    t.removed_globals <- t.removed_globals + 1;
    if t.removed_globals * 2 > t.global_count
    then (
      t.allocated_globals
      <- List.filter t.allocated_globals ~f:(fun g -> not (Rt.Global.removed g));
      t.global_count <- t.global_count - t.removed_globals;
      t.removed_globals <- 0))
;;

let register_root t ptrs = Root_table.register t.root_table ptrs

let unregister_root t id =
  if not t.destroyed then Root_table.unregister t.root_table id
;;

let defer_unregister_root t id =
  if not t.destroyed then Root_table.defer_unregister t.root_table id
;;

let with_temp_value t layout ~f =
  let desc = header_of_layout t layout in
  let addr = Rt.shadow_push_frame t.rt ~desc in
  Exn.protect
    ~f:(fun () -> f ~addr)
    ~finally:(fun () -> Rt.shadow_pop_frame t.rt)
;;

let with_snapshot t (snapshot : Runtime_objects.Value_snapshot.t) ~f =
  with_temp_value t snapshot.layout ~f:(fun ~addr ->
    Runtime_objects.Value_snapshot.write_to_memory snapshot ~dst:addr;
    f ~addr)
;;
