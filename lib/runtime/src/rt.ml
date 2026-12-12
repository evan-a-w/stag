open! Import
module Addr = Memory.Addr

let[@cold] fail sexp = raise (Error.to_exn (Error.create_s sexp))

type raw

module Gc_config = struct
  type t =
    { space_overhead : int
    ; min_words : int
    }
  [@@deriving sexp_of]

  let default = { space_overhead = 120; min_words = 32768 }
end

module Gc_stats = struct
  type t =
    { collections : int
    ; marked_blocks : int
    ; marked_words : int
    ; freed_blocks : int
    ; freed_words : int
    ; live_words : int
    }
  [@@deriving sexp_of]
end

module Region_mark = struct
  type t = int

  let[@inline] [@zero_alloc] equal a b = Int.(a = b)

  let sexp_of_t t =
    let depth = t land ((1 lsl 24) - 1) in
    let generation = t lsr 24 in
    [%sexp { depth : int; generation : int }]
  ;;
end

module Global = struct
  type t =
    { layout : Layout.t
    ; addr : Addr.t
    ; mutable removed : bool
    }

  let layout t = t.layout
  let[@inline] [@zero_alloc] addr t = t.addr
  let removed t = t.removed
end

module Handle_ref = struct
  type t =
    { addr : Addr.t
    ; id : int
    }

  let addr t = t.addr
  let id t = t.id
  let sexp_of_t t = [%sexp (t.id : int)]
end

module Handle_entry = struct
  type t =
    | T :
        { kind : 'a Handle_kind.t
        ; payload : 'a
        ; addr : Addr.t
        }
        -> t
end

type t =
  { raw : raw
  ; handles : Handle_entry.t Int.Table.t
  ; mutable next_handle_id : int
  ; mutable destroyed : bool
  }

external create_raw : unit -> raw = "stag_rt_ocaml_create"
external destroy_raw : raw -> unit = "stag_rt_ocaml_destroy" [@@noalloc]

external empty_block_raw
  :  unit
  -> (Nativeint_u.t[@unboxed])
  = "stag_rt_ocaml_empty_block_bc" "stag_rt_ocaml_empty_block"
[@@noalloc]

external empty_bytes_raw
  :  unit
  -> (Nativeint_u.t[@unboxed])
  = "stag_rt_ocaml_empty_bytes_bc" "stag_rt_ocaml_empty_bytes"
[@@noalloc]

external initial_quote_stamp : unit -> int = "stag_rt_ocaml_initial_quote_stamp"
[@@noalloc]

let initial_quote_stamp = initial_quote_stamp ()

external set_gc_config_raw
  :  raw
  -> int
  -> int
  -> unit
  = "stag_rt_ocaml_set_gc_config"
[@@noalloc]

external gc_alloc_raw
  :  raw
  -> (Int64_u.t[@unboxed])
  -> (Nativeint_u.t[@unboxed])
  = "stag_rt_ocaml_gc_alloc_bc" "stag_rt_ocaml_gc_alloc"
[@@noalloc]

external gc_alloc_array_raw
  :  raw
  -> (Nativeint_u.t[@unboxed])
  -> int
  -> (Nativeint_u.t[@unboxed])
  = "stag_rt_ocaml_gc_alloc_array_bc" "stag_rt_ocaml_gc_alloc_array"
[@@noalloc]

external intern_type_desc_raw
  :  raw
  -> int
  -> int
  -> int64 array
  -> nativeint
  = "stag_rt_ocaml_intern_type_desc"

external intern_array_desc_raw
  :  raw
  -> int
  -> int
  -> int64 array
  -> nativeint
  = "stag_rt_ocaml_intern_array_desc"

external gc_collect_raw : raw -> unit = "stag_rt_ocaml_gc_collect" [@@noalloc]
external gc_stats_raw : raw -> Gc_stats.t = "stag_rt_ocaml_gc_stats"

external gc_collections_raw : raw -> int = "stag_rt_ocaml_gc_collections"
[@@noalloc]

external gc_check_invariants_raw
  :  raw
  -> string option
  = "stag_rt_ocaml_gc_check_invariants"

external heap_block_start_raw
  :  raw
  -> (Nativeint_u.t[@unboxed])
  -> (Nativeint_u.t[@unboxed])
  = "stag_rt_ocaml_heap_block_start_bc" "stag_rt_ocaml_heap_block_start"
[@@noalloc]

external heap_owns_raw
  :  raw
  -> (Nativeint_u.t[@unboxed])
  -> bool
  = "stag_rt_ocaml_heap_owns_bc" "stag_rt_ocaml_heap_owns"
[@@noalloc]

external heap_is_live_raw
  :  raw
  -> (Nativeint_u.t[@unboxed])
  -> bool
  = "stag_rt_ocaml_heap_is_live_bc" "stag_rt_ocaml_heap_is_live"
[@@noalloc]

external heap_live_words_raw : raw -> int = "stag_rt_ocaml_heap_live_words"
[@@noalloc]

external heap_live_blocks_raw : raw -> int = "stag_rt_ocaml_heap_live_blocks"
[@@noalloc]

external freed_handles_count_raw
  :  raw
  -> int
  = "stag_rt_ocaml_freed_handles_count"
[@@noalloc]

external drain_freed_handles_raw
  :  raw
  -> (int * nativeint) array
  = "stag_rt_ocaml_drain_freed_handles"

external static_alloc_raw
  :  raw
  -> (Int64_u.t[@unboxed])
  -> (Nativeint_u.t[@unboxed])
  = "stag_rt_ocaml_static_alloc_bc" "stag_rt_ocaml_static_alloc"
[@@noalloc]

external static_owns_raw
  :  raw
  -> (Nativeint_u.t[@unboxed])
  -> bool
  = "stag_rt_ocaml_static_owns_bc" "stag_rt_ocaml_static_owns"
[@@noalloc]

external register_global_roots_desc_raw
  :  raw
  -> (Nativeint_u.t[@unboxed])
  -> (Int64_u.t[@unboxed])
  -> unit
  = "stag_rt_ocaml_register_global_roots_desc_bc"
    "stag_rt_ocaml_register_global_roots_desc"
[@@noalloc]

external unregister_global_roots_desc_raw
  :  raw
  -> (Nativeint_u.t[@unboxed])
  -> unit
  = "stag_rt_ocaml_unregister_global_roots_desc_bc"
    "stag_rt_ocaml_unregister_global_roots_desc"
[@@noalloc]

external register_global_roots_raw
  :  raw
  -> (Nativeint_u.t[@unboxed])
  -> int
  -> unit
  = "stag_rt_ocaml_register_global_roots_bc"
    "stag_rt_ocaml_register_global_roots"
[@@noalloc]

external unregister_global_roots_raw
  :  raw
  -> (Nativeint_u.t[@unboxed])
  -> unit
  = "stag_rt_ocaml_unregister_global_roots_bc"
    "stag_rt_ocaml_unregister_global_roots"
[@@noalloc]

external region_enter_raw : raw -> int = "stag_rt_ocaml_region_enter"
[@@noalloc]

external region_exit_raw : raw -> int -> unit = "stag_rt_ocaml_region_exit"
[@@noalloc]

external region_mark_is_live_raw
  :  raw
  -> int
  -> bool
  = "stag_rt_ocaml_region_mark_is_live"
[@@noalloc]

external region_alloc_raw
  :  raw
  -> (Int64_u.t[@unboxed])
  -> (Nativeint_u.t[@unboxed])
  = "stag_rt_ocaml_region_alloc_bc" "stag_rt_ocaml_region_alloc"
[@@noalloc]

external region_alloc_array_raw
  :  raw
  -> (Nativeint_u.t[@unboxed])
  -> int
  -> (Nativeint_u.t[@unboxed])
  = "stag_rt_ocaml_region_alloc_array_bc" "stag_rt_ocaml_region_alloc_array"
[@@noalloc]

external data_stack_contains_raw
  :  raw
  -> (Nativeint_u.t[@unboxed])
  -> bool
  = "stag_rt_ocaml_data_stack_contains_bc" "stag_rt_ocaml_data_stack_contains"
[@@noalloc]

external data_stack_live_contains_raw
  :  raw
  -> (Nativeint_u.t[@unboxed])
  -> bool
  = "stag_rt_ocaml_data_stack_live_contains_bc"
    "stag_rt_ocaml_data_stack_live_contains"
[@@noalloc]

external clear_dead_region_ptrs_raw
  :  raw
  -> (Nativeint_u.t[@unboxed])
  -> int
  -> unit
  = "stag_rt_ocaml_clear_dead_region_ptrs_bc"
    "stag_rt_ocaml_clear_dead_region_ptrs"
[@@noalloc]

external clear_dead_region_ptrs_frame_raw
  :  raw
  -> (Nativeint_u.t[@unboxed])
  -> (Int64_u.t[@unboxed])
  -> unit
  = "stag_rt_ocaml_clear_dead_region_ptrs_frame_bc"
    "stag_rt_ocaml_clear_dead_region_ptrs_frame"
[@@noalloc]

external data_stack_depth_raw : raw -> int = "stag_rt_ocaml_data_stack_depth"
[@@noalloc]

external data_stack_segment_count_raw
  :  raw
  -> int
  = "stag_rt_ocaml_data_stack_segment_count"
[@@noalloc]

external shadow_push_frame_raw
  :  raw
  -> (Int64_u.t[@unboxed])
  -> (Nativeint_u.t[@unboxed])
  = "stag_rt_ocaml_shadow_push_frame_bc" "stag_rt_ocaml_shadow_push_frame"
[@@noalloc]

external shadow_push_raw
  :  raw
  -> int
  -> (Nativeint_u.t[@unboxed])
  = "stag_rt_ocaml_shadow_push_bc" "stag_rt_ocaml_shadow_push"
[@@noalloc]

external shadow_pop_raw : raw -> int -> unit = "stag_rt_ocaml_shadow_pop"
[@@noalloc]

external shadow_pop_frame_raw : raw -> unit = "stag_rt_ocaml_shadow_pop_frame"
[@@noalloc]

external shadow_depth_raw : raw -> int = "stag_rt_ocaml_shadow_depth"
[@@noalloc]

external shadow_slot_count_raw : raw -> int = "stag_rt_ocaml_shadow_slot_count"
[@@noalloc]

external shadow_top_slots_raw : raw -> int = "stag_rt_ocaml_shadow_top_slots"
[@@noalloc]

external shadow_get_raw
  :  raw
  -> int
  -> (Nativeint_u.t[@unboxed])
  = "stag_rt_ocaml_shadow_get_bc" "stag_rt_ocaml_shadow_get"
[@@noalloc]

external shadow_set_raw
  :  raw
  -> int
  -> (Nativeint_u.t[@unboxed])
  -> unit
  = "stag_rt_ocaml_shadow_set_bc" "stag_rt_ocaml_shadow_set"
[@@noalloc]

external root_slot_push_raw
  :  raw
  -> (Nativeint_u.t[@unboxed])
  -> int
  = "stag_rt_ocaml_root_slot_push_bc" "stag_rt_ocaml_root_slot_push"
[@@noalloc]

external root_slot_pop_raw : raw -> unit = "stag_rt_ocaml_root_slot_pop"
[@@noalloc]

external root_slot_get_raw
  :  raw
  -> int
  -> (Nativeint_u.t[@unboxed])
  = "stag_rt_ocaml_root_slot_get_bc" "stag_rt_ocaml_root_slot_get"
[@@noalloc]

external root_slot_set_raw
  :  raw
  -> int
  -> (Nativeint_u.t[@unboxed])
  -> unit
  = "stag_rt_ocaml_root_slot_set_bc" "stag_rt_ocaml_root_slot_set"
[@@noalloc]

external root_slot_count_raw : raw -> int = "stag_rt_ocaml_root_slot_count"
[@@noalloc]

external heap_blocks_raw : raw -> nativeint array = "stag_rt_ocaml_heap_blocks"

external data_stack_blocks_raw
  :  raw
  -> nativeint array
  = "stag_rt_ocaml_data_stack_blocks"

external static_blocks_raw
  :  raw
  -> nativeint array
  = "stag_rt_ocaml_static_blocks"

external mark_stack_capacity_raw
  :  raw
  -> int
  = "stag_rt_ocaml_gc_mark_stack_capacity"
[@@noalloc]

let[@inline] [@zero_alloc] check_live t ~name =
  if t.destroyed then fail [%message "Rt: destroyed" (name : string)]
;;

let[@cold] drain_freed_handles_slow t =
  let freed = drain_freed_handles_raw t.raw in
  for i = 0 to Array.length freed - 1 do
    let id, block_raw = freed.(i) in
    let freed_block = Addr.of_word (Nativeint_u.of_nativeint block_raw) in
    match Hashtbl.find t.handles id with
    | Some (Handle_entry.T entry) when Addr.equal entry.addr freed_block ->
      Hashtbl.remove t.handles id;
      Handle_kind.on_free entry.kind entry.payload
    | Some _ | None -> ()
  done
;;

let[@inline] drain_freed_handles t =
  if Int.(freed_handles_count_raw t.raw > 0) then drain_freed_handles_slow t
;;

let set_gc_config t ({ space_overhead; min_words } : Gc_config.t) =
  check_live t ~name:"set_gc_config";
  if space_overhead < 0 || min_words < 0
  then
    fail
      [%message
        "Rt.set_gc_config: negative parameter"
          (space_overhead : int)
          (min_words : int)];
  set_gc_config_raw t.raw space_overhead min_words
;;

let create ?(gc_config = Gc_config.default) () =
  let raw = create_raw () in
  let t =
    { raw
    ; handles = Int.Table.create ()
    ; next_handle_id = 0
    ; destroyed = false
    }
  in
  set_gc_config t gc_config;
  t
;;

let destroy t =
  if not t.destroyed
  then (
    t.destroyed <- true;
    destroy_raw t.raw;
    Hashtbl.clear t.handles)
;;

let[@inline] [@zero_alloc] is_destroyed t = t.destroyed
let[@inline] [@zero_alloc] empty_block () = Addr.of_word (empty_block_raw ())
let[@inline] [@zero_alloc] empty_bytes () = Addr.of_word (empty_bytes_raw ())

let alloc_type_desc t ~size_words ~ptr_bitmap =
  check_live t ~name:"alloc_type_desc";
  let ptrdata_words = Bitmap.ptrdata_words ptr_bitmap in
  if size_words < 0 || size_words > Header.max_size_words
  then fail [%message "Rt.alloc_type_desc: size_words" (size_words : int)];
  if ptrdata_words > size_words
  then
    fail
      [%message
        "Rt.alloc_type_desc: ptrdata_words > size_words"
          (ptrdata_words : int)
          (size_words : int)];
  let words = Bitmap.to_words ptr_bitmap in
  Addr.of_word
    (Nativeint_u.of_nativeint
       (intern_type_desc_raw t.raw size_words ptrdata_words words))
;;

let alloc_array_desc t ~elem_bytes ~elem_bitmap =
  check_live t ~name:"alloc_array_desc";
  let elem_ptrdata_words = Bitmap.ptrdata_words elem_bitmap in
  if elem_bytes < 0 || elem_bytes > Header.max_size_words
  then fail [%message "Rt.alloc_array_desc: elem_bytes" (elem_bytes : int)];
  if elem_ptrdata_words > 0
     && (elem_bytes % 8 <> 0 || elem_ptrdata_words * 8 > elem_bytes)
  then
    fail
      [%message
        "Rt.alloc_array_desc: invalid elem_bytes for pointer bitmap"
          (elem_bytes : int)
          (elem_ptrdata_words : int)];
  let words = Bitmap.to_words elem_bitmap in
  Addr.of_word
    (Nativeint_u.of_nativeint
       (intern_array_desc_raw t.raw elem_bytes elem_ptrdata_words words))
;;

let header_of_layout t layout color =
  Block.header
    (Block.fixed layout)
    ~length:0
    ~alloc_type_desc:(alloc_type_desc t)
    ~alloc_array_desc:(alloc_array_desc t)
    color
;;

let[@inline] [@zero_alloc] check_fixed_alloc_kind ~name header =
  match Header.kind header with
  | Free -> fail [%message name "a Free header" (header : Header.t)]
  | Handle -> fail [%message name "a Handle header" (header : Header.t)]
  | Desc_array ->
    fail
      [%message name "use array allocator for Desc_array" (header : Header.t)]
  | Ptr_only | Bytes | Inline_bitmap | Desc_fixed -> ()
;;

let gc_alloc t header =
  check_live t ~name:"gc_alloc";
  (match Header.kind header with
   | Free -> fail [%message "Rt.gc_alloc: a Free header" (header : Header.t)]
   | Handle ->
     fail [%message "Rt.gc_alloc: use Rt.alloc_handle" (header : Header.t)]
   | Desc_array ->
     fail [%message "Rt.gc_alloc: use Rt.gc_alloc_array" (header : Header.t)]
   | Ptr_only | Bytes | Inline_bitmap | Desc_fixed -> ());
  (match Header.color header with
   | Marked ->
     fail [%message "Rt.gc_alloc: a Marked header" (header : Header.t)]
   | Unmarked | Immortal -> ());
  let addr = Addr.of_word (gc_alloc_raw t.raw (Header.to_int64 header)) in
  drain_freed_handles t;
  addr
;;

let gc_alloc_array t ~desc ~capacity =
  check_live t ~name:"gc_alloc_array";
  if Addr.is_null desc || not (Addr.is_aligned desc 8)
  then fail [%message "Rt.gc_alloc_array: invalid descriptor address"];
  if capacity < 0
  then fail [%message "Rt.gc_alloc_array: negative capacity" (capacity : int)];
  let addr =
    Addr.of_word (gc_alloc_array_raw t.raw (Addr.to_word desc) capacity)
  in
  drain_freed_handles t;
  addr
;;

let gc_collect t =
  check_live t ~name:"gc_collect";
  gc_collect_raw t.raw;
  drain_freed_handles t;
  gc_stats_raw t.raw
;;

let gc_stats t =
  check_live t ~name:"gc_stats";
  gc_stats_raw t.raw
;;

let[@inline] [@zero_alloc] gc_collections t =
  if t.destroyed then 0 else gc_collections_raw t.raw
;;

let[@inline] [@zero_alloc] heap_block_start t addr =
  if t.destroyed
  then Addr.null ()
  else Addr.of_word (heap_block_start_raw t.raw (Addr.to_word addr))
;;

let[@inline] [@zero_alloc] heap_owns t addr =
  if t.destroyed then false else heap_owns_raw t.raw (Addr.to_word addr)
;;

let[@inline] [@zero_alloc] heap_is_live t addr =
  if t.destroyed then false else heap_is_live_raw t.raw (Addr.to_word addr)
;;

let[@inline] [@zero_alloc] heap_live_words t =
  if t.destroyed then 0 else heap_live_words_raw t.raw
;;

let[@inline] [@zero_alloc] heap_live_blocks t =
  if t.destroyed then 0 else heap_live_blocks_raw t.raw
;;

let[@inline] [@zero_alloc] data_stack_contains t addr =
  if t.destroyed
  then false
  else data_stack_contains_raw t.raw (Addr.to_word addr)
;;

let[@inline] [@zero_alloc] data_stack_live_contains t addr =
  if t.destroyed
  then false
  else data_stack_live_contains_raw t.raw (Addr.to_word addr)
;;

let[@inline] [@zero_alloc] clear_dead_region_ptrs t slots ~count =
  check_live t ~name:"clear_dead_region_ptrs";
  if Int.(count < 0)
  then fail [%message "Rt.clear_dead_region_ptrs: negative count" (count : int)];
  if Int.(count > 0)
  then clear_dead_region_ptrs_raw t.raw (Addr.to_word slots) count
;;

let[@inline] [@zero_alloc] clear_dead_region_ptrs_frame t ~frame ~desc =
  check_live t ~name:"clear_dead_region_ptrs_frame";
  check_fixed_alloc_kind ~name:"Rt.clear_dead_region_ptrs_frame" desc;
  clear_dead_region_ptrs_frame_raw
    t.raw
    (Addr.to_word frame)
    (Header.to_int64 desc)
;;

let[@inline] [@zero_alloc] data_stack_depth t =
  if t.destroyed then 0 else data_stack_depth_raw t.raw
;;

let[@inline] [@zero_alloc] data_stack_segment_count t =
  if t.destroyed then 0 else data_stack_segment_count_raw t.raw
;;

let[@inline] [@zero_alloc] shadow_push_frame t ~desc =
  check_live t ~name:"shadow_push_frame";
  check_fixed_alloc_kind ~name:"Rt.shadow_push_frame" desc;
  (match Header.color desc with
   | Marked ->
     fail [%message "Rt.shadow_push_frame: a Marked header" (desc : Header.t)]
   | Unmarked | Immortal -> ());
  Addr.of_word (shadow_push_frame_raw t.raw (Header.to_int64 desc))
;;

let[@inline] [@zero_alloc] shadow_push t ~slots =
  check_live t ~name:"shadow_push";
  if Int.(slots < 0)
  then fail [%message "Rt.shadow_push: negative slots" (slots : int)];
  Addr.of_word (shadow_push_raw t.raw slots)
;;

let[@inline] [@zero_alloc] shadow_pop t ~slots =
  check_live t ~name:"shadow_pop";
  if Int.(shadow_depth_raw t.raw = 0)
  then fail [%message "Rt.shadow_pop: empty shadow stack"];
  let top = shadow_top_slots_raw t.raw in
  if Int.(top <> slots)
  then
    fail
      [%message
        "Rt.shadow_pop: slot count mismatch" ~expected:(top : int) (slots : int)];
  shadow_pop_raw t.raw slots
;;

let[@inline] [@zero_alloc] shadow_pop_frame t =
  check_live t ~name:"shadow_pop_frame";
  if Int.(shadow_depth_raw t.raw = 0)
  then fail [%message "Rt.shadow_pop_frame: empty shadow stack"];
  shadow_pop_frame_raw t.raw
;;

let[@inline] [@zero_alloc] shadow_depth t =
  if t.destroyed then 0 else shadow_depth_raw t.raw
;;

let[@inline] [@zero_alloc] shadow_slot_count t =
  if t.destroyed then 0 else shadow_slot_count_raw t.raw
;;

let[@inline] [@zero_alloc] shadow_get t index =
  check_live t ~name:"shadow_get";
  let total = shadow_slot_count_raw t.raw in
  if Int.(index < 0 || index >= total)
  then
    fail
      [%message "Rt.shadow_get: index out of range" (index : int) (total : int)];
  Addr.of_word (shadow_get_raw t.raw index)
;;

let[@inline] [@zero_alloc] shadow_set t index addr =
  check_live t ~name:"shadow_set";
  let total = shadow_slot_count_raw t.raw in
  if Int.(index < 0 || index >= total)
  then
    fail
      [%message "Rt.shadow_set: index out of range" (index : int) (total : int)];
  shadow_set_raw t.raw index (Addr.to_word addr)
;;

let alloc_handle t kind payload =
  check_live t ~name:"alloc_handle";
  let collections_before = gc_collections t in
  let refs = Handle_kind.refs kind payload in
  check_live t ~name:"alloc_handle";
  if gc_collections t <> collections_before
  then
    fail
      [%message
        "Rt.alloc_handle: refs collected" ~kind:(Handle_kind.name kind : string)];
  let n = Array.length refs in
  for i = 0 to n - 1 do
    let r = refs.(i) in
    if not (Addr.is_non_pointer r)
    then (
      if data_stack_contains t r
      then
        fail
          [%message
            "Rt.alloc_handle: ref points into data stack"
              ~kind:(Handle_kind.name kind : string)];
      if heap_owns t r && Addr.is_null (heap_block_start t r)
      then
        fail
          [%message
            "Rt.alloc_handle: ref points into heap but not a live block"
              ~kind:(Handle_kind.name kind : string)])
  done;
  let header = Header.handle ~refs:n in
  let block =
    if n > 0
    then (
      let frame = shadow_push t ~slots:n in
      let mutable block = Addr.null () in
      (try
         for i = 0 to n - 1 do
           Memory.store_addr (Addr.add frame (i * 8)) refs.(i)
         done;
         block <- Addr.of_word (gc_alloc_raw t.raw (Header.to_int64 header))
       with
       | exn ->
         if not t.destroyed then shadow_pop_frame t;
         raise exn);
      shadow_pop_frame t;
      block)
    else Addr.of_word (gc_alloc_raw t.raw (Header.to_int64 header))
  in
  drain_freed_handles t;
  let id = t.next_handle_id in
  t.next_handle_id <- id + 1;
  Memory.store_64 block (Int64_u.of_int id);
  for i = 0 to n - 1 do
    Memory.store_addr (Addr.add block ((i + 1) * 8)) refs.(i)
  done;
  Hashtbl.add_exn
    t.handles
    ~key:id
    ~data:(Handle_entry.T { kind; payload; addr = block });
  block
;;

let get_handle (type a) t (kind : a Handle_kind.t) addr : a option =
  check_live t ~name:"get_handle";
  if not (heap_is_live t addr)
  then None
  else (
    let header = Header.load addr in
    if not (Header.Kind.equal (Header.kind header) Handle)
    then None
    else (
      let id = Int64_u.to_int (Memory.load_64 addr) in
      match Hashtbl.find t.handles id with
      | None -> None
      | Some (Handle_entry.T entry) ->
        if not (Addr.equal entry.addr addr)
        then None
        else (
          match Handle_kind.same_witness entry.kind kind with
          | None -> None
          | Some T -> Some entry.payload)))
;;

let handle_ref t addr =
  check_live t ~name:"handle_ref";
  if not (heap_is_live t addr)
  then fail [%message "Rt.handle_ref: address is not a live block"];
  let header = Header.load addr in
  if not (Header.Kind.equal (Header.kind header) Handle)
  then fail [%message "Rt.handle_ref: block is not a Handle"];
  let id = Int64_u.to_int (Memory.load_64 addr) in
  match Hashtbl.find t.handles id with
  | Some (Handle_entry.T entry) when Addr.equal entry.addr addr ->
    { Handle_ref.addr; id }
  | Some _ | None ->
    fail [%message "Rt.handle_ref: unknown handle ID" (id : int)]
;;

let get_handle_checked (type a) t (kind : a Handle_kind.t) (href : Handle_ref.t)
  : a option
  =
  check_live t ~name:"get_handle_checked";
  match Hashtbl.find t.handles href.id with
  | None -> None
  | Some (Handle_entry.T entry) ->
    if not (Addr.equal entry.addr href.addr)
    then None
    else if not (heap_is_live t href.addr)
    then None
    else (
      let header = Header.load href.addr in
      if not (Header.Kind.equal (Header.kind header) Handle)
      then None
      else if not
                (Int.equal (Int64_u.to_int (Memory.load_64 href.addr)) href.id)
      then None
      else (
        match Handle_kind.same_witness entry.kind kind with
        | None -> None
        | Some T -> Some entry.payload))
;;

let handle_count t = Hashtbl.length t.handles

let check_handles t =
  let errors = ref [] in
  if freed_handles_count_raw t.raw <> 0
  then
    errors
    := [%message
         "undrained freed handles" ~count:(freed_handles_count_raw t.raw : int)]
       :: !errors;
  let blocks = heap_blocks_raw t.raw in
  let handle_blocks = ref 0 in
  for i = 0 to Array.length blocks - 1 do
    let block = Addr.of_word (Nativeint_u.of_nativeint blocks.(i)) in
    let header = Header.load block in
    if Header.Kind.equal (Header.kind header) Handle
    then (
      incr handle_blocks;
      let id = Int64_u.to_int (Memory.load_64 block) in
      match Hashtbl.find t.handles id with
      | None ->
        errors
        := [%message "a handle block with no metadata" (id : int)] :: !errors
      | Some (Handle_entry.T entry) ->
        if not (Addr.equal entry.addr block)
        then
          errors
          := [%message "a handle block whose metadata is another's" (id : int)]
             :: !errors)
  done;
  let entries = Hashtbl.length t.handles in
  if !handle_blocks <> entries
  then
    errors
    := [%message
         "handle blocks and metadata entries of different counts"
           ~blocks:(!handle_blocks : int)
           (entries : int)]
       :: !errors;
  Hashtbl.iteri t.handles ~f:(fun ~key:id ~data:(Handle_entry.T entry) ->
    if not (heap_is_live t entry.addr)
    then
      errors
      := [%message
           "handle table entry is not live in heap"
             (id : int)
             ~kind:(Handle_kind.name entry.kind : string)]
         :: !errors
    else (
      let header = Header.load entry.addr in
      if not (Header.Kind.equal (Header.kind header) Handle)
      then
        errors
        := [%message
             "handle table entry does not have Handle header"
               (id : int)
               (header : Header.t)]
           :: !errors
      else (
        let stored_id = Int64_u.to_int (Memory.load_64 entry.addr) in
        if stored_id <> id
        then
          errors
          := [%message "handle ID mismatch" (id : int) (stored_id : int)]
             :: !errors;
        let stored_count = Header.size_words header - 1 in
        let current_refs = Handle_kind.refs entry.kind entry.payload in
        for j = 0 to Array.length current_refs - 1 do
          let r = current_refs.(j) in
          if not (Addr.is_non_pointer r)
          then (
            let mutable found = false in
            for i = 0 to stored_count - 1 do
              if Addr.equal
                   (Memory.load_addr (Addr.add entry.addr ((i + 1) * 8)))
                   r
              then found <- true
            done;
            if not found
            then
              errors
              := [%message
                   "handle payload ref missing from handle block"
                     (id : int)
                     ~kind:(Handle_kind.name entry.kind : string)]
                 :: !errors)
        done)));
  List.rev !errors
;;

let check_invariants t =
  if t.destroyed
  then Or_error.error_string "Rt.check_invariants: runtime destroyed"
  else (
    match gc_check_invariants_raw t.raw with
    | Some err -> Or_error.error_string err
    | None ->
      (match check_handles t with
       | [] -> Ok ()
       | errors ->
         Or_error.error_s
           [%message
             "Rt.check_invariants: handle errors" (errors : Sexp.t list)]))
;;

let static_alloc t header =
  check_live t ~name:"static_alloc";
  (match Header.kind header with
   | Free ->
     fail [%message "Rt.static_alloc: a Free header" (header : Header.t)]
   | Handle ->
     fail [%message "Rt.static_alloc: a Handle header" (header : Header.t)]
   | Desc_array ->
     fail [%message "Rt.static_alloc: a Desc_array header" (header : Header.t)]
   | Ptr_only | Bytes | Inline_bitmap | Desc_fixed -> ());
  Addr.of_word (static_alloc_raw t.raw (Header.to_int64 header))
;;

let[@inline] [@zero_alloc] static_owns t addr =
  if t.destroyed then false else static_owns_raw t.raw (Addr.to_word addr)
;;

let alloc_global t layout =
  check_live t ~name:"alloc_global";
  let bytes = Layout.bytes layout in
  let addr = static_alloc t (Header.bytes ~length:bytes Immortal) in
  if Layout.has_ptrs layout
  then (
    let desc = header_of_layout t layout Unmarked in
    register_global_roots_desc_raw
      t.raw
      (Addr.to_word addr)
      (Header.to_int64 desc));
  { Global.layout; addr; removed = false }
;;

let remove_global t (global : Global.t) =
  if global.removed then fail [%message "Rt.remove_global: already removed"];
  if (not t.destroyed) && Layout.has_ptrs global.layout
  then unregister_global_roots_desc_raw t.raw (Addr.to_word global.addr);
  global.removed <- true
;;

let[@inline] [@zero_alloc] region_enter t =
  check_live t ~name:"region_enter";
  region_enter_raw t.raw
;;

let[@inline] [@zero_alloc] region_exit t mark =
  check_live t ~name:"region_exit";
  if not (region_mark_is_live_raw t.raw mark)
  then fail [%message "Rt.region_exit: not a live mark" (mark : Region_mark.t)];
  region_exit_raw t.raw mark
;;

let[@inline] [@zero_alloc] region_alloc t header =
  check_live t ~name:"region_alloc";
  (match Header.kind header with
   | Free ->
     fail [%message "Rt.region_alloc: a Free header" (header : Header.t)]
   | Handle ->
     fail [%message "Rt.region_alloc: a Handle header" (header : Header.t)]
   | Desc_array ->
     fail
       [%message
         "Rt.region_alloc: use Rt.region_alloc_array" (header : Header.t)]
   | Ptr_only | Bytes | Inline_bitmap | Desc_fixed -> ());
  Addr.of_word (region_alloc_raw t.raw (Header.to_int64 header))
;;

let[@inline] [@zero_alloc] region_alloc_array t ~desc ~capacity =
  check_live t ~name:"region_alloc_array";
  if Addr.is_null desc || not (Addr.is_aligned desc 8)
  then fail [%message "Rt.region_alloc_array: invalid descriptor address"];
  if Int.(capacity < 0)
  then
    fail [%message "Rt.region_alloc_array: negative capacity" (capacity : int)];
  Addr.of_word (region_alloc_array_raw t.raw (Addr.to_word desc) capacity)
;;

let[@inline] [@zero_alloc] root_slot_push t addr =
  check_live t ~name:"root_slot_push";
  root_slot_push_raw t.raw (Addr.to_word addr)
;;

let[@inline] [@zero_alloc] root_slot_pop t =
  check_live t ~name:"root_slot_pop";
  if Int.(root_slot_count_raw t.raw = 0)
  then fail [%message "Rt.root_slot_pop: empty"];
  root_slot_pop_raw t.raw
;;

let[@inline] [@zero_alloc] root_slot_get t index =
  check_live t ~name:"root_slot_get";
  let count = root_slot_count_raw t.raw in
  if Int.(index < 0 || index >= count)
  then
    fail
      [%message
        "Rt.root_slot_get: index out of range" (index : int) (count : int)];
  Addr.of_word (root_slot_get_raw t.raw index)
;;

let[@inline] [@zero_alloc] root_slot_set t index addr =
  check_live t ~name:"root_slot_set";
  let count = root_slot_count_raw t.raw in
  if Int.(index < 0 || index >= count)
  then
    fail
      [%message
        "Rt.root_slot_set: index out of range" (index : int) (count : int)];
  root_slot_set_raw t.raw index (Addr.to_word addr)
;;

let[@inline] [@zero_alloc] root_slot_count t =
  if t.destroyed then 0 else root_slot_count_raw t.raw
;;

module For_testing = struct
  let iter_nativeints arr ~(f : _ @ local) =
    for i = 0 to Array.length arr - 1 do
      f (Addr.of_word (Nativeint_u.of_nativeint arr.(i)))
    done
  ;;

  let heap_iter t ~f =
    check_live t ~name:"For_testing.heap_iter";
    iter_nativeints (heap_blocks_raw t.raw) ~f
  ;;

  let data_stack_iter t ~f =
    check_live t ~name:"For_testing.data_stack_iter";
    iter_nativeints (data_stack_blocks_raw t.raw) ~f
  ;;

  let static_iter t ~f =
    check_live t ~name:"For_testing.static_iter";
    iter_nativeints (static_blocks_raw t.raw) ~f
  ;;

  let[@inline] [@zero_alloc] mark_stack_capacity t =
    if t.destroyed then 0 else mark_stack_capacity_raw t.raw
  ;;

  let register_global_roots t ptrs ~count =
    check_live t ~name:"For_testing.register_global_roots";
    if count < 0
    then
      fail
        [%message
          "Rt.For_testing.register_global_roots: negative count" (count : int)];
    register_global_roots_raw t.raw (Addr.to_word ptrs) count
  ;;

  let unregister_global_roots t ptrs =
    check_live t ~name:"For_testing.unregister_global_roots";
    unregister_global_roots_raw t.raw (Addr.to_word ptrs)
  ;;

  let register_global_roots_desc t base ~desc =
    check_live t ~name:"For_testing.register_global_roots_desc";
    check_fixed_alloc_kind
      ~name:"Rt.For_testing.register_global_roots_desc"
      desc;
    register_global_roots_desc_raw
      t.raw
      (Addr.to_word base)
      (Header.to_int64 desc)
  ;;

  let unregister_global_roots_desc t base =
    check_live t ~name:"For_testing.unregister_global_roots_desc";
    unregister_global_roots_desc_raw t.raw (Addr.to_word base)
  ;;
end
