open! Import
module Addr = Memory.Addr

type t =
  { rt : Rt.t
  ; scalar_stack : Scalar_stack.t
  ; root_table : Root_table.t
  ; exn_table : Runtime_objects.Exn_table.t
  ; partial_table : Runtime_objects.Partial_table.t
  ; static_strings : Nativeint.t String.Table.t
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
    Root_table.destroy t.root_table;
    Scalar_stack.destroy t.scalar_stack;
    Rt.destroy t.rt)
;;

let create ?(gc_config = Rt.Gc_config.default) () =
  let rt = Rt.create ~gc_config () in
  let scalar_stack = Scalar_stack.create () in
  let root_table = Root_table.create rt in
  let t =
    { rt
    ; scalar_stack
    ; root_table
    ; exn_table = Runtime_objects.Exn_table.create ()
    ; partial_table = Runtime_objects.Partial_table.create ()
    ; static_strings = String.Table.create ()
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
let scalar_stack t = t.scalar_stack
let root_table t = t.root_table
let exn_table t = t.exn_table
let partial_table t = t.partial_table
let check_invariants t = Rt.check_invariants t.rt

let collect t =
  Root_table.drain_deferred t.root_table;
  Rt.gc_collect t.rt
;;

let fixed_header layout = Block.header (Block.fixed layout) ~length:0 Unmarked

let alloc_heap_block t layout =
  Root_table.drain_deferred t.root_table;
  Rt.gc_alloc t.rt (fixed_header layout)
;;

let alloc_region_block t layout = Rt.region_alloc t.rt (fixed_header layout)

let alloc_with_header t ~(placement : Compiled.Placement.t) header =
  match placement with
  | Heap ->
    Root_table.drain_deferred t.root_table;
    Rt.gc_alloc t.rt header
  | Region | Caller_region -> Rt.region_alloc t.rt header
;;

let alloc_block t ~placement layout =
  alloc_with_header t ~placement (fixed_header layout)
;;

let set_fn_owner t f = t.fn_owner <- f

(* A closure or partial application of a run's function holds the run's owner in
   a pointer word after its payload. *)
let owner_words t fn_id = if Option.is_some (t.fn_owner fn_id) then 1 else 0

let store_owner t fn_id addr ~words =
  match t.fn_owner fn_id with
  | None -> ()
  | Some owner ->
    Memory.store_addr (Addr.add addr (words * 8)) (Run_owner.handle owner)
;;

let alloc_closure_block t ~placement ~fn_id ~env_layout =
  let env_scalar_words =
    Layout_mem.round_up_word (Layout.scalar_bytes env_layout) / 8
  in
  let scalar_words = 1 + env_scalar_words in
  let ptr_words = Layout.ptr_words env_layout + owner_words t fn_id in
  let header =
    Header.scanned ~size_words:(scalar_words + ptr_words) ~scalar_words Unmarked
  in
  let addr = alloc_with_header t ~placement header in
  Memory.store_64 addr (Int64_u.of_int (Compiled.Fn_id.to_int fn_id));
  store_owner t fn_id addr ~words:(scalar_words + Layout.ptr_words env_layout);
  addr
;;

let alloc_immortal_closure_block t ~fn_id =
  let header = Header.scanned ~size_words:1 ~scalar_words:1 Immortal in
  let addr = Rt.static_alloc t.rt header in
  Memory.store_64 addr (Int64_u.of_int (Compiled.Fn_id.to_int fn_id));
  addr
;;

let alloc_partial_block t ~placement (desc : Runtime_objects.Partial_desc.t) =
  let payload_scalar_words = desc.payload_layout.scalar_bytes / 8 in
  let scalar_words = 1 + payload_scalar_words in
  let ptr_words = desc.payload_layout.ptr_words + owner_words t desc.fn_id in
  let header =
    Header.scanned ~size_words:(scalar_words + ptr_words) ~scalar_words Unmarked
  in
  let addr = alloc_with_header t ~placement header in
  Memory.store_64
    addr
    (Int64_u.of_int (Runtime_objects.Partial_desc.tag_word desc));
  store_owner
    t
    desc.fn_id
    addr
    ~words:(scalar_words + desc.payload_layout.ptr_words);
  addr
;;

let alloc_intrinsic_partial_block
  t
  ~placement
  (desc : Runtime_objects.Intrinsic_partial_desc.t)
  =
  let payload_scalar_words = desc.payload_layout.scalar_bytes / 8 in
  let scalar_words = 1 + payload_scalar_words in
  let ptr_words = desc.payload_layout.ptr_words in
  let header =
    Header.scanned ~size_words:(scalar_words + ptr_words) ~scalar_words Unmarked
  in
  let addr = alloc_with_header t ~placement header in
  Memory.store_64
    addr
    (Int64_u.of_int (Runtime_objects.Intrinsic_partial_desc.tag_word desc));
  addr
;;

let alloc_exn_block t ~exn_id ~payload_layout =
  let payload_scalar_words =
    Layout_mem.round_up_word (Layout.scalar_bytes payload_layout) / 8
  in
  let scalar_words = 1 + payload_scalar_words in
  let ptr_words = Layout.ptr_words payload_layout in
  let header =
    Header.scanned ~size_words:(scalar_words + ptr_words) ~scalar_words Unmarked
  in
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
  let mark = Scalar_stack.enter t.scalar_stack in
  Exn.protect
    ~f:(fun () ->
      let scalars =
        Scalar_stack.alloc t.scalar_stack (Layout.scalar_bytes layout)
      in
      let ptr_words = Layout.ptr_words layout in
      if ptr_words > 0
      then (
        let ptrs = Rt.shadow_push t.rt ~slots:ptr_words in
        Exn.protect
          ~f:(fun () -> f ~scalars ~ptrs)
          ~finally:(fun () -> Rt.shadow_pop_frame t.rt))
      else f ~scalars ~ptrs:(Addr.null ()))
    ~finally:(fun () -> Scalar_stack.exit t.scalar_stack mark)
;;

let with_snapshot t (snapshot : Runtime_objects.Value_snapshot.t) ~f =
  with_temp_value t snapshot.layout ~f:(fun ~scalars ~ptrs ->
    Runtime_objects.Value_snapshot.write_to_memory
      snapshot
      ~dst_s:scalars
      ~dst_p:ptrs;
    f ~scalars ~ptrs)
;;
