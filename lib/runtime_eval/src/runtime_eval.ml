open! Import
open Or_error.Let_syntax
module Value = Value
module Addr = Memory.Addr

exception Stag_raised of Loc.t
exception Eval_failed of Error.t

module Global_state = struct
  type t =
    | Unevaluated
    | Evaluating
    | Evaluated
    | Failed of
        { error : Error.t
        ; uncatchable : Error.t
        }
end

module Global_entry = struct
  type t =
    { storage : Rt.Global.t
    ; mutable state : Global_state.t
    }
end

module Phase = struct
  type t =
    | Run_time
    | Compile_time of { reflect : Reflector.t }
    | Expect_test of { on_expect : string Located.t -> unit }

  let is_compile_time = function
    | Compile_time _ -> true
    | Run_time | Expect_test _ -> false
  ;;

  let reflect = function
    | Compile_time { reflect } -> Some reflect
    | Run_time | Expect_test _ -> None
  ;;
end

module Region_entry = struct
  type t =
    { mark : Rt.Region_mark.t
    ; mutable exited : bool
    }
end

module Fn_region = struct
  type t =
    | Dormant
    | Open of Rt.Region_mark.t
    | Exited

  let is_open t =
    match !t with
    | Open _ -> true
    | Dormant | Exited -> false
  ;;

  let ensure_open rt t =
    match !t with
    | Dormant -> t := Open (Rt.region_enter rt)
    | Open _ | Exited -> ()
  ;;

  let release state t =
    (match !t with
     | Open mark -> Runtime_state.region_exit state mark
     | Dormant | Exited -> ());
    t := Dormant
  ;;

  let exclave state t ~snapshot =
    match !t with
    | Open mark ->
      (* The enclosing call is still responsible for this mark if saving its
         closure environment fails. *)
      let saved = snapshot () in
      Runtime_state.region_exit state mark;
      t := Exited;
      Some saved
    | Dormant | Exited ->
      t := Exited;
      None
  ;;
end

module Frame = struct
  type t =
    { fn : Compiled.Fn.t option
    ; caller_has_region : bool
    ; frame : Addr.t
    ; frame_desc : Header.t
    ; env : Addr.t
    ; fn_region : Fn_region.t ref
    ; inner_regions : Region_entry.t list ref
    }

  let has_open_inner_region t =
    List.exists !(t.inner_regions) ~f:(fun (r : Region_entry.t) -> not r.exited)
  ;;

  let detach_inner_regions t =
    List.iter !(t.inner_regions) ~f:(fun (r : Region_entry.t) ->
      r.exited <- true)
  ;;

  let detach_frame_regions t =
    detach_inner_regions t;
    if Fn_region.is_open t.fn_region then t.fn_region := Fn_region.Dormant
  ;;

  let release_regions state ~inner_regions ~fn_region =
    List.iter !inner_regions ~f:(fun (r : Region_entry.t) ->
      if not r.exited
      then (
        r.exited <- true;
        Runtime_state.region_exit state r.mark));
    inner_regions := [];
    Fn_region.release state fn_region
  ;;

  let ensure_region_open rt t =
    if not (has_open_inner_region t) then Fn_region.ensure_open rt t.fn_region
  ;;

  (* Resolves [placement] into an actual [Heap] or [Region] placement for
     [Data_stack] while preserving both LIFO lifetime safety and the GC
     invariant that no [Heap] block may hold a pointer into [Data_stack]. Every
     non-tail caller opens its region before entering [call_fn], so the caller's
     region mark is strictly below all marks of [t]. *)
  let resolve_placement
    data_stack
    t
    ~(placement : Compiled.Placement.t)
    ~has_ds_ptr
    : Compiled.Placement.t
    =
    match placement with
    | Region ->
      ensure_region_open data_stack t;
      if (not (has_open_inner_region t)) && not (Fn_region.is_open t.fn_region)
      then if t.caller_has_region || has_ds_ptr then Region else Heap
      else Region
    | Caller_region ->
      if t.caller_has_region
         && (not (has_open_inner_region t))
         && not (Fn_region.is_open t.fn_region)
      then Region
      else if has_ds_ptr
      then (
        if t.caller_has_region
        then detach_frame_regions t
        else (
          detach_inner_regions t;
          ensure_region_open data_stack t);
        Region)
      else Heap
    | Heap ->
      if not has_ds_ptr
      then Heap
      else (
        if t.caller_has_region
        then detach_frame_regions t
        else (
          detach_inner_regions t;
          ensure_region_open data_stack t);
        Region)
  ;;

  let resolve_partial_placement
    data_stack
    t
    ~(placement : Compiled.Placement.t)
    ~tail
    ~has_ds_ptr
    : Compiled.Placement.t
    =
    match placement with
    | Caller_region when not tail ->
      if t.caller_has_region
      then resolve_placement data_stack t ~placement:Region ~has_ds_ptr
      else if has_ds_ptr
      then (
        ensure_region_open data_stack t;
        Region)
      else Heap
    | Heap | Region | Caller_region ->
      resolve_placement data_stack t ~placement ~has_ds_ptr
  ;;

  let resolve_intrinsic_box_placement data_stack t ~tail ~has_ds_ptr =
    if not has_ds_ptr
    then Compiled.Placement.Heap
    else
      resolve_placement
        data_stack
        t
        ~placement:(if tail then Caller_region else Region)
        ~has_ds_ptr:true
  ;;
end

module Call_state = struct
  type t =
    { mutable frame : Addr.t
    ; mutable frame_desc : Header.t
    ; mutable shadow_pushed : bool
    ; fn_region : Fn_region.t ref
    ; inner_regions : Region_entry.t list ref
    }

  let release state t =
    Frame.release_regions
      state
      ~inner_regions:t.inner_regions
      ~fn_region:t.fn_region;
    if t.shadow_pushed
    then (
      t.shadow_pushed <- false;
      Rt.shadow_pop_frame (Runtime_state.rt state))
  ;;

  let push rt t (desc : Header.t) =
    t.frame <- Rt.shadow_push_frame rt ~desc;
    t.frame_desc <- desc;
    t.shadow_pushed <- true
  ;;

  let replace state t layout =
    let rt = Runtime_state.rt state in
    let desc = Runtime_state.frame_desc_of_layout state layout in
    release state t;
    push rt t desc
  ;;
end

module Step_result = struct
  type t =
    | Done
    | Tail_call
    | Goto of int
    (** Continue at this block of the enclosing [Machine]: only of what is in
        tail position of one ([Compiled.machine]). *)
end

module Tail_scratch = struct
  type t =
    { mutable next_fn : Compiled.Fn.t option
    ; mutable next_env_owner : Addr.t
    ; mutable next_loc : Loc.t
    ; mutable bytes : bytes
    ; mutable has_staged_env : bool
    ; mutable env_bytes : bytes
    }

  let create () =
    { next_fn = None
    ; next_env_owner = Addr.null ()
    ; next_loc = Loc.none
    ; bytes = Bytes.create 64
    ; has_staged_env = false
    ; env_bytes = Bytes.create 64
    }
  ;;

  let ensure_capacity t ~bytes =
    if Bytes.length t.bytes < bytes
    then (
      let cap = Int.max bytes (Bytes.length t.bytes * 2) in
      t.bytes <- Bytes.create cap)
  ;;

  let ensure_env_capacity t ~bytes =
    if Bytes.length t.env_bytes < bytes
    then (
      let cap = Int.max bytes (Bytes.length t.env_bytes * 2) in
      t.env_bytes <- Bytes.create cap)
  ;;
end

module Expr_cache_key = struct
  module T = struct
    type t =
      { loc : Loc.t
      ; bindings : (Typed.Ident.t * Mono_type.Key.t) list
      }
    [@@deriving compare, equal, hash, sexp_of]
  end

  include T
  include Hashable.Make_plain (T)
end

module Expr_cache_entry = struct
  type t =
    { expr : Typed.Expr.t
    ; unit : Compiled.Expr_unit.t
    }
end

(* The runs of code alive ([Run_owner]): those whose handles were swept are
   freed before the next run. A run's functions and tables live off the Stag
   heap, so they count as pressure on it: a run collects once the live runs have
   doubled since the last collection. *)
module Owners = struct
  module Persistent_use = struct
    type t =
      { mutable users : int
      ; root : Root_table.Id.t option
      }
  end

  type t =
    { freed : Run_owner.t Queue.t
    ; mutable live : int
    ; mutable live_after_collect : int
    ; persistent : Persistent_use.t Typed.Ident.Table.t
    (** The persistent entries runs added, held by the runs using them. *)
    }

  let create () =
    { freed = Queue.create ()
    ; live = 0
    ; live_after_collect = 0
    ; persistent = Typed.Ident.Table.create ()
    }
  ;;
end

type t =
  { state : Runtime_state.t
  ; lower : Lower.t
  ; budget : Budget.t
  ; c_functions : C_call.t
  ; stamps : Stamp_counter.t
  ; default_global_ids : Compiled.Global_id.t Typed.Toplevel_ident.Table.t
  ; global_slots : Global_entry.t Compiled.Global_id.Table.t
  ; immortal_closures : Nativeint.t Compiled.Fn_id.Table.t
  ; mutable persistent_roots : Root_table.Id.t list
  ; mutable check_code :
      (Run_code.t -> ty:Type.ty option -> level:int -> Typed.Expr.t Or_error.t)
        option
  ; pending_exn : Rt.Global.t
  ; tail_owner : Rt.Global.t
  (** Holds a tail call's next run from the pop of the caller's frame until the
      next function's frame does. *)
  ; expr_unit_cache : Expr_cache_entry.t list Expr_cache_key.Table.t
  ; owners : Owners.t
  ; tail_scratch : Tail_scratch.t
  ; mutable output : string -> unit
  ; mutable argv : string list
  ; mutable phase : Phase.t
  }

let type_id = Type_equal.Id.create ~name:"Runtime_eval" sexp_of_opaque

let create_with_config ?gc_config ~stamps () =
  let state = Runtime_state.create ?gc_config () in
  let pending_exn = Runtime_state.alloc_global state Slot.ptr_layout in
  let tail_owner = Runtime_state.alloc_global state Slot.ptr_layout in
  let lower = Lower.create ~stamps () in
  Runtime_state.set_fn_owner state (Lower.fn_owner lower);
  { state
  ; lower
  ; budget = Budget.create Limits.unlimited
  ; c_functions = C_call.create ()
  ; stamps
  ; default_global_ids = Typed.Toplevel_ident.Table.create ()
  ; global_slots = Compiled.Global_id.Table.create ()
  ; immortal_closures = Compiled.Fn_id.Table.create ()
  ; persistent_roots = []
  ; check_code = None
  ; pending_exn
  ; tail_owner
  ; expr_unit_cache = Expr_cache_key.Table.create ()
  ; owners = Owners.create ()
  ; tail_scratch = Tail_scratch.create ()
  ; output = Out_channel.output_string stdout
  ; argv = []
  ; phase = Run_time
  }
;;

let create ~stamps () = create_with_config ~stamps ()
let runtime_state t = t.state
let lower t = t.lower
let check_invariants t = Runtime_state.check_invariants t.state
let gc_collections t = Rt.gc_collections (Runtime_state.rt t.state)

let destroy t =
  List.iter t.persistent_roots ~f:(Runtime_state.unregister_root t.state);
  t.persistent_roots <- [];
  Runtime_state.destroy t.state
;;

let shadow_stack_depth t = Rt.shadow_depth (Runtime_state.rt t.state)
let live_root_count t = Root_table.live_count (Runtime_state.root_table t.state)
let set_output t output = t.output <- output
let set_argv t argv = t.argv <- argv

let with_output t output ~f =
  let previous = t.output in
  t.output <- output;
  Exn.protect ~f ~finally:(fun () -> t.output <- previous)
;;

let set_limits t limits = Budget.set_limits t.budget limits
let set_check_code t check = t.check_code <- Some check
let set_viewpoint_seal t seal = Lower.set_viewpoint_seal t.lower seal
let set_fresh_type_id t f = Lower.set_fresh_type_id t.lower f
let set_frames t frames = Lower.set_frames t.lower frames

let add_type_decl t ~name ~decl =
  Lower.add_type_decl t.lower ~name ~decl;
  Hashtbl.clear t.expr_unit_cache
;;

let add_scc t (scc : Typed.Scc.t) ~allocations =
  List.iter scc.members ~f:(fun { ident; _ } ->
    match Hashtbl.find t.default_global_ids ident with
    | None -> ()
    | Some gid ->
      (match Hashtbl.find t.global_slots gid with
       | Some { state = Evaluating | Evaluated; _ } ->
         raise_s
           [%message
             "Runtime_eval.add_scc: toplevel already evaluated"
               (ident : Typed.Toplevel_ident.t)]
       | Some { state = Unevaluated | Failed _; _ } | None -> ()));
  Lower.add_scc t.lower scc ~allocations;
  Hashtbl.clear t.expr_unit_cache
;;

let[@inline] slot_addr frame (slot : Slot.t) = Addr.add frame slot.offset
let[@inline] io t : Prim.Io.t = { output = t.output; argv = t.argv }

let[@cold] raise_runtime_error ~loc message =
  raise
    (Eval_failed (Runtime_error.to_error (Runtime_error.create ~loc message)))
;;

let[@cold] raise_reached_error ~loc =
  raise
    (Eval_failed
       (Runtime_error.to_error { Runtime_error.loc; kind = Reached_error }))
;;

let raise_stag_exn t ~loc exn_addr =
  Memory.store_addr (Rt.Global.addr t.pending_exn) exn_addr;
  raise (Stag_raised loc)
;;

let raise_prim_exn t ~loc exn =
  Prim_eval.store_prim_exn
    ~state:t.state
    ~dst:(Rt.Global.addr t.pending_exn)
    exn;
  raise (Stag_raised loc)
;;

let catch_eval t ~f =
  Type_desc.catch (fun () ->
    try Ok (f ()) with
    | Eval_failed err -> Error err
    | Stag_raised loc ->
      let pending = Rt.Global.addr t.pending_exn in
      let exn_addr = Memory.load_addr pending in
      let exn_val =
        Value.of_snapshot
          ~state:t.state
          ~runtime_types:(Lower.runtime_types t.lower)
          (Runtime_objects.Value_snapshot.of_ptr ~ty:Type.exn exn_addr)
      in
      Memory.store_addr pending (Addr.null ());
      Error (Runtime_error.to_error (Runtime_error.raise_exn ~loc exn_val)))
;;

let with_fresh_frame t layout ~f =
  let rt = Runtime_state.rt t.state in
  let frame_desc = Runtime_state.frame_desc_of_layout t.state layout in
  let fn_region = ref Fn_region.Dormant in
  let inner_regions = ref [] in
  let frame = Rt.shadow_push_frame rt ~desc:frame_desc in
  Exn.protect
    ~finally:(fun () ->
      Frame.release_regions t.state ~inner_regions ~fn_region;
      Rt.shadow_pop_frame rt)
    ~f:(fun () ->
      Fn_region.ensure_open rt fn_region;
      f
        { Frame.fn = None
        ; caller_has_region = false
        ; frame
        ; frame_desc
        ; env = Addr.null ()
        ; fn_region
        ; inner_regions
        })
;;

let with_call_frame t ~loc layout ~f =
  let init_desc = Runtime_state.frame_desc_of_layout t.state layout in
  let rt = Runtime_state.rt t.state in
  let st : Call_state.t =
    { frame = Addr.null ()
    ; frame_desc = init_desc
    ; shadow_pushed = false
    ; fn_region = ref Fn_region.Dormant
    ; inner_regions = ref []
    }
  in
  (match Budget.enter t.budget ~loc with
   | Ok () -> ()
   | Error err -> raise (Eval_failed err));
  Exn.protect
    ~finally:(fun () ->
      Call_state.release t.state st;
      Memory.store_addr (Rt.Global.addr t.tail_owner) (Addr.null ());
      Budget.exit t.budget)
    ~f:(fun () ->
      Call_state.push rt st init_desc;
      f st)
;;

module For_testing = struct
  let with_fresh_frame t layout ~f =
    catch_eval t ~f:(fun () -> with_fresh_frame t layout ~f:(fun _ -> f ()))
  ;;

  let budget_depth t = Budget.depth t.budget

  let with_call_frame t layout ~f =
    let rt = Runtime_state.rt t.state in
    catch_eval t ~f:(fun () ->
      with_call_frame t ~loc:Loc.none layout ~f:(fun st ->
        Fn_region.ensure_open rt st.fn_region;
        f ~replace:(Call_state.replace t.state st) ~exclave:(fun ~snapshot ->
          ignore
            (Fn_region.exclave t.state st.fn_region ~snapshot : unit option))))
  ;;
end

let in_phase t phase ~f =
  let outer = t.phase in
  t.phase <- phase;
  Exn.protect
    ~f:(fun () -> Budget.protect_depth t.budget ~f)
    ~finally:(fun () -> t.phase <- outer)
;;

let copy_mem_to_bytes ~src ~dst ~dst_off ~len =
  let mutable i = 0 in
  while i + 8 <= len do
    Stdlib.Bytes.set_int64_le
      dst
      (dst_off + i)
      (Int64_u.to_int64 (Memory.load_64 (Addr.add src i)));
    i <- i + 8
  done;
  while i < len do
    Bytes.unsafe_set
      dst
      (dst_off + i)
      (Char.unsafe_of_int
         (Int8_u.to_int (Memory.load_8 (Addr.add src i)) land 0xff));
    i <- i + 1
  done
;;

let copy_bytes_to_mem ~src ~src_off ~dst ~len =
  let mutable i = 0 in
  while i + 8 <= len do
    Memory.store_64
      (Addr.add dst i)
      (Int64_u.of_int64 (Stdlib.Bytes.get_int64_le src (src_off + i)));
    i <- i + 8
  done;
  while i < len do
    Memory.store_8
      (Addr.add dst i)
      (Int8_u.of_int (Char.to_int (Bytes.unsafe_get src (src_off + i))));
    i <- i + 1
  done
;;

let total_param_bytes (params : Slot.t array) =
  let mutable total = 0 in
  for i = 0 to Array.length params - 1 do
    total <- total + Layout.bytes params.(i).layout
  done;
  total
;;

let env_base t env_owner =
  if Addr.is_non_pointer env_owner
  then Addr.null ()
  else (
    let tag = Runtime_objects.closure_tag env_owner in
    if tag >= 0
    then Runtime_objects.closure_env env_owner
    else (
      let desc =
        Runtime_objects.Partial_table.find
          (Runtime_state.partial_table t.state)
          (-(tag + 1))
      in
      let payload = Runtime_objects.Partial_desc.payload env_owner in
      slot_addr payload desc.env_slot))
;;

let stage_env_if_local t (fn : Compiled.Fn.t) env_owner =
  let scratch = t.tail_scratch in
  let rt = Runtime_state.rt t.state in
  if (not (Addr.is_non_pointer env_owner))
     && Rt.data_stack_contains rt env_owner
  then (
    let len = Layout.bytes fn.env_layout in
    Tail_scratch.ensure_env_capacity scratch ~bytes:len;
    let env = env_base t env_owner in
    if len > 0
    then copy_mem_to_bytes ~src:env ~dst:scratch.env_bytes ~dst_off:0 ~len;
    scratch.has_staged_env <- true)
  else scratch.has_staged_env <- false
;;

let install_tail_env_owner
  t
  (scratch : Tail_scratch.t)
  (fn : Compiled.Fn.t)
  ~has_staged_env
  ~cur_fn_region
  ~next_env_owner
  ~dst_frame
  =
  let rt = Runtime_state.rt t.state in
  if (not has_staged_env) || Rt.data_stack_live_contains rt next_env_owner
  then Memory.store_addr dst_frame next_env_owner
  else (
    let len = Layout.bytes fn.env_layout in
    let live_ptrs =
      Layout_mem.extract_live_ptrs fn.env_layout scratch.env_bytes
    in
    let mutable has_local_ptr = false in
    for i = 0 to Array.length live_ptrs - 1 do
      if Rt.data_stack_contains rt live_ptrs.(i) then has_local_ptr <- true
    done;
    if has_local_ptr
    then (
      Fn_region.ensure_open rt cur_fn_region;
      let blk =
        Runtime_state.alloc_closure_block
          t.state
          ~placement:Region
          ~fn_id:fn.id
          ~env_layout:fn.env_layout
      in
      Memory.store_addr dst_frame blk)
    else if Array.length live_ptrs > 0
    then (
      let n = Array.length live_ptrs in
      let tmp = Rt.shadow_push rt ~slots:n in
      for i = 0 to n - 1 do
        Memory.store_addr (Addr.add tmp (i * 8)) live_ptrs.(i)
      done;
      Exn.protect
        ~finally:(fun () -> Rt.shadow_pop_frame rt)
        ~f:(fun () ->
          let blk =
            Runtime_state.alloc_closure_block
              t.state
              ~placement:Heap
              ~fn_id:fn.id
              ~env_layout:fn.env_layout
          in
          Memory.store_addr dst_frame blk))
    else (
      let blk =
        Runtime_state.alloc_closure_block
          t.state
          ~placement:Heap
          ~fn_id:fn.id
          ~env_layout:fn.env_layout
      in
      Memory.store_addr dst_frame blk);
    let blk = Memory.load_addr dst_frame in
    if len > 0
    then
      copy_bytes_to_mem
        ~src:scratch.env_bytes
        ~src_off:0
        ~dst:(Runtime_objects.closure_env blk)
        ~len)
;;

let stage_direct_tail_call
  t
  ~callee:(fn : Compiled.Fn.t)
  ~loc
  ~frame
  ~(arg_slots : Slot.t array)
  =
  let scratch = t.tail_scratch in
  let total = total_param_bytes fn.params in
  Tail_scratch.ensure_capacity scratch ~bytes:total;
  let mutable off = 0 in
  for i = 0 to Array.length fn.params - 1 do
    let src_slot = arg_slots.(i) in
    let len = Layout.bytes fn.params.(i).layout in
    if len > 0
    then (
      copy_mem_to_bytes
        ~src:(slot_addr frame src_slot)
        ~dst:scratch.bytes
        ~dst_off:off
        ~len;
      off <- off + len)
  done;
  scratch.has_staged_env <- false;
  scratch.next_fn <- Some fn;
  scratch.next_env_owner <- Addr.null ();
  scratch.next_loc <- loc
;;

let stage_closure_tail_call
  t
  ~callee:(fn : Compiled.Fn.t)
  ~env_owner
  ~loc
  ~frame
  ~(arg_slot : Slot.t)
  =
  let scratch = t.tail_scratch in
  let len = Layout.bytes fn.params.(0).layout in
  Tail_scratch.ensure_capacity scratch ~bytes:len;
  if len > 0
  then
    copy_mem_to_bytes
      ~src:(slot_addr frame arg_slot)
      ~dst:scratch.bytes
      ~dst_off:0
      ~len;
  stage_env_if_local t fn env_owner;
  scratch.next_fn <- Some fn;
  scratch.next_env_owner <- env_owner;
  scratch.next_loc <- loc
;;

let stage_partial_tail_call
  t
  ~callee:(fn : Compiled.Fn.t)
  ~partial_addr
  ~(prev_desc : Runtime_objects.Partial_desc.t)
  ~loc
  ~frame
  ~(arg_slot : Slot.t)
  =
  let scratch = t.tail_scratch in
  let total = total_param_bytes fn.params in
  Tail_scratch.ensure_capacity scratch ~bytes:total;
  let prev = Runtime_objects.Partial_desc.payload partial_addr in
  let mutable off = 0 in
  for i = 0 to prev_desc.applied_count - 1 do
    let src_slot = prev_desc.arg_slots.(i) in
    let len = Layout.bytes fn.params.(i).layout in
    if len > 0
    then (
      copy_mem_to_bytes
        ~src:(slot_addr prev src_slot)
        ~dst:scratch.bytes
        ~dst_off:off
        ~len;
      off <- off + len)
  done;
  let last_len = Layout.bytes fn.params.(prev_desc.applied_count).layout in
  if last_len > 0
  then
    copy_mem_to_bytes
      ~src:(slot_addr frame arg_slot)
      ~dst:scratch.bytes
      ~dst_off:off
      ~len:last_len;
  stage_env_if_local t fn partial_addr;
  scratch.next_fn <- Some fn;
  scratch.next_env_owner <- partial_addr;
  scratch.next_loc <- loc
;;

let install_staged_params (scratch : Tail_scratch.t) (fn : Compiled.Fn.t) ~frame
  =
  let mutable off = 0 in
  for i = 0 to Array.length fn.params - 1 do
    let dst_slot = fn.params.(i) in
    let len = Layout.bytes dst_slot.layout in
    if len > 0
    then (
      copy_bytes_to_mem
        ~src:scratch.bytes
        ~src_off:off
        ~dst:(slot_addr frame dst_slot)
        ~len;
      off <- off + len)
  done
;;

let addr_is_data_stack rt addr =
  let w = Memory.load_addr addr in
  (not (Addr.is_non_pointer w)) && Rt.data_stack_contains rt w
;;

let captures_have_data_stack
  t
  (frame : Frame.t)
  (captures : Compiled.Capture.t array)
  =
  let rt = Runtime_state.rt t.state in
  let mutable found = false in
  let mutable i = 0 in
  while i < Array.length captures && not found do
    let cap = captures.(i) in
    (match cap.src with
     | Local slot ->
       if Layout_mem.layout_has_data_stack
            rt
            cap.dst.layout
            ~addr:(slot_addr frame.frame slot)
       then found <- true
     | Outer_capture place ->
       if Layout_mem.layout_has_data_stack
            rt
            cap.dst.layout
            ~addr:(Addr.add frame.env place.offset)
       then found <- true
     | Self_closure ->
       let env_owner = Memory.load_addr frame.frame in
       let cur_fn = Option.value_exn frame.fn in
       if ((not (Addr.is_non_pointer env_owner))
           && Runtime_objects.closure_tag env_owner >= 0
           && Rt.data_stack_contains rt env_owner)
          || Layout_mem.layout_has_data_stack
               rt
               cur_fn.env_layout
               ~addr:frame.env
       then found <- true);
    i <- i + 1
  done;
  found
;;

let materialize_self_closure
  t
  (frame : Frame.t)
  ~(fn : Compiled.Fn.t)
  ~placement
  ~env_owner
  ~env
  ~dst
  =
  if (not (Addr.is_non_pointer env_owner))
     && Runtime_objects.closure_tag env_owner >= 0
  then Memory.store_addr dst env_owner
  else (
    let rt = Runtime_state.rt t.state in
    let has_ds_ptr =
      Layout_mem.layout_has_data_stack rt fn.env_layout ~addr:env
    in
    let placement = Frame.resolve_placement rt frame ~placement ~has_ds_ptr in
    let blk =
      Runtime_state.alloc_closure_block
        t.state
        ~placement
        ~fn_id:fn.id
        ~env_layout:fn.env_layout
    in
    Memory.store_addr dst blk;
    Layout_mem.copy
      fn.env_layout
      ~src:env
      ~dst:(Runtime_objects.closure_env blk))
;;

let clear_dangling_frame_ptrs t (frame : Frame.t) =
  Rt.clear_dead_region_ptrs_frame
    (Runtime_state.rt t.state)
    ~frame:frame.frame
    ~desc:frame.frame_desc
;;

let rec captures_use_self_closure (captures : Compiled.Quote_capture.t array) =
  Array.exists captures ~f:(fun cap ->
    match cap.kind with
    | Value { src = Self_closure; _ } -> true
    | Value _ | Fn _ | Persistent_value _ -> false
    | Generic_fn { captures; _ } | Generic_value { captures; _ } ->
      captures_use_self_closure captures)
;;

let root_persistent_entry t (entry : Runtime_objects.Persistent_entry.t)
  : Root_table.Id.t option
  =
  let rt = Runtime_state.rt t.state in
  let rec collect acc = function
    | Runtime_objects.Persistent_entry.Value { snap; _ } ->
      let ptrs = Runtime_objects.Value_snapshot.live_ptrs snap in
      for i = 0 to Array.length ptrs - 1 do
        if Rt.data_stack_contains rt ptrs.(i)
        then
          raise_s
            [%message
              "Runtime_eval: persistent splice value points into Data_stack"]
      done;
      if Array.length ptrs > 0 then ptrs :: acc else acc
    | Poly_fn { captures; _ } | Poly_value { captures; _ } ->
      List.fold captures ~init:acc ~f:(fun acc (_, sub) -> collect acc sub)
  in
  match collect [] entry with
  | [] -> None
  | arrays ->
    let total =
      List.fold arrays ~init:0 ~f:(fun acc a -> acc + Array.length a)
    in
    let live = Array.create ~len:total (Addr.null ()) in
    let pos = ref 0 in
    List.iter arrays ~f:(fun a ->
      for i = 0 to Array.length a - 1 do
        live.(!pos) <- a.(i);
        incr pos
      done);
    Some (Runtime_state.register_root t.state live)
;;

let is_boxed_mut (g : Compiled.Global.t) =
  match g.kind with
  | Value { mutable_ = true; _ } -> true
  | Value { mutable_ = false; _ } | Function _ | Persistent _ -> false
;;

let global_entry t gid =
  Hashtbl.find_or_add t.global_slots gid ~default:(fun () ->
    let g = Lower.global t.lower gid in
    let storage_layout = if is_boxed_mut g then Slot.ptr_layout else g.layout in
    let storage = Runtime_state.alloc_global t.state storage_layout in
    { Global_entry.storage; state = Unevaluated })
;;

let default_global_id t ~ident =
  match Hashtbl.find t.default_global_ids ident with
  | Some gid -> Ok gid
  | None ->
    let%map gid = Lower.specialize_toplevel t.lower ~ident () in
    Hashtbl.set t.default_global_ids ~key:ident ~data:gid;
    gid
;;

let find_matching_case
  t
  (frame : Frame.t)
  ~load_global_ptr
  ~load_global_i64
  ~src
  (cases : Compiled.Match_case.t array)
  =
  let n = Array.length cases in
  let rec loop i =
    if i >= n
    then None
    else (
      let case = cases.(i) in
      match
        Pattern_eval.match_pattern
          ~state:t.state
          ~frame:frame.frame
          ~env:frame.env
          ~load_global_ptr
          ~load_global_i64
          ~src
          case.pattern
      with
      | Ok true -> Some case.body
      | Ok false -> loop (i + 1)
      | Error err -> raise (Eval_failed err))
  in
  loop 0
;;

let free_run_owner t owner =
  t.owners.live <- t.owners.live - 1;
  let ({ fns; globals } : Lower.Freed.t) = Lower.free_run_owner t.lower owner in
  List.iter fns ~f:(fun (fn : Compiled.Fn.t) ->
    Runtime_objects.Partial_table.remove_fn
      (Runtime_state.partial_table t.state)
      ~fn_id:fn.id
      ~arity:(Array.length fn.params));
  List.iter globals ~f:(fun gid ->
    Option.iter (Hashtbl.find_and_remove t.global_slots gid) ~f:(fun entry ->
      Runtime_state.free_global t.state entry.storage));
  List.iter (Run_owner.persistent owner) ~f:(fun ident ->
    match Hashtbl.find t.owners.persistent ident with
    | None -> ()
    | Some use ->
      use.users <- use.users - 1;
      if use.users = 0
      then (
        Hashtbl.remove t.owners.persistent ident;
        Lower.remove_persistent t.lower ident;
        Option.iter use.root ~f:(Runtime_state.unregister_root t.state)))
;;

let free_run_owners t =
  while not (Queue.is_empty t.owners.freed) do
    free_run_owner t (Queue.dequeue_exn t.owners.freed)
  done
;;

let collect t =
  let stats = Runtime_state.collect t.state in
  free_run_owners t;
  Lower.collect t.lower;
  stats
;;

let new_run_owner t =
  free_run_owners t;
  if t.owners.live > (2 * t.owners.live_after_collect) + 16
  then (
    let (_ : Rt.Gc_stats.t) = Runtime_state.collect t.state in
    free_run_owners t;
    t.owners.live_after_collect <- t.owners.live);
  let owner = Run_owner.create ~freed:t.owners.freed in
  Run_owner.set_handle
    owner
    (Runtime_state.alloc_handle t.state Run_owner.handle_kind owner);
  t.owners.live <- t.owners.live + 1;
  owner
;;

(* A run holds the persistent entries of the code it runs (polymorphic ones,
   which its lowering looks up) until it is freed; those the program added
   (toplevel splices) are kept for good. *)
let use_persistent t owner ~ident ~entry =
  match Hashtbl.find t.owners.persistent ident with
  | Some use ->
    use.users <- use.users + 1;
    Run_owner.add_persistent owner ident
  | None ->
    if Option.is_none (Lower.persistent_entry t.lower ident)
    then (
      let root = root_persistent_entry t entry in
      Hashtbl.set t.owners.persistent ~key:ident ~data:{ users = 1; root };
      Lower.add_persistent t.lower ~ident ~entry;
      Run_owner.add_persistent owner ident)
;;

let run_handle t (fn : Compiled.Fn.t) =
  Run_owner.handle (Option.value_exn (Lower.fn_owner t.lower fn.id))
;;

(* A run's function holds its run while it runs, as a frame slot. *)
let hold_owner t (fn : Compiled.Fn.t) ~frame =
  match fn.owner_slot with
  | None -> ()
  | Some slot -> Memory.store_addr (slot_addr frame slot) (run_handle t fn)
;;

let rec eval_expr t (frame : Frame.t) (expr : Compiled.Expr.t) ~tail ~dst
  : Step_result.t
  =
  match expr with
  | Lit lit ->
    (match lit with
     | Int n -> Memory.store_64 dst (Int64_u.of_int64 n)
     | Bool b -> Memory.store_8 dst (Int8_u.of_int (if b then 1 else 0))
     | Char c -> Memory.store_8 dst (Int8_u.of_int (Char.to_int c))
     | String s ->
       let addr = Runtime_state.alloc_static_string t.state s in
       Memory.store_addr dst addr
     | Unit -> ());
    Done
  | Local slot ->
    Layout_mem.copy slot.layout ~src:(slot_addr frame.frame slot) ~dst;
    Done
  | Capture place ->
    Layout_mem.copy place.layout ~src:(Addr.add frame.env place.offset) ~dst;
    Done
  | Self_closure ->
    let fn = Option.value_exn frame.fn in
    let env_owner = Memory.load_addr frame.frame in
    materialize_self_closure
      t
      frame
      ~fn
      ~placement:Heap
      ~env_owner
      ~env:frame.env
      ~dst;
    Done
  | Global { id; loc } ->
    let entry = ensure_global_ready t id ~loc in
    let g = Lower.global t.lower id in
    if is_boxed_mut g
    then (
      let blk = Memory.load_addr (Rt.Global.addr entry.storage) in
      Layout_mem.copy g.layout ~src:blk ~dst)
    else Layout_mem.copy g.layout ~src:(Rt.Global.addr entry.storage) ~dst;
    Done
  | Free_var { name; loc = _ } ->
    raise
      (Eval_failed
         (Error.create_s [%message "Free variable of code evaluated" name]))
  | Make_closure { fn; placement; env_layout; captures } ->
    if Array.is_empty captures && Option.is_none (Lower.fn_owner t.lower fn)
    then (
      let blk =
        Type_layout_util.addr_of_nativeint
          (Hashtbl.find_or_add t.immortal_closures fn ~default:(fun () ->
             Type_layout_util.addr_to_nativeint
               (Runtime_state.alloc_immortal_closure_block t.state ~fn_id:fn)))
      in
      Memory.store_addr dst blk;
      Done)
    else (
      let rt = Runtime_state.rt t.state in
      let has_ds_ptr = captures_have_data_stack t frame captures in
      let placement = Frame.resolve_placement rt frame ~placement ~has_ds_ptr in
      let blk =
        Runtime_state.alloc_closure_block
          t.state
          ~placement
          ~fn_id:fn
          ~env_layout
      in
      Memory.store_addr dst blk;
      let dst_env = Runtime_objects.closure_env blk in
      for i = 0 to Array.length captures - 1 do
        let cap = captures.(i) in
        let dst_c = Addr.add dst_env cap.dst.offset in
        match cap.src with
        | Local slot ->
          Layout_mem.copy
            cap.dst.layout
            ~src:(slot_addr frame.frame slot)
            ~dst:dst_c
        | Outer_capture place ->
          Layout_mem.copy
            cap.dst.layout
            ~src:(Addr.add frame.env place.offset)
            ~dst:dst_c
        | Self_closure ->
          let cur_fn = Option.value_exn frame.fn in
          let env_owner = Memory.load_addr frame.frame in
          materialize_self_closure
            t
            frame
            ~fn:cur_fn
            ~placement
            ~env_owner
            ~env:frame.env
            ~dst:dst_c
      done;
      Done)
  | Call_direct { fn; args; arg_slots; tail = call_tail; loc } ->
    eval_args_into_slots t frame args arg_slots;
    let callee = Lower.fn t.lower fn in
    if tail && call_tail
    then (
      stage_direct_tail_call t ~callee ~loc ~frame:frame.frame ~arg_slots;
      Tail_call)
    else (
      Frame.ensure_region_open (Runtime_state.rt t.state) frame;
      call_fn
        t
        ~loc
        callee
        ~env_owner:(Addr.null ())
        ~dst
        ~init_params:(fun ~frame:callee_frame ->
          for i = 0 to Array.length callee.params - 1 do
            let src_slot = arg_slots.(i) in
            let dst_slot = callee.params.(i) in
            Layout_mem.copy
              dst_slot.layout
              ~src:(slot_addr frame.frame src_slot)
              ~dst:(slot_addr callee_frame dst_slot)
          done);
      Done)
  | Call_indirect { fn; fn_slot; arg; arg_slot; tail = call_tail; loc } ->
    eval_into_slot t frame fn fn_slot;
    eval_into_slot t frame arg arg_slot;
    call_indirect t frame ~fn_slot ~arg_slot ~tail:(tail && call_tail) ~loc ~dst
  | Prim_op { op; args; arg_slots; loc } ->
    eval_args_into_slots t frame args arg_slots;
    Prim_eval.eval_prim_op
      op
      ~frame:frame.frame
      ~arg_slots
      ~dst
      ~raise_prim_exn:(raise_prim_exn t ~loc);
    Done
  | Prim_call { prim; args; arg_slots; loc } ->
    eval_args_into_slots t frame args arg_slots;
    (match
       Prim_eval.eval_prim_slots
         ~state:t.state
         ~runtime_types:(Lower.runtime_types t.lower)
         ~io:(io t)
         ~is_compile_time:(Phase.is_compile_time t.phase)
         ~loc
         prim
         ~frame:frame.frame
         ~arg_slots
         ~dst
         ~raise_prim_exn:(raise_prim_exn t ~loc)
     with
     | Ok () -> Done
     | Error err -> raise (Eval_failed err))
  | Prim_partial { prim; args; arg_slots; placement = _; loc = _ } ->
    eval_args_into_slots t frame args arg_slots;
    let applied =
      List.init (Array.length arg_slots) ~f:(fun i ->
        let slot = arg_slots.(i) in
        Runtime_objects.Value_snapshot.of_memory
          ~ty:Type.unit
          ~layout:slot.layout
          ~src:(slot_addr frame.frame slot))
    in
    let handle =
      Runtime_state.alloc_handle
        t.state
        Runtime_objects.Callable.handle_kind
        (Prim { prim; applied })
    in
    Memory.store_addr dst handle;
    Done
  | Prim_val { prim; placement = _ } ->
    let handle =
      Runtime_state.alloc_handle
        t.state
        Runtime_objects.Callable.handle_kind
        (Prim { prim; applied = [] })
    in
    Memory.store_addr dst handle;
    Done
  | Ptr_make { value; value_slot; content_layout; content_ty; placement }
  | Box_make { value; value_slot; content_layout; content_ty; placement } ->
    eval_into_slot t frame value value_slot;
    let rt = Runtime_state.rt t.state in
    let src = slot_addr frame.frame value_slot in
    let has_ds_ptr =
      Layout_mem.layout_has_data_stack rt content_layout ~addr:src
    in
    let placement = Frame.resolve_placement rt frame ~placement ~has_ds_ptr in
    let blk = Runtime_state.alloc_block t.state ~placement content_layout in
    Runtime_state.register_cell t.state blk content_ty;
    Memory.store_addr dst blk;
    Layout_mem.copy content_layout ~src ~dst:blk;
    Done
  | Intrinsic_call
      { intrinsic; args; arg_slots; intrinsic_info; placement; loc } ->
    eval_args_into_slots t frame args arg_slots;
    let rt = Runtime_state.rt t.state in
    let has_ds_ptr =
      match intrinsic with
      | Array_make ->
        let val_slot = arg_slots.(1) in
        Layout_mem.layout_has_data_stack
          rt
          val_slot.layout
          ~addr:(slot_addr frame.frame val_slot)
      | _ -> false
    in
    let array_placement =
      Frame.resolve_placement rt frame ~placement ~has_ds_ptr
    in
    let arg_addrs =
      Array.map arg_slots ~f:(fun slot ->
        { Intrinsic_eval.Arg.layout = slot.layout
        ; addr = slot_addr frame.frame slot
        })
    in
    (match
       Intrinsic_eval.eval
         ~state:t.state
         ~runtime_types:(Lower.runtime_types t.lower)
         ~is_compile_time:(Phase.is_compile_time t.phase)
         ~reflect:(Phase.reflect t.phase)
         ~viewpoint_seal:(Lower.viewpoint_seal t.lower)
         ~run_code:(run_code t)
         ~raise_stag_exn:(raise_stag_exn t)
         ~raise_prim_exn:(raise_prim_exn t ~loc)
         ~resolve_box_placement:(fun ~has_ds_ptr ->
           Frame.resolve_intrinsic_box_placement
             (Runtime_state.rt t.state)
             frame
             ~tail
             ~has_ds_ptr)
         ~array_placement
         ~intrinsic_info
         ~loc
         intrinsic
         ~args:arg_addrs
         ~dst
     with
     | Ok () -> Done
     | Error err -> raise (Eval_failed err))
  | Intrinsic_partial
      { intrinsic
      ; args
      ; arg_slots
      ; intrinsic_info
      ; param_layouts = _
      ; result_layout = _
      ; placement
      ; loc = _
      } ->
    eval_args_into_slots t frame args arg_slots;
    let rt = Runtime_state.rt t.state in
    let has_ds_ptr =
      Array.exists arg_slots ~f:(fun slot ->
        Layout_mem.layout_has_data_stack
          rt
          slot.layout
          ~addr:(slot_addr frame.frame slot))
    in
    let placement = Frame.resolve_placement rt frame ~placement ~has_ds_ptr in
    let arg_layouts = Array.map arg_slots ~f:(fun (s : Slot.t) -> s.layout) in
    let desc =
      Runtime_objects.Partial_table.intern_intrinsic
        (Runtime_state.partial_table t.state)
        ~intrinsic
        ~intrinsic_info
        ~arg_layouts
    in
    let blk =
      Runtime_state.alloc_intrinsic_partial_block t.state ~placement desc
    in
    Memory.store_addr dst blk;
    let payload = Runtime_objects.Intrinsic_partial_desc.payload blk in
    for i = 0 to Array.length arg_slots - 1 do
      let src_slot = arg_slots.(i) in
      let dst_slot = desc.arg_slots.(i) in
      Layout_mem.copy
        src_slot.layout
        ~src:(slot_addr frame.frame src_slot)
        ~dst:(slot_addr payload dst_slot)
    done;
    Done
  | Intrinsic_val
      { intrinsic
      ; intrinsic_info
      ; param_layouts = _
      ; result_layout = _
      ; placement = _
      ; loc = _
      } ->
    let handle =
      Runtime_state.alloc_handle
        t.state
        Runtime_objects.Callable.handle_kind
        (Intrinsic { intrinsic; intrinsic_info })
    in
    Memory.store_addr dst handle;
    Done
  | External_call { symbol; kind; args; arg_slots; loc } ->
    eval_args_into_slots t frame args arg_slots;
    (match kind with
     | Js _ ->
       raise_runtime_error
         ~loc
         (sprintf
            "JS external %S cannot be called outside the JS backend"
            symbol)
     | C { signature; at_compile_time } ->
       (match
          C_call.call_slots
            t.c_functions
            ~symbol
            ~signature
            ~at_compile_time
            ~is_compile_time:(Phase.is_compile_time t.phase)
            ~frame:frame.frame
            ~arg_slots
            ~dst
        with
        | Ok () -> Done
        | Error (Sys_error msg) -> raise_prim_exn t ~loc (Sys_error msg)
        | Error (Failure msg) -> raise_prim_exn t ~loc (Failure msg)
        | Error (Runtime_error msg) -> raise_runtime_error ~loc msg))
  | External_val { symbol; kind = Js { arity = 0; _ }; loc } ->
    raise_runtime_error
      ~loc
      (sprintf
         "JS external %S cannot be evaluated outside the JS backend"
         symbol)
  | External_val { symbol; kind; loc = _ } ->
    let handle =
      Runtime_state.alloc_handle
        t.state
        Runtime_objects.Callable.handle_kind
        (External { symbol; kind; applied = [] })
    in
    Memory.store_addr dst handle;
    Done
  | Tuple items | Record items ->
    for i = 0 to Array.length items - 1 do
      let (place : Layout.Place.t), sub_expr = items.(i) in
      ignore
        (eval_expr t frame sub_expr ~tail:false ~dst:(Addr.add dst place.offset)
         : Step_result.t)
    done;
    Done
  | Array { elem_layout; items; item_slots; placement; loc } ->
    eval_args_into_slots t frame items item_slots;
    let rt = Runtime_state.rt t.state in
    let has_ds_ptr =
      Array.exists item_slots ~f:(fun slot ->
        Layout_mem.layout_has_data_stack
          rt
          elem_layout
          ~addr:(slot_addr frame.frame slot))
    in
    let placement = Frame.resolve_placement rt frame ~placement ~has_ds_ptr in
    (match
       Array_mem.of_slots
         t.state
         ~placement
         ~elem_layout
         ~frame:frame.frame
         ~item_slots
         ~dst
     with
     | Ok () -> Done
     | Error `Overflow ->
       raise_prim_exn t ~loc (Invalid_argument "array literal overflow"))
  | Array_index { arr; arr_slot; idx; idx_slot; elem_layout; loc } ->
    eval_into_slot t frame arr arr_slot;
    eval_into_slot t frame idx idx_slot;
    let i = Memory.load_64 (slot_addr frame.frame idx_slot) in
    if not
         (Array_mem.get
            ~elem_layout
            ~arr:(slot_addr frame.frame arr_slot)
            ~idx:i
            ~dst)
    then raise_prim_exn t ~loc (Invalid_argument "index out of bounds");
    Done
  | Element_addr { arr; arr_slot; idx; idx_slot; elem_layout; loc } ->
    eval_into_slot t frame arr arr_slot;
    eval_into_slot t frame idx idx_slot;
    let i = Memory.load_64 (slot_addr frame.frame idx_slot) in
    let addr =
      Array_mem.element_addr
        ~elem_layout
        ~arr:(slot_addr frame.frame arr_slot)
        ~idx:i
    in
    if Addr.is_null addr
    then raise_prim_exn t ~loc (Invalid_argument "index out of bounds");
    Memory.store_addr dst addr;
    Done
  | Interior { base; base_slot; offset } ->
    eval_into_slot t frame base base_slot;
    Memory.store_addr
      dst
      (Addr.add (Memory.load_addr (slot_addr frame.frame base_slot)) offset);
    Done
  | Interior_at { base; base_slot; offset; offset_slot } ->
    eval_into_slot t frame base base_slot;
    eval_into_slot t frame offset offset_slot;
    Memory.store_addr
      dst
      (Addr.add
         (Memory.load_addr (slot_addr frame.frame base_slot))
         (Int64_u.to_int (Memory.load_64 (slot_addr frame.frame offset_slot))));
    Done
  | Array_index_set
      { arr; arr_slot; idx; idx_slot; value; value_slot; elem_layout; loc } ->
    eval_into_slot t frame arr arr_slot;
    eval_into_slot t frame idx idx_slot;
    eval_into_slot t frame value value_slot;
    let i = Memory.load_64 (slot_addr frame.frame idx_slot) in
    if not
         (Array_mem.set
            ~elem_layout
            ~arr:(slot_addr frame.frame arr_slot)
            ~idx:i
            ~value:(slot_addr frame.frame value_slot))
    then raise_prim_exn t ~loc (Invalid_argument "index out of bounds");
    Done
  | Record_update { base; base_slot; copy_fields; updates } ->
    eval_into_slot t frame base base_slot;
    let base_addr = slot_addr frame.frame base_slot in
    for i = 0 to Array.length copy_fields - 1 do
      let src_place, dst_place = copy_fields.(i) in
      Layout_mem.copy
        src_place.layout
        ~src:(Addr.add base_addr src_place.offset)
        ~dst:(Addr.add dst dst_place.offset)
    done;
    for i = 0 to Array.length updates - 1 do
      let dst_place, sub_expr = updates.(i) in
      ignore
        (eval_expr
           t
           frame
           sub_expr
           ~tail:false
           ~dst:(Addr.add dst dst_place.offset)
         : Step_result.t)
    done;
    Done
  | Poly_extend { added; base; base_slot; copy_fields } ->
    for i = 0 to Array.length added - 1 do
      let _, slot, sub_expr = added.(i) in
      eval_into_slot t frame sub_expr slot
    done;
    eval_into_slot t frame base base_slot;
    let base_addr = slot_addr frame.frame base_slot in
    for i = 0 to Array.length copy_fields - 1 do
      let src_place, dst_place = copy_fields.(i) in
      Layout_mem.copy
        src_place.layout
        ~src:(Addr.add base_addr src_place.offset)
        ~dst:(Addr.add dst dst_place.offset)
    done;
    for i = 0 to Array.length added - 1 do
      let dst_place, slot, _ = added.(i) in
      Layout_mem.copy
        dst_place.layout
        ~src:(slot_addr frame.frame slot)
        ~dst:(Addr.add dst dst_place.offset)
    done;
    Done
  | Poly_restrict { base; base_slot; copy_fields } ->
    eval_into_slot t frame base base_slot;
    let base_addr = slot_addr frame.frame base_slot in
    for i = 0 to Array.length copy_fields - 1 do
      let src_place, dst_place = copy_fields.(i) in
      Layout_mem.copy
        src_place.layout
        ~src:(Addr.add base_addr src_place.offset)
        ~dst:(Addr.add dst dst_place.offset)
    done;
    Done
  | Field { expr = inner; expr_slot; place } ->
    eval_into_slot t frame inner expr_slot;
    Layout_mem.copy
      place.layout
      ~src:(Addr.add (slot_addr frame.frame expr_slot) place.offset)
      ~dst;
    Done
  | Construct { case = _; write_plan; args } ->
    for i = 0 to Array.length args - 1 do
      let _, slot, sub_expr = args.(i) in
      eval_into_slot t frame sub_expr slot
    done;
    (match write_plan with
     | None -> ()
     | Some plan ->
       Layout_mem.zero_plan_ptrs plan ~dst;
       for i = 0 to Array.length args - 1 do
         let place, slot, _ = args.(i) in
         Layout_mem.copy
           place.layout
           ~src:(slot_addr frame.frame slot)
           ~dst:(Addr.add dst place.offset)
       done;
       Layout_mem.write_plan_tag plan ~dst);
    Done
  | Construct_exn { name; payload_layout; args; arg_tys } ->
    for i = 0 to Array.length args - 1 do
      let _, slot, sub_expr = args.(i) in
      eval_into_slot t frame sub_expr slot
    done;
    let desc =
      Runtime_objects.Exn_table.intern
        (Runtime_state.exn_table t.state)
        ~name
        ~arg_tys
        ~payload_layout
    in
    let blk =
      Runtime_state.alloc_exn_block t.state ~exn_id:desc.id ~payload_layout
    in
    Memory.store_addr dst blk;
    let payload = Runtime_objects.exn_payload blk in
    for i = 0 to Array.length args - 1 do
      let place, slot, _ = args.(i) in
      Layout_mem.copy
        place.layout
        ~src:(slot_addr frame.frame slot)
        ~dst:(Addr.add payload place.offset)
    done;
    Done
  | Deref { ptr; ptr_slot; content_layout } ->
    eval_into_slot t frame ptr ptr_slot;
    let blk = Memory.load_addr (slot_addr frame.frame ptr_slot) in
    Layout_mem.copy content_layout ~src:blk ~dst;
    Done
  | Store { ptr; ptr_slot; place; value; value_slot } ->
    eval_into_slot t frame ptr ptr_slot;
    eval_into_slot t frame value value_slot;
    let blk = Memory.load_addr (slot_addr frame.frame ptr_slot) in
    Layout_mem.copy
      place.layout
      ~src:(slot_addr frame.frame value_slot)
      ~dst:(Addr.add blk place.offset);
    Done
  | Let { slot; body; in_ } | Let_mut { slot; body; in_ } ->
    eval_into_slot t frame body slot;
    eval_expr t frame in_ ~tail ~dst
  | Let_mut_cell
      { slot
      ; value_slot
      ; content_layout
      ; content_ty
      ; placement
      ; recursive = true
      ; body
      ; in_
      } ->
    let blk = Runtime_state.alloc_block t.state ~placement content_layout in
    Runtime_state.register_cell t.state blk content_ty;
    Memory.store_addr (slot_addr frame.frame slot) blk;
    eval_into_slot t frame body value_slot;
    let blk = Memory.load_addr (slot_addr frame.frame slot) in
    Layout_mem.copy
      content_layout
      ~src:(slot_addr frame.frame value_slot)
      ~dst:blk;
    eval_expr t frame in_ ~tail ~dst
  | Let_mut_cell
      { slot
      ; value_slot
      ; content_layout
      ; content_ty
      ; placement
      ; recursive = false
      ; body
      ; in_
      } ->
    eval_into_slot t frame body value_slot;
    let rt = Runtime_state.rt t.state in
    let src = slot_addr frame.frame value_slot in
    let has_ds_ptr =
      Layout_mem.layout_has_data_stack rt content_layout ~addr:src
    in
    let placement = Frame.resolve_placement rt frame ~placement ~has_ds_ptr in
    let blk = Runtime_state.alloc_block t.state ~placement content_layout in
    Runtime_state.register_cell t.state blk content_ty;
    Memory.store_addr (slot_addr frame.frame slot) blk;
    Layout_mem.copy content_layout ~src ~dst:blk;
    eval_expr t frame in_ ~tail ~dst
  | Assign_local { slot; value; value_slot } ->
    eval_into_slot t frame value value_slot;
    Layout_mem.copy
      slot.layout
      ~src:(slot_addr frame.frame value_slot)
      ~dst:(slot_addr frame.frame slot);
    Done
  | Assign_global { global; value; value_slot; loc } ->
    eval_into_slot t frame value value_slot;
    let entry = ensure_global_ready t global ~loc in
    let g = Lower.global t.lower global in
    let src = slot_addr frame.frame value_slot in
    if is_boxed_mut g
    then (
      let blk = Memory.load_addr (Rt.Global.addr entry.storage) in
      Layout_mem.copy g.layout ~src ~dst:blk)
    else Layout_mem.copy g.layout ~src ~dst:(Rt.Global.addr entry.storage);
    Done
  | Seq { first; first_slot; second } ->
    eval_into_slot t frame first first_slot;
    eval_expr t frame second ~tail ~dst
  | Region { body; clear_words = first_word, count } ->
    let entry : Region_entry.t =
      { mark = Runtime_state.region_enter t.state; exited = false }
    in
    frame.inner_regions := entry :: !(frame.inner_regions);
    Exn.protect
      ~finally:(fun () ->
        (match !(frame.inner_regions) with
         | top :: rest when phys_equal top entry -> frame.inner_regions := rest
         | others ->
           frame.inner_regions
           := List.filter others ~f:(fun r -> not (phys_equal r entry)));
        if not entry.exited
        then (
          entry.exited <- true;
          Runtime_state.region_exit t.state entry.mark);
        if count > 0
        then
          Memory.fill_zero
            (Addr.add frame.frame (first_word * 8))
            ~bytes:(count * 8))
      ~f:(fun () ->
        ignore (eval_expr t frame body ~tail:false ~dst : Step_result.t));
    Done
  | Machine { entry; blocks; loc } ->
    let rec run expr : Step_result.t =
      match eval_expr t frame expr ~tail:false ~dst with
      | Goto block ->
        (* A loop of the coroutine's body: as a tail call would be. *)
        (match Budget.tail_step t.budget ~loc with
         | Ok () -> run blocks.(block)
         | Error err -> raise (Eval_failed err))
      | (Done | Tail_call) as result -> result
    in
    run entry
  | Goto block -> Goto block
  | Exclave inner ->
    let rt = Runtime_state.rt t.state in
    let frame =
      match !(frame.inner_regions) with
      | entry :: rest ->
        frame.inner_regions := rest;
        if not entry.exited
        then (
          entry.exited <- true;
          Runtime_state.region_exit t.state entry.mark;
          clear_dangling_frame_ptrs t frame);
        frame
      | [] ->
        let env_owner =
          match frame.fn with
          | None -> Addr.null ()
          | Some _ -> Memory.load_addr frame.frame
        in
        (match
           Fn_region.exclave t.state frame.fn_region ~snapshot:(fun () ->
             match frame.fn with
             | Some fn
               when (not (Addr.is_non_pointer env_owner))
                    && Rt.data_stack_contains rt env_owner ->
               Some
                 ( fn
                 , Runtime_objects.Value_snapshot.of_memory
                     ~ty:Type.unit
                     ~layout:fn.env_layout
                     ~src:frame.env )
             | _ -> None)
         with
         | Some saved_env ->
           let frame =
             match saved_env with
             | Some (fn, snap)
               when not (Rt.data_stack_live_contains rt env_owner) ->
               let blk =
                 Runtime_state.alloc_closure_block
                   t.state
                   ~placement:Region
                   ~fn_id:fn.id
                   ~env_layout:fn.env_layout
               in
               Memory.store_addr frame.frame blk;
               let env = Runtime_objects.closure_env blk in
               Runtime_objects.Value_snapshot.write_to_memory snap ~dst:env;
               { frame with env }
             | _ -> frame
           in
           clear_dangling_frame_ptrs t frame;
           frame
         | None -> frame)
    in
    eval_expr t frame inner ~tail ~dst
  | Match
      { scrutinee; scrutinee_slot; scrutinee_ty; cases; exception_cases; loc }
    ->
    if Array.is_empty exception_cases
    then (
      eval_into_slot t frame scrutinee scrutinee_slot;
      eval_value_cases
        t
        frame
        ~scrutinee_slot
        ~scrutinee_ty
        ~cases
        ~tail
        ~loc
        ~dst)
    else (
      let raised =
        match eval_into_slot t frame scrutinee scrutinee_slot with
        | () -> None
        | exception Stag_raised raised_loc -> Some raised_loc
      in
      match raised with
      | None ->
        eval_value_cases
          t
          frame
          ~scrutinee_slot
          ~scrutinee_ty
          ~cases
          ~tail
          ~loc
          ~dst
      | Some raised_loc ->
        let rt = Runtime_state.rt t.state in
        let pending = Rt.Global.addr t.pending_exn in
        let exn_addr = Memory.load_addr pending in
        let exn_slot = Rt.shadow_push rt ~slots:1 in
        Memory.store_addr exn_slot exn_addr;
        Memory.store_addr pending (Addr.null ());
        let matched_body =
          Exn.protect
            ~finally:(fun () -> Rt.shadow_pop_frame rt)
            ~f:(fun () ->
              match
                find_matching_case
                  t
                  frame
                  ~load_global_ptr:(load_global_ptr t)
                  ~load_global_i64:(load_global_i64 t)
                  ~src:exn_slot
                  exception_cases
              with
              | Some body -> Some body
              | None ->
                Memory.store_addr pending (Memory.load_addr exn_slot);
                None)
        in
        (match matched_body with
         | Some body -> eval_expr t frame body ~tail ~dst
         | None -> raise (Stag_raised raised_loc)))
  | Quote
      { body; viewpoint; types = _; splices; captures; placement = _; level } ->
    let run_quote ~self_closure : Step_result.t =
      let eval_splice idx ~dst:splice_dst =
        let splice_expr, _splice_slot, _sealed_ty = splices.(idx) in
        try
          ignore
            (eval_expr t frame splice_expr ~tail:false ~dst:splice_dst
             : Step_result.t);
          Ok ()
        with
        | Eval_failed err -> Error err
      in
      match
        Quote_eval.eval_quote
          ~state:t.state
          ~runtime_types:(Lower.runtime_types t.lower)
          ~stamps:t.stamps
          ~budget:t.budget
          ~find_persistent:(Lower.persistent_entry t.lower)
          ~frame:frame.frame
          ~env:frame.env
          ~self_closure
          ~body
          ~viewpoint
          ~captures
          ~level
          ~eval_splice
          ~splice_sealed_ty:(fun idx ->
            let _, _, sealed_ty = splices.(idx) in
            sealed_ty)
          ~dst
      with
      | Ok () -> Done
      | Error err -> raise (Eval_failed err)
    in
    if captures_use_self_closure captures
    then (
      let rt = Runtime_state.rt t.state in
      let self_slot = Rt.shadow_push rt ~slots:1 in
      Exn.protect
        ~finally:(fun () -> Rt.shadow_pop_frame rt)
        ~f:(fun () ->
          let fn = Option.value_exn frame.fn in
          let env_owner = Memory.load_addr frame.frame in
          materialize_self_closure
            t
            frame
            ~fn
            ~placement:Heap
            ~env_owner
            ~env:frame.env
            ~dst:self_slot;
          run_quote ~self_closure:(Memory.load_addr self_slot)))
    else run_quote ~self_closure:(Addr.null ())
  | Type_val ty_expr ->
    let handle =
      Runtime_state.alloc_handle
        t.state
        Runtime_objects.Type_val.handle_kind
        ty_expr
    in
    Memory.store_addr dst handle;
    Done
  | Expect expected ->
    (match t.phase with
     | Expect_test { on_expect } ->
       on_expect expected;
       Done
     | Run_time | Compile_time _ ->
       raise
         (Eval_failed
            (Error.create_s
               [%message "[%expect] outside a running expect test"])))
  | Error loc -> raise_reached_error ~loc
  | Pack { placement; pkg_layout; slots; meta } ->
    for i = 0 to Array.length slots - 1 do
      match snd slots.(i) with
      | Val { expr; slot }
      | Unsized_val_inline { expr; slot; _ }
      | Exn_tag_expr { expr; slot } -> eval_into_slot t frame expr slot
      | Mut_local _ | Mut_local_inline _ | Mut_capture _ | Exn_static _ -> ()
      | Mut_global { global; loc } ->
        ignore (ensure_global_ready t global ~loc : Global_entry.t)
      | Unsized_val_pkg_slot { pkg; pkg_slot; _ }
      | Mut_pkg_slot { pkg; pkg_slot; _ }
      | Exn_pkg_slot { pkg; pkg_slot; _ } -> eval_into_slot t frame pkg pkg_slot
    done;
    let rt = Runtime_state.rt t.state in
    let has_ds_ptr =
      Array.exists slots ~f:(fun (_, slot_op) ->
        match slot_op with
        | Val { slot; _ }
        | Unsized_val_inline { slot; _ }
        | Mut_local_inline { slot; _ } ->
          Layout_mem.layout_has_data_stack
            rt
            slot.layout
            ~addr:(slot_addr frame.frame slot)
        | Mut_local cell_slot ->
          addr_is_data_stack rt (slot_addr frame.frame cell_slot)
        | Mut_capture cell_place ->
          addr_is_data_stack rt (Addr.add frame.env cell_place.offset)
        | Mut_global _ | Exn_static _ | Exn_tag_expr _ | Exn_pkg_slot _ -> false
        | Unsized_val_pkg_slot { pkg_slot; place = src_place; _ }
        | Mut_pkg_slot { pkg_slot; place = src_place; _ } ->
          let src_pkg = Memory.load_addr (slot_addr frame.frame pkg_slot) in
          addr_is_data_stack rt (Addr.add src_pkg src_place.offset))
    in
    let placement = Frame.resolve_placement rt frame ~placement ~has_ds_ptr in
    let blk = Runtime_state.alloc_block t.state ~placement pkg_layout in
    Memory.store_addr dst blk;
    for i = 0 to Array.length slots - 1 do
      let dst_place, slot_op = slots.(i) in
      let slot_dst = Addr.add blk dst_place.offset in
      match slot_op with
      | Val { slot; _ } ->
        Layout_mem.copy
          dst_place.layout
          ~src:(slot_addr frame.frame slot)
          ~dst:slot_dst
      | Unsized_val_inline { slot; trail_place; trail_addr_offset; _ }
      | Mut_local_inline { slot; trail_place; trail_addr_offset } ->
        Layout_mem.copy
          trail_place.layout
          ~src:(slot_addr frame.frame slot)
          ~dst:(Addr.add blk trail_place.offset);
        Memory.store_addr slot_dst (Addr.add blk trail_addr_offset)
      | Mut_local cell_slot ->
        Memory.store_addr
          slot_dst
          (Memory.load_addr (slot_addr frame.frame cell_slot))
      | Mut_capture cell_place ->
        Memory.store_addr
          slot_dst
          (Memory.load_addr (Addr.add frame.env cell_place.offset))
      | Mut_global { global; loc } ->
        let entry = ensure_global_ready t global ~loc in
        Memory.store_addr
          slot_dst
          (Memory.load_addr (Rt.Global.addr entry.storage))
      | Unsized_val_pkg_slot { pkg_slot; place = src_place; _ }
      | Mut_pkg_slot { pkg_slot; place = src_place; _ } ->
        let src_pkg = Memory.load_addr (slot_addr frame.frame pkg_slot) in
        let cell_ptr = Memory.load_addr (Addr.add src_pkg src_place.offset) in
        Memory.store_addr slot_dst cell_ptr
      | Exn_static name ->
        let desc =
          Runtime_objects.Exn_table.intern
            (Runtime_state.exn_table t.state)
            ~name
            ~arg_tys:[||]
            ~payload_layout:Slot.unit_layout
        in
        Memory.store_64 slot_dst (Int64_u.of_int desc.id)
      | Exn_tag_expr { slot; _ } ->
        Memory.store_64 slot_dst (Memory.load_64 (slot_addr frame.frame slot))
      | Exn_pkg_slot { pkg_slot; place = src_place; _ } ->
        let src_pkg = Memory.load_addr (slot_addr frame.frame pkg_slot) in
        let exn_id = Memory.load_64 (Addr.add src_pkg src_place.offset) in
        Memory.store_64 slot_dst exn_id
    done;
    if Rt.heap_is_live rt blk || Rt.data_stack_live_contains rt blk
    then (
      let resolve_from_pkg ~fallback pkg_slot src_index =
        let src_pkg = Memory.load_addr (slot_addr frame.frame pkg_slot) in
        match Runtime_state.find_package t.state src_pkg with
        | Some src_info when src_index < Array.length src_info.slots ->
          Option.value
            (Runtime_state.Package_info.Slot.ty src_info.slots.(src_index))
            ~default:fallback
        | _ -> fallback
      in
      let info_slots =
        Array.map meta.slots ~f:(fun (s : Compiled.Expr.package_meta_slot) ->
          match s with
          | Meta_val { place; ty; from_pkg_slot } ->
            let ty =
              match from_pkg_slot with
              | Some (pkg_slot, src_index) ->
                resolve_from_pkg ~fallback:ty pkg_slot src_index
              | None -> ty
            in
            Runtime_state.Package_info.Slot.Val { place; ty }
          | Meta_unsized_val_inline
              { ptr_place; trail_place; trail_addr_offset; ty } ->
            Unsized_val_inline { ptr_place; trail_place; trail_addr_offset; ty }
          | Meta_unsized_val_pkg_slot { ptr_place; pkg_slot; src_index; ty } ->
            let ty = resolve_from_pkg ~fallback:ty pkg_slot src_index in
            Unsized_val_ptr { ptr_place; ty }
          | Meta_mut_ptr { ptr_place; ty; from_pkg_slot } ->
            let ty =
              match from_pkg_slot with
              | Some (pkg_slot, src_index) ->
                resolve_from_pkg ~fallback:ty pkg_slot src_index
              | None -> ty
            in
            Mut_ptr { ptr_place; ty }
          | Meta_mut_inline { ptr_place; trail_place; trail_addr_offset; ty } ->
            Mut_inline { ptr_place; trail_place; trail_addr_offset; ty }
          | Meta_exn { place } -> Exn { place })
      in
      Runtime_state.register_package
        t.state
        blk
        { layout = meta.layout; slots = info_slots });
    Done
  | Package_get { pkg; pkg_slot; place } ->
    eval_into_slot t frame pkg pkg_slot;
    let blk = Memory.load_addr (slot_addr frame.frame pkg_slot) in
    Layout_mem.copy place.layout ~src:(Addr.add blk place.offset) ~dst;
    Done
  | Package_get_mut { pkg; pkg_slot; place; content_layout } ->
    eval_into_slot t frame pkg pkg_slot;
    let blk = Memory.load_addr (slot_addr frame.frame pkg_slot) in
    let cell = Memory.load_addr (Addr.add blk place.offset) in
    Layout_mem.copy content_layout ~src:cell ~dst;
    Done
  | Package_set_mut { pkg; pkg_slot; place; content_layout; value; value_slot }
    ->
    eval_into_slot t frame pkg pkg_slot;
    eval_into_slot t frame value value_slot;
    let blk = Memory.load_addr (slot_addr frame.frame pkg_slot) in
    let cell = Memory.load_addr (Addr.add blk place.offset) in
    Layout_mem.copy
      content_layout
      ~src:(slot_addr frame.frame value_slot)
      ~dst:cell;
    Done
  | Package_addr_inline { pkg; pkg_slot; offset } ->
    eval_into_slot t frame pkg pkg_slot;
    let blk = Memory.load_addr (slot_addr frame.frame pkg_slot) in
    Memory.store_addr dst (Addr.add blk offset);
    Done
  | Package_addr_ptr { pkg; pkg_slot; place } ->
    eval_into_slot t frame pkg pkg_slot;
    let blk = Memory.load_addr (slot_addr frame.frame pkg_slot) in
    let cell = Memory.load_addr (Addr.add blk place.offset) in
    Memory.store_addr dst cell;
    Done
  | Fresh_exn { name } ->
    let id =
      Runtime_objects.Exn_table.fresh_generative
        (Runtime_state.exn_table t.state)
        ~name
    in
    Memory.store_64 dst (Int64_u.of_int id);
    Done
  | Dynamic_exn_construct { source; payload_layout; args; arg_tys } ->
    (match source with
     | Static _ -> ()
     | Tag_expr { expr; slot } -> eval_into_slot t frame expr slot
     | Pkg_slot { pkg; pkg_slot; _ } -> eval_into_slot t frame pkg pkg_slot);
    for i = 0 to Array.length args - 1 do
      let _, slot, sub_expr = args.(i) in
      eval_into_slot t frame sub_expr slot
    done;
    let exn_table = Runtime_state.exn_table t.state in
    let desc =
      match source with
      | Static name ->
        Runtime_objects.Exn_table.intern
          exn_table
          ~name
          ~arg_tys
          ~payload_layout
      | Tag_expr { slot; _ } ->
        let tag_id =
          Int64_u.to_int (Memory.load_64 (slot_addr frame.frame slot))
        in
        Runtime_objects.Exn_table.intern_for_tag
          exn_table
          ~tag_id
          ~arg_tys
          ~payload_layout
      | Pkg_slot { pkg_slot; place; _ } ->
        let pkg_blk = Memory.load_addr (slot_addr frame.frame pkg_slot) in
        let tag_id =
          Int64_u.to_int (Memory.load_64 (Addr.add pkg_blk place.offset))
        in
        Runtime_objects.Exn_table.intern_for_tag
          exn_table
          ~tag_id
          ~arg_tys
          ~payload_layout
    in
    let blk =
      Runtime_state.alloc_exn_block t.state ~exn_id:desc.id ~payload_layout
    in
    Memory.store_addr dst blk;
    let payload = Runtime_objects.exn_payload blk in
    for i = 0 to Array.length args - 1 do
      let arg_place, slot, _ = args.(i) in
      Layout_mem.copy
        arg_place.layout
        ~src:(slot_addr frame.frame slot)
        ~dst:(Addr.add payload arg_place.offset)
    done;
    Done

and load_global_ptr t gid ~loc =
  let entry = ensure_global_ready t gid ~loc in
  Memory.load_addr (Rt.Global.addr entry.storage)

and load_global_i64 t gid ~loc =
  let entry = ensure_global_ready t gid ~loc in
  Int64_u.to_int (Memory.load_64 (Rt.Global.addr entry.storage))

and eval_into_slot t (frame : Frame.t) expr (slot : Slot.t) =
  ignore
    (eval_expr t frame expr ~tail:false ~dst:(slot_addr frame.frame slot)
     : Step_result.t)

and eval_args_into_slots t (frame : Frame.t) args arg_slots =
  for i = 0 to Array.length args - 1 do
    eval_into_slot t frame args.(i) arg_slots.(i)
  done

and eval_value_cases
  t
  (frame : Frame.t)
  ~scrutinee_slot
  ~scrutinee_ty
  ~cases
  ~tail
  ~loc
  ~dst
  =
  let src = slot_addr frame.frame scrutinee_slot in
  match
    find_matching_case
      t
      frame
      ~load_global_ptr:(load_global_ptr t)
      ~load_global_i64:(load_global_i64 t)
      ~src
      cases
  with
  | Some body -> eval_expr t frame body ~tail ~dst
  | None ->
    let formatted =
      Value.to_string_for_message_mem
        ~state:t.state
        ~runtime_types:(Lower.runtime_types t.lower)
        ~ty:scrutinee_ty
        ~layout:scrutinee_slot.layout
        ~src
    in
    raise_runtime_error
      ~loc
      ("Match failure: no case matches the value " ^ formatted)

and call_indirect
  t
  (frame : Frame.t)
  ~(fn_slot : Slot.t)
  ~(arg_slot : Slot.t)
  ~tail
  ~loc
  ~dst
  : Step_result.t
  =
  let callee_addr = Memory.load_addr (slot_addr frame.frame fn_slot) in
  dispatch_indirect t frame ~callee_addr ~arg_slot ~tail ~loc ~dst

and dispatch_indirect
  t
  (frame : Frame.t)
  ~callee_addr
  ~(arg_slot : Slot.t)
  ~tail
  ~loc
  ~dst
  : Step_result.t
  =
  match Header.kind (Header.load callee_addr) with
  | Bytes | Inline_bitmap | Desc_fixed ->
    let tag = Runtime_objects.closure_tag callee_addr in
    if tag >= 0
    then (
      let fn_id = Compiled.Fn_id.of_int tag in
      let callee = Lower.fn t.lower fn_id in
      let arity = Array.length callee.params in
      if arity = 1
      then
        if tail
        then (
          stage_closure_tail_call
            t
            ~callee
            ~env_owner:callee_addr
            ~loc
            ~frame:frame.frame
            ~arg_slot;
          Tail_call)
        else (
          Frame.ensure_region_open (Runtime_state.rt t.state) frame;
          call_fn
            t
            ~loc
            callee
            ~env_owner:callee_addr
            ~dst
            ~init_params:(fun ~frame:callee_frame ->
              let dst_slot = callee.params.(0) in
              Layout_mem.copy
                dst_slot.layout
                ~src:(slot_addr frame.frame arg_slot)
                ~dst:(slot_addr callee_frame dst_slot));
          Done)
      else (
        let placement =
          if Array.length callee.partials > 0
          then callee.partials.(0)
          else Compiled.Placement.Heap
        in
        let rt = Runtime_state.rt t.state in
        let has_ds_ptr =
          Layout_mem.layout_has_data_stack
            rt
            callee.env_layout
            ~addr:(Runtime_objects.closure_env callee_addr)
          || Layout_mem.layout_has_data_stack
               rt
               arg_slot.layout
               ~addr:(slot_addr frame.frame arg_slot)
        in
        let placement =
          Frame.resolve_partial_placement rt frame ~placement ~tail ~has_ds_ptr
        in
        let desc =
          Runtime_objects.Partial_table.intern
            (Runtime_state.partial_table t.state)
            ~fn_id
            ~applied_count:1
            ~env_layout:callee.env_layout
            ~arg_layouts:[| callee.params.(0).layout |]
        in
        let blk = Runtime_state.alloc_partial_block t.state ~placement desc in
        Memory.store_addr dst blk;
        let payload = Runtime_objects.Partial_desc.payload blk in
        Layout_mem.copy
          callee.env_layout
          ~src:(Runtime_objects.closure_env callee_addr)
          ~dst:(slot_addr payload desc.env_slot);
        Layout_mem.copy
          arg_slot.layout
          ~src:(slot_addr frame.frame arg_slot)
          ~dst:(slot_addr payload desc.arg_slots.(0));
        Done))
    else (
      match
        Runtime_objects.Partial_table.find_entry
          (Runtime_state.partial_table t.state)
          (-(tag + 1))
      with
      | Fn prev_desc ->
        let callee = Lower.fn t.lower prev_desc.fn_id in
        let arity = Array.length callee.params in
        let new_applied = prev_desc.applied_count + 1 in
        if new_applied = arity
        then
          if tail
          then (
            stage_partial_tail_call
              t
              ~callee
              ~partial_addr:callee_addr
              ~prev_desc
              ~loc
              ~frame:frame.frame
              ~arg_slot;
            Tail_call)
          else (
            let prev = Runtime_objects.Partial_desc.payload callee_addr in
            Frame.ensure_region_open (Runtime_state.rt t.state) frame;
            call_fn
              t
              ~loc
              callee
              ~env_owner:callee_addr
              ~dst
              ~init_params:(fun ~frame:callee_frame ->
                for i = 0 to prev_desc.applied_count - 1 do
                  let src_slot = prev_desc.arg_slots.(i) in
                  let dst_slot = callee.params.(i) in
                  Layout_mem.copy
                    dst_slot.layout
                    ~src:(slot_addr prev src_slot)
                    ~dst:(slot_addr callee_frame dst_slot)
                done;
                let last_dst = callee.params.(prev_desc.applied_count) in
                Layout_mem.copy
                  last_dst.layout
                  ~src:(slot_addr frame.frame arg_slot)
                  ~dst:(slot_addr callee_frame last_dst));
            Done)
        else (
          let placement =
            if prev_desc.applied_count < Array.length callee.partials
            then callee.partials.(prev_desc.applied_count)
            else Compiled.Placement.Heap
          in
          let rt = Runtime_state.rt t.state in
          let has_ds_ptr =
            Layout_mem.bitmap_has_data_stack
              rt
              prev_desc.payload_layout.ptr_bitmap
              ~addr:(Runtime_objects.Partial_desc.payload callee_addr)
            || Layout_mem.layout_has_data_stack
                 rt
                 arg_slot.layout
                 ~addr:(slot_addr frame.frame arg_slot)
          in
          let placement =
            Frame.resolve_partial_placement
              rt
              frame
              ~placement
              ~tail
              ~has_ds_ptr
          in
          let arg_layouts =
            Array.init new_applied ~f:(fun i -> callee.params.(i).layout)
          in
          let desc =
            Runtime_objects.Partial_table.intern
              (Runtime_state.partial_table t.state)
              ~fn_id:prev_desc.fn_id
              ~applied_count:new_applied
              ~env_layout:callee.env_layout
              ~arg_layouts
          in
          let blk = Runtime_state.alloc_partial_block t.state ~placement desc in
          Memory.store_addr dst blk;
          let prev = Runtime_objects.Partial_desc.payload callee_addr in
          let payload = Runtime_objects.Partial_desc.payload blk in
          Layout_mem.copy
            callee.env_layout
            ~src:(slot_addr prev prev_desc.env_slot)
            ~dst:(slot_addr payload desc.env_slot);
          for i = 0 to prev_desc.applied_count - 1 do
            let src_slot = prev_desc.arg_slots.(i) in
            let dst_slot = desc.arg_slots.(i) in
            Layout_mem.copy
              dst_slot.layout
              ~src:(slot_addr prev src_slot)
              ~dst:(slot_addr payload dst_slot)
          done;
          let last_dst = desc.arg_slots.(prev_desc.applied_count) in
          Layout_mem.copy
            arg_slot.layout
            ~src:(slot_addr frame.frame arg_slot)
            ~dst:(slot_addr payload last_dst);
          Done)
      | Intrinsic prev_desc ->
        let prev_count = Array.length prev_desc.arg_layouts in
        let new_applied = prev_count + 1 in
        let rt = Runtime_state.rt t.state in
        if new_applied = Intrinsic.arity prev_desc.intrinsic
        then (
          let prev =
            Runtime_objects.Intrinsic_partial_desc.payload callee_addr
          in
          let args =
            Array.init new_applied ~f:(fun i ->
              if i < prev_count
              then (
                let slot = prev_desc.arg_slots.(i) in
                { Intrinsic_eval.Arg.layout = prev_desc.arg_layouts.(i)
                ; addr = slot_addr prev slot
                })
              else
                { Intrinsic_eval.Arg.layout = arg_slot.layout
                ; addr = slot_addr frame.frame arg_slot
                })
          in
          let has_ds_ptr =
            match prev_desc.intrinsic with
            | Array_make ->
              Layout_mem.layout_has_data_stack
                rt
                arg_slot.layout
                ~addr:(slot_addr frame.frame arg_slot)
            | _ -> false
          in
          let array_placement =
            Frame.resolve_placement rt frame ~placement:Heap ~has_ds_ptr
          in
          match
            Intrinsic_eval.eval
              ~state:t.state
              ~runtime_types:(Lower.runtime_types t.lower)
              ~is_compile_time:(Phase.is_compile_time t.phase)
              ~reflect:(Phase.reflect t.phase)
              ~viewpoint_seal:(Lower.viewpoint_seal t.lower)
              ~run_code:(run_code t)
              ~raise_stag_exn:(raise_stag_exn t)
              ~raise_prim_exn:(raise_prim_exn t ~loc)
              ~resolve_box_placement:(fun ~has_ds_ptr ->
                Frame.resolve_intrinsic_box_placement
                  (Runtime_state.rt t.state)
                  frame
                  ~tail
                  ~has_ds_ptr)
              ~array_placement
              ~intrinsic_info:prev_desc.intrinsic_info
              ~loc
              prev_desc.intrinsic
              ~args
              ~dst
          with
          | Ok () -> Done
          | Error err -> raise (Eval_failed err))
        else (
          let has_ds_ptr =
            Layout_mem.bitmap_has_data_stack
              rt
              prev_desc.payload_layout.ptr_bitmap
              ~addr:(Runtime_objects.Intrinsic_partial_desc.payload callee_addr)
            || Layout_mem.layout_has_data_stack
                 rt
                 arg_slot.layout
                 ~addr:(slot_addr frame.frame arg_slot)
          in
          let placement =
            Frame.resolve_intrinsic_box_placement rt frame ~tail ~has_ds_ptr
          in
          let arg_layouts =
            Array.init new_applied ~f:(fun i ->
              if i < prev_count
              then prev_desc.arg_layouts.(i)
              else arg_slot.layout)
          in
          let desc =
            Runtime_objects.Partial_table.intern_intrinsic
              (Runtime_state.partial_table t.state)
              ~intrinsic:prev_desc.intrinsic
              ~intrinsic_info:prev_desc.intrinsic_info
              ~arg_layouts
          in
          let blk =
            Runtime_state.alloc_intrinsic_partial_block t.state ~placement desc
          in
          Memory.store_addr dst blk;
          let prev =
            Runtime_objects.Intrinsic_partial_desc.payload callee_addr
          in
          let payload = Runtime_objects.Intrinsic_partial_desc.payload blk in
          for i = 0 to prev_count - 1 do
            let src_slot = prev_desc.arg_slots.(i) in
            let dst_slot = desc.arg_slots.(i) in
            Layout_mem.copy
              dst_slot.layout
              ~src:(slot_addr prev src_slot)
              ~dst:(slot_addr payload dst_slot)
          done;
          let last_dst = desc.arg_slots.(prev_count) in
          Layout_mem.copy
            arg_slot.layout
            ~src:(slot_addr frame.frame arg_slot)
            ~dst:(slot_addr payload last_dst);
          Done))
  | Handle ->
    (match
       Runtime_state.get_handle
         t.state
         Runtime_objects.Callable.handle_kind
         callee_addr
     with
     | Some (Prim { prim; applied }) ->
       if List.length applied + 1 < Prim.arity prim
       then (
         let snap =
           Runtime_objects.Value_snapshot.of_memory
             ~ty:Type.unit
             ~layout:arg_slot.layout
             ~src:(slot_addr frame.frame arg_slot)
         in
         let handle =
           Runtime_state.alloc_handle
             t.state
             Runtime_objects.Callable.handle_kind
             (Prim { prim; applied = applied @ [ snap ] })
         in
         Memory.store_addr dst handle;
         Done)
       else (
         match
           Prim_eval.eval_prim_snapshots
             ~state:t.state
             ~runtime_types:(Lower.runtime_types t.lower)
             ~io:(io t)
             ~is_compile_time:(Phase.is_compile_time t.phase)
             ~loc
             prim
             ~applied
             ~last:(slot_addr frame.frame arg_slot)
             ~dst
             ~raise_prim_exn:(raise_prim_exn t ~loc)
         with
         | Ok () -> Done
         | Error err -> raise (Eval_failed err))
     | Some (Intrinsic { intrinsic; intrinsic_info }) ->
       if 1 < Intrinsic.arity intrinsic
       then (
         let rt = Runtime_state.rt t.state in
         let has_ds_ptr =
           Layout_mem.layout_has_data_stack
             rt
             arg_slot.layout
             ~addr:(slot_addr frame.frame arg_slot)
         in
         let placement =
           Frame.resolve_intrinsic_box_placement rt frame ~tail ~has_ds_ptr
         in
         let desc =
           Runtime_objects.Partial_table.intern_intrinsic
             (Runtime_state.partial_table t.state)
             ~intrinsic
             ~intrinsic_info
             ~arg_layouts:[| arg_slot.layout |]
         in
         let blk =
           Runtime_state.alloc_intrinsic_partial_block t.state ~placement desc
         in
         Memory.store_addr dst blk;
         let payload = Runtime_objects.Intrinsic_partial_desc.payload blk in
         Layout_mem.copy
           arg_slot.layout
           ~src:(slot_addr frame.frame arg_slot)
           ~dst:(slot_addr payload desc.arg_slots.(0));
         Done)
       else (
         let args =
           [| { Intrinsic_eval.Arg.layout = arg_slot.layout
              ; addr = slot_addr frame.frame arg_slot
              }
           |]
         in
         match
           Intrinsic_eval.eval
             ~state:t.state
             ~runtime_types:(Lower.runtime_types t.lower)
             ~is_compile_time:(Phase.is_compile_time t.phase)
             ~reflect:(Phase.reflect t.phase)
             ~viewpoint_seal:(Lower.viewpoint_seal t.lower)
             ~run_code:(run_code t)
             ~raise_stag_exn:(raise_stag_exn t)
             ~raise_prim_exn:(raise_prim_exn t ~loc)
             ~resolve_box_placement:(fun ~has_ds_ptr ->
               Frame.resolve_intrinsic_box_placement
                 (Runtime_state.rt t.state)
                 frame
                 ~tail
                 ~has_ds_ptr)
             ~array_placement:Heap
             ~intrinsic_info
             ~loc
             intrinsic
             ~args
             ~dst
         with
         | Ok () -> Done
         | Error err -> raise (Eval_failed err))
     | Some (External { symbol; kind; applied }) ->
       if List.length applied + 1 < External_kind.arity kind
       then (
         let snap =
           Runtime_objects.Value_snapshot.of_memory
             ~ty:Type.unit
             ~layout:arg_slot.layout
             ~src:(slot_addr frame.frame arg_slot)
         in
         let handle =
           Runtime_state.alloc_handle
             t.state
             Runtime_objects.Callable.handle_kind
             (External { symbol; kind; applied = applied @ [ snap ] })
         in
         Memory.store_addr dst handle;
         Done)
       else (
         match kind with
         | Js _ ->
           raise_runtime_error
             ~loc
             (sprintf
                "JS external %S cannot be called outside the JS backend"
                symbol)
         | C { signature; at_compile_time } ->
           (match
              C_call.call_snapshots
                t.c_functions
                ~symbol
                ~signature
                ~at_compile_time
                ~is_compile_time:(Phase.is_compile_time t.phase)
                ~applied
                ~last:(slot_addr frame.frame arg_slot)
                ~dst
            with
            | Ok () -> Done
            | Error (Sys_error msg) -> raise_prim_exn t ~loc (Sys_error msg)
            | Error (Failure msg) -> raise_prim_exn t ~loc (Failure msg)
            | Error (Runtime_error msg) -> raise_runtime_error ~loc msg))
     | None ->
       raise (Eval_failed (Error.create_s [%message "Applied a non-function"])))
  | Ptr_only | Free | Desc_array ->
    raise (Eval_failed (Error.create_s [%message "Applied a non-function"]))

and call_fn t ~loc (init_fn : Compiled.Fn.t) ~env_owner ~init_params ~dst =
  with_call_frame t ~loc init_fn.frame ~f:(fun st ->
    Memory.store_addr st.frame env_owner;
    init_params ~frame:st.frame;
    let rec loop fn =
      let frame_addr = st.frame in
      let env_owner = Memory.load_addr frame_addr in
      let env = env_base t env_owner in
      let frame : Frame.t =
        { fn = Some fn
        ; caller_has_region = true
        ; frame = frame_addr
        ; frame_desc = st.frame_desc
        ; env
        ; fn_region = st.fn_region
        ; inner_regions = st.inner_regions
        }
      in
      match eval_expr t frame fn.body ~tail:true ~dst with
      | Done -> ()
      | Goto block ->
        raise_s
          [%message
            "Runtime_eval: a Goto outside any Machine" (block : int) fn.name]
      | Tail_call ->
        let scratch = t.tail_scratch in
        let next_fn = Option.value_exn scratch.next_fn in
        let next_env_owner = scratch.next_env_owner in
        let next_loc = scratch.next_loc in
        let has_staged_env = scratch.has_staged_env in
        scratch.next_fn <- None;
        scratch.next_env_owner <- Addr.null ();
        scratch.has_staged_env <- false;
        (match Budget.tail_step t.budget ~loc:next_loc with
         | Ok () -> ()
         | Error err -> raise (Eval_failed err));
        (* [next_fn]'s run, which the frame popped below may be all that holds,
           stays rooted until [next_fn]'s frame holds it. *)
        let tail_owner = Rt.Global.addr t.tail_owner in
        (match next_fn.owner_slot with
         | None -> ()
         | Some _ ->
           (* A call to itself reads its run from its own frame. *)
           let handle =
             match fn.owner_slot with
             | Some slot when phys_equal next_fn fn ->
               Memory.load_addr (slot_addr frame_addr slot)
             | Some _ | None -> run_handle t next_fn
           in
           Memory.store_addr tail_owner handle);
        Call_state.replace t.state st next_fn.frame;
        let next_frame = st.frame in
        (match next_fn.owner_slot with
         | None -> ()
         | Some slot ->
           Memory.store_addr
             (slot_addr next_frame slot)
             (Memory.load_addr tail_owner);
           Memory.store_addr tail_owner (Addr.null ()));
        install_staged_params scratch next_fn ~frame:next_frame;
        install_tail_env_owner
          t
          scratch
          next_fn
          ~has_staged_env
          ~cur_fn_region:st.fn_region
          ~next_env_owner
          ~dst_frame:next_frame;
        loop next_fn
    in
    hold_owner t init_fn ~frame:st.frame;
    loop init_fn)

and eval_in_fresh_frame
  t
  ~(frame_layout : Frame_layout.t)
  ~init_frame
  ~body
  ~dst
  =
  with_fresh_frame t frame_layout ~f:(fun frame ->
    init_frame ~frame:frame.frame;
    ignore (eval_expr t frame body ~tail:false ~dst : Step_result.t))

(* Runs [code] at [result_ty], checked anew at it. Its embedded values are
   locals of the frame it runs in, but polymorphic ones become persistent
   entries, as a splice's do. *)
and run_code
  t
  ({ expr; persistent; level; viewpoint } : Runtime_objects.Code.t)
  ~result_ty
  ~dst
  =
  let%bind check_code =
    match t.check_code with
    | Some check_code -> Ok check_code
    | None -> Or_error.error_s [%message "Stag.Code.run: no type checker"]
  in
  let owner = new_run_owner t in
  let owner_root =
    Runtime_state.register_root t.state [| Run_owner.handle owner |]
  in
  Exn.protect
    ~finally:(fun () -> Runtime_state.unregister_root t.state owner_root)
    ~f:(fun () ->
      let%map unit, embedded =
        Code_instantiate.with_run_copy
          { stamps = t.stamps; budget = t.budget }
          expr
          ~captured:(Map.keys persistent)
          ~viewpoint
          ~level
          ~compile_time:(Phase.is_compile_time t.phase)
          ~f:(fun copy ~run_level ~owner:ident_owner ~captured ->
            (* The copy's, which only this run uses, so its polymorphic ones are
               entries of the run. *)
            let persistent =
              Map.to_alist persistent
              |> List.map ~f:(fun (ident, entry) ->
                Map.find_exn captured ident, entry)
              |> Typed.Ident.Map.of_alist_exn
            in
            Map.iteri persistent ~f:(fun ~key:ident ~data:entry ->
              match entry with
              | Value _ -> ()
              | Poly_fn _ | Poly_value _ -> use_persistent t owner ~ident ~entry);
            let embedded =
              Map.filter_map persistent ~f:(function
                | Runtime_objects.Persistent_entry.Value
                    { snap; capture_ty = _; capture_modes = _ } -> Some snap
                | Poly_fn _ | Poly_value _ -> None)
            in
            let%bind expr =
              check_code
                { Run_code.expr =
                    Typed
                      { expr = copy
                      ; captures =
                          Runtime_objects.Persistent_entry.captures
                            ~fresh_id:(Lower.fresh_type_id t.lower)
                            persistent
                      }
                ; owner = ident_owner
                }
                ~ty:(Some result_ty)
                ~level:run_level
            in
            let%map unit =
              Lower.compile_expr
                t.lower
                ~run_owner:owner
                ~level:run_level
                ~bindings:
                  (Map.to_alist embedded
                   |> List.map
                        ~f:
                          (fun
                            (ident, (snap : Runtime_objects.Value_snapshot.t))
                          -> ident, snap.ty))
                expr
            in
            unit, embedded)
      in
      let snaps = Map.data embedded in
      eval_in_fresh_frame
        t
        ~frame_layout:unit.frame
        ~init_frame:(fun ~frame ->
          List.iteri snaps ~f:(fun i snap ->
            let _, slot = unit.bindings.(i) in
            Runtime_objects.Value_snapshot.write_to_memory
              snap
              ~dst:(slot_addr frame slot)))
        ~body:unit.body
        ~dst)

and ensure_global_ready t gid ~loc : Global_entry.t =
  let entry = global_entry t gid in
  (match entry.state with
   | Evaluated -> ()
   | Evaluating ->
     let g = Lower.global t.lower gid in
     raise_runtime_error
       ~loc
       (sprintf
          "%s is used before its value is defined (a value may not depend on \
           itself)"
          g.name)
   | Failed { uncatchable; _ } -> raise (Eval_failed uncatchable)
   | Unevaluated ->
     (match force_global t gid with
      | Ok () -> ()
      | Error err ->
        (match entry.state with
         | Failed { uncatchable; _ } -> raise (Eval_failed uncatchable)
         | Unevaluated | Evaluating | Evaluated -> raise (Eval_failed err))));
  entry

and force_global t gid : unit Or_error.t =
  let entry = global_entry t gid in
  match entry.state with
  | Evaluated -> Ok ()
  | Evaluating ->
    let g = Lower.global t.lower gid in
    Error
      (Runtime_error.to_error
         (Runtime_error.create
            ~loc:Loc.none
            (sprintf
               "%s is used before its value is defined (a value may not depend \
                on itself)"
               g.name)))
  | Failed { error; uncatchable = _ } -> Error error
  | Unevaluated ->
    let g = Lower.global t.lower gid in
    let dst = Rt.Global.addr entry.storage in
    (match g.kind with
     | Function fn_id ->
       let blk = Runtime_state.alloc_immortal_closure_block t.state ~fn_id in
       Memory.store_addr dst blk;
       entry.state <- Evaluated;
       Ok ()
     | Persistent ident ->
       (match Lower.persistent_entry t.lower ident with
        | Some (Value { snap; capture_ty = _; capture_modes = _ }) ->
          let result =
            if Mono_type.Key.equal
                 (Mono_type.Subst.key_of_concrete_ty snap.ty)
                 (Mono_type.Subst.key_of_concrete_ty g.ty)
            then (
              Runtime_objects.Value_snapshot.write_to_memory snap ~dst;
              Ok ())
            else
              Or_error.error_s
                [%message
                  "Runtime_eval: embedded value used at another type than it \
                   was made at"
                    (ident : Typed.Ident.t)
                    ~made_at:(Type.to_string_hum snap.ty : string)
                    ~used_at:(Type.to_string_hum g.ty : string)]
          in
          (match result with
           | Ok () ->
             entry.state <- Evaluated;
             Ok ()
           | Error error ->
             Layout_mem.zero_ptrs (Layout.ptr_bitmap g.layout) ~dst;
             entry.state <- Failed { error; uncatchable = error };
             Error error)
        | Some (Poly_fn _ | Poly_value _) ->
          Or_error.error_s
            [%message
              "Runtime_eval: polymorphic persistent entry cannot be forced as \
               a value global"
                (ident : Typed.Ident.t)]
        | None ->
          Or_error.error_s
            [%message
              "Runtime_eval: missing persistent entry" (ident : Typed.Ident.t)])
     | Value { init; frame = frame_layout; mutable_; loc } ->
       entry.state <- Evaluating;
       let storage_bitmap =
         if mutable_ then Bitmap.single 0 else Layout.ptr_bitmap g.layout
       in
       let result =
         try
           catch_eval t ~f:(fun () ->
             (match Budget.enter t.budget ~loc with
              | Ok () -> ()
              | Error err -> raise (Eval_failed err));
             Exn.protect
               ~finally:(fun () -> Budget.exit t.budget)
               ~f:(fun () ->
                 if mutable_
                 then (
                   let blk =
                     Runtime_state.alloc_block t.state ~placement:Heap g.layout
                   in
                   Runtime_state.register_cell t.state blk g.ty;
                   Memory.store_addr dst blk;
                   eval_in_fresh_frame
                     t
                     ~frame_layout
                     ~init_frame:(fun ~frame:_ -> ())
                     ~body:init
                     ~dst:blk)
                 else
                   eval_in_fresh_frame
                     t
                     ~frame_layout
                     ~init_frame:(fun ~frame:_ -> ())
                     ~body:init
                     ~dst))
         with
         | exn ->
           Layout_mem.zero_ptrs storage_bitmap ~dst;
           entry.state <- Unevaluated;
           raise exn
       in
       (match result with
        | Ok () ->
          entry.state <- Evaluated;
          Ok ()
        | Error error ->
          Layout_mem.zero_ptrs storage_bitmap ~dst;
          let uncatchable =
            match Runtime_error.of_error error with
            | Some { kind = Raised exn; loc } ->
              Runtime_error.to_error
                (Runtime_error.create
                   ~loc
                   (sprintf
                      "Initialization of %s raised %s"
                      g.name
                      (Runtime_error.Raised.to_string_for_message exn)))
            | Some
                { kind = Message _ | Reached_error | Exited _ | Abstract_type _
                ; loc = _
                }
            | None -> error
          in
          entry.state <- Failed { error; uncatchable };
          Error error))
;;

let eval_unit_to_value t ?(bindings = []) ~loc (unit : Compiled.Expr_unit.t)
  : Value.t Or_error.t
  =
  Runtime_state.with_temp_value t.state unit.result_layout ~f:(fun ~addr:dst ->
    let%map () =
      catch_eval t ~f:(fun () ->
        (match Budget.enter t.budget ~loc with
         | Ok () -> ()
         | Error err -> raise (Eval_failed err));
        Exn.protect
          ~finally:(fun () -> Budget.exit t.budget)
          ~f:(fun () ->
            eval_in_fresh_frame
              t
              ~frame_layout:unit.frame
              ~init_frame:(fun ~frame ->
                List.iteri bindings ~f:(fun i (_, value) ->
                  let _, slot = unit.bindings.(i) in
                  Value.write_to_memory value ~dst:(slot_addr frame slot)))
              ~body:unit.body
              ~dst))
    in
    Value.of_memory
      ~state:t.state
      ~runtime_types:(Lower.runtime_types t.lower)
      ~ty:unit.result_ty
      ~layout:unit.result_layout
      ~src:dst)
;;

let splice t ~code ~owner ~level ~viewpoint ~entry ~reflect =
  in_phase
    t
    (Compile_time { reflect })
    ~f:(fun () ->
      let%bind unit = Lower.compile_expr t.lower ~viewpoint ~level code in
      let%bind code_expr, code_viewpoint, embedded_captures =
        Runtime_state.with_temp_value
          t.state
          Slot.ptr_layout
          ~f:(fun ~addr:dst ->
            let%bind () =
              catch_eval t ~f:(fun () ->
                (match Budget.enter t.budget ~loc:code.loc with
                 | Ok () -> ()
                 | Error err -> raise (Eval_failed err));
                Exn.protect
                  ~finally:(fun () -> Budget.exit t.budget)
                  ~f:(fun () ->
                    eval_in_fresh_frame
                      t
                      ~frame_layout:unit.frame
                      ~init_frame:(fun ~frame:_ -> ())
                      ~body:unit.body
                      ~dst))
            in
            let code_addr = Memory.load_addr dst in
            match
              Runtime_state.get_handle
                t.state
                Runtime_objects.Code.handle_kind
                code_addr
            with
            | None -> Or_error.error_s [%message "Spliced a non-code value"]
            | Some
                { expr = code_expr
                ; persistent
                ; level = _
                ; viewpoint = code_viewpoint
                } ->
              let embedded_captures =
                Runtime_objects.Persistent_entry.captures
                  ~fresh_id:(Lower.fresh_type_id t.lower)
                  persistent
              in
              Map.iteri persistent ~f:(fun ~key:ident ~data:p_entry ->
                Option.iter
                  (Hashtbl.find_and_remove t.owners.persistent ident)
                  ~f:(fun (use : Owners.Persistent_use.t) ->
                    Option.iter
                      use.root
                      ~f:(Runtime_state.unregister_root t.state));
                Option.iter (root_persistent_entry t p_entry) ~f:(fun root ->
                  t.persistent_roots <- root :: t.persistent_roots);
                Lower.add_persistent t.lower ~ident ~entry:p_entry);
              Ok (code_expr, code_viewpoint, embedded_captures))
      in
      let%map expr =
        Code_instantiate.toplevel_splice
          { stamps = t.stamps; budget = t.budget }
          code_expr
          ~owner
          ~code_viewpoint
          ~splice_viewpoint:viewpoint
          ~entry
      in
      expr, embedded_captures)
;;

let run t ?viewpoint expr ~level ~reflect =
  in_phase
    t
    (Compile_time { reflect })
    ~f:(fun () ->
      let%bind unit = Lower.compile_expr t.lower ~level ?viewpoint expr in
      eval_unit_to_value t ~loc:expr.loc unit)
;;

let rec matches_generated_syntax
  : type a. Runtime_types.t -> a Generated_syntax.t -> Type.ty -> bool
  =
  fun runtime_types kind ty ->
  let matches_con expected =
    match Type_layout_util.expand_ty runtime_types ty with
    | TCon (name, []) -> Canonical_name.equal name expected
    | _ -> false
  in
  let matches_list elem_kind =
    match Type_layout_util.expand_ty runtime_types ty with
    | TCon (name, [ ATy elem ]) when Canonical_name.equal name Prelude_name.list
      -> matches_generated_syntax runtime_types elem_kind elem
    | _ -> false
  in
  match kind with
  | Expr -> matches_con Prelude_name.Stag.Expr.t
  | Type_expr -> matches_con Prelude_name.Stag.Type_expr.t
  | Type_decl_kind -> matches_con Prelude_name.Stag.Type_decl.Kind.t
  | Toplevel -> matches_con Prelude_name.Stag.Toplevel.t
  | Program -> matches_list Toplevel
  | Sig_item -> matches_con Prelude_name.Stag.Module_type.Item.t
  | Sig_items -> matches_list Sig_item
;;

let apply_syntax
  (type a b)
  t
  ?viewpoint:_
  (fn : Value.t)
  ~(input_kind : a Generated_syntax.t)
  ~(input : a)
  ~(output_kind : b Generated_syntax.t)
  ~loc
  ~reflect
  : b Or_error.t
  =
  let%bind () = Value.check_alive_for_state fn ~state:t.state in
  let runtime_types = Lower.runtime_types t.lower in
  let input_ty = Generated_syntax.ty input_kind in
  let output_ty = Generated_syntax.ty output_kind in
  let%bind input_layout =
    Type_layout_util.layout_of_ty runtime_types input_ty
  in
  let%bind output_layout =
    Type_layout_util.layout_of_ty runtime_types output_ty
  in
  let check_fn_ty () =
    match Type_layout_util.expand_ty runtime_types (Value.ty fn) with
    | TArrow (param_ty, res_ty, _) ->
      if matches_generated_syntax runtime_types input_kind param_ty
         && matches_generated_syntax runtime_types output_kind res_ty
         && Layout.equal (Value.layout fn) Slot.ptr_layout
      then Ok ()
      else
        Or_error.error_s
          [%message
            "Runtime_eval.apply_syntax: function type mismatch"
              ~fn_ty:(Type.to_string_hum (Value.ty fn) : string)
              ~expected_input:(Type.to_string_hum input_ty : string)
              ~expected_output:(Type.to_string_hum output_ty : string)]
    | other ->
      Or_error.error_s
        [%message
          "Runtime_eval.apply_syntax: expected a function value"
            ~got:(Type.to_string_hum other : string)]
  in
  let%bind () = check_fn_ty () in
  in_phase
    t
    (Compile_time { reflect })
    ~f:(fun () ->
      let builder = Frame_layout.Builder.create ~with_owner:false () in
      let fn_slot = Frame_layout.Builder.alloc builder Slot.ptr_layout in
      let arg_slot = Frame_layout.Builder.alloc builder input_layout in
      let frame_layout = Frame_layout.Builder.finalize builder in
      Runtime_state.with_temp_value t.state output_layout ~f:(fun ~addr:dst ->
        let decoded = ref None in
        let%bind () =
          catch_eval t ~f:(fun () ->
            (match Budget.enter t.budget ~loc with
             | Ok () -> ()
             | Error err -> raise (Eval_failed err));
            Exn.protect
              ~finally:(fun () -> Budget.exit t.budget)
              ~f:(fun () ->
                with_fresh_frame t frame_layout ~f:(fun frame ->
                  Value.write_to_memory fn ~dst:(slot_addr frame.frame fn_slot);
                  (match
                     Or_error.try_with (fun () ->
                       Syntax_lift.write_syntax
                         ~state:t.state
                         ~runtime_types
                         ~dst:(slot_addr frame.frame arg_slot)
                         input_kind
                         input)
                   with
                   | Ok () -> ()
                   | Error err -> raise (Eval_failed err));
                  ignore
                    (call_indirect
                       t
                       frame
                       ~fn_slot
                       ~arg_slot
                       ~tail:false
                       ~loc
                       ~dst
                     : Step_result.t);
                  decoded
                  := Some
                       (Syntax_decode.decode
                          ~state:t.state
                          ~runtime_types
                          ~format_value:(fun ~ty ~layout ~src ->
                            Value.to_string_for_message_mem
                              ~state:t.state
                              ~runtime_types
                              ~ty
                              ~layout
                              ~src)
                          ~loc
                          output_kind
                          ~ty:output_ty
                          ~layout:output_layout
                          ~src:dst))))
        in
        match !decoded with
        | Some res -> res
        | None ->
          Or_error.error_s
            [%message "Runtime_eval.apply_syntax: missing decoded result"]))
;;

let run_expect_test t ({ body; _ } : Typed.Expect_test.t) ~on_expect =
  in_phase
    t
    (Expect_test { on_expect })
    ~f:(fun () ->
      let%bind unit = Lower.compile_expr t.lower ~level:0 body in
      Runtime_state.with_temp_value
        t.state
        unit.result_layout
        ~f:(fun ~addr:dst ->
          catch_eval t ~f:(fun () ->
            (match Budget.enter t.budget ~loc:body.loc with
             | Ok () -> ()
             | Error err -> raise (Eval_failed err));
            Exn.protect
              ~finally:(fun () -> Budget.exit t.budget)
              ~f:(fun () ->
                eval_in_fresh_frame
                  t
                  ~frame_layout:unit.frame
                  ~init_frame:(fun ~frame:_ -> ())
                  ~body:unit.body
                  ~dst))))
;;

let cached_expr_unit t ~bindings (expr : Typed.Expr.t) =
  let key : Expr_cache_key.t =
    { loc = expr.loc
    ; bindings =
        List.map bindings ~f:(fun (ident, value) ->
          ident, Mono_type.Subst.key_of_concrete_ty (Value.ty value))
    }
  in
  let existing =
    Hashtbl.find t.expr_unit_cache key |> Option.value ~default:[]
  in
  match
    List.find existing ~f:(fun (e : Expr_cache_entry.t) ->
      phys_equal e.expr expr)
  with
  | Some entry -> Ok entry.unit
  | None ->
    let binding_tys =
      List.map bindings ~f:(fun (ident, value) -> ident, Value.ty value)
    in
    let%map unit =
      Lower.compile_expr t.lower ~bindings:binding_tys ~level:0 expr
    in
    Hashtbl.set
      t.expr_unit_cache
      ~key
      ~data:({ Expr_cache_entry.expr; unit } :: existing);
    unit
;;

let eval_expr ?(bindings = []) t (expr : Typed.Expr.t) =
  Budget.protect_depth t.budget ~f:(fun () ->
    let%bind unit = cached_expr_unit t ~bindings expr in
    eval_unit_to_value t ~bindings ~loc:expr.loc unit)
;;

let eval_toplevel t ~ident =
  Budget.protect_depth t.budget ~f:(fun () ->
    let%bind gid = default_global_id t ~ident in
    force_global t gid)
;;

let find t ~ident =
  match Typed.Toplevel_ident.of_ident ident with
  | Some toplevel when Lower.mem_toplevel t.lower toplevel ->
    let%bind gid = default_global_id t ~ident:toplevel in
    let entry = global_entry t gid in
    (match entry.state with
     | Evaluated ->
       let g = Lower.global t.lower gid in
       let src =
         if is_boxed_mut g
         then Memory.load_addr (Rt.Global.addr entry.storage)
         else Rt.Global.addr entry.storage
       in
       Ok
         (Value.of_memory
            ~state:t.state
            ~runtime_types:(Lower.runtime_types t.lower)
            ~ty:g.ty
            ~layout:g.layout
            ~src)
     | Unevaluated | Evaluating | Failed _ ->
       Or_error.error_s [%message "Unbound ident" (ident : Typed.Ident.t)])
  | Some _ | None ->
    (match Lower.persistent_entry t.lower ident with
     | Some (Value { snap; capture_ty = _ }) ->
       Ok
         (Value.of_snapshot
            ~state:t.state
            ~runtime_types:(Lower.runtime_types t.lower)
            snap)
     | Some (Poly_fn _ | Poly_value _) | None ->
       Or_error.error_s [%message "Unbound ident" (ident : Typed.Ident.t)])
;;

let check_run_code t code ~ty ~level =
  match t.check_code with
  | Some check_code -> check_code code ~ty:(Some ty) ~level
  | None -> Or_error.error_s [%message "Stag.Code.run: no type checker"]
;;

let stamps t = t.stamps

let add_embedded t ~owner ~name ~ty =
  Typed.Ident.fresh
    ~owner
    t.stamps
    name
    ~info:{ ty; level = 0; mode = None; polymorphic = false }
;;
