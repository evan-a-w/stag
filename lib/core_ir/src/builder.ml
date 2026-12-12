open! Import

module Block_builder = struct
  type t =
    { id : Block_id.t
    ; params : (Vreg.t * Ty.t) list
    ; instrs : Instr.t Queue.t
    ; mutable term : Terminator.t option
    }
end

type t =
  { id : Fn_id.t
  ; name : string
  ; ret : Ty.t option
  ; mutable export : (string * C_signature.t) option
  ; params : (Vreg.t * Ty.t) Queue.t
  ; scalar_slots : Func.Scalar_slot_decl.t Queue.t
  ; mutable frame_bytes : int
  ; mutable frame_ptr_bitmap : Bitmap.t
  ; mutable exn_slots : int
  ; mutable next_vreg : int
  ; vreg_tys : Ty.t Vreg.Table.t
  ; blocks : Block_builder.t Queue.t
  ; mutable block_arr : Block_builder.t option array
  ; mutable current : Block_builder.t option
  }

let round_up_word n = (n + 7) land lnot 7

let create ~id ~name ~ret =
  { id
  ; name
  ; ret
  ; export = None
  ; params = Queue.create ()
  ; scalar_slots = Queue.create ()
  ; frame_bytes = 0
  ; frame_ptr_bitmap = Bitmap.empty
  ; exn_slots = 0
  ; next_vreg = 0
  ; vreg_tys = Vreg.Table.create ()
  ; blocks = Queue.create ()
  ; block_arr = Array.create ~len:16 None
  ; current = None
  }
;;

let set_export t export = t.export <- export

let fresh_vreg t ty =
  let id = Vreg.of_int t.next_vreg in
  t.next_vreg <- t.next_vreg + 1;
  Hashtbl.set t.vreg_tys ~key:id ~data:ty;
  id
;;

let add_param t ty =
  let v = fresh_vreg t ty in
  Queue.enqueue t.params (v, ty);
  v
;;

let alloc_scalar_slot t ~bytes ~align =
  let idx = Queue.length t.scalar_slots in
  Queue.enqueue t.scalar_slots { Func.Scalar_slot_decl.bytes; align };
  Scalar_slot.of_int idx
;;

let alloc_frame_region t ~bytes ~ptr_bitmap =
  let padded = round_up_word bytes in
  if padded = 0
  then 0
  else (
    let offset = t.frame_bytes in
    t.frame_bytes <- offset + padded;
    if not (Bitmap.is_empty ptr_bitmap)
    then
      t.frame_ptr_bitmap
      <- Bitmap.union
           t.frame_ptr_bitmap
           (Bitmap.shift ptr_bitmap ~words:(offset / 8));
    offset)
;;

let alloc_frame_ptr t =
  alloc_frame_region t ~bytes:8 ~ptr_bitmap:(Bitmap.single 0)
;;

let alloc_frame_layout t layout =
  alloc_frame_region
    t
    ~bytes:(Layout.bytes layout)
    ~ptr_bitmap:(Layout.ptr_bitmap layout)
;;

let alloc_exn_slot t =
  let idx = t.exn_slots in
  t.exn_slots <- t.exn_slots + 1;
  Exn_slot.of_int idx
;;

let ensure_block_cap t idx =
  if idx >= Array.length t.block_arr
  then (
    let new_len = Int.max (idx + 1) (Array.length t.block_arr * 2) in
    let next = Array.create ~len:new_len None in
    Array.blit
      ~src:t.block_arr
      ~src_pos:0
      ~dst:next
      ~dst_pos:0
      ~len:(Array.length t.block_arr);
    t.block_arr <- next)
;;

let new_block t ?(params = []) () =
  let idx = Queue.length t.blocks in
  let id = Block_id.of_int idx in
  let param_pairs = List.map params ~f:(fun ty -> fresh_vreg t ty, ty) in
  let bb : Block_builder.t =
    { id; params = param_pairs; instrs = Queue.create (); term = None }
  in
  Queue.enqueue t.blocks bb;
  ensure_block_cap t idx;
  t.block_arr.(idx) <- Some bb;
  id, List.map param_pairs ~f:fst
;;

let get_block_exn t id =
  match t.block_arr.(Block_id.to_int id) with
  | Some bb -> bb
  | None ->
    raise_s [%message "Core_ir.Builder: unknown block" (id : Block_id.t)]
;;

let block_params t id = (get_block_exn t id).params
let switch_to t id = t.current <- Some (get_block_exn t id)

let current_exn t =
  match t.current with
  | Some bb -> bb
  | None -> raise_s [%message "Core_ir.Builder: no active block"]
;;

let current_block t = (current_exn t).id
let is_terminated t = Option.is_some (current_exn t).term

let emit_val t ty op =
  let bb = current_exn t in
  if Option.is_some bb.term
  then
    raise_s
      [%message
        "Core_ir.Builder.emit_val: active block already terminated"
          ~block:(bb.id : Block_id.t)];
  let v = fresh_vreg t ty in
  Queue.enqueue bb.instrs { Instr.dst = Some (v, ty); op };
  v
;;

let emit_void t op =
  let bb = current_exn t in
  if Option.is_none bb.term
  then Queue.enqueue bb.instrs { Instr.dst = None; op }
;;

let terminate t term =
  let bb = current_exn t in
  if Option.is_none bb.term then bb.term <- Some term
;;

let const_i64 t n = emit_val t I64 (Const_i64 n)
let const_int t n = const_i64 t (Int64.of_int n)
let const_i32 t n = emit_val t I32 (Const_i32 n)
let const_i16 t n = emit_val t I16 (Const_i16 n)
let const_i8 t n = emit_val t I8 (Const_i8 n)
let null_ptr t addr_space = emit_val t (Ptr addr_space) (Null_ptr addr_space)
let binop t ty op lhs rhs = emit_val t ty (Binop { op; lhs; rhs })
let icmp t pred lhs rhs = emit_val t I8 (Icmp { pred; lhs; rhs })

let ptr_add t addr_space ptr offset =
  emit_val t (Ptr addr_space) (Ptr_add { ptr; offset })
;;

let ptr_add_const t addr_space ptr offset =
  if offset = 0
  then ptr
  else (
    let off = const_int t offset in
    ptr_add t addr_space ptr off)
;;

let as_raw t v =
  match Hashtbl.find t.vreg_tys v with
  | Some (Ptr Raw) -> v
  | _ -> emit_val t (Ptr Raw) (Addr_space_cast { value = v; to_ = Raw })
;;

let load t ~ptr ~offset ty = emit_val t ty (Load { ptr; offset; ty })

let store t ~ptr ~offset ~value ty =
  emit_void t (Store { ptr; offset; value; ty })
;;

let frame_addr t = emit_val t (Ptr Raw) Frame_addr

let frame_slot_addr t offset =
  let base = frame_addr t in
  ptr_add_const t Raw base offset
;;

let load_frame_ptr t offset =
  let base = frame_addr t in
  load t ~ptr:base ~offset (Ptr Gc)
;;

let store_frame_ptr t offset value =
  let base = frame_addr t in
  store t ~ptr:base ~offset ~value (Ptr Gc)
;;

let memcpy_const t ~dst ~src ~bytes =
  if bytes > 0
  then (
    let n = const_int t bytes in
    emit_void t (Memcpy { dst; src; bytes = n }))
;;

let memzero_const t ~dst ~bytes =
  if bytes > 0
  then (
    let n = const_int t bytes in
    emit_void t (Memzero { dst; bytes = n }))
;;

let zero_ptr_offsets t ~dst offsets =
  match offsets with
  | [] -> ()
  | _ ->
    (* Coalesce contiguous 8-byte runs of >= 4 pointers into [Memzero]. *)
    let flush_run start count =
      if count >= 4
      then (
        let p = ptr_add_const t Raw dst start in
        memzero_const t ~dst:p ~bytes:(count * 8))
      else (
        let null = null_ptr t Gc in
        for i = 0 to count - 1 do
          store t ~ptr:dst ~offset:(start + (i * 8)) ~value:null (Ptr Gc)
        done)
    in
    let rec go start count = function
      | [] -> flush_run start count
      | off :: rest ->
        if off = start + (count * 8)
        then go start (count + 1) rest
        else (
          flush_run start count;
          go off 1 rest)
    in
    (match offsets with
     | first :: rest -> go first 1 rest
     | [] -> ())
;;

let copy_layout t layout ~src ~dst =
  let bytes = Layout.bytes layout in
  if bytes = 0
  then ()
  else if Layout.has_ptrs layout
  then
    if bytes = 8 && Layout.is_ptr_only layout
    then (
      let p = load t ~ptr:src ~offset:0 (Ptr Gc) in
      store t ~ptr:dst ~offset:0 ~value:p (Ptr Gc))
    else memcpy_const t ~dst ~src ~bytes
  else (
    match bytes, Layout.align layout with
    | 1, _ ->
      let v = load t ~ptr:src ~offset:0 I8 in
      store t ~ptr:dst ~offset:0 ~value:v I8
    | 2, 2 ->
      let v = load t ~ptr:src ~offset:0 I16 in
      store t ~ptr:dst ~offset:0 ~value:v I16
    | 4, 4 ->
      let v = load t ~ptr:src ~offset:0 I32 in
      store t ~ptr:dst ~offset:0 ~value:v I32
    | 8, 8 ->
      let v = load t ~ptr:src ~offset:0 I64 in
      store t ~ptr:dst ~offset:0 ~value:v I64
    | _ -> memcpy_const t ~dst ~src ~bytes)
;;

let finalize t ~entry : Func.t =
  let blocks =
    Queue.to_array t.blocks
    |> Array.map ~f:(fun (bb : Block_builder.t) ->
      let term = Option.value bb.term ~default:Terminator.Unreachable in
      { Block.id = bb.id
      ; params = bb.params
      ; instrs = Queue.to_array bb.instrs
      ; term
      })
  in
  let frame =
    if t.frame_bytes = 0
    then None
    else
      Some
        { Func.Frame_desc.bytes = t.frame_bytes
        ; ptr_bitmap = t.frame_ptr_bitmap
        }
  in
  { Func.id = t.id
  ; name = t.name
  ; params = Queue.to_list t.params
  ; ret = t.ret
  ; scalar_slots = Queue.to_array t.scalar_slots
  ; frame
  ; exn_slots = t.exn_slots
  ; export = t.export
  ; entry
  ; blocks
  }
;;
