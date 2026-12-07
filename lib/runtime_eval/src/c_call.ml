open! Import
module Addr = Memory.Addr

type t = Shared_c_call.t

let create = Shared_c_call.create

module Call_error = Shared_c_call.Call_error

let store_result ~dst_s : Shared_c_call.Value.t -> unit = function
  | Int n | Raw_ptr n -> Memory.store_64 dst_s (Int64_u.of_int64 n)
  | Bool b -> Memory.store_8 dst_s (Int8_u.of_int (if b then 1 else 0))
  | Char c -> Memory.store_8 dst_s (Int8_u.of_int (Char.to_int c))
  | Unit -> ()
;;

let call_slots
  t
  ~symbol
  ~signature
  ~at_compile_time
  ~is_compile_time
  ~frame_s
  ~frame_p
  ~(arg_slots : Slot.t array)
  ~dst_s
  ~dst_p:_
  =
  let get_i64 i =
    Int64_u.to_int64
      (Memory.load_64 (Addr.add frame_s arg_slots.(i).scalar_offset))
  in
  let src : Shared_c_call.Arg_source.t =
    { count = Array.length arg_slots
    ; get_unit = (fun _ -> ())
    ; get_int = get_i64
    ; get_bool =
        (fun i ->
          Layout_mem.load_scalar_int
            I8
            (Addr.add frame_s arg_slots.(i).scalar_offset)
          <> 0)
    ; get_char =
        (fun i ->
          Char.of_int_exn
            (Layout_mem.load_scalar_int
               I8
               (Addr.add frame_s arg_slots.(i).scalar_offset)))
    ; get_string =
        (fun i ->
          Runtime_state.read_string
            (Memory.load_addr (Addr.add frame_p (arg_slots.(i).ptr_index * 8))))
    ; get_raw_ptr = get_i64
    }
  in
  Shared_c_call.call t ~symbol ~signature ~at_compile_time ~is_compile_time src
  |> Result.map ~f:(store_result ~dst_s)
;;

let call_snapshots
  t
  ~symbol
  ~signature
  ~at_compile_time
  ~is_compile_time
  ~(applied : Runtime_objects.Value_snapshot.t list)
  ~last_s
  ~last_p
  ~dst_s
  ~dst_p:_
  =
  let applied = Array.of_list applied in
  let n_applied = Array.length applied in
  let get_i64 i =
    if i < n_applied
    then Stdlib.Bytes.get_int64_le applied.(i).scalars 0
    else Int64_u.to_int64 (Memory.load_64 last_s)
  in
  let src : Shared_c_call.Arg_source.t =
    { count = n_applied + 1
    ; get_unit = (fun _ -> ())
    ; get_int = get_i64
    ; get_bool =
        (fun i ->
          if i < n_applied
          then Char.to_int (Bytes.get applied.(i).scalars 0) <> 0
          else Layout_mem.load_scalar_int I8 last_s <> 0)
    ; get_char =
        (fun i ->
          if i < n_applied
          then Bytes.get applied.(i).scalars 0
          else Char.of_int_exn (Layout_mem.load_scalar_int I8 last_s))
    ; get_string =
        (fun i ->
          if i < n_applied
          then Runtime_state.read_string applied.(i).ptrs.(0)
          else Runtime_state.read_string (Memory.load_addr last_p))
    ; get_raw_ptr = get_i64
    }
  in
  Shared_c_call.call t ~symbol ~signature ~at_compile_time ~is_compile_time src
  |> Result.map ~f:(store_result ~dst_s)
;;
