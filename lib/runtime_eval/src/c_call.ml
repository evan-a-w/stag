open! Import
module Addr = Memory.Addr

type t = Shared_c_call.t

let create = Shared_c_call.create

module Call_error = Shared_c_call.Call_error

let store_result ~dst : Shared_c_call.Value.t -> unit = function
  | Int n | Raw_ptr n -> Memory.store_64 dst (Int64_u.of_int64 n)
  | Bool b -> Memory.store_8 dst (Int8_u.of_int (if b then 1 else 0))
  | Char c -> Memory.store_8 dst (Int8_u.of_int (Char.to_int c))
  | Unit -> ()
;;

let call_slots
  t
  ~symbol
  ~signature
  ~at_compile_time
  ~is_compile_time
  ~frame
  ~(arg_slots : Slot.t array)
  ~dst
  =
  let get_i64 i =
    Int64_u.to_int64 (Memory.load_64 (Addr.add frame arg_slots.(i).offset))
  in
  let src : Shared_c_call.Arg_source.t =
    { count = Array.length arg_slots
    ; get_unit = (fun _ -> ())
    ; get_int = get_i64
    ; get_bool =
        (fun i ->
          Layout_mem.load_scalar_int I8 (Addr.add frame arg_slots.(i).offset)
          <> 0)
    ; get_char =
        (fun i ->
          Char.of_int_exn
            (Layout_mem.load_scalar_int
               I8
               (Addr.add frame arg_slots.(i).offset)))
    ; get_string =
        (fun i ->
          Runtime_state.read_string
            (Memory.load_addr (Addr.add frame arg_slots.(i).offset)))
    ; get_raw_ptr = get_i64
    }
  in
  Shared_c_call.call t ~symbol ~signature ~at_compile_time ~is_compile_time src
  |> Result.map ~f:(store_result ~dst)
;;

let call_snapshots
  t
  ~symbol
  ~signature
  ~at_compile_time
  ~is_compile_time
  ~(applied : Runtime_objects.Value_snapshot.t list)
  ~last
  ~dst
  =
  let applied = Array.of_list applied in
  let n_applied = Array.length applied in
  let get_i64 i =
    if i < n_applied
    then Stdlib.Bytes.get_int64_le applied.(i).bytes 0
    else Int64_u.to_int64 (Memory.load_64 last)
  in
  let src : Shared_c_call.Arg_source.t =
    { count = n_applied + 1
    ; get_unit = (fun _ -> ())
    ; get_int = get_i64
    ; get_bool =
        (fun i ->
          if i < n_applied
          then Char.to_int (Bytes.get applied.(i).bytes 0) <> 0
          else Layout_mem.load_scalar_int I8 last <> 0)
    ; get_char =
        (fun i ->
          if i < n_applied
          then Bytes.get applied.(i).bytes 0
          else Char.of_int_exn (Layout_mem.load_scalar_int I8 last))
    ; get_string =
        (fun i ->
          if i < n_applied
          then (
            let word = Stdlib.Bytes.get_int64_le applied.(i).bytes 0 in
            let addr =
              Addr.of_word
                (Nativeint_u.of_nativeint (Int64.to_nativeint_exn word))
            in
            Runtime_state.read_string addr)
          else Runtime_state.read_string (Memory.load_addr last))
    ; get_raw_ptr = get_i64
    }
  in
  Shared_c_call.call t ~symbol ~signature ~at_compile_time ~is_compile_time src
  |> Result.map ~f:(store_result ~dst)
;;
