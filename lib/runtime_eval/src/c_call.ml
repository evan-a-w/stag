open! Import
module Addr = Memory.Addr

module Arg_source = struct
  type t =
    { count : int
    ; get_int : int -> int
    ; get_i64 : int -> int64
    ; get_bool : int -> bool
    ; get_char : int -> char
    ; get_string : int -> string
    }
end

type fn =
  | Fn :
      ('a -> 'b) Ctypes.fn
      * (('a -> 'b) -> Arg_source.t -> dst_s:Addr.t -> unit)
      -> fn

type result_ =
  | Result_ : 'r Ctypes.typ * ('r -> dst_s:Addr.t -> unit) -> result_

type arg = Arg : 'a Ctypes.typ * (Arg_source.t -> 'a) -> arg

exception Out_of_range of string

exception
  Argument_out_of_range of
    { index : int
    ; value : int
    ; c_int : C_int.t
    }

exception
  Nul_in_string of
    { index : int
    ; string : string
    }

type c_int =
  | C_int :
      { typ : 'a Ctypes.typ
      ; signed : bool
      ; of_int : int -> 'a
      ; to_int : 'a -> int option
      ; to_string : 'a -> string
      }
      -> c_int

let unsigned (type a) typ (module U : Unsigned.S with type t = a) =
  C_int
    { typ
    ; signed = false
    ; of_int = (fun n -> U.of_int64 (Int64.of_int n))
    ; to_int =
        (fun n ->
          let n = U.to_int64 n in
          if Int64.(n < zero) then None else Int64.to_int n)
    ; to_string = U.to_string
    }
;;

let small_signed typ =
  C_int
    { typ
    ; signed = true
    ; of_int = Fn.id
    ; to_int = Option.some
    ; to_string = Int.to_string
    }
;;

let c_int : C_int.t -> c_int = function
  | Int8 -> small_signed Ctypes.int8_t
  | Int16 -> small_signed Ctypes.int16_t
  | Int -> small_signed Ctypes.int
  | Int32 ->
    C_int
      { typ = Ctypes.int32_t
      ; signed = true
      ; of_int = Int32.of_int_trunc
      ; to_int = (fun n -> Some (Int32.to_int_exn n))
      ; to_string = Int32.to_string
      }
  | Int64 ->
    C_int
      { typ = Ctypes.int64_t
      ; signed = true
      ; of_int = Int64.of_int
      ; to_int = Int64.to_int
      ; to_string = Int64.to_string
      }
  | Long ->
    C_int
      { typ = Ctypes.long
      ; signed = true
      ; of_int = Signed.Long.of_int
      ; to_int = (fun n -> Int64.to_int (Signed.Long.to_int64 n))
      ; to_string = Signed.Long.to_string
      }
  | Uint8 -> unsigned Ctypes.uint8_t (module Unsigned.UInt8)
  | Uint16 -> unsigned Ctypes.uint16_t (module Unsigned.UInt16)
  | Uint32 -> unsigned Ctypes.uint32_t (module Unsigned.UInt32)
  | Uint64 -> unsigned Ctypes.uint64_t (module Unsigned.UInt64)
  | Uint -> unsigned Ctypes.uint (module Unsigned.UInt)
  | Ulong -> unsigned Ctypes.ulong (module Unsigned.ULong)
  | Size_t -> unsigned Ctypes.size_t (module Unsigned.Size_t)
;;

let in_range n ~bits ~signed =
  match signed with
  | true ->
    bits >= Int.num_bits || (n >= -(1 lsl (bits - 1)) && n < 1 lsl (bits - 1))
  | false -> n >= 0 && (bits >= Int.num_bits || n < 1 lsl bits)
;;

let result_ : C_signature.Result.t -> result_ = function
  | Int ->
    Result_
      ( Ctypes.int64_t
      , fun n ~dst_s ->
          match Int64.to_int n with
          | Some n -> Memory.store_64 dst_s (Int64_u.of_int n)
          | None -> raise (Out_of_range (Int64.to_string n)) )
  | Bool ->
    Result_
      ( Ctypes.bool
      , fun b ~dst_s ->
          Memory.store_8 dst_s (Int8_u.of_int (if b then 1 else 0)) )
  | Char ->
    Result_
      ( Ctypes.char
      , fun c ~dst_s -> Memory.store_8 dst_s (Int8_u.of_int (Char.to_int c)) )
  | Unit -> Result_ (Ctypes.void, fun () ~dst_s:_ -> ())
  | C_int kind ->
    let (C_int { typ; to_int; to_string; _ }) = c_int kind in
    Result_
      ( typ
      , fun n ~dst_s ->
          match to_int n with
          | Some n -> Memory.store_64 dst_s (Int64_u.of_int n)
          | None -> raise (Out_of_range (to_string n)) )
  | Raw_ptr ->
    Result_
      ( Ctypes.(ptr void)
      , fun p ~dst_s ->
          let addr = Int64.of_nativeint (Ctypes.raw_address_of_ptr p) in
          Memory.store_64 dst_s (Int64_u.of_int64 addr) )
;;

let arg ~index : C_signature.Arg.t -> arg =
  let pos = index - 1 in
  function
  | Int -> Arg (Ctypes.int64_t, fun src -> Int64.of_int (src.get_int pos))
  | Bool -> Arg (Ctypes.bool, fun src -> src.get_bool pos)
  | Char -> Arg (Ctypes.char, fun src -> src.get_char pos)
  | String ->
    Arg
      ( Ctypes.string
      , fun src ->
          let s = src.get_string pos in
          if String.mem s '\000'
          then raise (Nul_in_string { index; string = s })
          else s )
  | C_int kind ->
    let (C_int { typ; signed; of_int; _ }) = c_int kind in
    let bits = 8 * Ctypes.sizeof typ in
    Arg
      ( typ
      , fun src ->
          let n = src.get_int pos in
          if in_range n ~bits ~signed
          then of_int n
          else raise (Argument_out_of_range { index; value = n; c_int = kind })
      )
  | Raw_ptr ->
    Arg
      ( Ctypes.(ptr void)
      , fun src ->
          Ctypes.ptr_of_raw_address (Nativeint.of_int64_trunc (src.get_i64 pos))
      )
;;

let wrong_count () = raise_s [%message "C_call: the wrong number of arguments"]

let fn (args : C_signature.Arg.t list) result : fn =
  let expected = Int.max 1 (List.length args) in
  let rec go ~index (args : C_signature.Arg.t list) : fn =
    match args with
    | [] ->
      let (Result_ (typ, of_c)) = result_ result in
      Fn
        ( Ctypes.(void @-> returning typ)
        , fun f _src ~dst_s -> of_c (f ()) ~dst_s )
    | [ only ] ->
      let (Arg (arg_typ, to_c)) = arg ~index only in
      let (Result_ (typ, of_c)) = result_ result in
      Fn
        ( Ctypes.(arg_typ @-> returning typ)
        , fun f src ~dst_s -> of_c (f (to_c src)) ~dst_s )
    | first :: rest ->
      let (Arg (arg_typ, to_c)) = arg ~index first in
      let (Fn (rest_typ, call)) = go ~index:(index + 1) rest in
      Fn
        ( Ctypes.(arg_typ @-> rest_typ)
        , fun f src ~dst_s -> call (f (to_c src)) src ~dst_s )
  in
  let (Fn (typ, call)) = go ~index:1 args in
  Fn
    ( typ
    , fun f src ~dst_s ->
        if src.count <> expected then wrong_count ();
        call f src ~dst_s )
;;

module Key = struct
  module T = struct
    type t = string * C_signature.t [@@deriving compare, hash, sexp_of]
  end

  include T
  include Hashable.Make_plain (T)
end

type t = (Arg_source.t -> dst_s:Addr.t -> unit, string) Result.t Key.Table.t

let create () = Key.Table.create ()

module Call_error = struct
  type t =
    | Sys_error of string
    | Runtime_error of string
  [@@deriving sexp_of]
end

let max_shown = 32

let abbreviate string =
  if String.length string <= max_shown
  then sprintf "%S" string
  else sprintf "%S..." (String.prefix string max_shown)
;;

let failed ~symbol message =
  Error
    (Call_error.Runtime_error
       (sprintf "The external %s could not be called: %s" symbol message))
;;

let invoke
  t
  ~symbol
  ~(signature : C_signature.t)
  ~(at_compile_time : Compile_time_c_calls.Policy.t)
  ~is_compile_time
  (src : Arg_source.t)
  ~dst_s
  =
  match at_compile_time with
  | Denied { external_; library } when is_compile_time ->
    Error
      (Call_error.Runtime_error
         (Compile_time_c_calls.Policy.denial ~external_ ~library))
  | Allowed | Denied _ ->
    let resolved =
      Hashtbl.find_or_add t (symbol, signature) ~default:(fun () ->
        let (Fn (typ, call)) = fn signature.args signature.result in
        match Foreign.foreign symbol typ with
        | f -> Ok (call f)
        | exception Dl.DL_error _ -> Error "there is no such C symbol")
    in
    (match resolved with
     | Error message -> failed ~symbol message
     | Ok call ->
       (match
          (* C may write to the same file descriptors, or exit. *)
          Out_channel.flush stdout;
          Out_channel.flush stderr
        with
        | exception Sys_error message -> Error (Call_error.Sys_error message)
        | () ->
          (match call src ~dst_s with
           | () -> Ok ()
           | exception Out_of_range n ->
             failed
               ~symbol
               (sprintf
                  "it returned %s, which is out of the range of int (63 bits)"
                  n)
           | exception Argument_out_of_range { index; value; c_int } ->
             failed
               ~symbol
               (sprintf
                  "argument %d (%d) is out of the range of C.%s"
                  index
                  value
                  (C_int.name c_int))
           | exception Nul_in_string { index; string } ->
             failed
               ~symbol
               (sprintf
                  "argument %d, the string %s, has a NUL character, so can't \
                   be passed to C"
                  index
                  (abbreviate string)))))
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
  let src : Arg_source.t =
    { count = Array.length arg_slots
    ; get_int =
        (fun i ->
          Int64_u.to_int
            (Memory.load_64 (Addr.add frame_s arg_slots.(i).scalar_offset)))
    ; get_i64 =
        (fun i ->
          Int64_u.to_int64
            (Memory.load_64 (Addr.add frame_s arg_slots.(i).scalar_offset)))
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
    }
  in
  invoke t ~symbol ~signature ~at_compile_time ~is_compile_time src ~dst_s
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
  let src : Arg_source.t =
    { count = n_applied + 1
    ; get_int =
        (fun i ->
          if i < n_applied
          then
            Int64.to_int_trunc (Stdlib.Bytes.get_int64_le applied.(i).scalars 0)
          else Int64_u.to_int (Memory.load_64 last_s))
    ; get_i64 =
        (fun i ->
          if i < n_applied
          then Stdlib.Bytes.get_int64_le applied.(i).scalars 0
          else Int64_u.to_int64 (Memory.load_64 last_s))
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
    }
  in
  invoke t ~symbol ~signature ~at_compile_time ~is_compile_time src ~dst_s
;;
