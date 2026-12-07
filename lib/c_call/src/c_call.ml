open! Import

module Arg_source = struct
  type t =
    { count : int
    ; get_unit : int -> unit
    ; get_int : int -> int64
    ; get_bool : int -> bool
    ; get_char : int -> char
    ; get_string : int -> string
    ; get_raw_ptr : int -> int64
    }
end

module Value = struct
  type t =
    | Int of int64
    | Bool of bool
    | Char of char
    | Unit
    | Raw_ptr of int64
  [@@deriving sexp_of]
end

module Call_error = struct
  type t =
    | Sys_error of string
    | Failure of string
    | Runtime_error of string
  [@@deriving sexp_of]
end

type fn =
  | Fn : ('a -> 'b) Ctypes.fn * (('a -> 'b) -> Arg_source.t -> Value.t) -> fn

type result_ = Result_ : 'r Ctypes.typ * ('r -> Value.t) -> result_
type arg = Arg : 'a Ctypes.typ * (Arg_source.t -> 'a) -> arg

exception Flush_sys_error of string
exception Result_out_of_range

exception
  Argument_out_of_range of
    { index : int
    ; c_int : C_int.t
    }

exception Nul_in_string of { index : int }

(* A C integer type as stag ints: [to_int64] is [None] out of signed 64-bit
   range. *)
type c_int =
  | C_int :
      { typ : 'a Ctypes.typ
      ; signed : bool
      ; of_int64 : int64 -> 'a
      ; to_int64 : 'a -> int64 option
      }
      -> c_int

let unsigned (type a) typ (module U : Unsigned.S with type t = a) =
  C_int
    { typ
    ; signed = false
    ; of_int64 = U.of_int64
    ; to_int64 =
        (fun n ->
          let n = U.to_int64 n in
          if Int64.(n < zero) then None else Some n)
    }
;;

let small_signed typ =
  C_int
    { typ
    ; signed = true
    ; of_int64 = Int64.to_int_trunc
    ; to_int64 = (fun n -> Some (Int64.of_int n))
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
      ; of_int64 = Int64.to_int32_trunc
      ; to_int64 = (fun n -> Some (Int64.of_int32 n))
      }
  | Int64 ->
    C_int
      { typ = Ctypes.int64_t
      ; signed = true
      ; of_int64 = Fn.id
      ; to_int64 = Option.some
      }
  | Long ->
    C_int
      { typ = Ctypes.long
      ; signed = true
      ; of_int64 = Signed.Long.of_int64
      ; to_int64 = (fun n -> Some (Signed.Long.to_int64 n))
      }
  | Uint8 -> unsigned Ctypes.uint8_t (module Unsigned.UInt8)
  | Uint16 -> unsigned Ctypes.uint16_t (module Unsigned.UInt16)
  | Uint32 -> unsigned Ctypes.uint32_t (module Unsigned.UInt32)
  | Uint64 -> unsigned Ctypes.uint64_t (module Unsigned.UInt64)
  | Uint -> unsigned Ctypes.uint (module Unsigned.UInt)
  | Ulong -> unsigned Ctypes.ulong (module Unsigned.ULong)
  | Size_t -> unsigned Ctypes.size_t (module Unsigned.Size_t)
;;

let in_range (n : int64) ~bits ~signed =
  match signed with
  | true ->
    bits >= 64
    ||
    let bound = Int64.shift_left 1L (bits - 1) in
    Int64.(n >= neg bound && n < bound)
  | false ->
    Int64.(n >= zero) && (bits >= 64 || Int64.(n < Int64.shift_left 1L bits))
;;

let result_ : C_signature.Result.t -> result_ = function
  | Int -> Result_ (Ctypes.int64_t, fun n -> Value.Int n)
  | Bool -> Result_ (Ctypes.bool, fun b -> Value.Bool b)
  | Char -> Result_ (Ctypes.char, fun c -> Value.Char c)
  | Unit -> Result_ (Ctypes.void, fun () -> Value.Unit)
  | C_int kind ->
    let (C_int { typ; to_int64; _ }) = c_int kind in
    Result_
      ( typ
      , fun n ->
          match to_int64 n with
          | Some n -> Value.Int n
          | None -> raise Result_out_of_range )
  | Raw_ptr ->
    Result_
      ( Ctypes.(ptr void)
      , fun p ->
          Value.Raw_ptr (Int64.of_nativeint (Ctypes.raw_address_of_ptr p)) )
;;

let arg ~index : C_signature.Arg.t -> arg =
  let pos = index - 1 in
  function
  | Int -> Arg (Ctypes.int64_t, fun src -> src.get_int pos)
  | Bool -> Arg (Ctypes.bool, fun src -> src.get_bool pos)
  | Char -> Arg (Ctypes.char, fun src -> src.get_char pos)
  | String ->
    Arg
      ( Ctypes.string
      , fun src ->
          let s = src.get_string pos in
          if String.mem s '\000' then raise (Nul_in_string { index }) else s )
  | C_int kind ->
    let (C_int { typ; signed; of_int64; _ }) = c_int kind in
    let bits = 8 * Ctypes.sizeof typ in
    Arg
      ( typ
      , fun src ->
          let n = src.get_int pos in
          if in_range n ~bits ~signed
          then of_int64 n
          else raise (Argument_out_of_range { index; c_int = kind }) )
  | Raw_ptr ->
    Arg
      ( Ctypes.(ptr void)
      , fun src ->
          Ctypes.ptr_of_raw_address
            (Nativeint.of_int64_trunc (src.get_raw_ptr pos)) )
;;

let wrong_count () = raise_s [%message "C_call: the wrong number of arguments"]

let flush_output () =
  (* C may write to the same file descriptors, or exit. *)
  try
    Out_channel.flush stdout;
    Out_channel.flush stderr
  with
  | Sys_error message -> raise (Flush_sys_error message)
;;

let fn (args : C_signature.Arg.t list) result : fn =
  let expected = Int.max 1 (List.length args) in
  let rec go ~index (args : C_signature.Arg.t list) : fn =
    match args with
    | [] ->
      let (Result_ (typ, of_c)) = result_ result in
      Fn
        ( Ctypes.(void @-> returning typ)
        , fun f src ->
            src.get_unit 0;
            flush_output ();
            of_c (f ()) )
    | [ only ] ->
      let (Arg (arg_typ, to_c)) = arg ~index only in
      let (Result_ (typ, of_c)) = result_ result in
      Fn
        ( Ctypes.(arg_typ @-> returning typ)
        , fun f src ->
            let c_arg = to_c src in
            flush_output ();
            of_c (f c_arg) )
    | first :: rest ->
      let (Arg (arg_typ, to_c)) = arg ~index first in
      let (Fn (rest_typ, call)) = go ~index:(index + 1) rest in
      Fn
        ( Ctypes.(arg_typ @-> rest_typ)
        , fun f src ->
            let c_arg = to_c src in
            call (f c_arg) src )
  in
  let (Fn (typ, call)) = go ~index:1 args in
  Fn
    ( typ
    , fun f src ->
        if src.count <> expected then wrong_count ();
        call f src )
;;

module Key = struct
  module T = struct
    type t = string * C_signature.t [@@deriving compare, hash, sexp_of]
  end

  include T
  include Hashable.Make_plain (T)
end

type t = (Arg_source.t -> Value.t, string) Result.t Key.Table.t

let create () = Key.Table.create ()

let call
  t
  ~symbol
  ~(signature : C_signature.t)
  ~at_compile_time
  ~is_compile_time
  src
  =
  match at_compile_time with
  | Compile_time_c_calls.Policy.Denied { external_; library }
    when is_compile_time ->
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
     | Error message ->
       Error
         (Call_error.Runtime_error
            (sprintf "The external %s could not be called: %s" symbol message))
     | Ok call ->
       (match call src with
        | value -> Ok value
        | exception Flush_sys_error message ->
          Error (Call_error.Sys_error message)
        | exception Result_out_of_range ->
          Error
            (Call_error.Failure
               (C_signature.Marshalling_error.result_out_of_range ~symbol))
        | exception Argument_out_of_range { index; c_int } ->
          Error
            (Call_error.Failure
               (C_signature.Marshalling_error.arg_out_of_range
                  ~symbol
                  ~index
                  ~c_int))
        | exception Nul_in_string { index } ->
          Error
            (Call_error.Failure
               (C_signature.Marshalling_error.nul_in_string ~symbol ~index))))
;;
