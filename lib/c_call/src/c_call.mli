open! Import

(** Calls C functions of the current process through libffi. *)

(** Cache of C functions resolved so far, and symbols found not to exist. *)
type t

val create : unit -> t

module Arg_source : sig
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

module Value : sig
  type t =
    | Int of int64
    | Bool of bool
    | Char of char
    | Unit
    | Raw_ptr of int64
  [@@deriving sexp_of]
end

module Call_error : sig
  type t =
    | Sys_error of string
    (** Flushing stdout/stderr before the call raised [Sys_error]. *)
    | Failure of string
    (** Value marshalling failed (NUL byte in string, out-of-range C integer
        argument, or unsigned 64-bit return value out of signed 64-bit [int]
        range). Callers raise a catchable Stag [Failure]. *)
    | Runtime_error of string
    (** Compile-time policy denial or missing C symbol. Callers raise an
        uncatchable fatal runtime error. *)
  [@@deriving sexp_of]
end

(** Calls [symbol], found by [dlsym] in the process, reading arguments from
    [Arg_source.t] according to [signature], and flushing stdout and stderr
    before invoking C. *)
val call
  :  t
  -> symbol:string
  -> signature:C_signature.t
  -> at_compile_time:Compile_time_c_calls.Policy.t
  -> is_compile_time:bool
  -> Arg_source.t
  -> (Value.t, Call_error.t) Result.t
