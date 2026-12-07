open! Import

(** Adapter from [Treewalk.Value.t] to [Stag_c_call.C_call]. *)

type t = Shared_c_call.t

val create : unit -> t

module Call_error = Shared_c_call.Call_error

val call
  :  t
  -> symbol:string
  -> signature:C_signature.t
  -> at_compile_time:Compile_time_c_calls.Policy.t
  -> is_compile_time:bool
  -> Value.t list
  -> (Value.t, Call_error.t) Result.t
