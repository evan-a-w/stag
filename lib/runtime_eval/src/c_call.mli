open! Import

(** Adapter from [Stag_runtime] frame slots and [Value_snapshot.t]s to
    [Stag_c_call.C_call]. *)

type t = Shared_c_call.t

val create : unit -> t

module Call_error = Shared_c_call.Call_error

val call_slots
  :  t
  -> symbol:string
  -> signature:C_signature.t
  -> at_compile_time:Compile_time_c_calls.Policy.t
  -> is_compile_time:bool
  -> frame:Memory.Addr.t
  -> arg_slots:Slot.t array
  -> dst:Memory.Addr.t
  -> (unit, Call_error.t) Result.t

(** Calls a saturated curried external. [applied] holds the previously applied
    arguments in parameter order (oldest first); [last] holds the final
    argument. *)
val call_snapshots
  :  t
  -> symbol:string
  -> signature:C_signature.t
  -> at_compile_time:Compile_time_c_calls.Policy.t
  -> is_compile_time:bool
  -> applied:Runtime_objects.Value_snapshot.t list
  -> last:Memory.Addr.t
  -> dst:Memory.Addr.t
  -> (unit, Call_error.t) Result.t
