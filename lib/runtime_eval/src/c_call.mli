open! Import

(** Calls C functions of the current process through libffi, reading arguments
    directly from [Stag_runtime] frame slots or [Value_snapshot.t]s and writing
    the result into [(dst_s, dst_p)]. *)

type t

val create : unit -> t

module Call_error : sig
  type t =
    | Sys_error of string
    (** Flushing stdout/stderr before the call raised [Sys_error]. *)
    | Runtime_error of string
    (** Compile-time policy denial, missing symbol, out-of-range int/result, or
        NUL byte in string. *)
  [@@deriving sexp_of]
end

val call_slots
  :  t
  -> symbol:string
  -> signature:C_signature.t
  -> at_compile_time:Compile_time_c_calls.Policy.t
  -> is_compile_time:bool
  -> frame_s:Memory.Addr.t
  -> frame_p:Memory.Addr.t
  -> arg_slots:Slot.t array
  -> dst_s:Memory.Addr.t
  -> dst_p:Memory.Addr.t
  -> (unit, Call_error.t) Result.t

(** Calls a saturated curried external. [applied] holds the previously applied
    arguments in parameter order (oldest first); [(last_s, last_p)] holds the
    final argument. *)
val call_snapshots
  :  t
  -> symbol:string
  -> signature:C_signature.t
  -> at_compile_time:Compile_time_c_calls.Policy.t
  -> is_compile_time:bool
  -> applied:Runtime_objects.Value_snapshot.t list
  -> last_s:Memory.Addr.t
  -> last_p:Memory.Addr.t
  -> dst_s:Memory.Addr.t
  -> dst_p:Memory.Addr.t
  -> (unit, Call_error.t) Result.t
