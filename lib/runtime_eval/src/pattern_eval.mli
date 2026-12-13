open! Import

(** Pattern matching of [Compiled.Pattern.t] values directly over [Stag_runtime]
    memory. Writes matched bindings into the current frame without allocating on
    the Stag GC heap. *)

val match_pattern
  :  state:Runtime_state.t
  -> frame:Memory.Addr.t
  -> env:Memory.Addr.t
  -> load_global_ptr:(Compiled.Global_id.t -> loc:Loc.t -> Memory.Addr.t)
  -> load_global_i64:(Compiled.Global_id.t -> loc:Loc.t -> int)
  -> src:Memory.Addr.t
  -> Compiled.Pattern.t
  -> bool Or_error.t
