open! Import

(** Pattern matching of [Compiled.Pattern.t] values directly over [Stag_runtime]
    memory. Writes matched bindings into the current frame's
    [(frame_s, frame_p)] without allocating on the Stag GC heap. *)

val match_pattern
  :  state:Runtime_state.t
  -> frame_s:Memory.Addr.t
  -> frame_p:Memory.Addr.t
  -> env_s:Memory.Addr.t
  -> env_p:Memory.Addr.t
  -> load_global_ptr:(Compiled.Global_id.t -> loc:Loc.t -> Memory.Addr.t)
  -> load_global_i64:(Compiled.Global_id.t -> loc:Loc.t -> int)
  -> src_s:Memory.Addr.t
  -> src_p:Memory.Addr.t
  -> Compiled.Pattern.t
  -> bool Or_error.t
