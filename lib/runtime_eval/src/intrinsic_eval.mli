open! Import

(** Evaluation of all [Intrinsic.t] forms directly over [Stag_runtime] memory,
    matching [Treewalk]'s semantics and error messages. *)

val eval
  :  state:Runtime_state.t
  -> runtime_types:Runtime_types.t
  -> is_compile_time:bool
  -> reflect:(string -> Reflected_decl.Reflection.t Or_error.t) option
  -> raise_stag_exn:(loc:Loc.t -> Memory.Addr.t -> unit)
  -> resolve_box_placement:(has_ds_ptr:bool -> Compiled.Placement.t)
  -> loc:Loc.t
  -> Intrinsic.t
  -> arg_layout:Layout.t
  -> arg_s:Memory.Addr.t
  -> arg_p:Memory.Addr.t
  -> dst_s:Memory.Addr.t
  -> dst_p:Memory.Addr.t
  -> unit Or_error.t
