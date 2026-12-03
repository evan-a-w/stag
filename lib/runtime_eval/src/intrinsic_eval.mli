open! Import

(** Evaluation of all [Intrinsic.t] forms directly over [Stag_runtime] memory,
    matching [Treewalk]'s semantics and error messages. *)

module Arg : sig
  type t =
    { layout : Layout.t
    ; s : Memory.Addr.t
    ; p : Memory.Addr.t
    }
end

val eval
  :  state:Runtime_state.t
  -> runtime_types:Runtime_types.t
  -> is_compile_time:bool
  -> reflect:
       (Syntax.Decl_name.t -> Reflected_decl.Reflection.t Or_error.t) option
  -> run_code:
       (Runtime_objects.Code.t
        -> result_ty:Type.ty
        -> dst_s:Memory.Addr.t
        -> dst_p:Memory.Addr.t
        -> unit Or_error.t)
  -> raise_stag_exn:(loc:Loc.t -> Memory.Addr.t -> unit)
  -> raise_prim_exn:(Prim.Exception.t -> unit)
  -> resolve_box_placement:(has_ds_ptr:bool -> Compiled.Placement.t)
  -> array_placement:Compiled.Placement.t
  -> intrinsic_info:Compiled.Intrinsic_info.t option
  -> loc:Loc.t
  -> Intrinsic.t
  -> args:Arg.t array
  -> dst_s:Memory.Addr.t
  -> dst_p:Memory.Addr.t
  -> unit Or_error.t
