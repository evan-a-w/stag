open! Import
open Lower_ctx

module Arg_loc : sig
  type t =
    { layout : Layout.t
    ; s : Vreg.t
    ; p : Vreg.t
    }
end

val prim_param_layouts : Prim.t -> Layout.t array
val prim_result_layout : Prim.t -> Layout.t

val lower_prim_op
  :  Fn_ctx.t
  -> Compiled.Prim_op.t
  -> args:Arg_loc.t array
  -> dst_s:Vreg.t
  -> dst_p:Vreg.t
  -> unit

val lower_prim
  :  Fn_ctx.t
  -> Prim.t
  -> args:Arg_loc.t array
  -> dst_s:Vreg.t
  -> dst_p:Vreg.t
  -> unit Or_error.t

val extern_param_layouts : C_signature.t -> Layout.t array
val extern_result_layout : C_signature.t -> Layout.t

val lower_extern_call
  :  Fn_ctx.t
  -> symbol:string
  -> signature:C_signature.t
  -> args:Arg_loc.t array
  -> dst_s:Vreg.t
  -> dst_p:Vreg.t
  -> unit
