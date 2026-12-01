open! Import
open Lower_ctx

module Callable_chains : sig
  type t =
    { prim : Prim.t -> (Fn_id.t array * Static_id.t) Or_error.t
    ; intrinsic :
        intrinsic:Intrinsic.t
        -> intrinsic_info:Compiled.Intrinsic_info.t option
        -> param_layouts:Layout.t array
        -> result_layout:Layout.t
        -> (Fn_id.t array * Static_id.t) Or_error.t
    ; extern :
        symbol:string
        -> signature:C_signature.t
        -> (Fn_id.t array * Static_id.t) Or_error.t
    }
end

type t

val create : eval_lower:Eval_lower.t -> state:Runtime_state.t option -> t
val cleanup : t -> unit

val collect_reachable_fns
  :  t
  -> Compiled.Global.t
  -> ident:Typed.Ident.t
  -> mark_fn:(Compiled.Fn_id.t -> unit)
  -> unit Or_error.t

val lower_persistent_global
  :  t
  -> prog:Prog_ctx.t
  -> static_lift:Static_lift.t
  -> callable_chains:Callable_chains.t
  -> Compiled.Global.t
  -> ident:Typed.Ident.t
  -> data_g:Global_id.t
  -> state_g:Global_id.t
  -> init_fn:Fn_id.t
  -> unit Or_error.t
