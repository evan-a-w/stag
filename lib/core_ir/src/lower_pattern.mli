open! Import
open Lower_ctx

val lower_pattern
  :  Fn_ctx.t
  -> src_s:Vreg.t
  -> src_p:Vreg.t
  -> on_fail:Block_id.t
  -> Compiled.Pattern.t
  -> unit Or_error.t
