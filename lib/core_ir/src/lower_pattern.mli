open! Import
open Lower_ctx

val lower_pattern
  :  Fn_ctx.t
  -> load_global_ptr:(Compiled.Global_id.t -> loc:Loc.t -> Vreg.t Or_error.t)
  -> load_global_i64:(Compiled.Global_id.t -> loc:Loc.t -> Vreg.t Or_error.t)
  -> src_s:Vreg.t
  -> src_p:Vreg.t
  -> on_fail:Block_id.t
  -> Compiled.Pattern.t
  -> unit Or_error.t
