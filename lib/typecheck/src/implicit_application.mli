open! Import

(** Check an explicit application containing local arguments. Each application
    exposes only its instantiated result signature to its parent. *)
val check
  :  Pack_check.Callbacks.t
  -> Fresh.t
  -> Scope.t
  -> loc:Loc.t
  -> param:string
  -> arg_name:string
  -> Implicit_resolve.Resolved.t
  -> (Local_module.t, Typecheck_error.t) Result.t
