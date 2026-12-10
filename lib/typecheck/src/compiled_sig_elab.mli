open! Import

(** Compiles surface [Syntax.Module_type.t] expressions into [Compiled_sig.t]
    using [Type_env] and [Self]-rooted canonical paths. *)

(** Compiles [mty] written at [scope] (seen from [viewpoint], defaulting to
    [scope]) into a [Compiled_sig.t] rooted at a fresh [Self] id. Errors are
    reported through [report] (defaulting to [Program_env.report program]) and
    recorded as the returned signature's [witness]. *)
val elaborate
  :  ?viewpoint:Module_scope.t
  -> ?report:(Typecheck_error.t -> Error_sink.Reported.t)
  -> Fresh.t
  -> Program_env.t
  -> Module_scope.t
  -> Syntax.Module_type.t
  -> Compiled_sig.t

(** Compiles the named [module type] declaration [name] (defined as [mty] at
    [scope]) once and caches the result on [program]. Subsequent calls for the
    same [name] return the cached [Compiled_sig.t] without re-reporting errors. *)
val compile_named
  :  Fresh.t
  -> Program_env.t
  -> name:Canonical_name.t
  -> scope:Module_scope.t
  -> Syntax.Module_type.t
  -> Compiled_sig.t

(** Compiles [mty] from an already-elaborated seal of [sealed] as seen from
    [viewpoint], for rendering [Signature.Item.Module_type] (errors explained by
    [Signature_check]). *)
val elaborate_sealed
  :  Fresh.t
  -> Program_env.t
  -> sealed:Module_scope.t
  -> viewpoint:Module_scope.t
  -> name:string
  -> Syntax.Module_type.t
  -> Compiled_sig.t
