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

(** Compiles and caches the seal of [sealed] on [program], returning both its
    uninstantiated ([Self]-rooted) and instantiated (at [sealed]'s path)
    compiled signatures. *)
val compile_seal
  :  ?report:(Typecheck_error.t -> Error_sink.Reported.t)
  -> Fresh.t
  -> Program_env.t
  -> Module_scope.t
  -> Program_env.Compiled_seal.t option

(** Compiles and caches the seal signature [mty] for a module at [path] written
    at [scope] (before [path]'s submodule is necessarily registered in
    [Module_scope]). *)
val compile_seal_mty
  :  ?is_module:bool
  -> report:(Typecheck_error.t -> Error_sink.Reported.t)
  -> Fresh.t
  -> Program_env.t
  -> scope:Module_scope.t
  -> path:Module_path.t
  -> Syntax.Module_type.t
  -> Program_env.Compiled_seal.t

(** Compiles and caches the parameter and optional result signatures of a
    functor at [functor_path] written at [scope]. *)
val compile_functor_seals
  :  report:(Typecheck_error.t -> Error_sink.Reported.t)
  -> Fresh.t
  -> Program_env.t
  -> scope:Module_scope.t
  -> functor_path:Module_path.t
  -> params:(Syntax.Name.t * Syntax.Module_type.t) list
  -> result:Syntax.Module_type.t option
  -> unit

(** Returns the instantiated [Compiled_sig.t] describing [seal.self] under
    [seal.sealed]'s seal, compiling and caching [seal.sealed] once. When
    [viewpoint] is given (or [seal.self] passes through a functor application),
    transparent aliases in functor arguments are expanded from that viewpoint. *)
val seal_compiled
  :  ?viewpoint:Module_scope.t
  -> Fresh.t
  -> Program_env.t
  -> Module_scope.Seal.t
  -> Compiled_sig.t option

(** Returns the instantiated [(param_name, compiled_sig)] pairs for applying
    [source] to [arg_paths], with each earlier parameter substituted by its
    argument path and each parameter's [Self] substituted by its own argument
    path. *)
val application_param_sigs
  :  Fresh.t
  -> Program_env.t
  -> source:Module_scope.Application_functor.t
  -> arg_paths:Module_path.t list
  -> (string * Compiled_sig.t) list

(** The result signature of applying [source] to [arg_paths], each parameter's
    [Self] substituted by its argument path, if [source] has a compiled functor
    signature (not a functor with a body). *)
val application_result_sig
  :  Fresh.t
  -> Program_env.t
  -> source:Module_scope.Application_functor.t
  -> arg_paths:Module_path.t list
  -> Compiled_sig.t option

(** Whether a module at [arg_path] described by [arg_sig] matches [param_sig],
    returning the first mismatch. Module aliases in [arg_sig] are resolved from
    [viewpoint]. *)
val sub_compiled
  :  Fresh.t
  -> Program_env.t
  -> viewpoint:Module_scope.t
  -> arg_path:Module_path.t
  -> arg_sig:Compiled_sig.t
  -> param_sig:Compiled_sig.t
  -> Typecheck_error.Kind.t option

(** Declares the types of [sig_], of a [Self]-rooted module, in [type_env], as
    [scope] sees them. *)
val register_compiled_types
  :  Type_env.t
  -> Module_scope.t
  -> Compiled_sig.t
  -> unit

(** Hooks for [Module_scope.create_root] and [Module_scope.create_layer] to
    populate functor parameters and compiled functors directly from
    [Compiled_sig.t] without synthesising stub syntax. *)
val compiled_hooks
  :  Fresh.t
  -> Program_env.t
  -> in_prelude:bool
  -> Module_scope.Compiled_hooks.t
