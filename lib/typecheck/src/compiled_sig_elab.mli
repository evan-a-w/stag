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
  -> ?enclosing:Type_env.Enclosing_vars.t
  -> ?local_lookup:Type_env.Local_lookup.t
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
  -> name_loc:Loc.t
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

(** Compiles and caches the seal of [sealed] on [program], once, returning both
    its uninstantiated ([Self]-rooted) and instantiated (at [sealed]'s path)
    compiled signatures, with the errors of its elaboration (reported by its
    check, [report_seal_errors]). *)
val compile_seal
  :  Fresh.t
  -> Program_env.t
  -> Module_scope.t
  -> Program_env.Compiled_seal.t option

(** The seal of [sealed], as [compile_seal], reporting the errors of its
    elaboration with [report] (the first time only). *)
val report_seal_errors
  :  Fresh.t
  -> Program_env.t
  -> Module_scope.t
  -> report:(Typecheck_error.t -> Error_sink.Reported.t)
  -> Program_env.Compiled_seal.t option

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

(** The compiled signature of [source], if it has one, else the witness of the
    error that left it out, if any (a functor with a body has none). *)
val compiled_functor_of_source
  :  Fresh.t
  -> Program_env.t
  -> Module_scope.Application_functor.t
  -> (Compiled_sig.t, Error_sink.Reported.t option) Result.t

(** Why [source] can't be applied to the arguments: its signature failed to
    compile ([Explained] by the error that says so), says it is not a functor,
    or takes [Arity] parameters. *)
module Inapplicable : sig
  type t =
    | Explained of Error_sink.Reported.t
    | Not_a_functor
    | Arity of int
  [@@deriving sexp_of]
end

(** Returns the instantiated [(param_name, compiled_sig)] pairs for applying
    [source] to [arg_paths], with each earlier parameter substituted by its
    argument path and each parameter's [Self] substituted by its own argument
    path. *)
val application_param_sigs
  :  Fresh.t
  -> Program_env.t
  -> source:Module_scope.Application_functor.t
  -> arg_paths:Module_path.t list
  -> ((string * Compiled_sig.t) list, Inapplicable.t) Result.t

(** The result signature of applying [source] to [arg_paths], each parameter's
    [Self] substituted by its argument path, if [source] has a compiled functor
    signature (not a functor with a body). *)
val application_result_sig
  :  Fresh.t
  -> Program_env.t
  -> source:Module_scope.Application_functor.t
  -> arg_paths:Module_path.t list
  -> Compiled_sig.t option

(** Declares the types of [sig_], of a [Self]-rooted module, in [type_env], as
    [scope] sees them. *)
val register_compiled_types
  :  Type_env.t
  -> Module_scope.t
  -> Compiled_sig.t
  -> unit

(** Elaborates [{param_name : mty}] in an [Implicit_arrow] type expression or
    implicit function parameter into a structural [Type.Implicit_sig.t], the
    underlying [Compiled_sig.t], and a [Type_env.Local_lookup.Module.t] binding
    [param_name] for the codomain. Suitable for
    [Type_env.set_implicit_sig_elaborate]. *)
val elaborate_implicit_sig
  :  Fresh.t
  -> Program_env.t
  -> module_:Module_scope.t
  -> viewpoint:Module_scope.t
  -> enclosing:Type_env.Enclosing_vars.t option
  -> local_lookup:Type_env.Local_lookup.t
  -> param_name:string
  -> Syntax.Module_type.t
  -> loc:Loc.t
  -> ( Type.Implicit_sig.t * Compiled_sig.t * Type_env.Local_lookup.Module.t
       , Typecheck_error.t )
       Result.t

(** Ensures the rigid abstract type parameters [['a, ...]] of an
    [implicit module] declaration are registered on [program.type_env] before
    its signature or body is elaborated. Returns the [(name, cn, ty)] list. *)
val ensure_implicit_type_params
  :  Program_env.t
  -> Module_scope.t
  -> (string * Canonical_name.t * Type.ty) list

(** Hooks for [Module_scope.create_root] and [Module_scope.create_layer] to
    populate functor parameters and compiled functors directly from
    [Compiled_sig.t] without synthesising stub syntax. *)
val compiled_hooks
  :  Fresh.t
  -> Program_env.t
  -> in_prelude:bool
  -> Module_scope.Compiled_hooks.t
