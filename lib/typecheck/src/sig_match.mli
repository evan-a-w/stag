open! Import

(** Matching modules, functor arguments and module types against compiled
    signatures. *)

(** Callbacks into [Typecheck] needed to check a value item against its
    signature. *)
module Callbacks : sig
  type t =
    { toplevel_scope : Fresh.t -> Program_env.t -> Module_scope.t -> Scope.t
    ; checking_code : 'a. Fresh.t -> Scope.t -> (unit -> 'a) -> 'a
    ; seen_toplevel_entry :
        Fresh.t
        -> Scope.t
        -> Toplevel_binding.t
        -> seals:Module_scope.Seal.t list
        -> loc:Loc.t
        -> (Env.Entry.t, Typecheck_error.t) Result.t
    }
end

(** The outermost of [seals] whose compiled signature gives the value a type,
    and that compiled [val] item. *)
val outermost_sig_val
  :  Fresh.t
  -> Program_env.t
  -> viewpoint:Module_scope.t
  -> Module_scope.Seal.t list
  -> (Module_scope.Seal.t * Compiled_sig.Val.t) option

(** What a module defines, as seen from where a signature is matched against it:
    its declarations, or the compiled items of the seal it is seen through. *)
module Seen : sig
  val type_
    :  Fresh.t
    -> Program_env.t
    -> Module_scope.View.t
    -> string
    -> [ `Missing | `Failed | `Found of Signature.Type_decl.t * Loc.t ]
end

(** Checks the compiled signature [compiled] (instantiated at [target]'s path)
    against what [target] defines as seen from [viewpoint], where [path] names
    it, if a path does. [target] is a structure (a functor's is its body's), so
    a functor type is reported at [loc]. The frames the signature seals are
    recorded as the frames of [frames_at]'s values (by default, the signature's
    own path): of the sealed module users see, where [target] is what it
    aliases. *)
val match_sig
  :  ?frames_at:Module_path.t
  -> ?report:(Program_env.t -> Typecheck_error.t -> unit)
  -> loc:Loc.t
  -> Callbacks.t
  -> Fresh.t
  -> Program_env.t
  -> viewpoint:Module_scope.t
  -> path:Syntax.Decl_path.t option
  -> Module_scope.t
  -> Compiled_sig.t
  -> unit

(** As [match_sig], for a [target] that may be a functor, which a functor type
    is matched against. *)
val match_module
  :  ?frames_at:Module_path.t
  -> ?report:(Program_env.t -> Typecheck_error.t -> unit)
  -> loc:Loc.t
  -> Callbacks.t
  -> Fresh.t
  -> Program_env.t
  -> viewpoint:Module_scope.t
  -> path:Syntax.Decl_path.t option
  -> Module_scope.t
  -> Compiled_sig.t
  -> unit

val match_implicits
  :  report:(Program_env.t -> Typecheck_error.t -> unit)
  -> Callbacks.t
  -> Fresh.t
  -> Program_env.t
  -> viewpoint:Module_scope.t
  -> Module_path.t
  -> Compiled_sig.Implicit_module.t list
  -> Compiled_sig.t
  -> unit

(** Semantic equivalence of compiled module types. *)
val equivalent_module_types
  :  Fresh.t
  -> Program_env.t
  -> viewpoint:Module_scope.t
  -> rank:Type.Rank.t
  -> Compiled_sig.t
  -> Compiled_sig.t
  -> bool

(** Matches a functor application's argument against its parameter's compiled
    signature, reporting mismatches where it is applied. *)
val check_argument
  :  Callbacks.t
  -> Fresh.t
  -> Program_env.t
  -> viewpoint:Module_scope.t
  -> path:Syntax.Decl_path.t
  -> loc:Loc.t
  -> cut_only:bool
  -> param:string
  -> functor_:string
  -> Module_scope.t
  -> Compiled_sig.t
  -> unit

(** Matches a functor's argument against its parameter's signature as seen in
    the instance, at [param_path], for what the frames the signature seals stand
    for there: the argument's. Mismatches are [check_argument]'s to report. *)
val witness_parameter_frames
  :  Callbacks.t
  -> Fresh.t
  -> Program_env.t
  -> viewpoint:Module_scope.t
  -> loc:Loc.t
  -> param_path:Module_path.t
  -> Module_scope.t
  -> Compiled_sig.t
  -> unit
