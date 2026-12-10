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

(** Whether the elaborated type declaration [defined] matches the non-abstract
    declaration [decl] up to alias expansion and renaming of parameters. *)
val matches_type_decl
  :  Fresh.t
  -> Program_env.t
  -> viewpoint:Module_scope.t
  -> rank:int
  -> Signature.Type_decl.t
  -> Signature.Type_decl.t
  -> bool

(** Checks the compiled signature [compiled] (instantiated at [target]'s path)
    against what [target] defines as seen from [viewpoint], where [path] names
    it, if a path does. [target] is a structure (a functor's is its body's), so
    a functor type is reported at [loc]. *)
val match_sig
  :  ?report:(Program_env.t -> Typecheck_error.t -> unit)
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
  :  ?report:(Program_env.t -> Typecheck_error.t -> unit)
  -> loc:Loc.t
  -> Callbacks.t
  -> Fresh.t
  -> Program_env.t
  -> viewpoint:Module_scope.t
  -> path:Syntax.Decl_path.t option
  -> Module_scope.t
  -> Compiled_sig.t
  -> unit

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
