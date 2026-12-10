open! Import

(** Matching modules, functor arguments and module types against signatures. *)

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

(** The outermost of [seals] that gives the value a type, and that type. *)
val outermost_sig_val
  :  Module_scope.Seal.t list
  -> (Module_scope.Seal.t * Sig_val.t) option

(** [sig_val]'s type, elaborated where [seal]'s signature is, seen from
    [viewpoint]. *)
val sig_val_type
  :  Program_env.t
  -> Module_scope.Seal.t * Sig_val.t
  -> viewpoint:Module_scope.t
  -> rank:int
  -> (Type.ty, Typecheck_error.t) Result.t

(** Of an error elaborating declarations to match, whether it is reported. *)
module Speculation : sig
  type t =
    | Report
    | Trial
end

(** What a module defines, as seen from where a signature is matched against it:
    its declarations, or the items of the seal it is seen through. Each is found
    with the module its types are elaborated in, and its location. *)
module Seen : sig
  val type_
    :  Module_scope.View.t
    -> string
    -> (Module_scope.t * Syntax.Type_decl.t * Loc.t) option
end

(** Whether the type [defined] of [impl_module] is the non-abstract [decl] of
    [sig_module]'s signature: the same up to alias expansion and renaming of
    parameters. *)
val matches_type_decl
  :  Fresh.t
  -> Program_env.t
  -> errors:Speculation.t
  -> sig_module:Module_scope.t
  -> impl_module:Module_scope.t
  -> viewpoint:Module_scope.t
  -> rank:int
  -> Syntax.Type_decl.t
  -> Syntax.Type_decl.t
  -> bool

(** Structural equivalence of elaborated module types. *)
val equivalent_module_types
  :  Fresh.t
  -> Program_env.t
  -> sig_module:Module_scope.t
  -> impl_module:Module_scope.t
  -> self_a:Module_path.t
  -> self_b:Module_path.t
  -> viewpoint:Module_scope.t
  -> rank:int
  -> Syntax.Module_type.t
  -> Syntax.Module_type.t
  -> bool

(** Checks the signature [items] of [target], seen from [viewpoint], against
    what [target] defines as seen from there, where [path] names it, if a path
    does. [self] is the path [items] name [target] by (by default its own). *)
val match_items
  :  ?report:(Program_env.t -> Typecheck_error.t -> unit)
  -> ?self:Module_path.t
  -> Callbacks.t
  -> Fresh.t
  -> Program_env.t
  -> viewpoint:Module_scope.t
  -> path:Syntax.Decl_path.t option
  -> Module_scope.t
  -> items:Syntax.Module_type.Item.t list
  -> unit

(** Whether [items] (or any nested [Sig]) contains a [Val] item. *)
val has_values : Syntax.Module_type.Item.t list -> bool

(** Matches a functor application's argument against its parameter's signature,
    reporting mismatches where it is applied. *)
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
  -> items:Syntax.Module_type.Item.t list
  -> unit
