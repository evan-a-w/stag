open! Import

(** Lexically scoped modules bound by [let module M = ... in body] or inline
    [(module struct ... end)]. *)

module Evidence_site : sig
  type t =
    { template : Canonical_name.t
    ; site : int list
    ; signature : Type_key.Moded.t * Type_key.Moded.t * Type_key.Moded.t
         [@hash.ignore]
    }
  [@@deriving compare, equal, hash, sexp_of]
end

module Sealed_modality : sig
  type t =
    { stage : Mode.Stage.t
    ; provenance : Mode.Provenance.t
    ; access : Mode.Access.t
    }
  [@@deriving sexp_of]
end

module Value_binding : sig
  type t =
    | Local of
        { entry : Env.Entry.t
        ; mut_ : bool
        ; sealed_modality : Sealed_modality.t option
        }
    | Package_slot of
        { pkg_entry : Env.Entry.t
        ; pkg_slots : Type.Package_slot.t list
        ; index : int
        ; ty : Type.ty
        ; mut_ : bool
        ; slot_is_mut : bool
        ; stage : Mode.Stage.t
        ; provenance : Mode.Provenance.t
        ; access : Mode.Access.t
        }
    | Toplevel of
        { toplevel : Toplevel_binding.t
        ; seals : Module_scope.Seal.t list
        ; sealed_ty : Type.ty option
        ; mut_ : bool
        ; sealed_modality : Sealed_modality.t option
        }
  [@@deriving sexp_of]
end

module Exn_binding : sig
  type t =
    | Static of Canonical_name.t * Signature.Constructor.t
    | Local of
        { tag_entry : Env.Entry.t
        ; ctor : Signature.Constructor.t
        }
    | Package_slot of
        { pkg_entry : Env.Entry.t
        ; pkg_slots : Type.Package_slot.t list
        ; index : int
        ; ctor : Signature.Constructor.t
        }
  [@@deriving sexp_of]
end

type t =
  { path : Module_path.t
  ; local_id : int option
  ; evidence_site : Evidence_site.t option
  ; types : Canonical_name.t String.Map.t
  ; constructors : (Canonical_name.t * int) String.Map.t
  ; fields : (Canonical_name.t * int) String.Map.t
  ; values : Value_binding.t String.Map.t
  ; exceptions : Exn_binding.t String.Map.t
  ; submodules : t String.Map.t
  ; module_types : Compiled_sig.t String.Map.t
  ; implicit_modules : Compiled_sig.Implicit_module.t list
  ; real_scope : Module_scope.t option
  ; viewpoint : Module_scope.t option
  ; from_package : bool
  }

val empty : path:Module_path.t -> ?local_id:int -> unit -> t

(** Whether [t] originated from unpacking a first-class module [(val ...)] or
    contains any [Package_slot] bindings. *)
val is_unpacked_package : t -> bool

(** Builds a local module from an unpacked first-class module package of
    signature [psig], registering all of its declared types in [type_env] under
    [Module_path.local ~id:local_id ~name ~rank []]. *)
val of_package_sig
  :  ?find_outer_local:(Module_path.t -> t option)
  -> Fresh.t
  -> Type_env.t
  -> enclosing:Module_scope.t
  -> local_id:int
  -> name:string
  -> rank:Type.Rank.t
  -> pkg_entry:Env.Entry.t
  -> Type.package_sig
  -> t

(** Wraps a static [Module_scope.t] as a local module alias (for
    [let module M = StaticMod]). *)
val of_static_module : viewpoint:Module_scope.t -> Module_scope.t -> t

(** Fresh arguments for a declaration's type parameters [params]: a sized
    parameter's is sized. *)
val fresh_type_args
  :  Fresh.t
  -> type_env:Type_env.t
  -> modes:Mode.Id_source.t
  -> rank:Type.Rank.t
  -> Type.arg list
  -> Type.arg list

(** Wraps a type-parameterised static [implicit module M ['a, ...] : S] as a
    local module, instantiating its [['a, ...]] type parameters to fresh
    [Unbound] variables at [rank] so [M.t] resolves polymorphically without
    exposing rigid declaration-time parameter types. *)
val of_static_with_type_params
  :  Fresh.t
  -> Program_env.t
  -> viewpoint:Module_scope.t
  -> rank:Type.Rank.t
  -> Implicit_entry.t
  -> Module_scope.t
  -> t

(** Builds an abstract local module for an implicit parameter [{M : S}] during
    generic body checking of an implicit function. *)
val of_compiled_param
  :  ?find_outer_local:(Module_path.t -> t option)
  -> Program_env.t
  -> enclosing:Module_scope.t
  -> level:Env.Level.t
  -> modes:Mode_rules.Ctx.t
  -> loc:Loc.t
  -> Compiled_sig.t
  -> t

val find_submodule : t -> string list -> t option
val find_type : t -> string list -> Canonical_name.t option
val find_value : Program_env.t -> t -> string list -> Value_binding.t option

val find_constructor
  :  Program_env.t
  -> t
  -> string list
  -> (Canonical_name.t * int) option

val find_field
  :  Program_env.t
  -> t
  -> string list
  -> (Canonical_name.t * int) option

val find_exception : Program_env.t -> t -> string list -> Exn_binding.t option

val find_module_type
  :  Fresh.t
  -> Program_env.t
  -> t
  -> string list
  -> Compiled_sig.t option

(** Callbacks into [Typecheck] / [Sig_match] used by [match_and_pack] and
    [seal]. *)
module Match_callbacks : sig
  type t =
    { match_static : Module_scope.t -> Compiled_sig.t -> loc:Loc.t -> unit
    ; match_implicits :
        Module_path.t
        -> Compiled_sig.Implicit_module.t list
        -> Compiled_sig.t
        -> unit
    ; equivalent_module_types : Compiled_sig.t -> Compiled_sig.t -> bool
    ; check_val_type :
        name:string
        -> Value_binding.t
        -> expected_ty:Type.ty
        -> mut_:bool
        -> stage:Mode.Stage.t
        -> provenance:Mode.Provenance.t
        -> access:Mode.Access.t
        -> loc:Loc.t
        -> unit
    ; pack_val :
        name:string
        -> Value_binding.t
        -> expected_ty:Type.ty
        -> stage:Mode.Stage.t
        -> provenance:Mode.Provenance.t
        -> access:Mode.Access.t
        -> loc:Loc.t
        -> Typed.Expr.t
    ; pack_mut :
        name:string
        -> Value_binding.t
        -> expected_ty:Type.ty
        -> stage:Mode.Stage.t
        -> provenance:Mode.Provenance.t
        -> access:Mode.Access.t
        -> loc:Loc.t
        -> Typed.Expr.t Typed.Expr.Mut_target.t
    ; pack_exn :
        Exn_binding.t -> loc:Loc.t -> Typed.Expr.t Typed.Expr.Exn_source.t
    ; report : Typecheck_error.t -> unit
    }
end

(** Matches [source] against [target_psig], reporting any signature mismatches,
    and builds the ordered pack slots and slot kinds matching
    [Type.package_slots]. *)
val match_and_pack
  :  Fresh.t
  -> Program_env.t
  -> viewpoint:Module_scope.t
  -> rank:Type.Rank.t
  -> loc:Loc.t
  -> Match_callbacks.t
  -> source:t
  -> Type.package_sig
  -> Typed.Expr.t Typed.Expr.Pack_slot.t list * Type.Package_slot.t list

(** Seals [source] against [sig_] at a fresh [Local] path (for
    [let module M : S = me] and [(me : S)]), checking conformance and producing
    a new [t] whose abstract types are opaque [Local]-rooted types registered in
    [program.type_env]. With [strengthen], the parameter keeps the source
    module’s type identities while exposing only the signature’s members. *)
val seal
  :  ?strengthen:bool
  -> ?find_outer_local:(Module_path.t -> t option)
  -> Fresh.t
  -> Program_env.t
  -> viewpoint:Module_scope.t
  -> rank:Type.Rank.t
  -> loc:Loc.t
  -> local_id:int
  -> name:string
  -> Match_callbacks.t
  -> source:t
  -> Compiled_sig.t
  -> t
