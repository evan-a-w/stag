open! Import

(** A module type compiled once where it is defined: its items carry elaborated
    types, schemes, modes, and declarations named relative to a dedicated [Self]
    root rather than any enclosing module path. *)

module Val : sig
  type t =
    { name : string
    ; mut_ : bool
    ; scheme : Type.ty
    ; stage : Mode.Stage.t
    ; provenance : Mode.Provenance.t
    ; access : Mode.Access.t
    ; loc : Loc.t
    ; name_loc : Loc.t
    ; mode_loc : Loc.t
    }
  [@@deriving sexp_of]
end

module Type_decl : sig
  type t =
    { decl : Signature.Type_decl.t
    ; reflected : (Reflected_decl.t option[@sexp.opaque])
    ; loc : Loc.t
    ; name_loc : Loc.t
    }
  [@@deriving sexp_of]
end

module Exception : sig
  type t =
    { ctor : Signature.Constructor.t
    ; loc : Loc.t
    ; name_loc : Loc.t
    }
  [@@deriving sexp_of]
end

module Module_alias : sig
  type t =
    { name : string
    ; target : Module_path.t
    ; views : Syntax.Decl_name.View.t list
    ; loc : Loc.t
    ; name_loc : Loc.t
    }
  [@@deriving sexp_of]
end

(** What of a signature failed to elaborate, left out of its items: the members
    its dropped items declare, or all of it, each with the witness of the error
    that dropped it. *)
module Dropped : sig
  type t =
    | Intact
    | Items of Error_sink.Reported.t Namespace.Name.Map.t
    (** Some of its items, declaring these members (maybe none, as modules). *)
    | All of Error_sink.Reported.t
  [@@deriving sexp_of]

  val is_dropped : t -> bool
  val union : t -> t -> t

  (** The witness of the error that dropped the item declaring the member. *)
  val witness_of : t -> Namespace.Name.t -> Error_sink.Reported.t option

  (** Whether a dropped item declares the member. *)
  val declares : t -> Namespace.Name.t -> bool
end

(** Provenance of a compiled signature for signature-preserving printing of
    [implicit module] items (e.g. [Copy with type t = int] or an [include]
    bundle). *)
module Sig_origin : sig
  type t =
    | Named of
        { name : Canonical_name.t
        ; with_types : Type.Implicit_with_type.t list
        }
    | Include_bundle of (Canonical_name.t * Type.Implicit_with_type.t list) list
  [@@deriving sexp_of]
end

type t =
  | Sig of
      { self : Module_path.t
      ; items : item list
      ; named_sigs : Canonical_name.Set.t
      ; direct_sigs : Canonical_name.Set.t
      ; sig_origin : Sig_origin.t option
      ; dropped : Dropped.t
      ; witness : Error_sink.Reported.t option
      }
  | Functor of
      { params : param list
      ; result : t
      ; witness : Error_sink.Reported.t option
      }

and param =
  { name : string
  ; self : int
  ; sig_ : t
  ; loc : Loc.t
  }

and implicit_module =
  { name : string
  ; type_params : (string * Type.arg) list
  ; fallback : bool
  ; implicit_params : param list
  ; sig_ : t
  ; loc : Loc.t
  ; name_loc : Loc.t
  }

and item =
  | Type of Type_decl.t
  | Val of Val.t
  | Exception of Exception.t
  | Module of
      { name : string
      ; sig_ : t
      ; loc : Loc.t
      ; name_loc : Loc.t
      }
  | Module_alias of Module_alias.t
  | Module_type of
      { name : string
      ; sig_ : t
      ; loc : Loc.t
      ; name_loc : Loc.t
      }
  | Implicit_module of implicit_module
[@@deriving sexp_of]

module Param : sig
  type nonrec t = param =
    { name : string
    ; self : int
    ; sig_ : t
    ; loc : Loc.t
    }
  [@@deriving sexp_of]
end

module Implicit_module : sig
  type nonrec t = implicit_module =
    { name : string
    ; type_params : (string * Type.arg) list
    ; fallback : bool
    ; implicit_params : param list
    ; sig_ : t
    ; loc : Loc.t
    ; name_loc : Loc.t
    }
  [@@deriving sexp_of]
end

module Item : sig
  type nonrec t = item =
    | Type of Type_decl.t
    | Val of Val.t
    | Exception of Exception.t
    | Module of
        { name : string
        ; sig_ : t
        ; loc : Loc.t
        ; name_loc : Loc.t
        }
    | Module_alias of Module_alias.t
    | Module_type of
        { name : string
        ; sig_ : t
        ; loc : Loc.t
        ; name_loc : Loc.t
        }
    | Implicit_module of implicit_module
  [@@deriving sexp_of]
end

val witness : t -> Error_sink.Reported.t option
val with_witness : t -> Error_sink.Reported.t option -> t
val named_sigs : t -> Canonical_name.Set.t
val direct_sigs : t -> Canonical_name.Set.t
val sig_origin : t -> Sig_origin.t option

(** Marks a compiled signature as the definition of the named module type [cn],
    adding [cn] to [named_sigs] and setting [sig_origin] to [Named]. *)
val with_named_sig : Canonical_name.t -> t -> t

val dropped : t -> Dropped.t
val is_dropped : t -> bool

(** Whether [t] (or any nested [Sig]) contains a [Val] item. *)
val has_values : t -> bool

val find_val : t -> string -> Val.t option
val find_type : t -> string -> Type_decl.t option
val find_exception : t -> string -> Exception.t option
val find_module : t -> string -> t option
val find_implicit_module : t -> string -> Implicit_module.t option
val implicit_modules : t -> Implicit_module.t list
val find_module_type : t -> string -> t option
val find_module_type_with_loc : t -> string -> (t * Loc.t) option
val find_module_alias : t -> string -> Module_alias.t option

(** [t], if a signature of its own [Self] (not yet instantiated), as describing
    the module at [target]. *)
val instantiate_top : Fresh.t -> target:Module_path.t -> t -> t

(** [instantiate_top] for a seal of the module at [frames_at] by [target]'s
    module (an alias): the frames the signature seals are [frames_at]'s, which
    users see, distinct from any of [target]'s own. *)
val instantiate_top_at
  :  Fresh.t
  -> target:Module_path.t
  -> frames_at:Module_path.t
  -> t
  -> t

(** The result of the functor [t] applied to [args], the instance at [at]. *)
val apply
  :  Fresh.t
  -> t
  -> args:Module_path.t list
  -> at:Module_path.t
  -> t option

(** Descends [t] along [segments] (entering [Module] items, instantiating
    [Functor] items on [Apply], or selecting a functor parameter). *)
val descend : Fresh.t -> t -> Module_path.segment list -> t option

val first_witness
  :  Error_sink.Reported.t option
  -> Error_sink.Reported.t option
  -> Error_sink.Reported.t option

(** Whether two parameter lists have the same length and parameter kinds ([ATy]
    / [ARow] / [AMode]). *)
val same_param_kinds : Type.arg list -> Type.arg list -> bool

(** [body] with a declaration's [params] substituted by [args], one of each
    parameter's kind (raises otherwise): a mode parameter by a variable, or
    fixed to a constant argument as [Mode_arg.Const.to_mode]. *)
val substitute_params
  :  Fresh.t
  -> params:Type.arg list
  -> args:Type.arg list
  -> Type.ty
  -> Type.ty

(** Replaces root [Self self] with [target] throughout [t] (types,
    abbreviations, [Generic] row/presence bounds while preserving [Var_layout]
    watchers without mutating the original vars, module alias targets, [self]
    paths), leaving distinct [Self id'] binders of nested [Module_type]s and
    inner [Functor] parameters untouched. *)
val substitute_root : Fresh.t -> self:int -> target:Module_path.t -> t -> t

val substitute_root_ty
  :  Fresh.t
  -> self:int
  -> target:Module_path.t
  -> Type.ty
  -> Type.ty

(** Applies [Module_path.substitute] throughout [t]. With [frame_substitution],
    the frames the signature seals are of the values at its paths rather than
    [substitution]'s: of the paths an alias's seal gives them, distinct from its
    target's own. *)
val substitute_paths
  :  ?frame_substitution:(Module_path.t * Module_path.t) list
  -> Fresh.t
  -> (Module_path.t * Module_path.t) list
  -> t
  -> t

val substitute_paths_ty
  :  Fresh.t
  -> (Module_path.t * Module_path.t) list
  -> Type.ty
  -> Type.ty

(** Applies [Module_path.substitute] to all paths in [decl], cycle-safely and
    preserving bounds and [Var_layout] watchers. *)
val substitute_paths_type_decl
  :  Fresh.t
  -> (Module_path.t * Module_path.t) list
  -> Signature.Type_decl.t
  -> Signature.Type_decl.t

(** Rewrites matching [TCon] nodes throughout [ty] (including inside [Generic]
    row/presence bounds while preserving [Var_layout] watchers and cycles). *)
val rewrite_ty_cons
  :  ?drop_changed_abbrev:bool
  -> ?on_rewritten_link:(old_id:int -> new_id:int -> unit)
  -> Fresh.t
  -> needs_rewrite:(Canonical_name.t -> bool)
  -> rewrite_con:
       (Canonical_name.t
        -> Type.arg list
        -> [ `Unchanged | `Replace of Type.ty ])
  -> Type.ty
  -> Type.ty

(** Applies [f] to every type occurring in [t] (type declaration kinds, value
    schemes, exception arguments, and recursively in submodules, module types,
    and functors). *)
val map_types : (Type.ty -> Type.ty) -> t -> t

(** Replaces expanded [Link] abbreviations matching [should_unexpand] back with
    unexpanded [TCon (name, args)] nodes throughout [ty]. *)
val unexpand_abbreviations
  :  Fresh.t
  -> (Canonical_name.t -> bool)
  -> Type.ty
  -> Type.ty

(** Strengthens abstract types of [t] (recursively into submodules matched by
    [submodule_target]) to aliases of [target]'s types, expanding references
    throughout [t] while preserving abbreviations. *)
val strengthen
  :  Fresh.t
  -> target:Module_path.t
  -> submodule_target:(prefix:string list -> Module_path.t option)
  -> resolve_type:(Canonical_name.t -> Type.arg list -> Type.ty)
  -> t
  -> t

module Rhs_size : sig
  (** Of the right-hand side of a [with type]. *)
  type t =
    | Sized
    | Unsized
    | Inferred
    (** A type not known yet, which the caller makes sized if the constrained
        type is. *)
end

(** Applies [with type <module_path>.<name> = <rhs>] to [t]: replaces the
    abstract type declaration with an [Alias] and rewrites all references to
    that type across [t] to expand to [rhs] while preserving [Type.abbreviation]
    so printing still shows the type's own name. Returns the updated signature,
    the constrained type's canonical name, and whether that type is sized. *)
val apply_with_type
  :  ?reflected:Reflected_decl.t
  -> rhs_size:Rhs_size.t
  -> Fresh.t
  -> module_path:string list
  -> name:string
  -> params:Type.arg list
  -> rhs:Type.ty
  -> loc:Loc.t
  -> t
  -> (t * Canonical_name.t * [ `Sized | `Unsized ], string) Result.t

(** Applies [with module <name> = ...] to [t], strengthening abstract types in
    submodule [name] (recursively) using [resolve_type] and checking manifest
    types using [check_manifest]. Returns the updated signature and all newly
    strengthened [(canonical_name, updated_decl)] pairs.

    Only types and the submodules holding them are constrained: values,
    exceptions, module types and functors of [name] are left as the signature
    declares them, for the module it seals to provide, so the constraint adds
    type equations and nothing else is relied on of the module it names (unlike
    OCaml's, which requires that module to include all of [name]'s signature). *)
val apply_with_module
  :  Fresh.t
  -> name:string
  -> loc:Loc.t
  -> has_submodule:(prefix:string list -> bool)
  -> resolve_type:
       (prefix:string list
        -> decl:Signature.Type_decl.t
        -> [ `Found of Type.ty | `Missing | `Mismatch of Loc.t ])
  -> check_manifest:
       (prefix:string list -> decl:Signature.Type_decl.t -> loc:Loc.t -> unit)
  -> report:(Typecheck_error.t -> unit)
  -> t
  -> t * (Canonical_name.t * Signature.Type_decl.t) list

val to_signature_module_type : t -> Signature.Module_type.t
val item_to_signature : Item.t -> Signature.Item.t
val to_implicit_module_type : t -> Signature.Implicit_module_type.t
