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
    }
  [@@deriving sexp_of]
end

module Type_decl : sig
  type t =
    { decl : Signature.Type_decl.t
    ; loc : Loc.t
    }
  [@@deriving sexp_of]
end

module Exception : sig
  type t =
    { ctor : Signature.Constructor.t
    ; loc : Loc.t
    }
  [@@deriving sexp_of]
end

module Module_alias : sig
  type t =
    { name : string
    ; target : Module_path.t
    ; views : Syntax.Decl_name.View.t list
    ; loc : Loc.t
    }
  [@@deriving sexp_of]
end

type t =
  | Sig of
      { self : Module_path.t
      ; items : item list
      ; dropped : bool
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

and item =
  | Type of Type_decl.t
  | Val of Val.t
  | Exception of Exception.t
  | Module of
      { name : string
      ; sig_ : t
      ; loc : Loc.t
      }
  | Module_alias of Module_alias.t
  | Module_type of
      { name : string
      ; sig_ : t
      ; loc : Loc.t
      }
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

module Item : sig
  type nonrec t = item =
    | Type of Type_decl.t
    | Val of Val.t
    | Exception of Exception.t
    | Module of
        { name : string
        ; sig_ : t
        ; loc : Loc.t
        }
    | Module_alias of Module_alias.t
    | Module_type of
        { name : string
        ; sig_ : t
        ; loc : Loc.t
        }
  [@@deriving sexp_of]
end

val witness : t -> Error_sink.Reported.t option
val with_witness : t -> Error_sink.Reported.t option -> t
val is_dropped : t -> bool

val first_witness
  :  Error_sink.Reported.t option
  -> Error_sink.Reported.t option
  -> Error_sink.Reported.t option

(** Whether two parameter lists have the same length and parameter kinds ([ATy]
    / [ARow] / [AMode]). *)
val same_param_kinds : Type.arg list -> Type.arg list -> bool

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

val substitute_root_type_decl
  :  Fresh.t
  -> self:int
  -> target:Module_path.t
  -> Signature.Type_decl.t
  -> Signature.Type_decl.t

(** Applies [Module_path.substitute] to all paths in [decl], cycle-safely and
    preserving bounds and [Var_layout] watchers. *)
val substitute_paths_type_decl
  :  Fresh.t
  -> (Module_path.t * Module_path.t) list
  -> Signature.Type_decl.t
  -> Signature.Type_decl.t

(** Applies [with type <module_path>.<name> = <rhs>] to [t]: replaces the
    abstract type declaration with an [Alias] and rewrites all references to
    that type across [t] to expand to [rhs] while preserving [Type.abbreviation]
    so printing still shows the type's own name. Returns the updated signature
    and the constrained type's canonical name. *)
val apply_with_type
  :  Fresh.t
  -> module_path:string list
  -> name:string
  -> params:Type.arg list
  -> rhs:Type.ty
  -> loc:Loc.t
  -> t
  -> (t * Canonical_name.t, string) Result.t

(** Applies [with module <name> = ...] to [t], strengthening abstract types in
    submodule [name] (recursively) using [resolve_type] and checking manifest
    types using [check_manifest]. Returns the updated signature and all newly
    strengthened [(canonical_name, updated_decl)] pairs. *)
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
