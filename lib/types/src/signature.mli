open! Import

(** A checked program: its module tree, with items in program order. Items are
    named unqualified, while types ([Type.TCon]) name declared types
    canonically: by the full module path joined with [.]. *)

module Value : sig
  type t =
    { name : string
    ; mut_ : bool [@sexp.bool] (** A [let mut], or [val mut]: assignable. *)
    ; scheme : Type.ty
    ; stage : Stag_mode.Stage.t
    (** Its least, so whether it may be used in quotes. *)
    ; provenance : Stag_mode.Provenance.t
    (** The least provenance of what its uses see: of a [let mut], what it
        holds. *)
    ; access : Stag_mode.Access.t (** Likewise. *)
    }
  [@@deriving sexp_of]
end

module Constructor : sig
  type t =
    { name : string
    ; args : Type.ty list
    ; modalities : Member_modality.t list (** Per argument. *)
    }
  [@@deriving sexp_of]
end

module Field : sig
  type t =
    { name : string
    ; ty : Type.ty
    ; modality : Member_modality.t
    }
  [@@deriving sexp_of]
end

module Type_decl : sig
  module Kind : sig
    type t =
      | Variant of Constructor.t list
      | Record of Field.t list
      | Alias of Type.ty
      (** Expanded: a recursive alias is a cyclic type, printed with the alias
          in place of the cycles reaching the whole body. *)
      | Abstract
      | Abstract_unsized
    [@@deriving sexp_of]

    val of_package_kind : Type.package_type_kind -> t
    val to_package_kind : t -> Type.package_type_kind
  end

  (** The [params] are [Generic], and shared with [kind]. *)
  type t =
    { name : string
    ; params : Type.arg list
    ; kind : Kind.t
    }
  [@@deriving sexp_of]
end

module Item : sig
  type t =
    | Value of Value.t
    | Type of Type_decl.t
    | Exception of Constructor.t
    | Module of
        { name : string
        ; implementation : Module_path.t option
        (** The canonical path of the module whose items these are, if not the
            module of this name's: of an alias's target. *)
        ; items : t list
        }
    | Module_alias of
        { name : string
        ; target : Module_path.t
        }
    | Module_type of
        { name : string
        ; body : module_type
        }
    | Module_functor of
        { name : string
        ; params : (string * Module_path.t * module_type) list
        ; result : module_type
        }
    | Functor of
        { name : string
        ; implementation : Module_path.t option [@sexp.option]
        (** The canonical path its items are named under, if not its own: of the
            functor a signature declares. *)
        ; params : (string * t list) list
        ; items : t list (** Of its result. *)
        }
    | Implicit_module of
        { name : string
        ; type_params : Type.arg list
        ; implicit_params : (string * Module_path.t * implicit_module_type) list
        ; body : implicit_module_type
        ; fallback : bool
        }

  and implicit_module_type =
    | Named of
        { name : Canonical_name.t
        ; with_types : Type.Implicit_with_type.t list
        }
    | Include_bundle of (Canonical_name.t * Type.Implicit_with_type.t list) list
    | Anonymous of module_type

  and module_type =
    | Sig of
        { self : Module_path.t
        ; items : t list
        }
    | Functor of
        { params : (string * Module_path.t * module_type) list
        ; result : module_type
        }
  [@@deriving sexp_of]
end

module Implicit_module_type : sig
  type t = Item.implicit_module_type =
    | Named of
        { name : Canonical_name.t
        ; with_types : Type.Implicit_with_type.t list
        }
    | Include_bundle of (Canonical_name.t * Type.Implicit_with_type.t list) list
    | Anonymous of Item.module_type
  [@@deriving sexp_of]
end

module Module_type : sig
  type t = Item.module_type =
    | Sig of
        { self : Module_path.t
        ; items : Item.t list
        }
    | Functor of
        { params : (string * Module_path.t * t) list
        ; result : t
        }
  [@@deriving sexp_of]
end

type t = Item.t list [@@deriving sexp_of]

(** Renders [t] like an OCaml signature, one item per line, types as by
    [Type.to_string_hum]. Variables are named per item.

    A type constructor is named relative to the module of the item it is in: by
    the shortest suffix of its canonical name that resolves back to it lexically
    from there, e.g. [M.N.t] is [t] inside [M.N], [N.t] inside [M] and [M.N.t]
    at the root. If no suffix does, as for a root type shadowed by a type of the
    same name in an enclosing module, it is the canonical name after a leading
    [.], which stands for the root: [.t], [.M.t].

    With [~of_prelude], [t] is the prelude's, so its names are named as the
    program's are, relative to its root. With [~modes] and [~crosses_access], as
    [Type.Printer.create].

    A type written as an alias [t] declares is printed as it, rather than
    expanded. *)
val to_string_hum
  :  ?of_prelude:bool
  -> ?modes:bool
  -> ?crosses_access:(Type.ty -> bool)
  -> t
  -> string

(** The items of the module at [path] of [t] (eg. [["Core"; "List"]]), as
    [to_string_hum] prints them within it: the interface of a file. [None] if
    [t] has no such module. Modes are printed in full, values' modes as [@@]
    modalities other than the default, so the text reads back as a signature of
    exactly these items: unconstrained modes of function types' sides of types
    satisfying [crosses] (crossing every mode axis) are left out. A coroutine
    frame is written [_], or as [frame_ability] says it allows ([_ : Copy]). Each signature
    starts with a [default %apply] if that saves writing modalities. With
    [polar] (by default), a [val]'s type is written as general as its scheme
    under submoding, as [match_value] matches it ([Type.Printer.create]'s
    [polar]), rather than as exactly its scheme. *)
val interface_to_string_hum
  :  ?of_prelude:bool
  -> ?polar:bool
  -> ?crosses:(Type.ty -> bool)
  -> ?frame_ability:(Type.ty -> Frame_ability.t)
  -> ?crosses_access:(Type.ty -> bool)
  -> t
  -> path:string list
  -> string option

(** The lines of [interface_to_string_hum], of the items satisfying [only].
    Types are named by the aliases they were written as, if [t] declares them
    and they satisfy [abbreviation] (given their canonical names), else
    expanded. With [active_default], the lines follow a default modality macro
    of that modality, and start with none of their own (nested signatures still
    may). *)
val interface_lines
  :  ?only:(Item.t -> bool)
  -> ?abbreviation:(Canonical_name.t -> bool)
  -> ?of_prelude:bool
  -> ?active_default:Value_modality.t
  -> ?polar:bool
  -> ?crosses:(Type.ty -> bool)
  -> ?frame_ability:(Type.ty -> Frame_ability.t)
  -> ?crosses_access:(Type.ty -> bool)
  -> t
  -> path:string list
  -> string list option

(** Its namespace and name, as [Stag_syntax.Interface.declared_name]. *)
val declared_name : Item.t -> Item_namespace.Name.t
