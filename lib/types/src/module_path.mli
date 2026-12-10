open! Import

module Root : sig
  type t =
    | Prelude
    | Program
    | Self of int
  [@@deriving compare, equal, hash, sexp_of]
end

(** The canonical path of a module, rooted at the prelude, the program, or an
    abstract signature self-reference ([Self]): its modules from the root,
    outermost first. *)
type t =
  { root : Root.t
  ; segments : segment list
  }

(** A module within its enclosing module. *)
and segment =
  | Name of string (** Declared with this name. *)
  | Apply of segment * t list
  (** The instance of the functor [segment] (a sibling: a [Name] or a
      [Sig_stub]) applied to the modules [t list]: [F(A)(B)]. *)
  | Struct_arg of string * int
  (** The module of the [i]th (from 0) [struct] argument of
      [module name = F (struct ... end)], which no written path names. *)
  | Sig_stub of string * int
  (** The [i]th (from 1) hidden functor made of a signature's functor item
      [name], to match a functor against it. *)
[@@deriving compare, equal, hash, sexp_of]

module Segment : sig
  type nonrec t = segment =
    | Name of string
    | Apply of segment * t list
    | Struct_arg of string * int
    | Sig_stub of string * int
  [@@deriving compare, equal, hash, sexp_of]

  include Hashable.S_plain with type t := t

  (** The member name it was declared or made from: [F] of [F(A)] or of
      [F#sig1]. *)
  val name : t -> string

  (** As in [to_string]. *)
  val to_string : t -> string

  val is_sig_stub : t -> bool
end

include Hashable.S_plain with type t := t
include Comparable.S_plain with type t := t

val program : segment list -> t
val prelude : segment list -> t
val self : int -> segment list -> t
val is_self : t -> bool
val self_id : t -> int option

(** [program], [prelude] or [self] of [Name]s. *)
val of_names : Root.t -> string list -> t

(** The canonical form, which canonical names ([Type.TCon]'s, values') are keyed
    by: segments joined with [.], [Prelude_path.root] first for the prelude's,
    [#self<id>] first for a [Self] root, an application as [F(A)(B)] of its
    arguments' canonical forms, a [Struct_arg] as [M#1] (numbered from 1), a
    [Sig_stub] as [F#sig1]. Injective. *)
val to_string : t -> string

(** As named from the root scope: within the prelude's module
    [Prelude_path.prim_module], without it, as prims are named from anywhere
    ([prelude.Prim.String] is [prelude.String]); others as they are. *)
val public : t -> t

(** For humans, as the user writes it: the prelude's without its root, unless
    [shadowed] (by default never: [shadowed kind name] tells whether the program
    has a type or module of that name in scope) shadows its first name (that of
    its first module, else, of a [`Type]'s path, its only name), then as a root
    path ([.option]), unless its first module is one of the program's
    [root_modules] too, where nothing names it, then with its root. A [Sig_stub]
    as the functor item it is made of, and what is within one unapplied (its
    parameters) from within it. So are applications' arguments, as modules.
    [kind] is what it is the path of (by default, a type's: its last segment is
    the type's name). *)
val to_string_hum
  :  ?shadowed:([ `Type | `Module ] -> string -> bool)
  -> ?root_modules:String.Set.t
  -> ?kind:[ `Type | `Module ]
  -> t
  -> string

val is_prefix : t -> prefix:t -> bool
val chop_prefix : t -> prefix:t -> segment list option
val append : t -> segment list -> t
val child : t -> segment -> t

(** The path of the module it is in, and its last segment. *)
val split_last : t -> (t * segment) option

(** [t] with its applications' arguments substituted, then its first prefix
    [substitution] maps (in order) replaced. *)
val substitute : t -> (t * t) list -> t

(** Replaces root [Self self] with [target] (appending [t]'s segments) and
    recursively substitutes inside [Apply] arguments, leaving other [Self] ids
    untouched. *)
val substitute_root : t -> self:int -> target:t -> t

(** Whether a segment, or an argument of an application, is a [Sig_stub]. *)
val mentions_sig_stub : t -> bool

(** Whether [t] has a [Self] root or an application argument that transitively
    mentions a [Self] root. *)
val mentions_self : t -> bool

(** Whether [t] has root [Self id] or an application argument that transitively
    mentions [Self id]. *)
val mentions_self_id : t -> self:int -> bool

(** Whether [t] can be written in source syntax: rooted at [Prelude] or
    [Program], and no segment or application argument is a [Struct_arg],
    [Sig_stub] or [Self]-rooted path. *)
val is_source_path : t -> bool

(** As the program writes it, for messages that otherwise show canonical paths:
    [Sig_stub]s as the functor items they are made of, and what is within one
    unapplied from within it. *)
val as_written : t -> t
