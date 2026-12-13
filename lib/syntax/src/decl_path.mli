open! Import

module Path_types : sig
  type path = segment list

  and segment =
    | Name of string
    | Apply of string * decl_path list
    (** The functor of this name applied to the modules the paths name:
        [F(A)(.B)]. *)
    | Struct_arg of string * int
    (** The module of the [i]th (from 0) [struct] argument of
        [module name = F (struct ... end)], [name#(i + 1)]: only generated code
        ([Stag.Path.Name]) names it, as an application's argument. *)

  and decl_path =
    | Path of path
    | Root of path
    | Resolved of Decl_name.t
    | Resolved_module of Module_path.t
    (** A module by its canonical path, which the checker makes. *)
  [@@deriving compare, equal, hash]

  val path_to_string : path -> string
  val segment_to_string : segment -> string
  val decl_path_to_string : decl_path -> string
end

module Path : sig
  module Segment : sig
    type t = Path_types.segment =
      | Name of string
      | Apply of string * Path_types.decl_path list
      | Struct_arg of string * int
    [@@deriving compare, equal, hash]

    val to_string : t -> string
    val sexp_of_t : t -> Sexp.t

    (** The name of what it names, or of the functor it applies. *)
    val name : t -> string
  end

  (** Non-empty. Rendered as its segments joined with [.]. *)
  type t = Segment.t list [@@deriving compare, equal, hash]

  val of_segments_exn : Segment.t list -> t
  val of_list_exn : string list -> t
  val name : string -> t
  val to_string : t -> string
  val sexp_of_t : t -> Sexp.t

  (** Its names, if it applies no functor. *)
  val names : t -> string list option

  val last : t -> string

  (** The segments naming the modules of [path], its applications' arguments by
      [arg]. *)
  val written_segments
    :  Module_path.t
    -> arg:(Module_path.t -> Path_types.decl_path)
    -> Segment.t list option

  val written_segment
    :  arg:(Module_path.t -> Path_types.decl_path)
    -> Module_path.segment
    -> Segment.t option
end

type t = Path_types.decl_path =
  | Path of Path.t
  | Root of Path.t
  | Resolved of Decl_name.t
  | Resolved_module of Module_path.t
[@@deriving compare, equal, hash]

val resolved : Canonical_name.t -> t

(** A path naming the module of canonical path [path] from anywhere: its root
    path, if the program's and written, else [Resolved_module]. *)
val of_module_path : Module_path.t -> t

(** A path naming the member of canonical name [name], for messages about names
    that are not found: as written from the root (the prelude's from its root
    module), unless not written. *)
val of_canonical : Canonical_name.t -> t

(** As [of_canonical], for a local's name too. *)
val of_value_name : Value_name.t -> t

(** The path from the root of member [name] of the program's module [path], if
    written. *)
val program_member : Module_path.t -> string -> t option

(** As parsed, and a [Resolved] as [<name>], or [<name via V>] seen through the
    view [V]. *)
val to_string : t -> string

val sexp_of_t : t -> Sexp.t

(** The source naming the declaration of canonical name [name] from anywhere,
    given the program's root modules: its root path, functors' arguments by
    theirs ([.F(.A).t]). Unless nothing names it: where the first module of a
    prelude path in it is a root module, or the prelude's intrinsics (named only
    within the prelude), or a module no source names (a [struct] argument's or a
    signature's stub) is in it. Then it is [<prelude.P>], which does not parse,
    [P] its public path. *)
val resolved_source : root_modules:String.Set.t -> Canonical_name.t -> string
