open! Import

(** The kinds of names in syntax, by the tokens they are written as. *)

type t =
  | Lower (** A lowercase identifier, not a keyword. *)
  | Type_name (** As [Lower], or [yield]. *)
  | Frame_name (** As [Type_name], or a capitalized frame name like [Read_k]. *)
  | Binder (** As [Lower], or [_]: a let's name or a parameter. *)
  | Upper
  | Label (** Written after a backtick. *)
  | Tyvar (** Written after a quote, not weak. *)
[@@deriving sexp_of]

(** Eg. ["a lowercase identifier"]. *)
val describe : t -> string

(** Whether [text] is exactly one token of the kind as the lexer reads it, so
    printed syntax would parse back. *)
val accepts : t -> string -> bool

(** The kinds of final identifier allowed in a declaration path. *)
module Decl_path_kind : sig
  type t =
    | Lower
    | Type
    | Frame
    | Upper
    | Module
  [@@deriving sexp_of]

  val describe : t -> string
end

(** Of a path written as text, its modules capitalized, its last name of the
    kind, from the root with a leading [.]. A module may be a functor's
    application to rooted paths, as reflection names an instance's members
    ([.M.F(.M.A).x], [Decl_ref.root_path]), which source can't write in a
    value's path. *)
val parse_decl_path : Decl_path_kind.t -> string -> Syntax.Decl_path.t option
