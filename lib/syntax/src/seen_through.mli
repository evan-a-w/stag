open! Import
open Syntax

(** Declarations seen through views: those of the views that view a module
    enclosing a declaration (after its inner views) are added outside the views
    it already has. *)

val canonical
  :  ?own:Decl_name.View.t list
  -> Canonical_name.t
  -> Decl_name.View.t list
  -> Decl_name.t

val name
  :  ?own:Decl_name.View.t list
  -> string
  -> Decl_name.View.t list
  -> Decl_name.t

val decl_path : Decl_name.View.t list -> Decl_path.t -> Decl_path.t

(** With [decl_path] applied to each of its [Resolved] paths. *)
val type_expr : Decl_name.View.t list -> Type_expr.t -> Type_expr.t
