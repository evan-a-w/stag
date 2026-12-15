open! Import
open Syntax

(** What is checked of a type declaration as written, before any of its types
    are: the same for a module's and a signature's. *)

(** A member's modality, of a declaration with [params]. *)
val member_modality
  :  params:Type_decl.Param.t Located.t list
  -> Mode_expr.t
  -> (Member_modality.t, Typecheck_error.t) Result.t

(** The error of a type parameter that is not the first of its name, or that is
    declared [unsized], which only an implicit module's can be. *)
val param_error : type_name:string -> Type_decl.t -> Typecheck_error.t option

(** The error if [decl] is [type t : unsized], which is only valid in
    signatures. *)
val abstract_unsized
  :  type_name:string
  -> Type_decl.t
  -> Typecheck_error.t option

(** The first error of [abstract_unsized] (unless [allow_unsized]),
    [param_error], a member's modality, or an unbound or kind-mismatched
    variable in the declaration's body. *)
val error
  :  ?allow_unsized:bool
  -> type_name:string
  -> Type_decl.t
  -> Typecheck_error.t option
