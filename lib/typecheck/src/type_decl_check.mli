open! Import
open Syntax

(** What is checked of a type declaration as written, before any of its types
    are: the same for a module's and a signature's. *)

(** A member's modality, of a declaration with [params]. *)
val member_modality
  :  params:Type_decl.Param.t Located.t list
  -> Mode_expr.t
  -> (Member_modality.t, Typecheck_error.t) Result.t

(** The error of a type parameter that is not the first of its name. *)
val duplicate_param
  :  type_name:string
  -> Type_decl.t
  -> Typecheck_error.t option

(** The first error of [duplicate_param], a member's modality, or an unbound or
    kind-mismatched variable in the declaration's body. *)
val error : type_name:string -> Type_decl.t -> Typecheck_error.t option
