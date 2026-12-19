open! Import

(** A generalised local in scope, whose instances are made where it is used: a
    coroutine literal that refers to it refers to what its definition does. *)
type t =
  { reaches : Typed.Ident.t list
  (** The locals its definition refers to
      ([Suspension_plan.definition_reaches]). *)
  ; definition : Typed.Expr.t
  ; chosen : Chosen_modules.t
  (** The implicit arguments its definition chose, once its obligations are
      settled. *)
  }
