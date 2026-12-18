open! Import

(** What the frame of a coroutine literal holds of the implicit parameters of
    the functions around it ([Typed.Expr.Desc.Coroutine]'s [instances]): the
    values its body reaches through them. The generic check of the code decides
    it, once the body's implicit arguments are chosen, and its specialisations
    replay that, so that every check lays the frame out alike. *)

(** Of each parameter, outermost first, the paths of its [Instance_param]
    [members] held. *)
type t = string list list list [@@deriving equal, sexp_of]

(** Every member of each of [params]: of code whose checks don't replay one
    another's choices. *)
val every : Instance_param.t list -> t

(** Adds the modules [resolved] is made of. *)
val add_chosen : Chosen_modules.t -> Implicit_resolve.Resolved.t -> unit

(** Of a generic check: the members of [params] that the frame reaches. A local
    one if it is among [captures], what the literal captures but its instances
    ([Suspension_plan.captures]); another if [body] or the definitions of the
    generalised locals it reaches ([polymorphic]) refer to it (as what nested
    literals hold, once they decide it). And those of the modules they chose as
    implicit arguments ([chosen], and each local's: all of a parameter chosen
    whole). *)
val decide
  :  Program_env.t
  -> Instance_param.t list
  -> body:Typed.Expr.t
  -> captures:Typed.Ident.t list
  -> chosen:Chosen_modules.t
  -> polymorphic:Polymorphic_local.t list
  -> t
