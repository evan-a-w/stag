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

(** The modules chosen as implicit arguments in the body of a literal. *)
module Reached : sig
  type t

  val create : unit -> t
  val add : t -> Implicit_resolve.Resolved.t -> unit
end

(** Of a generic check: the members of [params] that [body] refers to (as what
    its nested literals hold, once they decide it), and those of the modules
    [reached] (all of a parameter chosen whole). *)
val decide
  :  Program_env.t
  -> Instance_param.t list
  -> body:Typed.Expr.t
  -> reached:Reached.t
  -> t
