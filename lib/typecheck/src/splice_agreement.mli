open! Import

(** Checks that each of a functor body's splices expands, in every instance of
    the functor, as it does in the body: the instance's names named as the
    body's ([Module_scope.body_relative]). *)

module Expansion : sig
  type t =
    | Expr of Syntax.Expr.t
    | Type_expr of Syntax.Type_expr.t
    | Toplevels of Syntax.Toplevel.t list
end

type t

val create : unit -> t

(** Records that the splice at [loc], written in [viewpoint]'s module, expanded
    to [expansion] there: an error if it is in a functor's body or instance, and
    it expanded differently in the body than in an instance (reported at the
    instance's expansion, even if the body's comes later). *)
val record
  :  t
  -> viewpoint:Module_scope.t
  -> loc:Loc.t
  -> Expansion.t
  -> Typecheck_error.t option
