open! Import

(** Checks that each of a functor body's splices expands, in every instance of
    the functor, as it does in the body: the same but for names, each of the
    instance's naming what the body's does there ([Module_scope.body_relative],
    an argument also as its parameter). *)

module Expansion : sig
  type t =
    | Expr of Syntax.Expr.t
    | Type_expr of Syntax.Type_expr.t
    | Toplevels of Syntax.Toplevel.t list
    | Sig_items of Syntax.Module_type.Item.t list
    | Embedding of
        { expr : Syntax.Expr.t
        ; values : Interpreter.Value.t option list
        }
    (** Typed code embedding locals of the compile-time code, each named by its
        name in [expr], and their values in order: [None] of one the interpreter
        can't give (in Runtime_eval, a function or a polymorphic value), so an
        instance's splice can't be checked against the body's. The body's and an
        instance's values are compared by [Interpreter.Value.same]. *)
end

type t

val create : unit -> t

(** Records that the splice of [code] at [loc], written in [viewpoint]'s module,
    expanded to [expansion] there (splices a splice generates have its [loc],
    but not its [code]; [None] if no syntax expresses [code]): an error if it is
    in a functor's body or instance, and it expanded differently in the body
    than in an instance (reported at the instance's expansion, even if the
    body's comes later). *)
val record
  :  ?step:int list
  -> t
  -> viewpoint:Module_scope.t
  -> loc:Loc.t
  -> code:Syntax.Expr.t option
  -> Expansion.t
  -> Typecheck_error.t option

(** Records that the splice of [code] at [loc] failed in a functor body, so
    instances skip running it. The witness of its failure recorded before, if it
    failed already: as checked again, once abandoned. *)
val record_failure
  :  ?step:int list
  -> t
  -> viewpoint:Module_scope.t
  -> loc:Loc.t
  -> code:Syntax.Expr.t option
  -> Error_sink.Reported.t
  -> Error_sink.Reported.t option

(** Whether the splice of [code] at [loc] has already been checked in the
    enclosing functor's body. *)
val body_status
  :  ?step:int list
  -> t
  -> viewpoint:Module_scope.t
  -> loc:Loc.t
  -> code:Syntax.Expr.t option
  -> [ `Expanded | `Failed of Error_sink.Reported.t | `Unchecked ]

(** The splices expanded in an instance, with the instance, whose body's
    expansion was never recorded. *)
val unmatched : t -> (Loc.t * string) list
