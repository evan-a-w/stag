open! Import

(** Local [let] functions within a coroutine's body that yield: whose own body
    has a [yield] or [yield_from] (not within a nested [->] function, coroutine
    or quote), or calls such a function. They are control flow of the coroutine,
    not closures, so each use must be a saturated direct call from the same
    coroutine, and the calls within a recursive group must be tail calls (so
    none within the scrutinee of a [match] with [exception] cases).

    [check body ~report] reports each other use, and gives [body] with those
    [Let]s marked [yielding]. *)
val check : Typed.Expr.t -> report:(Typecheck_error.t -> unit) -> Typed.Expr.t
