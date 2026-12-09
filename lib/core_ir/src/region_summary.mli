open! Import

(** Of each function lowered: whether it needs a region of its own, and whether
    it allocates in its caller's region (where a tail call leaves its
    allocations to the region of the frame it replaces). *)
type t

(** Of [fns], which call nothing else. *)
val compute : Compiled.Fn.t list -> t

(** Adds [fns], whose callees are in [t] or [fns]: raises otherwise, so a callee
    left out is never taken as allocating nowhere. What [t] has calls nothing of
    [fns], so its summaries stay as they are. *)
val extend : t -> Compiled.Fn.t list -> unit

(** Forgets a function (of a freed run object). *)
val remove : t -> Compiled.Fn_id.t -> unit

(** Of a summarised function (raises for another). *)

val uses_caller_region : t -> Compiled.Fn_id.t -> bool
val needs_region : t -> Compiled.Fn_id.t -> bool

(** Whether code [body], whose callees are summarised, needs a region of its
    own. *)
val body_needs_region : t -> Compiled.Expr.t -> bool
