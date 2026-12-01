open! Import

val of_lower
  :  Eval_lower.t
  -> ?state:Runtime_state.t
  -> ?freestanding:bool
  -> toplevels:Typed.Ident.t list
  -> ?extra_exprs:(string * Typed.Expr.t) list
  -> unit
  -> Program.t Or_error.t

(** The [main] of a binary run by the host of [stag test -compiled] or
    [stag bench -compiled], over the protocol of [c_runtime/stag_harness.c],
    instead of the program's own. *)
module Harness : sig
  module Bench_session : sig
    type t =
      { param : (Typed.Ident.t * Typed.Expr.t) option
      (** The parameter bound in [body], and its argument. *)
      ; body : Typed.Expr.t
      }
  end

  type t =
    | Expect_tests of Typed.Expr.t list
    (** Each test, and each [[%expect]] in them, is between markers. *)
    | Bench_server of Bench_session.t list
    (** A server of sessions, each running batches of iterations of a body. *)
end

(** As [of_lower], with [harness] as the entry point, and the [[%expect]]s
    lowered, by the index their markers name. *)
val with_harness
  :  Eval_lower.t
  -> ?state:Runtime_state.t
  -> toplevels:Typed.Ident.t list
  -> Harness.t
  -> (Program.t * string Located.t list) Or_error.t
