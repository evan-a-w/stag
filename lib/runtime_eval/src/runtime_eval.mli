open! Import
module Value = Value

(** Execution engine over [Compiled] IR and [Stag_runtime] memory, implementing
    [Interpreter_intf.S]. *)

include Interpreter_intf.S with module Value := Value

(** {2 Testing and inspection hooks} *)

val create_with_config
  :  ?gc_config:Rt.Gc_config.t
  -> stamps:Stamp_counter.t
  -> unit
  -> t

val runtime_state : t -> Runtime_state.t
val lower : t -> Lower.t
val check_invariants : t -> unit Or_error.t

(** Collects the Stag heap, and frees the runs of code it found unreachable. *)
val collect : t -> Rt.Gc_stats.t

val gc_collections : t -> int
val destroy : t -> unit
val shadow_stack_depth : t -> int
val live_root_count : t -> int

module For_testing : sig
  val budget_depth : t -> int

  val with_call_frame
    :  t
    -> Frame_layout.t
    -> f:
         (replace:(Frame_layout.t -> unit)
          -> exclave:(snapshot:(unit -> unit) -> unit)
          -> unit)
    -> unit Or_error.t

  val with_fresh_frame
    :  t
    -> Frame_layout.t
    -> f:(unit -> unit)
    -> unit Or_error.t
end

(** Checks code anew as [Stag.Code.run] does, with the checker of the program
    being checked ([set_check_code]). *)
val check_run_code
  :  t
  -> Run_code.t
  -> ty:Type.ty
  -> level:int
  -> Typed.Expr.t Or_error.t

val stamps : t -> Stamp_counter.t

(** A fresh ident of a value of type [ty] code embeds, to bind in
    [Run_code.embedded]. *)
val add_embedded
  :  t
  -> owner:Typed.Ident.Owner.t
  -> name:string
  -> ty:Type.ty
  -> Typed.Ident.t
