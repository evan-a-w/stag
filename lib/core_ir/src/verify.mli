open! Import

val check_program : Program.t -> unit Or_error.t

(** Check every declaration's layout. Resolve references only in definitions:
    split JIT objects need not include dependencies of external initialisers. *)
val check_statics
  :  ?is_extern:(Static_id.t -> bool)
  -> Program.t
  -> unit Or_error.t

val check_freestanding : Program.t -> unit Or_error.t

module Incremental : sig
  type t

  val create : Program.t -> t Or_error.t

  val add
    :  t
    -> Program.t
    -> new_fns:Fn_id.Set.t
    -> new_statics:Static_id.Set.t
    -> new_globals:Global_id.Set.t
    -> unit Or_error.t

  val remove : t -> Program.t -> removed_fns:Fn_id.Set.t -> unit

  module For_testing : sig
    val live_fns : t -> Fn_id.Set.t
    val analyses_performed : t -> int
  end
end
