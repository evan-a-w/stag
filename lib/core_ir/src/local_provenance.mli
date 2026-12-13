open! Import

(** Check stack-address provenance after structural verification. Inputs are
    symbolic: passing a borrowed aggregate's address is not passing its
    contents. Tracks explicit data flow (including comparison results), not
    information leaked by control flow. *)
val check_program : Program.t -> unit Or_error.t

module Incremental : sig
  type t

  val create : Program.t -> t Or_error.t
  val is_live : t -> Fn_id.t -> bool
  val add : t -> Program.t -> new_fns:Fn_id.Set.t -> unit Or_error.t
  val remove : t -> Program.t -> removed_fns:Fn_id.Set.t -> unit

  module For_testing : sig
    val live_fns : t -> Fn_id.Set.t
    val analyses_performed : t -> int
  end
end
