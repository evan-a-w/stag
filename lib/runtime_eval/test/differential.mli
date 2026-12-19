open! Import

(** Checking [Runtime_eval] against [Treewalk]: the same checks, output, errors
    and values. *)

val bench_dir : string

(** Fuel and depth only: a wall-clock limit fails whenever the machine is
    loaded, and fuel bounds a runaway evaluation as surely. *)
val corpus_limits : Limits.t

val read_source_file : dir:string -> string -> Source_file.t

(** The toplevels of the program itself, not of the prelude. *)
val non_prelude_toplevels : Driver.t -> Typed.Toplevel.t list

(** An evaluation error's kind, message and location. *)
val error_summary : Error.t -> string * string * string

(** Raises unless [rt]'s shadow stack is empty, its heap's invariants hold
    before and after a collection, and, if [require_zero_roots], it has no live
    roots. *)
val check_runtime_invariants
  :  ?require_zero_roots:bool
  -> context:string
  -> Runtime_eval.t
  -> unit

(** Raises unless both evaluated the same toplevels of [file] to the same
    values, and returns how many it compared. *)
val compare_toplevels
  :  file:string
  -> tw_driver:Driver.t
  -> rt_driver:Driver.t
  -> int

(** Prints, for each file of [shard] of [tests/*.stag] (see [Corpus.shard]), its
    numbers of expect tests and toplevels compared, once its checks, output,
    toplevels' values and expect tests are checked to be the same with both, its
    tests passing; or the error. *)
val corpus_shard : shard:int -> shards:int -> unit
