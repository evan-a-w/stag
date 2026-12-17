open! Import

(** Lowering whole programs of the corpus to Core IR, and verifying it. *)

val tests_dir : string
val bench_dir : string

(** Fuel and depth only: a wall-clock limit fails whenever the machine is
    loaded, and fuel bounds a runaway evaluation as surely. *)
val corpus_limits : Limits.t

(** Prints, for each file of [shard] of [tests/*.stag] (see [Corpus.shard]), the
    number of functions of its lowered and verified program, or the error
    lowering or verifying it. *)
val tests_shard : shard:int -> shards:int -> unit

(** As [tests_shard], of all of [bench/programs/*.stag]. *)
val bench : unit -> unit
