open! Import

(** Compiling programs natively, with each runtime, and checking they agree with
    each other and the interpreters. *)

val jit_lib : string

(** Fuel and depth only: a wall-clock limit fails whenever the machine is
    loaded, and fuel bounds a runaway evaluation as surely. *)
val corpus_limits : Limits.t

(** Compiles and runs [program] with the C runtime and the Stag runtime, raising
    unless their results are equal. *)
val compile_and_run_both_programs
  :  ?opt_level:Llvm.Opt_level.t
  -> ?runtime_codegen:bool
  -> ?argv:string list
  -> Core_ir.Program.t
  -> Test_helpers.Run_result.t

val compile_and_run_both_sources
  :  ?opt_level:Llvm.Opt_level.t
  -> ?argv:string list
  -> string
  -> Test_helpers.Run_result.t

(** Prints, for each file of [shard] of [tests/*.stag] (see [Corpus.shard]), its
    number of expect tests and the length of its output, once the native output
    of its toplevels and tests is checked to be Treewalk's. *)
val tests_shard : shard:int -> shards:int -> unit

(** As [tests_shard], of all of [bench/programs/*.stag]. *)
val bench : unit -> unit
