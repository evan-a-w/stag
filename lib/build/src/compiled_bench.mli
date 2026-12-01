open! Import

(** Benchmarks compiled: a binary built with
    [Core_ir.Lower.Harness.Bench_server] serves the benches of a program, timing
    and counting the allocations of batches of iterations itself, see
    [c_runtime/stag_harness.c]. *)

type t

(** The benches of [driver]'s program, as [Bench_runner.benches] makes them,
    except that [driver] must be of [Stag_runtime_eval] and not evaluated, as
    the binary, built into [cache_dir], evaluates it. A parameterised bench's
    labels are the source text of its arguments, which [source] gives. One
    server runs from the first bench measured until [close]: one that crashes
    fails the bench it was running, and the next bench starts another. With
    [fake_clock], the binary's clock is fake, moving by it at each read. *)
val create
  :  ?files:String.Set.t
  -> ?program_source:Stag_jit.Program_source.t Or_error.t
  -> Compiled_binary.Options.t
  -> cache_dir:string
  -> fake_clock:Time_ns.Span.t option
  -> source:(Loc.t -> string option)
  -> Driver.t
  -> (t, Diagnostic.t) Result.t

val benches : t -> Measure.Suite.Bench.t list

(** Stops the server. *)
val close : t -> unit

(** [-compiled], with [Compiled_binary.Options.param]: [None] to bench
    interpreted. *)
val param : Compiled_binary.Options.t option Command.Param.t

(** The text of [loc] in the file it names, read from [root]. *)
val read_source : root:string -> Loc.t -> string option

(** Says what [-compiled] does, for [-help]. *)
val readme : cache_dir:string -> string
