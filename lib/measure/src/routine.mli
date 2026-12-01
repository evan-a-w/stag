open! Import

(** What is measured: an iteration is one call of [run]. *)
type t =
  | Plain of (unit -> unit Or_error.t)
  | Batched :
      { setup : unit -> 'input Or_error.t
      ; run : 'input -> unit Or_error.t
      }
      -> t
  (** [setup] makes the input of each iteration, outside the timing, eg. for a
      routine that consumes its input. Inputs are made in chunks, each just
      before it is timed, see [Measurement]. *)
  | Self_timed of (int -> (Time_ns.Span.t * Alloc.t option) Or_error.t)
  (** Runs and times that many iterations itself, eg. in another process,
      returning how long they took and what they allocated, if it measures that,
      kept if [Measurement.run] is given [alloc]. Neither its clock nor [alloc]
      are read. *)
