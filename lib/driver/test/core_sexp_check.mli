open! Import

(** [Core.Sexp] against OCaml's Sexplib and Parsexp, on generated sexps and
    inputs, checked in parts so that they run in parallel. *)

(** Generated sexps, and inputs to parse: edge cases, random tokens, and some of
    the sexps printed. *)
val cases : unit -> Sexplib0.Sexp.t list * string list

(** Prints how many of what [Core.Sexp] prints of [sexps] (as [to_string] and
    [to_string_hum]), and parses of [inputs] (as one sexp and as many), differ
    from what Sexplib prints and Parsexp parses, and the first few that do. *)
val check : sexps:Sexplib0.Sexp.t list -> inputs:string list -> unit

(** [check] of the inputs of [cases] whose index is [shard] modulo [shards]. *)
val check_inputs : shard:int -> shards:int -> unit
