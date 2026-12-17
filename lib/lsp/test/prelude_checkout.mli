open! Import

(** A stag checkout of the embedded prelude's sources, under [stag/], as
    [Client.with_server ~files] takes it. *)
val checkout : (string * string) list

(** The paths of the prelude's sources in [checkout]. *)
val stdlib_files : string list

(** The line and character of the first [pattern] in [contents], plus [offset]. *)
val position : ?offset:int -> string -> string -> int * int

(** The contents of [file] in [checkout]. *)
val contents : string -> string

(** [f client file ~line ~character] at
    [position ?offset (contents file) pattern]. *)
val at
  :  ?offset:int
  -> Client.t
  -> string
  -> string
  -> f:(Client.t -> string -> line:int -> character:int -> unit)
  -> unit

(** Tells the server [file] changed on disk. *)
val watched_change : Client.t -> string -> unit

(** Opens, in a server of [checkout], each of [stdlib_files] whose index is
    [shard] modulo [shards], printing it, and what the server sends: nothing
    unless it has errors. The prelude's sources are split so that their checks
    run in parallel, in test files of their own. *)
val open_shard : shard:int -> shards:int -> unit
