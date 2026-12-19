open! Import

(** A file another process writes, read back by byte offsets: not through a
    channel, whose buffer could be stale once the file is truncated. *)
type t

(** [path], not opened until read. *)
val create : string -> t

val path : t -> string

(** The bytes from [pos] to [stop], or to its end without [stop]. *)
val slice : t -> pos:int -> stop:int option -> string

(** Its size, or 0 if it doesn't exist. *)
val size : t -> int

(** Closes it, and removes it. *)
val close : t -> unit
