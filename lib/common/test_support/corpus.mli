open! Core

(** The [.stag] files of a directory, by name, for tests run over each of them.
    A test over many files is split into [shards] test files, each covering one
    [shard], so that they run in parallel. Which shard a file is in depends only
    on its name, so adding a file doesn't move the others. *)

(** The names of the [.stag] files in [dir], sorted. *)
val stag_files : string -> string list

(** Those of [stag_files dir] in [shard], from 0 to [shards - 1]. *)
val shard : string -> shard:int -> shards:int -> string list
