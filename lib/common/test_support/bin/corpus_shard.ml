(* Prints the names of [Corpus.shard dir ~shard ~shards], one per line, for
   shell tests. *)
open! Core

let () =
  match Sys.get_argv () with
  | [| _; dir; shard; shards |] ->
    List.iter
      (Stag_common_test_support.Corpus.shard
         dir
         ~shard:(int_of_string shard)
         ~shards:(int_of_string shards))
      ~f:print_endline
  | _ ->
    prerr_endline "usage: corpus_shard DIR SHARD SHARDS";
    exit 2
;;
