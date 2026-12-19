open! Core

let stag_files dir =
  Stdlib.Sys.readdir dir
  |> Array.to_list
  |> List.filter ~f:(String.is_suffix ~suffix:".stag")
  |> List.sort ~compare:String.compare
;;

let shard_of file ~shards =
  let digest = Md5.to_binary (Md5.digest_string file) in
  Char.to_int digest.[0] lor (Char.to_int digest.[1] lsl 8) % shards
;;

let shard dir ~shard ~shards =
  List.filter (stag_files dir) ~f:(fun file -> shard_of file ~shards = shard)
;;
