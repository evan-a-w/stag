open! Import

let checkout =
  ("stag/stag-stdlib", "")
  :: List.map
       (Prelude.Sources.files Prelude.Sources.embedded)
       ~f:(fun { path; contents } ->
         ( "stag/" ^ Option.value_exn (Stdlib_checkout.checkout_path path)
         , contents ))
;;

let stdlib_files = List.tl_exn checkout |> List.map ~f:fst

let position ?(offset = 0) contents pattern =
  let index = String.substr_index_exn contents ~pattern + offset in
  let before = String.prefix contents index in
  let line = String.count before ~f:(Char.equal '\n') in
  let character =
    match String.rindex before '\n' with
    | Some newline -> index - newline - 1
    | None -> index
  in
  line, character
;;

let contents file = List.Assoc.find_exn checkout file ~equal:String.equal

let at ?offset client file pattern ~f =
  let line, character = position ?offset (contents file) pattern in
  f client file ~line ~character
;;

let watched_change client file =
  Client.notify
    client
    "workspace/didChangeWatchedFiles"
    (`Assoc
      [ ( "changes"
        , `List
            [ `Assoc [ "uri", `String (Client.uri client file); "type", `Int 2 ]
            ] )
      ])
;;

let open_shard ~shard ~shards =
  Client.with_server ~files:checkout (fun client ->
    List.iteri stdlib_files ~f:(fun i file ->
      if i % shards = shard
      then (
        Client.did_open client file;
        printf "opened %s\n" file)))
;;
