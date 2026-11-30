let content =
  match List.assoc_opt "libstag_rt_stag.a" Embedded.files with
  | Some data -> data
  | None -> failwith "Stag_runtime_archive: embedded libstag_rt_stag.a missing"
;;
