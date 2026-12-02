open! Import

let rec remove path =
  if Sys_unix.is_directory_exn ~follow_symlinks:false path
  then (
    Array.iter (Sys_unix.readdir path) ~f:(fun name -> remove (path ^/ name));
    Core_unix.rmdir path)
  else Sys_unix.remove path
;;

let with_dir files ~f =
  let root = Filename_unix.temp_dir "stag_build" "" in
  List.iter files ~f:(fun (path, contents) ->
    Core_unix.mkdir_p (Filename.dirname (root ^/ path));
    Out_channel.write_all (root ^/ path) ~data:contents);
  Exn.protect ~f:(fun () -> f root) ~finally:(fun () -> remove root)
;;

let diagnostics_to_string ~root diagnostics =
  let contents path =
    Option.try_with (fun () -> In_channel.read_all (root ^/ path))
  in
  String.concat
    (List.map diagnostics ~f:(fun diagnostic ->
       Diagnostic.to_string_hum ~contents diagnostic))
;;

let print_diagnostics ~root diagnostics =
  print_string (diagnostics_to_string ~root diagnostics)
;;
