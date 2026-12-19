open! Import

external poll : int array -> int -> bool array = "stag_build_poll"

let readable fds ~timeout =
  let fds = Array.of_list fds in
  let timeout_ms =
    match timeout with
    | None -> -1
    | Some span ->
      (* Rounded up, so as not to wake before [timeout] and wait again. *)
      Float.iround_up_exn
        (Time_ns.Span.to_ms (Time_ns.Span.max span Time_ns.Span.zero))
  in
  let ready = poll (Array.map fds ~f:Core_unix.File_descr.to_int) timeout_ms in
  Array.filteri fds ~f:(fun i _ -> ready.(i)) |> Array.to_list
;;
