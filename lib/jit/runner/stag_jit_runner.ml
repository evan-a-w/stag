open! Core
module Session = Stag_jit.Session

let session = ref None

let compile program lib site expr_s expr_p captures =
  let session =
    match !session with
    | Some session -> session
    | None ->
      let created =
        Or_error.try_with_join (fun () -> Session.create ~program ~lib)
      in
      session := Some created;
      created
  in
  match
    Or_error.bind session ~f:(fun session ->
      Session.compile session ~site ~expr_s ~expr_p ~captures)
  with
  | Ok entry -> Ok entry
  | Error error -> Error (Error.to_string_hum error)
;;

let () =
  (Callback.register [@alert "-unsafe_multidomain"])
    "stag_jit_runner_compile"
    compile
;;
