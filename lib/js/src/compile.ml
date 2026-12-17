open! Import
open Or_error.Let_syntax

let emit ?(extern_imports = []) ?expect_tests (driver : Driver.t) =
  let%bind treewalk =
    match Interpreter.state (Driver.interpreter driver) Treewalk.type_id with
    | Some tw -> Ok tw
    | None ->
      Or_error.error_string
        "Stag_js.Compile: driver must be checked with Stag_treewalk interpreter"
  in
  let checked = Driver.checked driver in
  let runtime_types = Treewalk.runtime_types treewalk in
  let%map body_stmts, expect_points =
    Emit.emit_program
      ?expect_tests
      ~program:checked.program
      ~eval_order:(Driver.eval_order driver)
      ~treewalk
      ~runtime_types
      ()
  in
  let stmts = Runtime.prelude_stmts ~extern_imports @ body_stmts in
  Js_print.program_to_string stmts, expect_points
;;

let emit_program ?extern_imports driver =
  Or_error.map (emit ?extern_imports driver) ~f:fst
;;

let emit_test_runner ?extern_imports driver tests =
  emit ?extern_imports ~expect_tests:tests driver
;;

let compile_to_file ?extern_imports driver ~output =
  let%bind js = emit_program ?extern_imports driver in
  Or_error.try_with (fun () -> Out_channel.write_all output ~data:js)
;;
