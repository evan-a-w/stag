open! Import
open Or_error.Let_syntax

let emit_program ?(extern_imports = []) (driver : Driver.t) : string Or_error.t =
  let%bind treewalk =
    match Interpreter.state (Driver.interpreter driver) Treewalk.type_id with
    | Some tw -> Ok tw
    | None ->
      Or_error.error_string
        "Stag_js.Compile: driver must be checked with Stag_treewalk interpreter"
  in
  let checked = Driver.checked driver in
  let runtime_types = Treewalk.runtime_types treewalk in
  let%map body_stmts =
    Emit.emit_program
      ~program:checked.program
      ~eval_order:(Driver.eval_order driver)
      ~treewalk
      ~runtime_types
  in
  let stmts = Runtime.prelude_stmts ~extern_imports @ body_stmts in
  Js_print.program_to_string stmts
;;

let compile_to_file ?extern_imports driver ~output =
  let%bind js = emit_program ?extern_imports driver in
  Or_error.try_with (fun () -> Out_channel.write_all output ~data:js)
;;
