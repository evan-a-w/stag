open! Import

let check_files
  ?(interpreter = Treewalk.interpreter)
  ?(run = false)
  ?(filter_diagnostic = Fn.id)
  files
  =
  let files =
    List.map files ~f:(fun (path, contents) -> { Source_file.path; contents })
  in
  let contents path =
    List.find_map files ~f:(fun (file : Source_file.t) ->
      Option.some_if (String.equal file.path path) file.contents)
  in
  let print_diagnostic diagnostic =
    print_string
      (filter_diagnostic (Diagnostic.to_string_hum ~contents diagnostic))
  in
  match Driver.check_files ~interpreter files with
  | Error error ->
    List.iter error ~f:(fun error ->
      print_diagnostic (Diagnostic.of_driver_error error))
  | Ok driver ->
    print_string (Signature.to_string_hum (Driver.checked driver).signature);
    if run
    then (
      let output = Buffer.create 64 in
      Interpreter.set_output
        (Driver.interpreter driver)
        (Buffer.add_string output);
      (match Driver.eval driver with
       | Ok () -> ()
       | Error error -> print_diagnostic (Diagnostic.of_runtime_error error));
      printf "--- output ---\n%s" (Buffer.contents output);
      let results = Expect_test_runner.run driver in
      List.iter results ~f:(fun result ->
        if not (Expect_test_runner.Test_result.passed result)
        then print_s [%sexp (result : Expect_test_runner.Test_result.t)]);
      List.iter files ~f:(fun { path; contents } ->
        Option.iter
          (Corrected_file.create
             ~path
             ~contents
             ~tests:results
             ~expansions:(Inline_expansion.stale driver))
          ~f:(printf "--- corrected ---\n%s")))
;;

let check ?interpreter ?run ?filter_diagnostic contents =
  check_files ?interpreter ?run ?filter_diagnostic [ "a.stag", contents ]
;;

let without_core_location diagnostic =
  String.split_lines diagnostic
  |> List.take_while ~f:(fun line ->
    not (String.is_prefix line ~prefix:"File \"<core>"))
  |> List.map ~f:(fun line -> line ^ "\n")
  |> String.concat
;;
