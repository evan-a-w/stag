open! Import

let%expect_test "nested phases are counted to their own, net of those inside" =
  Timings.enable ();
  let allocate n =
    ignore (Sys.opaque_identity (Array.create ~len:n 0) : int array)
  in
  Timings.record Typecheck (fun () ->
    allocate 1000;
    Timings.record Generalize (fun () -> allocate 50_000);
    Timings.record Generalize (fun () -> ());
    Timings.record Compile_time (fun () ->
      Timings.record Eval (fun () -> allocate 100)));
  Timings.record Parse (fun () -> ());
  let report = Timings.Report.current () in
  print_s (Timings.Report.sexp_of_counts report);
  [%expect
    {| ((parse 1) (typecheck 1) (generalize 2) (compile_time 1) (eval 1) (other 0)) |}];
  (* Without the time columns. *)
  String.split_lines (Timings.Report.to_string_hum report)
  |> List.iter ~f:(fun line ->
    match
      String.split line ~on:' ' |> List.filter ~f:(Fn.non String.is_empty)
    with
    | [ name; _; _; words; entries ] -> printf "%s %s %s\n" name words entries
    | [ name; _; _; words ] -> printf "%s %s\n" name words
    | _ -> print_endline line);
  [%expect
    {|
    phase allocated entries
    parse 8 1
    typecheck 1.0k 1
    generalize 50.0k 2
    compile_time 8 1
    eval 109 1
    other 0 0
    total 51.2k
    |}]
;;
