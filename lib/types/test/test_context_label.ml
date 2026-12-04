open! Import

let%expect_test "of_label" =
  List.iter [ "x"; "M.x"; "A.B.f"; "Stag.Code.run" ] ~f:(fun label ->
    print_s
      [%sexp (label : string), (Context_label.of_label label : Context_label.t)]);
  [%expect
    {|
    (x (Local x))
    (M.x (Toplevel M.x))
    (A.B.f (Toplevel A.B.f))
    (Stag.Code.run (Toplevel Stag.Code.run))
    |}]
;;
