open! Import

let%expect_test "of_label" =
  List.iter [ "x"; "M.x"; "A.B.f"; "Stag.Code.run" ] ~f:(fun label ->
    let name = Value_name.of_label label in
    let kind =
      match name with
      | Local _ -> "Local"
      | Toplevel _ -> "Toplevel"
    in
    print_s
      [%sexp
        (label : string)
        , (kind : string)
        , (String.equal (Value_name.to_label name) label : bool)]);
  [%expect
    {|
    (x Local true)
    (M.x Toplevel true)
    (A.B.f Toplevel true)
    (Stag.Code.run Toplevel true)
    |}]
;;
