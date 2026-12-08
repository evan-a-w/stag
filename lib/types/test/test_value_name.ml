open! Import

let%expect_test "labels print as written, and compare by structure" =
  let root_x = Value_name.Toplevel (Canonical_name.toplevel "x") in
  let local_x = Value_name.Local "x" in
  let m_x =
    Value_name.Toplevel
      (Canonical_name.create (Module_path.of_names Program [ "M" ]) "x")
  in
  List.iter [ local_x; root_x; m_x ] ~f:(fun name ->
    print_s
      [%sexp
        (name : Value_name.t)
        , (Value_name.to_string name : string)
        , (Value_name.equal name local_x : bool)]);
  [%expect
    {|
    (x x true)
    (x x false)
    (M.x M.x false)
    |}]
;;
