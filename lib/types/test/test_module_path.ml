open! Import

let%expect_test "canonical strings round-trip" =
  List.iter
    [ "A.B"
    ; "F(A.B)"
    ; "M.F(G(X).Y)(Z).N"
    ; "prelude.Core.List"
    ; "M.F(prelude.Core.Int)"
    ; "M.J#1"
    ; "L.Bad#sig1.X"
    ; "Impl.F#sig3(Impl.F#sig2.O)"
    ]
    ~f:(fun string ->
      let path = Canonical_form.module_path string in
      print_s
        [%message
          string
            ~round_trips:
              (String.equal (Module_path.to_string path) string : bool)
            ~hum:(Module_path.to_string_hum path : string)]);
  [%expect
    {|
    (A.B (round_trips true) (hum A.B))
    ("F(A.B)" (round_trips true) (hum "F(A.B)"))
    ("M.F(G(X).Y)(Z).N" (round_trips true) (hum "M.F(G(X).Y)(Z).N"))
    (prelude.Core.List (round_trips true) (hum Core.List))
    ("M.F(prelude.Core.Int)" (round_trips true) (hum "M.F(Core.Int)"))
    (M.J#1 (round_trips true) (hum M.J#1))
    (L.Bad#sig1.X (round_trips true) (hum X))
    ("Impl.F#sig3(Impl.F#sig2.O)" (round_trips true) (hum "Impl.F(O)"))
    |}]
;;

let%expect_test "malformed" =
  List.iter [ "F(A"; "F(A))"; "M.J#0"; "F(A)x" ] ~f:(fun string ->
    print_s
      [%message
        string
          ~parsed:
            (Option.try_with (fun () -> Canonical_form.module_path string)
             : Module_path.t option)]);
  [%expect
    {|
    ("F(A" (parsed ()))
    ("F(A))" (parsed ()))
    (M.J#0 (parsed ()))
    ("F(A)x" (parsed ()))
    |}]
;;

let%expect_test "substitute" =
  let p = Canonical_form.module_path in
  print_s
    [%sexp
      (Module_path.substitute
         (p "F.X.G(F.X)")
         [ p "F.X", p "A"; p "F", p "F(A)" ]
       : Module_path.t)];
  [%expect {| "A.G(A)" |}]
;;
