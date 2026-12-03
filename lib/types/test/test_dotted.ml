open! Import

let%expect_test "application" =
  List.iter
    [ "F(A)"
    ; "F(A)(B.C)"
    ; "F(G(A).B)(.C)"
    ; "M"
    ; "F()"
    ; "F(A)junk"
    ; "F(A)foo(B)"
    ; "F(A))"
    ; "F(A)(B"
    ; "F(A)(B))("
    ; "F)A("
    ; "F("
    ]
    ~f:(fun name ->
      print_s
        [%message
          name ~_:(Dotted.application name : (string * string list) option)]);
  [%expect
    {|
    ("F(A)" ((F (A))))
    ("F(A)(B.C)" ((F (A B.C))))
    ("F(G(A).B)(.C)" ((F ("G(A).B" .C))))
    (M ())
    ("F()" ((F (""))))
    ("F(A)junk" ())
    ("F(A)foo(B)" ())
    ("F(A))" ())
    ("F(A)(B" ())
    ("F(A)(B))(" ())
    ("F)A(" ())
    ("F(" ())
    |}]
;;
