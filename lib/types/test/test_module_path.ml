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
    ; "#self0"
    ; "#self2.A.B"
    ; "M.F(#self1.X)(#self2.Y)"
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
    (#self0 (round_trips true) (hum #self0))
    (#self2.A.B (round_trips true) (hum #self2.A.B))
    ("M.F(#self1.X)(#self2.Y)" (round_trips true)
     (hum "M.F(#self1.X)(#self2.Y)"))
    |}]
;;

let%expect_test "malformed" =
  List.iter
    [ "F(A"; "F(A))"; "M.J#0"; "F(A)x"; "#self"; "#selfx" ]
    ~f:(fun string ->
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
    (#self (parsed ()))
    (#selfx (parsed ()))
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

let%expect_test "self root properties" =
  let p = Canonical_form.module_path in
  let paths =
    [ Module_path.program [ Name "A" ]
    ; Module_path.prelude [ Name "Core" ]
    ; Module_path.self 0 []
    ; Module_path.self 0 [ Name "Sub" ]
    ; Module_path.self 1 [ Name "Sub" ]
    ; Module_path.program [ Struct_arg ("self", 0) ]
    ; p "M.F(#self0.T)"
    ; p "prelude.F(#self1.X)"
    ]
  in
  List.iter paths ~f:(fun path ->
    print_s
      [%message
        (Module_path.to_string path)
          ~is_self:(Module_path.is_self path : bool)
          ~self_id:(Module_path.self_id path : int option)
          ~is_source_path:(Module_path.is_source_path path : bool)]);
  print_s
    [%message
      "equality"
        ~same_id:
          (Module_path.equal
             (Module_path.self 1 [ Name "A" ])
             (Module_path.of_names (Self 1) [ "A" ])
           : bool)
        ~diff_id:
          (Module_path.equal
             (Module_path.self 1 [ Name "A" ])
             (Module_path.self 2 [ Name "A" ])
           : bool)
        ~distinct_from_struct_arg:
          (not
             (String.equal
                (Module_path.to_string (Module_path.self 1 []))
                (Module_path.to_string
                   (Module_path.program [ Struct_arg ("self", 0) ])))
           : bool)];
  [%expect
    {|
    (A (is_self false) (self_id ()) (is_source_path true))
    (prelude.Core (is_self false) (self_id ()) (is_source_path true))
    (#self0 (is_self true) (self_id (0)) (is_source_path false))
    (#self0.Sub (is_self true) (self_id (0)) (is_source_path false))
    (#self1.Sub (is_self true) (self_id (1)) (is_source_path false))
    (self#1 (is_self false) (self_id ()) (is_source_path false))
    ("M.F(#self0.T)" (is_self false) (self_id ()) (is_source_path false))
    ("prelude.F(#self1.X)" (is_self false) (self_id ()) (is_source_path false))
    (equality (same_id true) (diff_id false) (distinct_from_struct_arg true))
    |}]
;;

let%expect_test "substitute_root" =
  let p = Canonical_form.module_path in
  let show path ~self ~target =
    print_s
      [%message
        ""
          ~path:(path : Module_path.t)
          ~self:(self : int)
          ~target:(target : Module_path.t)
          ~result:
            (Module_path.substitute_root path ~self ~target : Module_path.t)]
  in
  show (p "#self1") ~self:1 ~target:(p "M");
  show (p "#self1.A.B") ~self:1 ~target:(p "M.N");
  show (p "#self2.A") ~self:1 ~target:(p "M");
  show (p "#self1.F(#self1.X)(#self2.Y)") ~self:1 ~target:(p "M");
  show (p "#self2.F(G(#self1.X))(#self2.Y)") ~self:1 ~target:(p "M.N");
  show (p "P.F(#self1.A)(prelude.Core)") ~self:1 ~target:(p "Q");
  show (p "#self1.Sub") ~self:1 ~target:(p "#self1.Wrapped");
  [%expect
    {|
    ((path #self1) (self 1) (target M) (result M))
    ((path #self1.A.B) (self 1) (target M.N) (result M.N.A.B))
    ((path #self2.A) (self 1) (target M) (result #self2.A))
    ((path "#self1.F(#self1.X)(#self2.Y)") (self 1) (target M)
     (result "M.F(M.X)(#self2.Y)"))
    ((path "#self2.F(G(#self1.X))(#self2.Y)") (self 1) (target M.N)
     (result "#self2.F(G(M.N.X))(#self2.Y)"))
    ((path "P.F(#self1.A)(prelude.Core)") (self 1) (target Q)
     (result "P.F(Q.A)(prelude.Core)"))
    ((path #self1.Sub) (self 1) (target #self1.Wrapped)
     (result #self1.Wrapped.Sub))
    |}]
;;
