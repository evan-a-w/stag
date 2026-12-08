open! Import
open Type

let%expect_test "rename_cons renames abbreviations" =
  let f_u = Canonical_name.create (Module_path.of_names Program [ "F" ]) "u" in
  let f_a_u =
    Canonical_name.create
      (Module_path.program
         [ Apply (Name "F", [ Module_path.of_names Program [ "A" ] ]) ])
      "u"
  in
  let next = ref 100 in
  let id () =
    incr next;
    !next
  in
  let show ty =
    let abbreviation =
      match ty with
      | TVar { abbreviation = Some { name; _ }; _ } -> Some name
      | _ -> None
    in
    print_s [%message (abbreviation : Canonical_name.t option) ~ty:(ty : ty)]
  in
  let rename name = Option.some_if (Canonical_name.equal name f_u) f_a_u in
  let con name args = TCon (name, args) in
  let renamed target =
    rename_cons
      (TVar (Var.abbreviation 0 { name = f_u; args = [] } ~target))
      ~rename
      ~con
      ~id
  in
  show (renamed Type.int);
  show (renamed (TCon (f_u, [])));
  [%expect
    {|
    ((abbreviation ("F(A).u")) (ty (TCon int ())))
    ((abbreviation ("F(A).u")) (ty (TCon "F(A).u" ())))
    |}]
;;
