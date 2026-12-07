open! Import
open Type

let%expect_test "rename_cons renames abbreviations" =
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
    print_s [%message (abbreviation : string option) ~ty:(ty : ty)]
  in
  let rename name = Option.some_if (String.equal name "F.u") "F(A).u" in
  let con name args = TCon (name, args) in
  let renamed target =
    rename_cons
      (TVar (Var.abbreviation 0 { name = "F.u"; args = [] } ~target))
      ~rename
      ~con
      ~id
  in
  show (renamed (TCon ("int", [])));
  show (renamed (TCon ("F.u", [])));
  [%expect
    {|
    ((abbreviation ("F(A).u")) (ty (TCon int ())))
    ((abbreviation ("F(A).u")) (ty (TCon "F(A).u" ())))
    |}]
;;
