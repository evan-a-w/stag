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

let%expect_test "rewrite_cons does not poison visited_ty from non-empty \
                 expanding"
  =
  let a = Canonical_name.toplevel "a" in
  let next = ref 100 in
  let id () =
    incr next;
    !next
  in
  let shared = Var.create (id ()) (Unbound 0) in
  Var.set_state shared (Link (TCon (a, [])));
  let v = TVar shared in
  (* First element expands [a] (adding [a] to [expanding]) and visits [v] while
     [a] is suppressed; second element visits [v] with [expanding = empty] and
     must still expand [a]. *)
  let root = TTuple [ TCon (a, []); v ] in
  let rewritten =
    rewrite_cons
      root
      ~id
      ~needs_rewrite:(Canonical_name.equal a)
      ~rewrite_con:(fun ~expanding name _args ->
        if Canonical_name.equal name a && not (Set.mem expanding a)
        then `Expand (a, TTuple [ v; Type.int ])
        else `Unchanged)
  in
  let elem1_expanded =
    match rewritten with
    | TTuple [ _; elem1 ] ->
      (match canonical_ty elem1 with
       | TTuple [ _; second ] -> Type.same_ty second Type.int
       | _ -> false)
    | _ -> false
  in
  print_s [%message (elem1_expanded : bool)];
  [%expect {| (elem1_expanded true) |}]
;;
