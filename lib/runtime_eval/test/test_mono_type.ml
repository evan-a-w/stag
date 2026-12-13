open! Import

let%expect_test "Mono_type.Key handles tail-RVar cyclic rows in TCode and TCon" =
  let next_id = ref 0 in
  let fresh_id () =
    let id = !next_id in
    incr next_id;
    id
  in
  let wrap_row_name = Canonical_name.toplevel "wrap_row" in
  (* Tail-RVar cycle through TCode: ctx = [{a : int; ..v}] v -> Link
     {b : <int>[{..ctx}]} *)
  let v1 = Type.Var.create (fresh_id ()) (Unbound 0) in
  let ctx1 = Type.RExtend ("a", Present, Absent, None, Type.int, RVar v1) in
  let code1 =
    Type.TCode
      { inner = Type.int; context = ctx1; mode = Arrow_modes.default.res }
  in
  Type.Var.set_state
    v1
    (Link (Type.RExtend ("b", Present, Absent, None, code1, REmpty)));
  (* One-step unrolled equivalent of [code1]. *)
  let v2 = Type.Var.create (fresh_id ()) (Unbound 0) in
  let ctx2 =
    Type.RExtend
      ( "a"
      , Present
      , Absent
      , None
      , Type.int
      , RExtend
          ( "b"
          , Present
          , Absent
          , None
          , TCode
              { inner = Type.int
              ; context = RVar v2
              ; mode = Arrow_modes.default.res
              }
          , REmpty ) )
  in
  Type.Var.set_state v2 (Link ctx2);
  let code2 =
    Type.TCode
      { inner = Type.int; context = ctx2; mode = Arrow_modes.default.res }
  in
  let k_code1 = Mono_type.Subst.key_of_concrete_ty code1 in
  let k_code2 = Mono_type.Subst.key_of_concrete_ty code2 in
  (* Tail-RVar cycle through TCon (_, [ARow ctx]). *)
  let v3 = Type.Var.create (fresh_id ()) (Unbound 0) in
  let ctx3 = Type.RExtend ("a", Present, Absent, None, Type.int, RVar v3) in
  let wrap3 = Type.TCon (wrap_row_name, [ ARow ctx3 ]) in
  Type.Var.set_state
    v3
    (Link (Type.RExtend ("b", Present, Absent, None, wrap3, REmpty)));
  let v4 = Type.Var.create (fresh_id ()) (Unbound 0) in
  let ctx4 =
    Type.RExtend
      ( "a"
      , Present
      , Absent
      , None
      , Type.int
      , RExtend
          ( "b"
          , Present
          , Absent
          , None
          , Type.TCon (wrap_row_name, [ ARow (RVar v4) ])
          , REmpty ) )
  in
  Type.Var.set_state v4 (Link ctx4);
  let wrap4 = Type.TCon (wrap_row_name, [ ARow ctx4 ]) in
  let k_wrap3 = Mono_type.Subst.key_of_concrete_ty wrap3 in
  let k_wrap4 = Mono_type.Subst.key_of_concrete_ty wrap4 in
  print_s
    [%message
      (Mono_type.Key.equal k_code1 k_code2 : bool)
        (Mono_type.Key.equal k_wrap3 k_wrap4 : bool)
        (Mono_type.Key.equal k_code1 k_wrap3 : bool)];
  [%expect
    {|
    (("Mono_type.Key.equal k_code1 k_code2" true)
     ("Mono_type.Key.equal k_wrap3 k_wrap4" true)
     ("Mono_type.Key.equal k_code1 k_wrap3" false))
    |}]
;;

let%expect_test "Mono_type.Key matches spine-only RVar loop with acyclic row" =
  let next_id = ref 0 in
  let fresh_id () =
    let id = !next_id in
    incr next_id;
    id
  in
  let mode = Arrow_modes.default.res in
  (* Spine-only loop: {a : int; ..v} where v -> Link {a : int; ..v} *)
  let v_loop = Type.Var.create (fresh_id ()) (Unbound 0) in
  let r_loop =
    Type.RExtend ("a", Present, Absent, None, Type.int, RVar v_loop)
  in
  Type.Var.set_state v_loop (Link r_loop);
  let r_acyclic = Type.RExtend ("a", Present, Absent, None, Type.int, REmpty) in
  let k_loop =
    Mono_type.Subst.key_of_concrete_ty
      (TCode { inner = Type.int; context = r_loop; mode })
  in
  let k_acyclic =
    Mono_type.Subst.key_of_concrete_ty
      (TCode { inner = Type.int; context = r_acyclic; mode })
  in
  (* Pure empty spine loop: v -> Link (RVar v) vs REmpty *)
  let v_empty = Type.Var.create (fresh_id ()) (Unbound 0) in
  Type.Var.set_state v_empty (Link (Type.RVar v_empty));
  let k_empty_loop =
    Mono_type.Subst.key_of_concrete_ty
      (TCode { inner = Type.int; context = RVar v_empty; mode })
  in
  let k_empty =
    Mono_type.Subst.key_of_concrete_ty
      (TCode { inner = Type.int; context = REmpty; mode })
  in
  print_s
    [%message
      (Mono_type.Key.equal k_loop k_acyclic : bool)
        (Mono_type.Key.equal k_empty_loop k_empty : bool)];
  [%expect
    {|
    (("Mono_type.Key.equal k_loop k_acyclic" true)
     ("Mono_type.Key.equal k_empty_loop k_empty" true))
    |}]
;;

let%expect_test "Round 3 #4: Mono_type.Key shares synthetic IDs across sibling \
                 and nested TPackage signatures"
  =
  let next_id = ref 0 in
  let fresh_id () =
    let id = !next_id in
    incr next_id;
    id
  in
  let mode = Arrow_modes.default.res in
  let mk_record fields =
    let row =
      List.fold_right fields ~init:Type.REmpty ~f:(fun (label, ty) rest ->
        Type.RExtend (label, Present, Absent, None, ty, rest))
    in
    Type.TRecord { id = fresh_id (); row }
  in
  let mk_variant cases =
    let row =
      List.fold_right cases ~init:Type.REmpty ~f:(fun (label, ty) rest ->
        Type.RExtend (label, Present, Absent, None, ty, rest))
    in
    Type.TVariant { id = fresh_id (); row }
  in
  let mk_pkg self_id items : Type.package_sig =
    { name = None; self = Module_path.self self_id []; items }
  in
  let pval name ty =
    Type.PVal
      { name
      ; mut_ = false
      ; unsized = false
      ; ty
      ; stage = Nonportable
      ; provenance = Gc
      ; access = Writable
      }
  in
  let s1 =
    mk_pkg
      1
      [ pval "r" (mk_record [ "a", Type.int ])
      ; pval "v" (mk_variant [ "A", Type.int; "B", Type.string ])
      ]
  in
  let s2 =
    mk_pkg
      2
      [ pval "r" (mk_record [ "b", Type.string ])
      ; pval "v" (mk_variant [ "C", Type.bool ])
      ]
  in
  let s1_alt =
    mk_pkg
      3
      [ pval "r" (mk_record [ "a", Type.int ])
      ; pval "v" (mk_variant [ "A", Type.int; "B", Type.string ])
      ]
  in
  (* Sibling packages in a tuple: (S1, S2) vs (S1, S1) *)
  let k_s1_s2 =
    Mono_type.Subst.key_of_concrete_ty (TTuple [ TPackage s1; TPackage s2 ])
  in
  let k_s1_s1 =
    Mono_type.Subst.key_of_concrete_ty (TTuple [ TPackage s1; TPackage s1_alt ])
  in
  (* Nested packages: Outer(r={a:int}, inner:S2) vs Outer(r={a:int}, inner:S1) *)
  let outer_s2 =
    mk_pkg
      4
      [ pval "r" (mk_record [ "a", Type.int ]); pval "inner" (TPackage s2) ]
  in
  let outer_s1 =
    mk_pkg
      5
      [ pval "r" (mk_record [ "a", Type.int ]); pval "inner" (TPackage s1_alt) ]
  in
  let k_outer_s2 = Mono_type.Subst.key_of_concrete_ty (TPackage outer_s2) in
  let k_outer_s1 = Mono_type.Subst.key_of_concrete_ty (TPackage outer_s1) in
  (* Cyclic wrapper forcing [key_of_cyclic_ty] on sibling and nested packages *)
  let wrap_cyclic inner_ty =
    let v = Type.Var.create (fresh_id ()) (Unbound 0) in
    let ctx =
      Type.RExtend
        ( "p"
        , Present
        , Absent
        , None
        , inner_ty
        , RExtend
            ( "self"
            , Present
            , Absent
            , None
            , TCode { inner = Type.int; context = RVar v; mode }
            , REmpty ) )
    in
    Type.Var.set_state v (Link ctx);
    Type.TCode { inner = Type.int; context = ctx; mode }
  in
  let kc_s1_s2 =
    Mono_type.Subst.key_of_concrete_ty
      (wrap_cyclic (TTuple [ TPackage s1; TPackage s2 ]))
  in
  let kc_s1_s1 =
    Mono_type.Subst.key_of_concrete_ty
      (wrap_cyclic (TTuple [ TPackage s1; TPackage s1_alt ]))
  in
  let kc_outer_s2 =
    Mono_type.Subst.key_of_concrete_ty (wrap_cyclic (TPackage outer_s2))
  in
  let kc_outer_s1 =
    Mono_type.Subst.key_of_concrete_ty (wrap_cyclic (TPackage outer_s1))
  in
  print_s
    [%message
      ""
        ~acyclic_siblings_distinct:
          (not (Mono_type.Key.equal k_s1_s2 k_s1_s1) : bool)
        ~acyclic_nested_distinct:
          (not (Mono_type.Key.equal k_outer_s2 k_outer_s1) : bool)
        ~cyclic_siblings_distinct:
          (not (Mono_type.Key.equal kc_s1_s2 kc_s1_s1) : bool)
        ~cyclic_nested_distinct:
          (not (Mono_type.Key.equal kc_outer_s2 kc_outer_s1) : bool)];
  [%expect
    {|
    ((acyclic_siblings_distinct true) (acyclic_nested_distinct true)
     (cyclic_siblings_distinct true) (cyclic_nested_distinct true))
    |}]
;;
