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
