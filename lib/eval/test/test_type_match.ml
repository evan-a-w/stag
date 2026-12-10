open! Import

let fresh_id =
  let next = ref 0 in
  fun () ->
    let id = !next in
    incr next;
    id
;;

let generic_ty () = Type.Var.create (fresh_id ()) Generic

let empty_matched : Type_match.Matched.t =
  { ty_map = Int.Map.empty; row_map = Int.Map.empty; pres_map = Int.Map.empty }
;;

let%expect_test "shadowed label before shared RVar link does not pollute later \
                 unshadowed match"
  =
  let g0 = generic_ty () in
  let g1 = generic_ty () in
  let rvar = Type.Var.create (fresh_id ()) (Unbound 0) in
  Type.Var.set_state
    rvar
    (Link (Type.RExtend ("x", Present, Absent, None, TVar g1, REmpty)));
  let r1 = Type.RVar rvar in
  (* [s1] shadows ["x"] before [r1], while [s2] uses [r1] unshadowed. *)
  let s1 = Type.RExtend ("x", Present, Absent, None, TVar g0, r1) in
  let s2 = r1 in
  let i_row = Type.RExtend ("x", Present, Absent, None, Type.int, REmpty) in
  let mode = Arrow_modes.default.res in
  let scheme =
    Type.TTuple
      [ TCode { inner = Type.int; context = s1; mode }
      ; TCode { inner = Type.int; context = s2; mode }
      ]
  in
  let instance =
    Type.TTuple
      [ TCode { inner = Type.int; context = i_row; mode }
      ; TCode { inner = Type.int; context = i_row; mode }
      ]
  in
  let matched =
    Type_match.match_vars
      ~expand:(fun _ _ -> None)
      ~preserve_tail:true
      ~init:empty_matched
      ~scheme
      ~instance
  in
  let lookup v =
    Map.find matched.ty_map v.Type.Var.id |> Option.map ~f:Type.to_string_hum
  in
  print_s [%message (lookup g0 : string option) (lookup g1 : string option)];
  [%expect {| (("lookup g0" (int)) ("lookup g1" (int))) |}]
;;

let%expect_test "tail-RVar cyclic row terminates in Type_match.match_vars" =
  let g0 = generic_ty () in
  let g1 = generic_ty () in
  let mode = Arrow_modes.default.res in
  let vs = Type.Var.create (fresh_id ()) (Unbound 0) in
  let ctx_s = Type.RExtend ("a", Present, Absent, None, TVar g0, RVar vs) in
  Type.Var.set_state
    vs
    (Link
       (Type.RExtend
          ( "b"
          , Present
          , Absent
          , None
          , TCode { inner = TVar g1; context = ctx_s; mode }
          , REmpty )));
  let vi = Type.Var.create (fresh_id ()) (Unbound 0) in
  let ctx_i = Type.RExtend ("a", Present, Absent, None, Type.int, RVar vi) in
  Type.Var.set_state
    vi
    (Link
       (Type.RExtend
          ( "b"
          , Present
          , Absent
          , None
          , TCode { inner = Type.bool; context = ctx_i; mode }
          , REmpty )));
  let matched =
    Type_match.match_vars
      ~expand:(fun _ _ -> None)
      ~preserve_tail:true
      ~init:empty_matched
      ~scheme:(TCode { inner = Type.unit; context = ctx_s; mode })
      ~instance:(TCode { inner = Type.unit; context = ctx_i; mode })
  in
  let lookup v =
    Map.find matched.ty_map v.Type.Var.id |> Option.map ~f:Type.to_string_hum
  in
  print_s [%message (lookup g0 : string option) (lookup g1 : string option)];
  [%expect {| (("lookup g0" (int)) ("lookup g1" (bool))) |}]
;;

let%expect_test "branching recursive aliases terminate in O(1) expansions" =
  let t1_name = Canonical_name.toplevel "t1" in
  let t2_name = Canonical_name.toplevel "t2" in
  let p1_name = Canonical_name.toplevel "p1" in
  let p2_name = Canonical_name.toplevel "p2" in
  let ptr ty = Type.TCon (Type.ptr_name, [ ATy ty ]) in
  let expansions = ref 0 in
  let expand name args =
    incr expansions;
    if Canonical_name.equal name t1_name && List.is_empty args
    then (
      let self = Type.TCon (t1_name, []) in
      Some (Type.TTuple [ ptr self; ptr self ]))
    else if Canonical_name.equal name t2_name && List.is_empty args
    then (
      let self = Type.TCon (t2_name, []) in
      Some (Type.TTuple [ ptr self; ptr self ]))
    else if Canonical_name.equal name p1_name
    then (
      match args with
      | [ (Type.ATy a as arg) ] ->
        let self = Type.TCon (p1_name, [ arg ]) in
        Some (Type.TTuple [ a; ptr self; ptr self ])
      | _ -> None)
    else if Canonical_name.equal name p2_name
    then (
      match args with
      | [ (Type.ATy a as arg) ] ->
        let self = Type.TCon (p2_name, [ arg ]) in
        Some (Type.TTuple [ a; ptr self; ptr self ])
      | _ -> None)
    else None
  in
  (* Parameterless branching recursive aliases: t1 = ptr[t1] * ptr[t1] vs t2. *)
  expansions := 0;
  let _ =
    Type_match.match_vars
      ~expand
      ~preserve_tail:true
      ~init:empty_matched
      ~scheme:(TCon (t1_name, []))
      ~instance:(TCon (t2_name, []))
  in
  let parameterless_expansions = !expansions in
  (* Parameterised branching recursive aliases: p1['g] vs p2[int]. *)
  let g = generic_ty () in
  expansions := 0;
  let m_single =
    Type_match.match_vars
      ~expand
      ~preserve_tail:true
      ~init:empty_matched
      ~scheme:(TCon (p1_name, [ ATy (TVar g) ]))
      ~instance:(TCon (p2_name, [ ATy Type.int ]))
  in
  let single_param_expansions = !expansions in
  (* Distinct type arguments must not be merged: p1['g1] * p1['g2] vs p2[int] *
     p2[bool]. *)
  let g1 = generic_ty () in
  let g2 = generic_ty () in
  expansions := 0;
  let m_multi =
    Type_match.match_vars
      ~expand
      ~preserve_tail:true
      ~init:empty_matched
      ~scheme:
        (TTuple
           [ TCon (p1_name, [ ATy (TVar g1) ])
           ; TCon (p1_name, [ ATy (TVar g2) ])
           ])
      ~instance:
        (TTuple
           [ TCon (p2_name, [ ATy Type.int ])
           ; TCon (p2_name, [ ATy Type.bool ])
           ])
  in
  let multi_param_expansions = !expansions in
  let lookup (m : Type_match.Matched.t) v =
    Map.find m.ty_map v.Type.Var.id |> Option.map ~f:Type.to_string_hum
  in
  print_s
    [%message
      (parameterless_expansions : int)
        (single_param_expansions : int)
        (lookup m_single g : string option)
        (multi_param_expansions : int)
        (lookup m_multi g1 : string option)
        (lookup m_multi g2 : string option)];
  [%expect
    {|
    ((parameterless_expansions 2) (single_param_expansions 2)
     ("lookup m_single g" (int)) (multi_param_expansions 4)
     ("lookup m_multi g1" (int)) ("lookup m_multi g2" (bool)))
    |}]
;;
