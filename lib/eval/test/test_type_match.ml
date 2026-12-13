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

let%expect_test "wide acyclic type with > 300 parameterised aliases binds \
                 every generic var"
  =
  let wrap_name = Canonical_name.toplevel "wrap" in
  let ptr ty = Type.TCon (Type.ptr_name, [ ATy ty ]) in
  let expand name args =
    if Canonical_name.equal name wrap_name
    then (
      match args with
      | [ Type.ATy a ] -> Some (ptr a)
      | _ -> None)
    else None
  in
  let n = 320 in
  let vars = List.init n ~f:(fun _ -> generic_ty ()) in
  let scheme =
    Type.TTuple
      (List.map vars ~f:(fun g -> Type.TCon (wrap_name, [ ATy (TVar g) ])))
  in
  let instance =
    Type.TTuple
      (List.init n ~f:(fun i -> ptr (if i % 2 = 0 then Type.int else Type.bool)))
  in
  let matched =
    Type_match.match_vars
      ~expand
      ~preserve_tail:true
      ~init:empty_matched
      ~scheme
      ~instance
  in
  let all_bound_correctly =
    List.for_alli vars ~f:(fun i g ->
      let expected = if i % 2 = 0 then "int" else "bool" in
      match Map.find matched.ty_map g.Type.Var.id with
      | Some ty -> String.equal (Type.to_string_hum ty) expected
      | None -> false)
  in
  let bound_count = Map.length matched.ty_map in
  print_s [%message (bound_count : int) (all_bound_correctly : bool)];
  [%expect {| ((bound_count 320) (all_bound_correctly true)) |}]
;;

let%expect_test "Mode_instance.atoms distinguishes DAG-shared TVar, TRecord, \
                 and RVar links"
  =
  let local_const =
    Mode.Const.set
      Arrow_modes.default_const
      Mode.Axis.Locality
      Mode.Locality.Local
  in
  let global_const =
    Mode.Const.set
      Arrow_modes.default_const
      Mode.Axis.Locality
      Mode.Locality.Global
  in
  let local_side = Arrow_modes.Side.Fixed local_const in
  let global_side = Arrow_modes.Side.Fixed global_const in
  let arrow_with side =
    Type.TArrow
      ( Type.int
      , Type.int
      , { Arrow_modes.arg = side
        ; res = Arrow_modes.default.res
        ; curry = Arrow_modes.default.curry
        } )
  in
  let local_arrow = arrow_with local_side in
  let global_arrow = arrow_with global_side in
  (* 1. TVar links: (v, v, w) vs (x, y, y). *)
  let mk_tvar target =
    let v = Type.Var.create (fresh_id ()) (Unbound 0) in
    Type.Var.set_state v (Link target);
    Type.TVar v
  in
  let v = mk_tvar local_arrow in
  let w = mk_tvar global_arrow in
  let x = mk_tvar local_arrow in
  let y = mk_tvar global_arrow in
  let atoms_vvw =
    Mode_instance.atoms Mode_instance.empty [ ATy (TTuple [ v; v; w ]) ]
  in
  let atoms_xyy =
    Mode_instance.atoms Mode_instance.empty [ ATy (TTuple [ x; y; y ]) ]
  in
  let tvar_distinct = not (Mode_instance.Atoms.equal atoms_vvw atoms_xyy) in
  (* 2. TRecord nodes: (r1, r1, r2) vs (r1', r2', r2'). *)
  let mk_rec ty =
    Type.TRecord
      { id = fresh_id ()
      ; row = Type.RExtend ("f", Present, Absent, None, ty, REmpty)
      }
  in
  let r1 = mk_rec local_arrow in
  let r2 = mk_rec global_arrow in
  let r1' = mk_rec local_arrow in
  let r2' = mk_rec global_arrow in
  let atoms_r112 =
    Mode_instance.atoms Mode_instance.empty [ ATy (TTuple [ r1; r1; r2 ]) ]
  in
  let atoms_r122 =
    Mode_instance.atoms Mode_instance.empty [ ATy (TTuple [ r1'; r2'; r2' ]) ]
  in
  let trecord_distinct =
    not (Mode_instance.Atoms.equal atoms_r112 atoms_r122)
  in
  (* 3. RVar links: (rv1, rv1, rv2) vs (rx, ry, ry). *)
  let mk_rvar side =
    let rv = Type.Var.create (fresh_id ()) (Unbound 0) in
    let modes = Entry_modes.same_mode side in
    Type.Var.set_state
      rv
      (Link (Type.RExtend ("x", Present, Absent, Some modes, Type.int, REmpty)));
    Type.TCode { inner = Type.int; context = RVar rv; mode = global_side }
  in
  let rv1 = mk_rvar local_side in
  let rv2 = mk_rvar global_side in
  let rx = mk_rvar local_side in
  let ry = mk_rvar global_side in
  let atoms_rv112 =
    Mode_instance.atoms Mode_instance.empty [ ATy (TTuple [ rv1; rv1; rv2 ]) ]
  in
  let atoms_rv122 =
    Mode_instance.atoms Mode_instance.empty [ ATy (TTuple [ rx; ry; ry ]) ]
  in
  let rvar_distinct = not (Mode_instance.Atoms.equal atoms_rv112 atoms_rv122) in
  (* 4. Tail-RVar cyclic row: RExtend identity stops re-walking entry "a". *)
  let cyc_rv = Type.Var.create (fresh_id ()) (Unbound 0) in
  let cyc_row =
    Type.RExtend
      ( "a"
      , Present
      , Absent
      , Some (Entry_modes.same_mode local_side)
      , Type.int
      , RVar cyc_rv )
  in
  Type.Var.set_state
    cyc_rv
    (Link
       (Type.RExtend
          ( "b"
          , Present
          , Absent
          , Some (Entry_modes.same_mode global_side)
          , TCode { inner = Type.int; context = cyc_row; mode = global_side }
          , REmpty )));
  let cyc_atoms = Mode_instance.atoms Mode_instance.empty [ ARow cyc_row ] in
  (* 5. Mode-free shared TVar does not add spurious sharing tokens. *)
  let int_v = mk_tvar Type.int in
  let shared_int_atoms =
    Mode_instance.atoms Mode_instance.empty [ ATy (TTuple [ int_v; int_v ]) ]
  in
  let unshared_int_atoms =
    Mode_instance.atoms
      Mode_instance.empty
      [ ATy (TTuple [ Type.int; Type.int ]) ]
  in
  let mode_free_equal =
    Mode_instance.Atoms.equal shared_int_atoms unshared_int_atoms
  in
  print_s
    [%message
      (tvar_distinct : bool)
        (trecord_distinct : bool)
        (rvar_distinct : bool)
        (mode_free_equal : bool)
        ~cyc_nonempty:
          (not (Mode_instance.Atoms.equal cyc_atoms Mode_instance.Atoms.empty)
           : bool)];
  [%expect
    {|
    ((tvar_distinct true) (trecord_distinct true) (rvar_distinct true)
     (mode_free_equal true) (cyc_nonempty true))
    |}]
;;

let%expect_test "TPackage matches with alpha-renamed self and bound \
                 PType.params"
  =
  let outer_a = generic_ty () in
  let param_s = generic_ty () in
  let param_i = generic_ty () in
  let self_s = Stag_types.Module_path.self (fresh_id ()) [] in
  let self_i = Stag_types.Module_path.self (fresh_id ()) [] in
  let mk_pkg ~self ~param ~outer_ty =
    let t_cn = Canonical_name.create self "t" in
    let box_t =
      Type.TCon (Type.box_name, [ ATy (Type.TCon (t_cn, [ ATy outer_ty ])) ])
    in
    Type.TPackage
      { self
      ; name = None
      ; items =
          [ PType
              { name = "t"
              ; params = [ Type.ATy (TVar param) ]
              ; kind = PAlias (Type.TTuple [ TVar param; outer_ty ])
              }
          ; PVal
              { name = "get"
              ; ty = Type.TArrow (box_t, outer_ty, Arrow_modes.default)
              ; mut_ = false
              ; unsized = false
              ; stage = Nonportable
              ; provenance = Gc
              ; access = Writable
              }
          ]
      }
  in
  let scheme = mk_pkg ~self:self_s ~param:param_s ~outer_ty:(TVar outer_a) in
  let instance = mk_pkg ~self:self_i ~param:param_i ~outer_ty:Type.string in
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
  let outer_a = lookup outer_a in
  let param_s_not_bound = Option.is_none (lookup param_s) in
  print_s [%message (outer_a : string option) (param_s_not_bound : bool)];
  [%expect {| ((outer_a (string)) (param_s_not_bound true)) |}]
;;
