open! Import
module Mode_arg = Stag_types.Mode_arg
module Member_modality = Stag_types.Member_modality
module Type_key = Stag_types.Type_key
module Variance = Stag_types.Variance

let pval ?(mut_ = false) ?(unsized = false) name ty =
  Type.PVal
    { name
    ; mut_
    ; unsized
    ; ty
    ; stage = Nonportable
    ; provenance = Gc
    ; access = Writable
    }
;;

let%expect_test "Module_path.Local properties" =
  let loc1 = Module_path.local ~id:1 ~name:"M" ~rank:2 [] in
  let loc1_sub = Module_path.local ~id:1 ~name:"M" ~rank:2 [ Name "Sub" ] in
  let loc2 = Module_path.local ~id:2 ~name:"N" ~rank:5 [] in
  let applied = Module_path.program [ Apply (Name "F", [ loc1; loc2 ]) ] in
  let paths = [ loc1; loc1_sub; applied ] in
  List.iter paths ~f:(fun path ->
    print_s
      [%message
        (Module_path.to_string path)
          ~hum:(Module_path.to_string_hum ~kind:`Module path : string)
          ~is_local:(Module_path.is_local path : bool)
          ~local_id:(Module_path.local_id path : int option)
          ~mentions_1:(Module_path.mentions_local_id path ~id:1 : bool)
          ~mentions_2:(Module_path.mentions_local_id path ~id:2 : bool)
          ~max_rank:(Module_path.max_local_rank path : int option)
          ~is_source:(Module_path.is_source_path path : bool)]);
  let with_self =
    Module_path.local
      ~id:1
      ~name:"M"
      ~rank:2
      [ Apply (Name "F", [ Module_path.self 7 [] ]) ]
  in
  print_s
    [%message
      "substitute_root preserves Local and rewrites Apply args"
        ~result:
          (Module_path.substitute_root
             with_self
             ~self:7
             ~target:(Module_path.program [ Name "A" ])
           : Module_path.t)];
  [%expect
    {|
    (#local1 (hum M) (is_local true) (local_id (1)) (mentions_1 true)
     (mentions_2 false) (max_rank (2)) (is_source false))
    (#local1.Sub (hum M.Sub) (is_local true) (local_id (1)) (mentions_1 true)
     (mentions_2 false) (max_rank (2)) (is_source false))
    ("F(#local1)(#local2)" (hum "F(M)(N)") (is_local false) (local_id ())
     (mentions_1 true) (mentions_2 true) (max_rank (5)) (is_source false))
    ("substitute_root preserves Local and rewrites Apply args"
     (result "#local1.F(A)"))
    |}]
;;

let%expect_test "package_slots ordering and target substitution" =
  let self0 = Module_path.self 0 [] in
  let self0_t = Type.TCon (Canonical_name.create self0 "t", []) in
  let sub_self = Module_path.self 0 [ Name "Sub" ] in
  let sub_u = Type.TCon (Canonical_name.create sub_self "u", []) in
  let pkg : Type.package_sig =
    { self = self0
    ; name = None
    ; items =
        [ PType { name = "t"; params = []; kind = PAbstract }
        ; pval "x" self0_t
        ; pval ~mut_:true "counter" Type.int
        ; PException { name = "Boom"; args = [ self0_t ]; modalities = [ Id ] }
        ; PModule_alias
            { name = "Alias"; target = Module_path.program [ Name "A" ] }
        ; PModule
            { name = "Sub"
            ; sig_ =
                { self = sub_self
                ; name = None
                ; items =
                    [ PType { name = "u"; params = []; kind = PAbstract }
                    ; pval "y" (Type.arrow self0_t sub_u)
                    ; PException
                        { name = "Sub_err"; args = []; modalities = [] }
                    ]
                }
            }
        ; PModule_type
            { name = "MT"
            ; sig_ =
                { self = Module_path.self 9 []
                ; name = None
                ; items = [ pval "ignored" Type.int ]
                }
            }
        ]
    }
  in
  print_s [%message "raw" (Type.package_slots pkg : Type.Package_slot.t list)];
  let target = Module_path.local ~id:42 ~name:"M" ~rank:1 [] in
  print_s
    [%message
      "instantiated" (Type.package_slots ~target pkg : Type.Package_slot.t list)];
  [%expect
    {|
    (raw
     ("Type.package_slots pkg"
      (((path (x)) (kind (Val (TCon #self0.t ()))))
       ((path (counter)) (kind (Mut (TCon int ())))) ((path (Boom)) (kind Exn))
       ((path (Sub y))
        (kind (Val (TArrow (TCon #self0.t ()) (TCon #self0.Sub.u ())))))
       ((path (Sub Sub_err)) (kind Exn)))))
    (instantiated
     ("Type.package_slots ~target pkg"
      (((path (x)) (kind (Val (TCon #local42.t ()))))
       ((path (counter)) (kind (Mut (TCon int ())))) ((path (Boom)) (kind Exn))
       ((path (Sub y))
        (kind (Val (TArrow (TCon #local42.t ()) (TCon #local42.Sub.u ())))))
       ((path (Sub Sub_err)) (kind Exn)))))
    |}]
;;

let%expect_test "Type.Printer renders TPackage cleanly" =
  let self0 = Module_path.self 0 [] in
  let t_con = Type.TCon (Canonical_name.create self0 "t", []) in
  let anon =
    Type.TPackage
      { self = self0
      ; name = None
      ; items =
          [ PType { name = "t"; params = []; kind = PAbstract }
          ; pval "show" (Type.arrow t_con Type.string)
          ; pval ~mut_:true "count" Type.int
          ; PException
              { name = "Bad"; args = [ Type.string ]; modalities = [ Id ] }
          ]
      }
  in
  let named =
    Type.TPackage
      { self = self0
      ; name = Some (Canonical_name.create (Module_path.program []) "SHOW")
      ; items =
          [ PType { name = "t"; params = []; kind = PAbstract }
          ; pval "show" (Type.arrow t_con Type.string)
          ]
      }
  in
  print_endline (Type.to_string_hum anon);
  print_endline (Type.to_string_hum named);
  [%expect
    {|
    (module sig type t val show : t -> string val mut count : int exception Bad of string end)
    (module SHOW)
    |}]
;;

let%expect_test "TPackage unification: alpha-equivalence, mismatch, and #self \
                 escape"
  =
  let fresh = Fresh.conservative () in
  let make_pkg self_id ?name val_ty =
    let self = Module_path.self self_id [] in
    let t = Type.TCon (Canonical_name.create self "t", []) in
    Type.TPackage
      { self
      ; name
      ; items =
          [ PType { name = "t"; params = []; kind = PAbstract }
          ; pval "f" (val_ty t)
          ]
      }
  in
  let pkg1 =
    make_pkg
      1
      ~name:(Canonical_name.create (Module_path.program []) "S1")
      (fun t -> Type.arrow t Type.int)
  in
  let pkg2 =
    make_pkg
      2
      ~name:(Canonical_name.create (Module_path.program []) "S2")
      (fun t -> Type.arrow t Type.int)
  in
  print_s
    [%message
      "alpha-equivalent"
        ~same_ty:(Type.same_ty pkg1 pkg2 : bool)
        ~compare_ty:(Type.compare_ty pkg1 pkg2 : int)
        ~same_key:
          (Type_key.equal (Type_key.of_ty pkg1) (Type_key.of_ty pkg2) : bool)
        ~unify:
          (Unify.unify_ty fresh ~ty1:pkg1 ~ty2:pkg2
           : (unit, Unification_error.t) Result.t)];
  (* #self must not escape into an outer unification variable. *)
  let outer = Type.TVar (Fresh.var fresh ~rank:1) in
  let pkg_with_var = make_pkg 3 (fun _ -> outer) in
  print_s
    [%message
      "self escape"
        ~unify:
          (Unify.unify_ty fresh ~ty1:pkg1 ~ty2:pkg_with_var
           : (unit, Unification_error.t) Result.t)];
  (* Mismatched item name fails. *)
  let pkg_diff_name =
    Type.TPackage
      { self = Module_path.self 4 []
      ; name = None
      ; items =
          [ PType { name = "t"; params = []; kind = PAbstract }
          ; pval "g" (Type.arrow Type.int Type.int)
          ]
      }
  in
  print_s
    [%message
      "different val name"
        ~clash:(Unify.clash pkg1 pkg_diff_name : bool)
        ~unify_ok:
          (Result.is_ok (Unify.unify_ty fresh ~ty1:pkg1 ~ty2:pkg_diff_name)
           : bool)];
  [%expect
    {|
    (alpha-equivalent (same_ty true) (compare_ty 0) (same_key true)
     (unify (Ok ())))
    ("self escape" (unify (Error (Abstract_type_escapes #self2.t))))
    ("different val name" (clash true) (unify_ok false))
    |}]
;;

let%expect_test "TPackage PType params: alpha-equiv, rigidity, and Scheme" =
  let fresh = Fresh.conservative () in
  let a1 = Type.Var.create (Fresh.id fresh) Generic in
  let a2 = Type.Var.create (Fresh.id fresh) Generic in
  let m1 = Mode.Var.create_generic (Fresh.modes fresh) in
  let m2 = Mode.Var.create_generic (Fresh.modes fresh) in
  let pkg1 =
    Type.TPackage
      { self = Module_path.self 10 []
      ; name = None
      ; items =
          [ PType
              { name = "box"
              ; params = [ ATy (TVar a1); AMode (Var m1) ]
              ; kind = PAlias (Type.ptr ~held:(Var m1) (TVar a1))
              }
          ]
      }
  in
  let pkg2 =
    Type.TPackage
      { self = Module_path.self 11 []
      ; name = None
      ; items =
          [ PType
              { name = "box"
              ; params = [ ATy (TVar a2); AMode (Var m2) ]
              ; kind = PAlias (Type.ptr ~held:(Var m2) (TVar a2))
              }
          ]
      }
  in
  let pkg_static =
    let a3 = Type.Var.create (Fresh.id fresh) Generic in
    let m3 = Mode.Var.create_generic (Fresh.modes fresh) in
    Type.TPackage
      { self = Module_path.self 12 []
      ; name = None
      ; items =
          [ PType
              { name = "box"
              ; params = [ ATy (TVar a3); AMode (Var m3) ]
              ; kind =
                  PAlias
                    (Type.ptr
                       ~held:
                         (Fixed { stage = Nonportable; provenance = Static })
                       (TVar a3))
              }
          ]
      }
  in
  print_s
    [%message
      "PType params"
        ~has_generic:(Type.has_generic_variable pkg1 : bool)
        ~has_weak:(Type.has_weak_variable pkg1 : bool)
        ~moded_closed:
          (Type_key.Moded.is_closed (Type_key.Moded.of_ty pkg1) : bool)
        ~same_moded_key:
          (Type_key.Moded.equal
             (Type_key.Moded.of_ty pkg1)
             (Type_key.Moded.of_ty pkg2)
           : bool)
        ~unify_alpha:
          (Unify.unify_ty fresh ~ty1:pkg1 ~ty2:pkg2
           : (unit, Unification_error.t) Result.t)
        ~unify_static_ok:
          (Result.is_ok (Unify.unify_ty fresh ~ty1:pkg1 ~ty2:pkg_static) : bool)];
  (* Outer unification var must not capture rigid PType param. *)
  let outer = Type.TVar (Fresh.var fresh ~rank:1) in
  let a4 = Type.Var.create (Fresh.id fresh) Generic in
  let pkg_escape =
    Type.TPackage
      { self = Module_path.self 13 []
      ; name = None
      ; items =
          [ PType
              { name = "id"; params = [ ATy (TVar a4) ]; kind = PAlias outer }
          ]
      }
  in
  let a5 = Type.Var.create (Fresh.id fresh) Generic in
  let pkg_id =
    Type.TPackage
      { self = Module_path.self 14 []
      ; name = None
      ; items =
          [ PType
              { name = "id"
              ; params = [ ATy (TVar a5) ]
              ; kind = PAlias (TVar a5)
              }
          ]
      }
  in
  print_s
    [%message
      "rigid param escape rejected"
        ~ok:
          (Result.is_ok (Unify.unify_ty fresh ~ty1:pkg_id ~ty2:pkg_escape)
           : bool)];
  (* Scheme.instantiate must NOT instantiate PType.params, while it DOES
     instantiate outer generic vars inside PVal. *)
  let outer_gen = Type.TVar (Fresh.var fresh ~rank:2) in
  let pkg_poly =
    Type.TPackage
      { self = Module_path.self 15 []
      ; name = None
      ; items =
          [ PType
              { name = "id"
              ; params = [ ATy (TVar a1) ]
              ; kind = PAlias (TVar a1)
              }
          ; pval "x" outer_gen
          ]
      }
  in
  Scheme.generalize fresh ~rank:1 [ pkg_poly ];
  let inst = Scheme.instantiate fresh ~rank:2 pkg_poly in
  print_s
    [%message
      "Scheme generalize/instantiate"
        ~poly_has_generic:(Type.has_generic_variable pkg_poly : bool)
        ~inst_has_generic:(Type.has_generic_variable inst : bool)
        ~inst_has_weak:(Type.has_weak_variable inst : bool)];
  [%expect
    {|
    ("PType params" (has_generic false) (has_weak false) (moded_closed true)
     (same_moded_key true) (unify_alpha (Ok ())) (unify_static_ok false))
    ("rigid param escape rejected" (ok false))
    ("Scheme generalize/instantiate" (poly_has_generic true)
     (inst_has_generic false) (inst_has_weak true))
    |}]
;;

let%expect_test "Local rank escape checks in Unify" =
  let fresh = Fresh.conservative () in
  let local_m = Module_path.local ~id:1 ~name:"M" ~rank:2 [] in
  let m_t = Type.TCon (Canonical_name.create local_m "t", []) in
  let outer_var = Type.TVar (Fresh.var fresh ~rank:1) in
  let inner_var = Type.TVar (Fresh.var fresh ~rank:2) in
  print_s
    [%message
      "bind outer var (rank 1) to M.t (rank 2)"
        ~result:
          (Unify.unify_ty fresh ~ty1:outer_var ~ty2:m_t
           : (unit, Unification_error.t) Result.t)];
  print_s
    [%message
      "bind inner var (rank 2) to M.t (rank 2)"
        ~result:
          (Unify.unify_ty fresh ~ty1:inner_var ~ty2:m_t
           : (unit, Unification_error.t) Result.t)];
  print_s
    [%message
      "check_no_escape"
        ~rank1:
          (Unify.check_no_escape ~rank:1 m_t
           : (unit, Unification_error.t) Result.t)
        ~rank2:
          (Unify.check_no_escape ~rank:2 m_t
           : (unit, Unification_error.t) Result.t)];
  let pkg_with_alias =
    Type.TPackage
      { self = Module_path.self 20 []
      ; name = None
      ; items = [ PModule_alias { name = "N"; target = local_m } ]
      }
  in
  print_s
    [%message
      "check_no_escape on PModule_alias"
        ~rank1:
          (Unify.check_no_escape ~rank:1 pkg_with_alias
           : (unit, Unification_error.t) Result.t)];
  [%expect
    {|
    ("bind outer var (rank 1) to M.t (rank 2)"
     (result (Error (Abstract_type_escapes #local1.t))))
    ("bind inner var (rank 2) to M.t (rank 2)" (result (Ok ())))
    (check_no_escape (rank1 (Error (Abstract_type_escapes #local1.t)))
     (rank2 (Ok ())))
    ("check_no_escape on PModule_alias"
     (rank1 (Error (Abstract_type_escapes #local1))))
    |}]
;;

let%expect_test "sub_ty on TPackage: immutable PVal covariant, mutable PVal \
                 invariant"
  =
  let fresh = Fresh.conservative () in
  let fn locality =
    Type.TArrow
      ( Type.int
      , Type.string
      , { Arrow_modes.default with
          res = Fixed { Arrow_modes.default_const with locality }
        } )
  in
  let pkg ~mut_ locality =
    Type.TPackage
      { self = Module_path.self (Fresh.id fresh) []
      ; name = None
      ; items = [ pval ~mut_ "f" (fn locality) ]
      }
  in
  print_s
    [%message
      "immutable: global <= local"
        ~result:
          (Unify.sub_ty
             fresh
             ~lower:(pkg ~mut_:false Global)
             ~upper:(pkg ~mut_:false Local)
           : (unit, Unification_error.t) Result.t)];
  print_s
    [%message
      "immutable: local <= global (should fail)"
        ~ok:
          (Result.is_ok
             (Unify.sub_ty
                fresh
                ~lower:(pkg ~mut_:false Local)
                ~upper:(pkg ~mut_:false Global))
           : bool)];
  print_s
    [%message
      "mutable: global <= local (should fail, invariant)"
        ~ok:
          (Result.is_ok
             (Unify.sub_ty
                fresh
                ~lower:(pkg ~mut_:true Global)
                ~upper:(pkg ~mut_:true Local))
           : bool)];
  [%expect
    {|
    ("immutable: global <= local" (result (Ok ())))
    ("immutable: local <= global (should fail)" (ok false))
    ("mutable: global <= local (should fail, invariant)" (ok false))
    |}]
;;

let%expect_test "Type_table round-trip for TPackage (including PType params \
                 and cycles)"
  =
  let fresh = Fresh.conservative () in
  let a = Type.Var.create (Fresh.id fresh) Generic in
  let self0 = Module_path.self 0 [] in
  let t_con = Type.TCon (Canonical_name.create self0 "t", []) in
  let pkg =
    Type.TPackage
      { self = self0
      ; name = None
      ; items =
          [ PType { name = "t"; params = []; kind = PAbstract }
          ; PType
              { name = "id"; params = [ ATy (TVar a) ]; kind = PAlias (TVar a) }
          ; pval "f" (Type.arrow t_con Type.int)
          ]
      }
  in
  (* Cyclic type through a TPackage: (module sig val self : 'a end) as 'a *)
  let knot = Fresh.var fresh ~rank:1 in
  let cyclic_pkg =
    Type.TPackage
      { self = Module_path.self 1 []
      ; name = None
      ; items = [ pval "self" (TVar knot) ]
      }
  in
  Type.Var.set_state knot (Link cyclic_pkg);
  let builder = Type_table.Builder.create () in
  let idx1 = Type_table.Builder.ty builder pkg in
  let idx2 = Type_table.Builder.ty builder (TVar knot) in
  let table = Type_table.Builder.finish builder ~fix:(fun _ -> Int.Map.empty) in
  let table =
    Type_table.of_entries (Type_table.entries table) |> Or_error.ok_exn
  in
  let mat = Type_table.Materialiser.create table (Fresh.conservative ()) in
  let pkg' = Type_table.Materialiser.ty mat idx1 ~rank:1 in
  let cyclic' = Type_table.Materialiser.ty mat idx2 ~rank:1 in
  print_s
    [%message
      "round-trip"
        ~is_ty_1:(Type_table.is_ty table idx1 : bool)
        ~is_ty_2:(Type_table.is_ty table idx2 : bool)
        ~same_pkg:(Type.same_ty pkg pkg' : bool)
        ~pkg'_has_weak:(Type.has_weak_variable pkg' : bool)
        ~pkg'_has_generic:(Type.has_generic_variable pkg' : bool)
        ~pkg'_printed:(Type.to_string_hum pkg' : string)
        ~cyclic_same:(Type.same_ty (TVar knot) cyclic' : bool)];
  [%expect
    {|
    (round-trip (is_ty_1 true) (is_ty_2 true) (same_pkg true)
     (pkg'_has_weak false) (pkg'_has_generic false)
     (pkg'_printed "(module sig type t type id['a] = 'a val f : t -> int end)")
     (cyclic_same true))
    |}]
;;

let%expect_test "Type_table materialization freshens Self IDs" =
  let self99 = Module_path.self 99 [] in
  let t_con = Type.TCon (Canonical_name.create self99 "t", []) in
  let pkg =
    Type.TPackage
      { self = self99
      ; name = None
      ; items =
          [ PType { name = "t"; params = []; kind = PAbstract }
          ; pval "x" t_con
          ]
      }
  in
  let builder = Type_table.Builder.create () in
  let idx = Type_table.Builder.ty builder pkg in
  let table = Type_table.Builder.finish builder ~fix:(fun _ -> Int.Map.empty) in
  let table =
    Type_table.of_entries (Type_table.entries table) |> Or_error.ok_exn
  in
  let dest_fresh = Fresh.conservative () in
  let pkg1 =
    Type_table.Materialiser.ty
      (Type_table.Materialiser.create table dest_fresh)
      idx
      ~rank:1
  in
  let pkg2 =
    Type_table.Materialiser.ty
      (Type_table.Materialiser.create table dest_fresh)
      idx
      ~rank:1
  in
  let self_id_of = function
    | Type.TPackage { self; _ } -> Module_path.self_id self
    | _ -> None
  in
  let s1 = self_id_of pkg1 in
  let s2 = self_id_of pkg2 in
  print_s
    [%message
      "freshened self"
        ~not_original:(not ([%equal: int option] s1 (Some 99)) : bool)
        ~distinct:(not ([%equal: int option] s1 s2) : bool)
        ~same_as_orig:(Type.same_ty pkg pkg1 : bool)
        ~same_each_other:(Type.same_ty pkg1 pkg2 : bool)];
  [%expect
    {|
    ("freshened self" (not_original true) (distinct true) (same_as_orig true)
     (same_each_other true))
    |}]
;;

let%expect_test "Generic row unification symmetry (Blocking #9)" =
  let fresh = Fresh.conservative () in
  let gen_r = Type.RVar (Type.Var.create (Fresh.id fresh) Generic) in
  let row_absent = Type.RExtend ("x", Absent, Absent, None, Type.int, gen_r) in
  let p = Type.PVar (Fresh.var fresh ~rank:1) in
  let row_pvar = Type.RExtend ("x", p, Absent, None, Type.int, gen_r) in
  let row_present =
    Type.RExtend ("x", Present, Absent, None, Type.int, gen_r)
  in
  let row_reordered_a =
    Type.RExtend
      ( "x"
      , Present
      , Absent
      , None
      , Type.int
      , Type.RExtend ("y", Present, Absent, None, Type.string, gen_r) )
  in
  let row_reordered_b =
    Type.RExtend
      ( "y"
      , Present
      , Absent
      , None
      , Type.string
      , Type.RExtend ("x", Present, Absent, None, Type.int, gen_r) )
  in
  print_s
    [%message
      "generic row unification"
        ~absent_vs_r:
          (Result.is_ok (Unify.unify_row fresh ~row1:row_absent ~row2:gen_r)
           : bool)
        ~r_vs_absent:
          (Result.is_ok (Unify.unify_row fresh ~row1:gen_r ~row2:row_absent)
           : bool)
        ~pvar_vs_r:
          (Result.is_ok (Unify.unify_row fresh ~row1:row_pvar ~row2:gen_r)
           : bool)
        ~r_vs_pvar:
          (Result.is_ok (Unify.unify_row fresh ~row1:gen_r ~row2:row_pvar)
           : bool)
        ~present_vs_r:
          (Result.is_ok (Unify.unify_row fresh ~row1:row_present ~row2:gen_r)
           : bool)
        ~reordered_same_tail:
          (Result.is_ok
             (Unify.unify_row fresh ~row1:row_reordered_a ~row2:row_reordered_b)
           : bool)];
  [%expect
    {|
    ("generic row unification" (absent_vs_r false) (r_vs_absent false)
     (pvar_vs_r false) (r_vs_pvar false) (present_vs_r false)
     (reordered_same_tail true))
    |}]
;;

let%expect_test "Type.side_variances traverses TCode.mode and AMode" =
  let fresh = Fresh.conservative () in
  let m_code = Mode.Var.create (Fresh.modes fresh) ~rank:1 in
  let m_arg = Mode.Var.create (Fresh.modes fresh) ~rank:1 in
  let code_ty =
    Type.TCode { inner = Type.int; context = REmpty; mode = Var m_code }
  in
  let custom_cn = Canonical_name.create (Module_path.program []) "holder" in
  let holder_ty = Type.TCon (custom_cn, [ AMode (Var m_arg) ]) in
  let fn_ty = Type.arrow holder_ty code_ty in
  let variances =
    Type.side_variances
      ~con:(fun cn ->
        if Canonical_name.equal cn custom_cn
        then Some [ Variance.Covariant ]
        else None)
      fn_ty
  in
  print_s
    [%message
      "side_variances"
        ~code_mode:
          (Hashtbl.find variances (Mode.Var.id m_code) : Variance.t option)
        ~holder_mode:
          (Hashtbl.find variances (Mode.Var.id m_arg) : Variance.t option)];
  [%expect
    {|
    (side_variances (code_mode (Covariant)) (holder_mode (Contravariant)))
    |}]
;;

let%expect_test "unsized watcher keys, Package_slot, Printer, Type_table" =
  let fresh = Fresh.conservative () in
  let v_unsized = Type.Var.create (Fresh.id fresh) Generic in
  let v_sized = Type.Var.create (Fresh.id fresh) Generic in
  Type.Var.set_watchers
    v_sized
    [ Stag_types.Watcher.create
        Type.Var.sized_ty_key
        ()
        ~bind:(fun () _ -> Ok ())
        ~instantiate:(fun () ~at:_ -> Some ())
        ~generalize:(fun () -> Ok ())
    ];
  let r_unsized = Type.Var.create (Fresh.id fresh) Generic in
  let r_sized = Type.Var.create (Fresh.id fresh) Generic in
  Type.Var.set_watchers
    r_sized
    [ Stag_types.Watcher.create
        Type.Var.sized_row_key
        ()
        ~bind:(fun () _ -> Ok ())
        ~instantiate:(fun () ~at:_ -> Some ())
        ~generalize:(fun () -> Ok ())
    ];
  print_s
    [%message
      "watcher keys"
        ~v_unsized:(Type.Var.is_sized_ty v_unsized : bool)
        ~v_sized:(Type.Var.is_sized_ty v_sized : bool)
        ~r_unsized:(Type.Var.is_sized_row r_unsized : bool)
        ~r_sized:(Type.Var.is_sized_row r_sized : bool)];
  let show_ty ty =
    let p = Type.Printer.create ~unsized:true () in
    let s = Type.Printer.ty p ty in
    s ^ Type.Printer.where p
  in
  print_endline
    (show_ty
       (Type.arrow (Type.ptr (TVar v_unsized)) (Type.ptr (TVar v_unsized))));
  print_endline
    (show_ty (Type.arrow (Type.ptr (TVar v_sized)) (Type.ptr (TVar v_sized))));
  print_endline
    (show_ty
       (Type.arrow
          (Type.ptr (TRecord { id = 1; row = RVar r_unsized }))
          (Type.ptr (TRecord { id = 2; row = RVar r_sized }))));
  let mk_pkg self_id ~unsized ~mut_ =
    let self = Module_path.self self_id [] in
    let t_cn = Canonical_name.create self "t" in
    Type.TPackage
      { self
      ; name = None
      ; items =
          [ PType { name = "t"; params = []; kind = PAbstract }
          ; PVal
              { name = "x"
              ; mut_
              ; unsized
              ; ty = TCon (t_cn, [])
              ; stage = Nonportable
              ; provenance = Gc
              ; access = Writable
              }
          ]
      }
  in
  let pkg_u_val = mk_pkg 100 ~unsized:true ~mut_:false in
  let pkg_s_val = mk_pkg 101 ~unsized:false ~mut_:false in
  let pkg_u_mut = mk_pkg 102 ~unsized:true ~mut_:true in
  let slot_names ty =
    match ty with
    | Type.TPackage psig ->
      List.map (Type.package_slots psig) ~f:(fun slot ->
        match slot.kind with
        | Val _ -> "Val"
        | Unsized_val _ -> "Unsized_val"
        | Mut _ -> "Mut"
        | Unsized_mut _ -> "Unsized_mut"
        | Exn -> "Exn")
    | _ -> []
  in
  let builder = Type_table.Builder.create () in
  let id_u = Type_table.Builder.ty builder pkg_u_val in
  let id_s = Type_table.Builder.ty builder pkg_s_val in
  let table = Type_table.Builder.finish builder ~fix:(fun _ -> Int.Map.empty) in
  let mat = Type_table.Materialiser.create table fresh in
  let decoded_u = Type_table.Materialiser.ty mat id_u ~rank:1 in
  let decoded_s = Type_table.Materialiser.ty mat id_s ~rank:1 in
  print_s
    [%message
      "package unsized"
        ~same_u_vs_s:(Type.same_ty pkg_u_val pkg_s_val : bool)
        ~unify_u_vs_s:
          (Result.is_ok (Unify.unify_ty fresh ~ty1:pkg_u_val ~ty2:pkg_s_val)
           : bool)
        ~slots_u_val:(slot_names pkg_u_val : string list)
        ~slots_s_val:(slot_names pkg_s_val : string list)
        ~slots_u_mut:(slot_names pkg_u_mut : string list)
        ~roundtrip_u:(Type.same_ty pkg_u_val decoded_u : bool)
        ~roundtrip_s:(Type.same_ty pkg_s_val decoded_s : bool)
        ~roundtrip_distinct:(not (Type.same_ty decoded_u decoded_s) : bool)];
  [%expect
    {|
    ("watcher keys" (v_unsized false) (v_sized true) (r_unsized false)
     (r_sized true))
    ptr['a] -> ptr['a] with 'a : unsized
    ptr['a] -> ptr['a]
    ptr[{..'a}] -> ptr[{..'b}] with ..'a : unsized
    ("package unsized" (same_u_vs_s false) (unify_u_vs_s false)
     (slots_u_val (Unsized_val)) (slots_s_val (Val)) (slots_u_mut (Unsized_mut))
     (roundtrip_u true) (roundtrip_s true) (roundtrip_distinct true))
    |}]
;;
