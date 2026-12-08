open! Import
open Syntax

let%expect_test "With_module preserves target.views on Resolved targets" =
  let scope =
    Module_scope.create_root
      ~types:[]
      ~declare:(fun _ _ ~generated_by:_ -> ())
      ~force:(fun _ -> Ok [])
      ~report:(fun error ->
        raise_s [%message (error : Stag_typecheck.Typecheck_error.t)])
      ()
  in
  let loc = Loc.none in
  let located txt = Located.create ~loc txt in
  Module_scope.add
    scope
    [ located
        (Toplevel.Module
           ( located "M"
           , [ located
                 (Toplevel.Type
                    { name = located "t"
                    ; params = []
                    ; kind = Abstract
                    ; nonrec_ = false
                    })
             ] ))
    ];
  let target_mod = Module_path.of_names Program [ "M" ] in
  let view_path = Module_path.of_names Program [ "V" ] in
  let view : Decl_name.View.t = { path = view_path; target = target_mod } in
  let target_decl : Decl_name.t =
    { name = Canonical_name.create (Module_path.of_names Program []) "M"
    ; views = [ view ]
    }
  in
  let sig_a =
    located
      (Module_type.Sig
         [ located
             (Module_type.Item.Module
                ( located "A"
                , located
                    (Module_type.Sig
                       [ located
                           (Module_type.Item.Type
                              { name = located "t"
                              ; params = []
                              ; kind = Abstract
                              ; nonrec_ = false
                              })
                       ]) ))
         ])
  in
  let mty =
    located
      (Module_type.With
         ( sig_a
         , With_module (located "A", located (Decl_path.Resolved target_decl))
         ))
  in
  let errors = ref [] in
  let elaborated =
    Module_scope.elaborate_signature
      scope
      mty
      ~self:(Module_path.of_names Program [ "Out" ])
      ~report:(fun err -> errors := err :: !errors)
  in
  let rec print_aliases (mty : Module_type.t) =
    match mty.txt with
    | Sig items ->
      List.iter items ~f:(fun item ->
        match item.txt with
        | Type
            { name
            ; kind = Alias { txt = Con ({ txt = Resolved decl; _ }, _); _ }
            ; _
            } -> print_s [%message (name.txt : string) (decl : Decl_name.t)]
        | Module (_, sub) -> print_aliases sub
        | _ -> ())
    | Functor (_, res) -> print_aliases res
    | With (inner, _) -> print_aliases inner
    | Path _ -> ()
  in
  print_s [%message "" ~errors:(List.length !errors : int)];
  print_aliases elaborated.mty;
  [%expect {|
    (errors 0)
    ((name.txt t) (decl (M.t V)))
    |}]
;;

let%expect_test "Type_decl_check validates Pointer_free variables and Assign \
                 locks"
  =
  let loc = Loc.none in
  let located txt = Located.create ~loc txt in
  let check params body =
    let decl : Type_decl.t =
      { name = located "t"
      ; params = List.map params ~f:located
      ; kind = Alias (located body)
      ; nonrec_ = false
      }
    in
    match Stag_typecheck.Type_decl_check.error ~type_name:"t" decl with
    | None -> print_endline "ok"
    | Some err ->
      print_s [%sexp (err.kind : Stag_typecheck.Typecheck_error.Kind.t)]
  in
  let int_ty = located (Type_expr.Tuple []) in
  let pf var = Type_expr.Constrained (int_ty, [ Pointer_free var ]) in
  (* A type variable: accepted when a type param, rejected when unbound or a row
     param. *)
  check [ Type_decl.Param.Ty "a" ] (pf (Ty "a"));
  check [ Type_decl.Param.Ty "a" ] (pf (Ty "b"));
  check [ Type_decl.Param.Row "r" ] (pf (Ty "r"));
  (* A row variable: accepted when a row param, rejected when unbound or a type
     param. *)
  check [ Type_decl.Param.Row "r" ] (pf (Row "r"));
  check [ Type_decl.Param.Row "r" ] (pf (Row "s"));
  check [ Type_decl.Param.Ty "a" ] (pf (Row "a"));
  (* Assign lock with Closure mode var: rejected when unbound, accepted when
     mode param, rejected when kind-mismatched. *)
  let assign_with_lock mode_name =
    let lock =
      located
        (Type_expr.Bound.Lock.Closure
           (Some (located (Mode_expr.Var (Named mode_name)))))
    in
    let bound =
      located
        (Type_expr.Bound.Assign
           { guard = None
           ; name = located "m"
           ; ty = int_ty
           ; inner = located (Mode_expr.Atoms [])
           ; outer = located (Mode_expr.Atoms [])
           ; locks = [ lock ]
           })
    in
    Type_expr.Bounded (int_ty, [ bound ])
  in
  check [] (assign_with_lock "m");
  check [ Type_decl.Param.Mode "m" ] (assign_with_lock "m");
  check [ Type_decl.Param.Ty "m" ] (assign_with_lock "m");
  [%expect
    {|
    ok
    (Unbound_type_variable b)
    (Type_variable_kind_mismatch r)
    ok
    (Unbound_type_variable s)
    (Type_variable_kind_mismatch a)
    (Mode_variable_in_declaration (Named m))
    ok
    (Type_variable_kind_mismatch m)
    |}]
;;
