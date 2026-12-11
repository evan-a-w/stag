open! Import
open Syntax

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
