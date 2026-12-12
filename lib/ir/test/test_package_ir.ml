open! Import
module Loc = Stag_common.Loc

let%expect_test "Typed.Expr package nodes: Traverse, iter_own_refs, locals" =
  let stamps = Stamp_counter.create () in
  let pkg_id = Typed.Ident.fresh stamps "pkg" in
  let mut_local = Typed.Ident.fresh stamps "m" in
  let mut_top =
    Typed.Toplevel_ident.fresh
      stamps
      (Canonical_name.create (Module_path.program []) "g")
  in
  let val_id = Typed.Ident.fresh stamps "v" in
  let pat_var = Typed.Ident.fresh stamps "e_arg" in
  let local_exn_tag = Typed.Ident.fresh stamps "exn_tag" in
  let mk desc ty : Typed.Expr.t =
    { desc; ty; loc = Loc.none; made = Typed.Expr.Made.none }
  in
  let pkg_var = mk (Var (Bound (Local pkg_id), [])) Type.unit in
  let val_var = mk (Var (Bound (Local val_id), [])) Type.int in
  let slot_kinds : Type.Package_slot.t list =
    [ { path = [ "x" ]; kind = Val Type.int }
    ; { path = [ "m" ]; kind = Mut Type.int }
    ; { path = [ "g" ]; kind = Mut Type.int }
    ; { path = [ "pm" ]; kind = Mut Type.int }
    ; { path = [ "E" ]; kind = Exn }
    ; { path = [ "PE" ]; kind = Exn }
    ; { path = [ "LE" ]; kind = Exn }
    ]
  in
  let pack =
    mk
      (Pack
         { slots =
             [ Val val_var
             ; Mut (Local mut_local)
             ; Mut (Toplevel mut_top)
             ; Mut
                 (Package_slot
                    { pkg = pkg_var
                    ; index = 1
                    ; slot_kinds
                    ; content_ty = Type.int
                    })
             ; Exn (Static (Canonical_name.create (Module_path.program []) "E"))
             ; Exn (Package_slot { pkg = pkg_var; index = 4; slot_kinds })
             ; Exn (Local (Bound (Local local_exn_tag)))
             ]
         ; slot_kinds
         })
      Type.unit
  in
  let pat : Typed.Pattern.t =
    { desc =
        Dynamic_exception
          { tag =
              Package_slot { pkg = Bound (Local pkg_id); index = 4; slot_kinds }
          ; arg_tys = [ Type.int ]
          ; modalities = [ Stag_types.Member_modality.Id ]
          ; args = [ { desc = Var pat_var; ty = Type.int; loc = Loc.none } ]
          }
    ; ty = Type.exn
    ; loc = Loc.none
    }
  in
  let local_pat : Typed.Pattern.t =
    { desc =
        Dynamic_exception
          { tag = Local (Persistent (Local local_exn_tag))
          ; arg_tys = [ Type.int ]
          ; modalities = [ Stag_types.Member_modality.Id ]
          ; args = [ { desc = Var pat_var; ty = Type.int; loc = Loc.none } ]
          }
    ; ty = Type.exn
    ; loc = Loc.none
    }
  in
  let local_ctor =
    mk
      (Dynamic_exn_construct
         { source = Local (Bound (Local local_exn_tag))
         ; modalities = [ Stag_types.Member_modality.Id ]
         ; args = [ mk (Lit (Int 42L)) Type.int ]
         })
      Type.exn
  in
  let fresh_exn =
    mk
      (Fresh_exn { name = Canonical_name.create (Module_path.program []) "LE" })
      Type.exn_tag
  in
  let match_exn =
    mk
      (Match
         { scrutinee =
             mk (Package_get { pkg = pkg_var; index = 0; slot_kinds }) Type.int
         ; cases = []
         ; exception_cases =
             [ pat, mk (Lit (Int 0L)) Type.int
             ; local_pat, mk (Lit (Int 1L)) Type.int
             ]
         })
      Type.int
  in
  let sorted_locals e =
    Typed.Expr.locals e
    |> Hash_set.to_list
    |> List.sort ~compare:Typed.Ident.compare
  in
  print_s
    [%message
      "pack"
        ~sub_expr_count:(List.length (Typed.Expr.sub_exprs pack) : int)
        ~locals:(sorted_locals pack : Typed.Ident.t list)
        ~refers_to_top:
          (Typed.Expr.refers_to pack ~f:(function
             | Toplevel t -> Typed.Toplevel_ident.equal t mut_top
             | Local _ -> false)
           : bool)];
  print_s
    [%message
      "local_ctor"
        ~sub_expr_count:(List.length (Typed.Expr.sub_exprs local_ctor) : int)
        ~locals:(sorted_locals local_ctor : Typed.Ident.t list)
        ~fresh_exn_sub_exprs:
          (List.length (Typed.Expr.sub_exprs fresh_exn) : int)];
  print_s
    [%message
      "match Dynamic_exception"
        ~pat_idents:(Typed.Pattern.idents pat : Typed.Ident.t list)
        ~pat_irrefutable:(Typed.Pattern.is_irrefutable pat : bool)
        ~locals:(sorted_locals match_exn : Typed.Ident.t list)];
  [%expect
    {|
    (pack (sub_expr_count 3) (locals (exn_tag/5 m/1 pkg/0 v/3))
     (refers_to_top true))
    (local_ctor (sub_expr_count 1) (locals (exn_tag/5)) (fresh_exn_sub_exprs 0))
    ("match Dynamic_exception" (pat_idents (e_arg/4)) (pat_irrefutable false)
     (locals (e_arg/4 exn_tag/5 pkg/0)))
    |}]
;;
