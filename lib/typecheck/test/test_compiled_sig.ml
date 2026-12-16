open! Import
module Compiled_sig = Stag_typecheck.Compiled_sig
module Fresh = Stag_types.Fresh
module Signature = Stag_types.Signature
module Unify = Stag_types.Unify
module Var_layout = Stag_types.Var_layout
module Mode = Stag_mode
module Arrow_modes = Stag_types.Arrow_modes

let mk_var_layout () =
  Var_layout.create
    ~layout_of:(fun ~viewpoint:_ _ -> Pointer_free)
    ~current_viewpoint:(fun () -> None)
    ()
;;

let%expect_test "substitute_root rewrites Generic RVar bounds and preserves \
                 Var_layout without mutating original"
  =
  let fresh = Fresh.conservative () in
  let vl = mk_var_layout () in
  let self0 = Module_path.of_names (Self 0) [] in
  let self_t = Type.TCon (Canonical_name.create self0 "t", []) in
  let target = Module_path.of_names Program [ "M" ] in
  let rvar = Fresh.var fresh ~rank:1 in
  Type.Var.mark_in_record rvar;
  let bound_row = Type.RExtend ("x", Present, Absent, None, self_t, REmpty) in
  Type.Var.set_bounds
    rvar
    [ { Type.row = bound_row
      ; shadowed = String.Set.empty
      ; locks = []
      ; loc = Loc.none
      ; viewpoint = None
      }
    ];
  let layout = Var_layout.of_row vl ~viewpoint:None rvar in
  let reason = Mode.Reason.create "test" ~loc:Loc.none in
  ignore
    (Mode.Layout.attempt (fun () -> Mode.Layout.bound_by layout reason)
     : (unit, Mode.Error.t) Result.t);
  Type.Var.set_state rvar Generic;
  let orig_ty = Fresh.record fresh (RVar rvar) in
  let subst_ty =
    Compiled_sig.substitute_root_ty fresh ~self:0 ~target orig_ty
  in
  printf "orig:  %s\n" (Type.to_string_hum orig_ty);
  printf "subst: %s\n" (Type.to_string_hum subst_ty);
  let orig_rvar_id = rvar.id in
  let subst_rvar =
    match subst_ty with
    | TRecord { row = RVar v; _ } -> v
    | _ -> assert false
  in
  printf
    "fresh_id=%b in_record=%b watchers_preserved=%b\n"
    (not (Int.equal orig_rvar_id subst_rvar.id))
    subst_rvar.in_record
    (not (List.is_empty subst_rvar.watchers));
  [%expect
    {|
    orig:  {..'a} where ..'a <= {x : immut #self0.t} with ..'a : pointer_free
    subst: {..'a} where ..'a <= {x : immut M.t} with ..'a : pointer_free
    fresh_id=true in_record=true watchers_preserved=true
    |}]
;;

let%expect_test "substitute_root rewrites Generic PVar If_present and \
                 If_assigned bounds without mutating original"
  =
  let fresh = Fresh.conservative () in
  let vl = mk_var_layout () in
  let self0 = Module_path.of_names (Self 0) [] in
  let self_t = Type.TCon (Canonical_name.create self0 "t", []) in
  let int_t =
    Type.TCon (Canonical_name.create (Module_path.of_names Prelude []) "int", [])
  in
  let target = Module_path.of_names Program [ "M" ] in
  let pvar = Fresh.var fresh ~rank:1 in
  let side = Arrow_modes.Side.Fixed Arrow_modes.default_const in
  Type.Var.set_bounds
    pvar
    [ Type.If_present (self_t, int_t)
    ; Type.If_assigned
        { name = "a"
        ; ty = self_t
        ; outer = side
        ; inner = side
        ; locks = []
        ; loc = Loc.none
        ; viewpoint = None
        }
    ];
  let _layout = Var_layout.of_presence vl ~viewpoint:None pvar in
  Type.Var.set_state pvar Generic;
  let orig_ty =
    Fresh.record fresh (RExtend ("k", PVar pvar, Absent, None, int_t, REmpty))
  in
  let subst_ty =
    Compiled_sig.substitute_root_ty fresh ~self:0 ~target orig_ty
  in
  let subst_pvar =
    match subst_ty with
    | TRecord { row = RExtend (_, PVar v, _, _, _, _); _ } -> v
    | _ -> assert false
  in
  let describe_bounds (v : (Type.presence, Type.presence_bound) Type.Var.t) =
    List.map v.bounds ~f:(function
      | If_present (t1, t2) ->
        sprintf
          "If_present(%s, %s)"
          (Type.to_string_hum t1)
          (Type.to_string_hum t2)
      | If_assigned c -> sprintf "If_assigned(%s)" (Type.to_string_hum c.ty)
      | At_most _ | At_least _ -> "ord")
    |> String.concat ~sep:", "
  in
  printf "orig bounds:  %s\n" (describe_bounds pvar);
  printf "subst bounds: %s\n" (describe_bounds subst_pvar);
  printf
    "fresh_id=%b watchers_preserved=%b\n"
    (not (Int.equal pvar.id subst_pvar.id))
    (not (List.is_empty subst_pvar.watchers));
  [%expect
    {|
    orig bounds:  If_present(#self0.t, int), If_assigned(#self0.t)
    subst bounds: If_present(M.t, int), If_assigned(M.t)
    fresh_id=true watchers_preserved=true
    |}]
;;

let%expect_test "substitute_root fast-path preserves physical equality when \
                 Self is not mentioned"
  =
  let fresh = Fresh.conservative () in
  let self1 = Module_path.of_names (Self 1) [] in
  let other_t = Type.TCon (Canonical_name.create self1 "t", []) in
  let target = Module_path.of_names Program [ "M" ] in
  let subst_ty =
    Compiled_sig.substitute_root_ty fresh ~self:0 ~target other_t
  in
  printf "phys_equal=%b\n" (phys_equal other_t subst_ty);
  [%expect {| phys_equal=true |}]
;;

let%expect_test "substitute_root preserves nested Module_type and inner \
                 Functor Self binders while rewriting outer Self"
  =
  let fresh = Fresh.conservative () in
  let self0 = Module_path.of_names (Self 0) [] in
  let self1 = Module_path.of_names (Self 1) [] in
  let self2 = Module_path.of_names (Self 2) [] in
  let self3 = Module_path.of_names (Self 3) [] in
  let t0 = Type.TCon (Canonical_name.create self0 "t", []) in
  let t1 = Type.TCon (Canonical_name.create self1 "u", []) in
  let t2 = Type.TCon (Canonical_name.create self2 "p", []) in
  let mk_val name scheme : Compiled_sig.Item.t =
    Val
      { name
      ; mut_ = false
      ; scheme
      ; stage = Arrow_modes.default_const.stage
      ; provenance = Arrow_modes.default_const.provenance
      ; access = Arrow_modes.default_const.access
      ; loc = Loc.none
      ; name_loc = Loc.none
      ; mode_loc = Loc.none
      }
  in
  let mk_abs name : Compiled_sig.Item.t =
    Type
      { decl = { name; params = []; kind = Abstract }
      ; reflected = None
      ; loc = Loc.none
      ; name_loc = Loc.none
      }
  in
  let inner_mty : Compiled_sig.t =
    Sig
      { self = self1
      ; items = [ mk_abs "u"; mk_val "from_outer" t0; mk_val "from_inner" t1 ]
      ; named_sigs = Canonical_name.Set.empty
      ; direct_sigs = Canonical_name.Set.empty
      ; sig_origin = None
      ; dropped = Intact
      ; witness = None
      }
  in
  let inner_functor : Compiled_sig.t =
    Functor
      { params =
          [ { name = "X"
            ; self = 2
            ; sig_ =
                Sig
                  { self = self2
                  ; items = [ mk_abs "p"; mk_val "outer_in_param" t0 ]
                  ; named_sigs = Canonical_name.Set.empty
                  ; direct_sigs = Canonical_name.Set.empty
                  ; sig_origin = None
                  ; dropped = Intact
                  ; witness = None
                  }
            ; loc = Loc.none
            }
          ]
      ; result =
          Sig
            { self = self3
            ; items = [ mk_val "pair" (TTuple [ t0; t2 ]) ]
            ; named_sigs = Canonical_name.Set.empty
            ; direct_sigs = Canonical_name.Set.empty
            ; sig_origin = None
            ; dropped = Intact
            ; witness = None
            }
      ; witness = None
      }
  in
  let outer : Compiled_sig.t =
    Sig
      { self = self0
      ; items =
          [ mk_abs "t"
          ; Module_type
              { name = "Inner"
              ; sig_ = inner_mty
              ; loc = Loc.none
              ; name_loc = Loc.none
              }
          ; Module
              { name = "F"
              ; sig_ = inner_functor
              ; loc = Loc.none
              ; name_loc = Loc.none
              }
          ]
      ; named_sigs = Canonical_name.Set.empty
      ; direct_sigs = Canonical_name.Set.empty
      ; sig_origin = None
      ; dropped = Intact
      ; witness = None
      }
  in
  let target = Module_path.of_names Program [ "M" ] in
  let subst = Compiled_sig.substitute_root fresh ~self:0 ~target outer in
  let sig_mty = Compiled_sig.to_signature_module_type subst in
  let rendered =
    Signature.to_string_hum
      [ Signature.Item.Module_type { name = "Out"; body = sig_mty } ]
  in
  print_endline rendered;
  [%expect
    {|
    module type Out = sig
      type t
      module type Inner = sig
        type u
        val from_outer : t
        val from_inner : u
      end
      module F (X : sig
        type p
        val outer_in_param : t
      end) : sig
        val pair : t * X.p
      end
    end
    |}]
;;

let%expect_test "apply_with_type preserves abbreviation for printing while \
                 unifying with RHS"
  =
  let fresh = Fresh.conservative () in
  let self0 = Module_path.of_names (Self 0) [] in
  let t0 = Type.TCon (Canonical_name.create self0 "t", []) in
  let int_t =
    Type.TCon (Canonical_name.create (Module_path.of_names Prelude []) "int", [])
  in
  let sig_ : Compiled_sig.t =
    Sig
      { self = self0
      ; items =
          [ Type
              { decl = { name = "t"; params = []; kind = Abstract }
              ; reflected = None
              ; loc = Loc.none
              ; name_loc = Loc.none
              }
          ; Val
              { name = "x"
              ; mut_ = false
              ; scheme = t0
              ; stage = Arrow_modes.default_const.stage
              ; provenance = Arrow_modes.default_const.provenance
              ; access = Arrow_modes.default_const.access
              ; loc = Loc.none
              ; name_loc = Loc.none
              ; mode_loc = Loc.none
              }
          ]
      ; named_sigs = Canonical_name.Set.empty
      ; direct_sigs = Canonical_name.Set.empty
      ; sig_origin = None
      ; dropped = Intact
      ; witness = None
      }
  in
  let updated, cn, _ =
    Result.ok_or_failwith
      (Compiled_sig.apply_with_type
         ~rhs_size:Sized
         fresh
         ~module_path:[]
         ~name:"t"
         ~params:[]
         ~rhs:int_t
         ~loc:Loc.none
         sig_)
  in
  let val_scheme =
    match updated with
    | Sig { items = [ _; Val v ]; _ } -> v.scheme
    | _ -> assert false
  in
  let unifies_with_int =
    Result.is_ok (Unify.unify_ty fresh ~ty1:val_scheme ~ty2:int_t)
  in
  let rendered =
    Signature.to_string_hum
      [ Signature.Item.Module_type
          { name = "S"; body = Compiled_sig.to_signature_module_type updated }
      ]
  in
  printf
    "cn=%s unifies_with_int=%b\n%s\n"
    (Canonical_name.to_string_hum cn)
    unifies_with_int
    rendered;
  [%expect
    {|
    cn=#self0.t unifies_with_int=true
    module type S = sig
      type t = int
      val x : t
    end
    |}]
;;

let%expect_test "apply_with_module strengthens abstract types and checks \
                 manifest types"
  =
  let fresh = Fresh.conservative () in
  let self0 = Module_path.of_names (Self 0) [] in
  let self_sub = Module_path.child self0 (Name "Sub") in
  let sub_t = Type.TCon (Canonical_name.create self_sub "t", []) in
  let int_t =
    Type.TCon (Canonical_name.create (Module_path.of_names Prelude []) "int", [])
  in
  let m_t =
    Type.TCon
      (Canonical_name.create (Module_path.of_names Program [ "M" ]) "t", [])
  in
  let sig_ : Compiled_sig.t =
    Sig
      { self = self0
      ; items =
          [ Module
              { name = "Sub"
              ; sig_ =
                  Sig
                    { self = self_sub
                    ; items =
                        [ Type
                            { decl =
                                { name = "t"; params = []; kind = Abstract }
                            ; reflected = None
                            ; loc = Loc.none
                            ; name_loc = Loc.none
                            }
                        ; Type
                            { decl =
                                { name = "u"; params = []; kind = Alias int_t }
                            ; reflected = None
                            ; loc = Loc.none
                            ; name_loc = Loc.none
                            }
                        ]
                    ; named_sigs = Canonical_name.Set.empty
                    ; direct_sigs = Canonical_name.Set.empty
                    ; sig_origin = None
                    ; dropped = Intact
                    ; witness = None
                    }
              ; loc = Loc.none
              ; name_loc = Loc.none
              }
          ; Val
              { name = "v"
              ; mut_ = false
              ; scheme = sub_t
              ; stage = Arrow_modes.default_const.stage
              ; provenance = Arrow_modes.default_const.provenance
              ; access = Arrow_modes.default_const.access
              ; loc = Loc.none
              ; name_loc = Loc.none
              ; mode_loc = Loc.none
              }
          ]
      ; named_sigs = Canonical_name.Set.empty
      ; direct_sigs = Canonical_name.Set.empty
      ; sig_origin = None
      ; dropped = Intact
      ; witness = None
      }
  in
  let checked_manifests = ref [] in
  let updated, strengthened =
    Compiled_sig.apply_with_module
      fresh
      ~name:"Sub"
      ~loc:Loc.none
      ~has_submodule:(fun ~prefix:_ -> true)
      ~resolve_type:(fun ~prefix:_ ~decl:_ -> `Found m_t)
      ~check_manifest:(fun ~prefix ~decl ~loc:_ ->
        checked_manifests := (prefix, decl.name) :: !checked_manifests)
      ~report:(fun err ->
        raise_s [%message (err : Stag_typecheck.Typecheck_error.t)])
      sig_
  in
  let rendered =
    Signature.to_string_hum
      [ Signature.Item.Module_type
          { name = "S"; body = Compiled_sig.to_signature_module_type updated }
      ]
  in
  print_s
    [%message
      (strengthened : (Canonical_name.t * Signature.Type_decl.t) list)
        (!checked_manifests : (string list * string) list)];
  print_endline rendered;
  [%expect
    {|
    ((strengthened
      ((#self0.Sub.t ((name t) (params ()) (kind (Alias (TCon M.t ())))))))
     (!checked_manifests ((() u))))
    module type S = sig
      module Sub : sig
        type t = .M.t
        type u = int
      end
      val v : Sub.t
    end
    |}]
;;
