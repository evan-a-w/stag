open! Import
open Type

let show_cn = Canonical_name.toplevel "Show"
let eq_cn = Canonical_name.toplevel "Eq"
let copy_cn = Canonical_name.toplevel "Copy"
let free_cn = Canonical_name.toplevel "Free"

let mk_param
  ?(with_types = [])
  ?(sig_types = [])
  ?inline_sig
  ~self
  ~sig_name
  ~named_sigs
  param
  : Implicit_sig.t
  =
  { param
  ; self
  ; sig_name
  ; named_sigs = Canonical_name.Set.of_list named_sigs
  ; with_types
  ; sig_types
  ; inline_sig
  }
;;

let%expect_test "TImplicit printing uses relative M.t names and chained with \
                 types"
  =
  let fresh = Fresh.conservative () in
  let self_e = Module_path.self 10 [] in
  let e_t = TCon (Canonical_name.create self_e "t", []) in
  let self_s = Module_path.self 11 [] in
  let p_e =
    mk_param
      ~self:10
      ~sig_name:(Some eq_cn)
      ~named_sigs:[ eq_cn ]
      ~sig_types:[ "t", None ]
      "E"
  in
  let p_s =
    mk_param
      ~self:11
      ~sig_name:(Some show_cn)
      ~named_sigs:[ show_cn ]
      ~with_types:[ { module_path = []; name = "t"; params = []; rhs = e_t } ]
      ~sig_types:[ "t", Some e_t ]
      "S"
  in
  let chained =
    TImplicit
      { param = p_e
      ; body = TImplicit { param = p_s; body = Type.arrow e_t Type.string }
      }
  in
  print_endline (Type.to_string_hum chained);
  (* Polymorphic with type t = 'a *)
  let a = TVar (Fresh.var fresh ~rank:1) in
  let p_poly =
    mk_param
      ~self:12
      ~sig_name:(Some show_cn)
      ~named_sigs:[ show_cn ]
      ~with_types:[ { module_path = []; name = "t"; params = []; rhs = a } ]
      ~sig_types:[ "t", Some a ]
      "S"
  in
  let poly = TImplicit { param = p_poly; body = Type.arrow a Type.string } in
  Scheme.generalize fresh ~rank:0 [ poly ];
  print_endline (Type.to_string_hum poly);
  (* Nested inline signature *)
  let self_m = Module_path.self 13 [] in
  let m_t = TCon (Canonical_name.create self_m "t", []) in
  let inline_sig : Type.package_sig =
    { self = self_m
    ; name = None
    ; items =
        [ PType { name = "t"; params = []; kind = PAbstract }
        ; PVal
            { name = "show"
            ; mut_ = false
            ; unsized = false
            ; ty = Type.arrow m_t Type.string
            ; stage = Nonportable
            ; provenance = Gc
            ; access = Writable
            }
        ]
    }
  in
  let p_inline =
    mk_param
      ~self:13
      ~sig_name:None
      ~named_sigs:[]
      ~sig_types:[ "t", None ]
      ~inline_sig
      "M"
  in
  let _ = self_s in
  let inline_ty =
    TImplicit { param = p_inline; body = Type.arrow m_t Type.string }
  in
  print_endline (Type.to_string_hum inline_ty);
  [%expect
    {|
    {E : Eq} -> {S : Show with type t = E.t} -> E.t -> string
    {S : Show with type t = 'a} -> 'a -> string
    {M : sig type t val show : t -> string end} -> M.t -> string
    |}]
;;

let%expect_test "TImplicit unification: alpha-equivalence, with_types \
                 unification, and mismatch"
  =
  let fresh = Fresh.conservative () in
  let s1_t = TCon (Canonical_name.create (Module_path.self 1 []) "t", []) in
  let s2_t = TCon (Canonical_name.create (Module_path.self 2 []) "t", []) in
  let ty1 =
    TImplicit
      { param =
          mk_param
            ~self:1
            ~sig_name:(Some show_cn)
            ~named_sigs:[ show_cn ]
            ~sig_types:[ "t", None ]
            "S1"
      ; body = Type.arrow s1_t Type.string
      }
  in
  let ty2 =
    TImplicit
      { param =
          mk_param
            ~self:2
            ~sig_name:(Some show_cn)
            ~named_sigs:[ show_cn ]
            ~sig_types:[ "t", None ]
            "S2"
      ; body = Type.arrow s2_t Type.string
      }
  in
  print_s
    [%message
      "alpha_equiv"
        ~result:
          (Unify.unify_ty fresh ~ty1 ~ty2
           : (unit, Unification_error.t) Result.t)];
  (* Unifying with_types instantiates a free type variable. *)
  let v = TVar (Fresh.var fresh ~rank:1) in
  let ty_var =
    TImplicit
      { param =
          mk_param
            ~self:3
            ~sig_name:(Some show_cn)
            ~named_sigs:[ show_cn ]
            ~with_types:
              [ { module_path = []; name = "t"; params = []; rhs = v } ]
            ~sig_types:[ "t", Some v ]
            "S"
      ; body = Type.arrow v Type.string
      }
  in
  let ty_int =
    TImplicit
      { param =
          mk_param
            ~self:4
            ~sig_name:(Some show_cn)
            ~named_sigs:[ show_cn ]
            ~with_types:
              [ { module_path = []; name = "t"; params = []; rhs = Type.int } ]
            ~sig_types:[ "t", Some Type.int ]
            "S"
      ; body = Type.arrow Type.int Type.string
      }
  in
  let unify_result = Unify.unify_ty fresh ~ty1:ty_var ~ty2:ty_int in
  print_s
    [%message
      "with_types_unify"
        ~result:(unify_result : (unit, Unification_error.t) Result.t)
        ~v:(Type.to_string_hum v : string)];
  (* Different signature names clash. *)
  let ty_eq =
    TImplicit
      { param =
          mk_param
            ~self:5
            ~sig_name:(Some eq_cn)
            ~named_sigs:[ eq_cn ]
            ~sig_types:[ "t", None ]
            "E"
      ; body =
          Type.arrow
            (TCon (Canonical_name.create (Module_path.self 5 []) "t", []))
            Type.string
      }
  in
  print_s
    [%message
      "sig_mismatch"
        ~ok:(Result.is_ok (Unify.unify_ty fresh ~ty1 ~ty2:ty_eq) : bool)];
  [%expect
    {|
    (alpha_equiv (result (Ok ())))
    (with_types_unify (result (Ok ())) (v int))
    (sig_mismatch (ok false))
    |}]
;;

let%expect_test "row_implicit_key: Scheme generalize/instantiate/reopen, \
                 propagation, and undo"
  =
  let fresh = Fresh.conservative () in
  let rv = Fresh.var fresh ~rank:1 in
  Type.Var.add_row_implicit rv copy_cn;
  Type.Var.add_row_implicit rv free_cn;
  let rec_ty = Fresh.record fresh (RVar rv) in
  let fn_ty = Type.arrow rec_ty rec_ty in
  Scheme.generalize fresh ~rank:0 [ fn_ty ];
  print_endline (Type.to_string_hum fn_ty);
  let inst = Scheme.instantiate fresh ~rank:1 fn_ty in
  print_endline (Type.to_string_hum inst);
  (* Unifying a constrained row variable with an extended row propagates the
     constraint to the tail variable, and rolls back if unification fails. *)
  let tail_var = Fresh.var fresh ~rank:1 in
  let ext_row = RExtend ("x", Present, Absent, None, Type.int, RVar tail_var) in
  let rv2 = Fresh.var fresh ~rank:1 in
  Type.Var.add_row_implicit rv2 copy_cn;
  assert (Result.is_ok (Unify.unify_row fresh ~row1:(RVar rv2) ~row2:ext_row));
  print_s
    [%message
      "propagated"
        ~tail_implicits:
          (Type.Var.row_implicits tail_var : Canonical_name.t list)];
  (* Rollback on failed unification restores watchers on [tail_var2]. *)
  let tail_var2 = Fresh.var fresh ~rank:1 in
  let rv3 = Fresh.var fresh ~rank:1 in
  Type.Var.add_row_implicit rv3 free_cn;
  let bad_rec1 =
    Fresh.record
      fresh
      (RExtend ("a", Present, Absent, None, Type.int, RVar rv3))
  in
  let bad_rec2 =
    Fresh.record
      fresh
      (RExtend ("a", Present, Absent, None, Type.string, RVar tail_var2))
  in
  let res = Unify.unify_ty fresh ~ty1:bad_rec1 ~ty2:bad_rec2 in
  print_s
    [%message
      "rolled_back"
        ~unify_ok:(Result.is_ok res : bool)
        ~tail_implicits:
          (Type.Var.row_implicits tail_var2 : Canonical_name.t list)];
  [%expect
    {|
    {..'a} -> {..'a} with ..'a : Copy and ..'a : Free
    {..'_a} -> {..'_a} with ..'_a : Copy and ..'_a : Free
    (propagated (tail_implicits (Copy)))
    (rolled_back (unify_ok false) (tail_implicits ()))
    |}]
;;
