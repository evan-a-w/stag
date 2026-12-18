open! Import
open Or_error.Let_syntax
open Js_ast

let static_exn_tag_expr (cn : Canonical_name.t) : Expr.t =
  match Runtime.builtin_exn_tag_ident cn with
  | Some ident -> Expr.Ident ident
  | None ->
    Expr.Call
      ( Expr.Ident (Ident.of_string "$staticExnTag")
      , [ Expr.String (Canonical_name.to_string cn)
        ; Expr.String (Canonical_name.to_string_hum cn)
        ] )
;;

let field_name (f : Typed.Field_ref.t) = f.record.fields.(f.index).name

let rec unwrap_transparent (e : Typed.Expr.t) : Typed.Expr.t =
  match e.desc with
  | Annotated (inner, _)
  | In_viewpoint { expr = inner; _ }
  | Marked ((Stack | Exclave | Region), inner)
  | Toplevel_splice { expansion = inner; _ } -> unwrap_transparent inner
  | Settled_splice s ->
    unwrap_transparent (Typed.Expr.Settled_splice.settled_exn s)
  | _ -> e
;;

let rec place_root_var_ref (expr : Typed.Expr.t) : Typed.Var_ref.t option =
  let expr = unwrap_transparent expr in
  match expr.desc with
  | Var (vr, _) -> Some vr
  | Field (inner, _) | Poly_field (inner, _) -> place_root_var_ref inner
  | _ -> None
;;

let place_root_local (expr : Typed.Expr.t) : Typed.Ident.t option =
  match place_root_var_ref expr with
  | Some (Bound (Local id) | Persistent (Local id)) -> Some id
  | _ -> None
;;

(* Whether [ident] (bound by a [let mut] in [scope_expr]) needs a heap [$Cell]
   instead of a plain JS [let] variable. *)
let mut_needs_cell (ident : Typed.Ident.t) (scope_expr : Typed.Expr.t) : bool =
  let rec pat_uses ~in_nested (p : Typed.Pattern.t) =
    match p.desc with
    | Dynamic_exception { tag; args; _ } ->
      let tag_hit =
        in_nested
        &&
        match tag with
        | Local (Bound (Local id) | Persistent (Local id))
        | Package_slot { pkg = Bound (Local id) | Persistent (Local id); _ } ->
          Typed.Ident.equal id ident
        | _ -> false
      in
      tag_hit || List.exists args ~f:(pat_uses ~in_nested)
    | Tuple ps | Array { items = ps; _ } | Construct (_, ps) | Error ps ->
      List.exists ps ~f:(pat_uses ~in_nested)
    | Deref inner | Poly_variant (_, Some inner) -> pat_uses ~in_nested inner
    | Record fields ->
      List.exists fields ~f:(fun (_, p) -> pat_uses ~in_nested p)
    | Poly_record { fields; _ } ->
      List.exists fields ~f:(fun (_, p) -> pat_uses ~in_nested p)
    | Or (p1, p2) -> pat_uses ~in_nested p1 || pat_uses ~in_nested p2
    | Any | Var _ | Lit _ | Poly_variant (_, None) -> false
  in
  let rec walk ~in_nested (e : Typed.Expr.t) =
    match e.desc with
    | Var ((Bound (Local id) | Persistent (Local id)), _) ->
      in_nested && Typed.Ident.equal id ident
    | Assign ((Bound (Local id) | Persistent (Local id)), _, rhs) ->
      (in_nested && Typed.Ident.equal id ident) || walk ~in_nested rhs
    | Addr place ->
      Option.equal Typed.Ident.equal (place_root_local place) (Some ident)
      || walk ~in_nested place
    | Store (place, rhs) ->
      Option.equal Typed.Ident.equal (place_root_local place) (Some ident)
      || walk ~in_nested place
      || walk ~in_nested rhs
    | Pack { slots; _ } ->
      List.exists slots ~f:(function
        | Typed.Expr.Pack_slot.Mut (Local id) -> Typed.Ident.equal id ident
        | Val e -> walk ~in_nested e
        | Mut (Package_slot { pkg; _ }) -> walk ~in_nested pkg
        | Mut (Toplevel _) -> false
        | Exn (Package_slot { pkg; _ }) -> walk ~in_nested pkg
        | Exn (Static _ | Local _) -> false)
    | Fun { body; _ } -> walk ~in_nested:true body
    | Let { args = _ :: _; body; in_; _ } ->
      walk ~in_nested:true body || walk ~in_nested in_
    | Coroutine { arg; body; reached; _ } ->
      List.mem reached ident ~equal:Typed.Ident.equal
      || pat_uses ~in_nested:true arg
      || walk ~in_nested:true body
    | Dynamic_exn_construct { source; args; _ } ->
      (match source with
       | Local (Bound (Local id) | Persistent (Local id))
         when in_nested && Typed.Ident.equal id ident -> true
       | Package_slot { pkg; _ } ->
         walk ~in_nested pkg || List.exists args ~f:(walk ~in_nested)
       | _ -> List.exists args ~f:(walk ~in_nested))
    | Match { scrutinee; cases; exception_cases } ->
      walk ~in_nested scrutinee
      || List.exists cases ~f:(fun (p, arm) ->
        pat_uses ~in_nested p || walk ~in_nested arm)
      || List.exists exception_cases ~f:(fun (p, arm) ->
        pat_uses ~in_nested p || walk ~in_nested arm)
    | Quote _ | Splice _ -> false
    | _ ->
      let found = ref false in
      Typed.Expr.iter_children e ~f:(fun _ sub ->
        if not !found then found := walk ~in_nested sub);
      !found
  in
  walk ~in_nested:false scope_expr
;;

(* Whether any of [params] is captured by a nested closure or coroutine inside
   [body]. Used to decide if a self-tail-call [while (true)] loop needs fresh
   per-iteration [const] copies of its parameters. *)
let any_param_captured (params : Typed.Ident.t list) (body : Typed.Expr.t)
  : bool
  =
  let param_set = Typed.Ident.Set.of_list params in
  let rec walk ~in_nested (e : Typed.Expr.t) =
    match e.desc with
    | Quote _ | Splice _ -> false
    | Fun { body; _ } -> walk ~in_nested:true body
    | Let { args = _ :: _; body; in_; _ } ->
      walk ~in_nested:true body || walk ~in_nested in_
    | Coroutine { body; reached; _ } ->
      List.exists reached ~f:(Set.mem param_set) || walk ~in_nested:true body
    | _ ->
      let hit = ref false in
      if in_nested
      then
        Typed.Expr.iter_own_refs e ~f:(function
          | Binder (Local id) when Set.mem param_set id -> hit := true
          | _ -> ());
      if not !hit
      then
        Typed.Expr.iter_children e ~f:(fun _ sub ->
          if not !hit then hit := walk ~in_nested sub);
      !hit
  in
  walk ~in_nested:false body
;;

let rec collect_app_spine (e : Typed.Expr.t) acc
  : Typed.Expr.t * Typed.Expr.t list
  =
  let u = unwrap_transparent e in
  match u.desc with
  | App (f, arg) -> collect_app_spine f (arg :: acc)
  | _ -> u, acc
;;

(* Whether [body] contains at least one direct saturated self-tail-call to
   [self_id] (of arity [arity]). *)
let has_self_tail_call
  ~(self_id : Typed.Binder.t)
  ~(arity : int)
  (body : Typed.Expr.t)
  : bool
  =
  let matches_head (h : Typed.Expr.t) =
    match h.desc with
    | Var ((Bound b | Persistent b), _) -> Typed.Binder.equal b self_id
    | Var (By_symbol tid, _) ->
      Typed.Binder.equal (Typed.Binder.Toplevel tid) self_id
    | _ -> false
  in
  let rec walk (e : Typed.Expr.t) =
    let e = unwrap_transparent e in
    match e.desc with
    | Marked (Nontail, _) -> false
    | App _ ->
      let head, args = collect_app_spine e [] in
      matches_head head && List.length args = arity
    | Let { in_; _ } | Let_mut { in_; _ } | Seq (_, in_) -> walk in_
    | Match { scrutinee = _; cases; exception_cases } ->
      List.exists cases ~f:(fun (_, arm) -> walk arm)
      || List.exists exception_cases ~f:(fun (_, arm) -> walk arm)
    | _ -> false
  in
  walk body
;;

let is_side_effect_free (e : Typed.Expr.t) : bool =
  let rec go (e : Typed.Expr.t) =
    let e = unwrap_transparent e in
    match e.desc with
    | Lit _ | Type _ | Offset _ | Quote _ -> true
    | Var ((Bound (Local _) | Persistent (Local _) | Prim _ | Intrinsic _), _)
      -> true
    | Tuple es -> List.for_all es ~f:go
    | Construct (c, es) ->
      (not (Typed.Constructor_ref.is_exception c)) && List.for_all es ~f:go
    | Record { fields; _ } -> List.for_all fields ~f:(fun (_, x) -> go x)
    | Poly_record fields -> List.for_all fields ~f:(fun (_, x) -> go x)
    | Poly_variant (_, None) -> true
    | Poly_variant (_, Some x) -> go x
    | Field (x, _) | Poly_field (x, _) -> go x
    | _ -> false
  in
  go e
;;

let is_pure_js_literal : Expr.t -> bool = function
  | Bigint _ | Int _ | Bool _ | String _ | Null | Undefined -> true
  | _ -> false
;;

let is_side_effect_free_js_expr : Expr.t -> bool = function
  | Bigint _ | Int _ | Bool _ | String _ | Null | Undefined | Ident _ -> true
  | _ -> false
;;

module Prim_emit = struct
  let emit_saturated (prim : Prim.t) (args : Expr.t list) : Expr.t =
    let call name xs = Expr.Call (Expr.Ident (Ident.of_string name), xs) in
    match Prim.kind prim, args with
    | Print_string, [ a ] -> call "$printString" [ a ]
    | Print_endline, [ a ] -> call "$printEndline" [ a ]
    | Print_int, [ a ] -> call "$printInt" [ a ]
    | Print_char, [ a ] -> call "$printChar" [ a ]
    | Prerr_string, [ a ] -> call "$prerrString" [ a ]
    | Prerr_endline, [ a ] -> call "$prerrEndline" [ a ]
    | Flush, [ _ ] -> call "$flush" []
    | Read_line, [ _ ] -> call "$readLine" []
    | Read_all_stdin, [ _ ] -> call "$readAllStdin" []
    | Read_file, [ a ] -> call "$readFile" [ a ]
    | Write_file, [ a; b ] -> call "$writeFile" [ a; b ]
    | Argv, [ _ ] -> call "$argv" []
    | Int_add, [ a; b ] -> call "$intAdd" [ a; b ]
    | Int_sub, [ a; b ] -> call "$intSub" [ a; b ]
    | Int_mul, [ a; b ] -> call "$intMul" [ a; b ]
    | Int_div, [ a; b ] -> call "$intDiv" [ a; b ]
    | Int_rem, [ a; b ] -> call "$intRem" [ a; b ]
    | Int_neg, [ a ] -> call "$intNeg" [ a ]
    | Int_equal, [ a; b ] -> Expr.Binop (Eq, a, b)
    | Int_compare, [ a; b ] -> call "$intCompare" [ a; b ]
    | Int_lt, [ a; b ] -> Expr.Binop (Lt, a, b)
    | Int_le, [ a; b ] -> Expr.Binop (Le, a, b)
    | Int_gt, [ a; b ] -> Expr.Binop (Gt, a, b)
    | Int_ge, [ a; b ] -> Expr.Binop (Ge, a, b)
    | Int_band, [ a; b ] -> call "$intBand" [ a; b ]
    | Int_bor, [ a; b ] -> call "$intBor" [ a; b ]
    | Int_bxor, [ a; b ] -> call "$intBxor" [ a; b ]
    | Int_bnot, [ a ] -> call "$intBnot" [ a ]
    | Int_ult, [ a; b ] -> call "$intUlt" [ a; b ]
    | Int_ule, [ a; b ] -> call "$intUle" [ a; b ]
    | Int_ugt, [ a; b ] -> call "$intUgt" [ a; b ]
    | Int_uge, [ a; b ] -> call "$intUge" [ a; b ]
    | Int_to_string, [ a ] -> call "$intToString" [ a ]
    | Int_of_string_exn, [ a ] -> call "$intOfStringExn" [ a ]
    | String_concat, [ a; b ] -> call "$strConcat" [ a; b ]
    | String_append, [ a; b ] -> call "$strAppend" [ a; b ]
    | String_length, [ a ] -> call "$strLength" [ a ]
    | String_get, [ a; b ] -> call "$strGet" [ a; b ]
    | String_sub, [ a; b; c ] -> call "$strSub" [ a; b; c ]
    | String_equal, [ a; b ] -> Expr.Binop (Eq, a, b)
    | String_compare, [ a; b ] -> call "$strCompare" [ a; b ]
    | Char_equal, [ a; b ] -> Expr.Binop (Eq, a, b)
    | Char_code, [ a ] -> call "$charCode" [ a ]
    | Char_of_code, [ a ] -> call "$charOfCode" [ a ]
    | Char_to_string, [ a ] -> call "$charToString" [ a ]
    | Bool_not, [ a ] -> Expr.Unop (Not, a)
    | Bool_equal, [ a; b ] -> Expr.Binop (Eq, a, b)
    | _, _ ->
      raise_s
        [%message
          "Stag_js.Emit: wrong arity for prim"
            (prim : Prim.t)
            (List.length args : int)]
  ;;

  let emit_curried (prim : Prim.t) ~(applied : Expr.t list) : Expr.t =
    let arity = Prim.arity prim in
    let remaining = arity - List.length applied in
    let params =
      List.init remaining ~f:(fun i -> Ident.of_string (sprintf "$p%d" i))
    in
    let all_args = applied @ List.map params ~f:(fun p -> Expr.Ident p) in
    let body = emit_saturated prim all_args in
    List.fold_right params ~init:body ~f:(fun p acc ->
      Expr.Arrow { params = [ p ]; body = Arrow_body.Expr acc })
  ;;
end

module Intrinsic_emit = struct
  let emit_saturated
    ~runtime_types
    ~(arg_tys : Type.ty list)
    (intr : Intrinsic.t)
    (args : Expr.t list)
    : Stmt.t list * Expr.t
    =
    let call name xs = [], Expr.Call (Expr.Ident (Ident.of_string name), xs) in
    match intr, args with
    | Raise, [ a ] -> call "$raise" [ a ]
    | Exit, [ a ] -> call "$exit" [ a ]
    | Ptr_make, [ a ] ->
      ( []
      , Expr.Call
          ( Expr.Ident (Ident.of_string "$ptr")
          , [ Expr.Call (Expr.Ident (Ident.of_string "$cell"), [ a ]) ] ) )
    | Box_make, [ a ] -> call "$box" [ a ]
    | Assume_global, [ a ] | Opaque_identity, [ a ] -> [], a
    | Array_length, [ a ] -> call "$arrLen" [ a ]
    | Array_capacity, [ a ] -> call "$arrCap" [ a ]
    | Array_get, [ a; b ] -> call "$arrGet" [ a; b ]
    | Array_set, [ a; b; c ] -> call "$arrSet" [ a; b; c ]
    | Array_make, [ a; b ] -> call "$arrMake" [ a; b ]
    | Array_push, [ a; b ] -> call "$arrPush" [ a; b ]
    | Array_pop, [ a ] -> call "$arrPop" [ a ]
    | Array_clear, [ a ] -> call "$arrClear" [ a ]
    | Array_copy, [ a ] -> call "$arrCopy" [ a ]
    | Int_lsl, [ a; b ] -> call "$intLsl" [ a; b ]
    | Int_lsr, [ a; b ] -> call "$intLsr" [ a; b ]
    | Int_asr, [ a; b ] -> call "$intAsr" [ a; b ]
    | Int_udiv, [ a; b ] -> call "$intUdiv" [ a; b ]
    | Int_urem, [ a; b ] -> call "$intUrem" [ a; b ]
    | Int_sdiv, [ a; b ] -> call "$intSdiv" [ a; b ]
    | Int_srem, [ a; b ] -> call "$intSrem" [ a; b ]
    | Raw_ptr_of_int, [ a ] | Raw_ptr_to_int, [ a ] -> [], a
    | Raw_ptr_is_null, [ a ] -> [], Expr.Binop (Eq, a, Expr.Bigint 0L)
    | Raw_ptr_equal, [ a; b ] -> [], Expr.Binop (Eq, a, b)
    | Raw_ptr_lt, [ a; b ] -> call "$intUlt" [ a; b ]
    | Raw_ptr_le, [ a; b ] -> call "$intUle" [ a; b ]
    | Raw_ptr_add, [ a; b ] -> call "$intAdd" [ a; b ]
    | Raw_ptr_sub, [ a; b ] -> call "$intSub" [ a; b ]
    | Offset_compose, [ a; b ] -> call "$offsetCompose" [ a; b ]
    | Coroutine_resume, [ a; b ] -> call "$coResumePtr" [ a; b ]
    | Layout_size_of, [ a ] ->
      (* Known here when the type is; otherwise the [Stag.Type.t] value carries
         its bytes ([emit_expr]'s [Type _]). *)
      (match arg_tys with
       | [ arg_ty ] ->
         (match Type_util.bytes_of_type_arg runtime_types arg_ty with
          | Some (Ok bytes) ->
            let pre =
              if is_side_effect_free_js_expr a then [] else [ Stmt.Expr a ]
            in
            pre, Expr.Bigint bytes
          | Some (Error _) | None -> [], Expr.Field (a, "$bytes"))
       | _ -> [], Expr.Field (a, "$bytes"))
    | ( ( Transmute
        | Raw_ptr_load_u8
        | Raw_ptr_store_u8
        | Raw_ptr_load_u16
        | Raw_ptr_store_u16
        | Raw_ptr_load_u32
        | Raw_ptr_store_u32
        | Raw_ptr_load_i64
        | Raw_ptr_store_i64
        | Raw_ptr_load_ptr
        | Raw_ptr_store_ptr
        | Raw_ptr_memcpy
        | Raw_ptr_memzero
        | Raw_ptr_static_buf
        | Run
        | Erase
        | Type_decl
        | Type_expr
        | Type_ref_name
        | Type_ref_path
        | Constructor_ref_name
        | Field_ref_name
        | Value_ref_name )
      , _ ) ->
      call
        "$runtimeError"
        [ Expr.String
            (sprintf
               "%s is not supported at runtime on the JS backend"
               (Intrinsic.public_name intr))
        ]
    | _, _ ->
      raise_s
        [%message
          "Stag_js.Emit: wrong arity for intrinsic"
            (intr : Intrinsic.t)
            (List.length args : int)]
  ;;

  let emit_curried ~runtime_types (intr : Intrinsic.t) ~(applied : Expr.t list)
    : Expr.t
    =
    let arity = Intrinsic.arity intr in
    let remaining = arity - List.length applied in
    let params =
      List.init remaining ~f:(fun i -> Ident.of_string (sprintf "$p%d" i))
    in
    let all_args = applied @ List.map params ~f:(fun p -> Expr.Ident p) in
    let pre, body = emit_saturated ~runtime_types ~arg_tys:[] intr all_args in
    let innermost_body =
      if List.is_empty pre
      then Arrow_body.Expr body
      else Arrow_body.Block (pre @ [ Stmt.Return (Some body) ])
    in
    match List.rev params with
    | [] -> body
    | last :: rest_rev ->
      let inner = Expr.Arrow { params = [ last ]; body = innermost_body } in
      List.fold rest_rev ~init:inner ~f:(fun acc p ->
        Expr.Arrow { params = [ p ]; body = Arrow_body.Expr acc })
  ;;
end

module Toplevel_info = struct
  type t =
    | Fn of
        { js_name : Ident.t
        ; arity : int
        ; top : Typed.Toplevel.t
        }
    | Js_extern_fn of
        { js_name : Ident.t
        ; symbol : string
        ; js_sig : Js_signature.t
        }
    | Js_extern_val of { symbol : string }
    | Prim_alias of
        { js_name : Ident.t
        ; prim : Prim.t
        }
    | Intrinsic_alias of
        { js_name : Ident.t
        ; intrinsic : Intrinsic.t
        }
    | Const_val of
        { js_name : Ident.t
        ; top : Typed.Toplevel.t
        }
    | Instances of
        { js_name : Ident.t
        ; top : Typed.Toplevel.t
        } (** A value that takes a dictionary ([Layout_needs]). *)
    | Lazy_val of
        { js_val : Ident.t
        ; js_state : Ident.t
        ; js_err : Ident.t
        ; js_force : Ident.t
        ; top : Typed.Toplevel.t
        }
    | Mut of
        { js_cell : Ident.t
        ; js_state : Ident.t
        ; js_err : Ident.t
        ; js_force : Ident.t
        ; top : Typed.Toplevel.t
        }
end

let curry_call (fn_expr : Expr.t) ~(arity : int) ~(applied : Expr.t list)
  : Expr.t
  =
  let remaining = arity - List.length applied in
  if remaining <= 0
  then Expr.Call (fn_expr, applied)
  else if arity = 1 && List.is_empty applied
  then fn_expr
  else (
    let params =
      List.init remaining ~f:(fun i -> Ident.of_string (sprintf "$p%d" i))
    in
    let all_args = applied @ List.map params ~f:(fun p -> Expr.Ident p) in
    let body =
      Expr.New
        ( Expr.Ident (Ident.of_string "$Bounce")
        , [ fn_expr; Expr.Array all_args ] )
    in
    List.fold_right params ~init:body ~f:(fun p acc ->
      Expr.Arrow { params = [ p ]; body = Arrow_body.Expr acc }))
;;

let rec wrap_stag_to_js ~depth (shape : Js_signature.Shape.t) (expr : Expr.t)
  : Expr.t
  =
  match shape with
  | Value -> expr
  | Fn { args; unit_arg; ret } ->
    let is_simple =
      List.for_all args ~f:(function
        | Js_signature.Shape.Value -> true
        | Fn _ -> false)
      &&
      match ret with
      | Value -> true
      | Fn _ -> false
    in
    if is_simple
    then
      Expr.Call
        ( Expr.Ident (Ident.of_string "$jsCallback")
        , [ expr; Expr.Int (List.length args); Expr.Bool unit_arg ] )
    else (
      let fn_param = Ident.of_string (sprintf "$cb_%d" depth) in
      let js_params =
        if unit_arg
        then []
        else
          List.mapi args ~f:(fun i _ ->
            Ident.of_string (sprintf "$c%d_%d" depth i))
      in
      let stag_args =
        if unit_arg
        then [ Expr.Undefined ]
        else
          List.map2_exn args js_params ~f:(fun arg_shape p ->
            wrap_js_to_stag ~depth:(depth + 1) arg_shape (Expr.Ident p))
      in
      let call_body =
        List.fold stag_args ~init:(Expr.Ident fn_param) ~f:(fun acc a ->
          Expr.Call
            (Expr.Ident (Ident.of_string "$run"), [ Expr.Call (acc, [ a ]) ]))
      in
      let wrapped_ret = wrap_stag_to_js ~depth:(depth + 1) ret call_body in
      Expr.Call
        ( Expr.Arrow
            { params = [ fn_param ]
            ; body =
                Arrow_body.Expr
                  (Expr.Arrow
                     { params = js_params; body = Arrow_body.Expr wrapped_ret })
            }
        , [ expr ] ))

and wrap_js_to_stag ~depth (shape : Js_signature.Shape.t) (expr : Expr.t)
  : Expr.t
  =
  match shape with
  | Value -> expr
  | Fn { args; unit_arg; ret } ->
    let fn_param = Ident.of_string (sprintf "$jf_%d" depth) in
    let stag_params =
      List.mapi args ~f:(fun i _ -> Ident.of_string (sprintf "$s%d_%d" depth i))
    in
    let call_args =
      if unit_arg
      then []
      else
        List.map2_exn args stag_params ~f:(fun arg_shape p ->
          wrap_stag_to_js ~depth:(depth + 1) arg_shape (Expr.Ident p))
    in
    let call_expr =
      wrap_js_to_stag
        ~depth:(depth + 1)
        ret
        (Expr.Call (Expr.Ident fn_param, call_args))
    in
    let curried =
      List.fold_right stag_params ~init:call_expr ~f:(fun p acc ->
        Expr.Arrow { params = [ p ]; body = Arrow_body.Expr acc })
    in
    Expr.Call
      ( Expr.Arrow { params = [ fn_param ]; body = Arrow_body.Expr curried }
      , [ expr ] )
;;

let emit_js_extern_call ~(symbol : string) ~(js_sig : Js_signature.t) args
  : Stmt.t list * Expr.t
  =
  let get_ext =
    Expr.Call (Expr.Ident (Ident.of_string "$getExt"), [ Expr.String symbol ])
  in
  if js_sig.arity = 0
  then [], get_ext
  else if js_sig.arity = 1 && js_sig.unit_arg
  then (
    let pre =
      match args with
      | [ v ] when not (is_side_effect_free_js_expr v) -> [ Stmt.Expr v ]
      | _ -> []
    in
    pre, Expr.Call (get_ext, []))
  else (
    let wrapped_args =
      List.map2_exn js_sig.arg_shapes args ~f:(fun shape arg ->
        wrap_stag_to_js ~depth:0 shape arg)
    in
    [], Expr.Call (get_ext, wrapped_args))
;;

let emit_js_extern_value ~(symbol : string) ~(kind : External_kind.t) ~applied
  : Expr.t Or_error.t
  =
  match kind with
  | C _ ->
    Or_error.errorf "C external %S is not supported by the JS backend" symbol
  | Js js_sig ->
    if js_sig.arity = 0
    then Ok (snd (emit_js_extern_call ~symbol ~js_sig []))
    else (
      let remaining = js_sig.arity - List.length applied in
      let params =
        List.init remaining ~f:(fun i -> Ident.of_string (sprintf "$p%d" i))
      in
      let all_args = applied @ List.map params ~f:(fun p -> Expr.Ident p) in
      let pre, body = emit_js_extern_call ~symbol ~js_sig all_args in
      let innermost_body =
        if List.is_empty pre
        then Arrow_body.Expr body
        else Arrow_body.Block (pre @ [ Stmt.Return (Some body) ])
      in
      match List.rev params with
      | [] -> Ok body
      | last :: rest_rev ->
        let inner = Expr.Arrow { params = [ last ]; body = innermost_body } in
        Ok
          (List.fold rest_rev ~init:inner ~f:(fun acc p ->
             Expr.Arrow { params = [ p ]; body = Arrow_body.Expr acc })))
;;

module Dest = struct
  type t =
    | Return
    | Assign of Ident.t
    | Drop
  [@@deriving equal]
end

module Self_tail = struct
  type t =
    { binder : Typed.Binder.t
    ; params : Ident.t list (** Its dictionary's, then its arguments'. *)
    ; current : Ident.t list
    (** What holds each of [params] in an iteration: it, or its iteration's
        copy. *)
    ; arity : int
    }
end

module Fn_ctx = struct
  type t =
    { scope : Mangle.Scope.t
    ; ident_map : Ident.t Typed.Ident.Map.t
    ; cell_idents : Typed.Ident.Set.t
    ; known_local_fns : (Ident.t * int) Typed.Ident.Map.t
    ; mutable_scope_idents : Typed.Ident.Set.t
    ; self_tail : Self_tail.t option
    ; tmp_counter : int ref
    ; sizes : (Js_size.Atom.t * Expr.t) list
    (** What the dictionaries of the enclosing binders hold ([Layout_needs]). *)
    }

  let fresh_tmp t prefix =
    let n = !(t.tmp_counter) in
    incr t.tmp_counter;
    Ident.of_string (sprintf "%s%d" prefix n)
  ;;
end

module Env = struct
  type t =
    { treewalk : Treewalk.t
    ; runtime_types : Runtime_types.t
    ; top_scope : Mangle.Scope.t
    ; toplevel_info : Toplevel_info.t Typed.Toplevel_ident.Table.t
    ; persistent_cells : Typed.Ident.Hash_set.t
    ; persistent_exn_tags : Typed.Ident.Hash_set.t
    ; mutable persistent : Persistent.t option
    ; extra_top_fns : Stmt.t Queue.t
    ; mutable co_counter : int
    ; expect_points : string Located.t Queue.t
    ; layout_needs : Layout_needs.t
    }
end

let get_persistent (env : Env.t) = Option.value_exn env.persistent

let reachability
  ~(program : Typed.Program.t)
  ~(eval_order : Typed.Toplevel_ident.t list)
  ~(expect_tests : Typed.Expr.t list)
  ~(treewalk : Treewalk.t)
  =
  let by_id = Typed.Toplevel_ident.Table.create () in
  List.iter program.sccs ~f:(fun scc ->
    List.iter scc.members ~f:(fun top ->
      Hashtbl.set by_id ~key:top.ident ~data:top));
  let reachable_tids = Typed.Toplevel_ident.Hash_set.create () in
  let reachable_order = Queue.create () in
  let tid_queue = Queue.create () in
  let persistent_seen = Typed.Ident.Hash_set.create () in
  let persistent_order = Queue.create () in
  let persistent_cells = Typed.Ident.Hash_set.create () in
  let persistent_exn_tags = Typed.Ident.Hash_set.create () in
  let visited_vals = ref [] in
  let enqueue_tid tid =
    if not (Hash_set.mem reachable_tids tid)
    then (
      Hash_set.add reachable_tids tid;
      Queue.enqueue reachable_order tid;
      Queue.enqueue tid_queue tid)
  in
  let rec enqueue_persistent ~is_cell ~is_exn_tag (id : Typed.Ident.t) =
    if is_cell then Hash_set.add persistent_cells id;
    if is_exn_tag then Hash_set.add persistent_exn_tags id;
    if not (Hash_set.mem persistent_seen id)
    then (
      Hash_set.add persistent_seen id;
      Queue.enqueue persistent_order id;
      match Treewalk.find treewalk ~ident:id with
      | Ok v -> scan_value v
      | Error _ -> ())
  and scan_value (v : Treewalk.Value.t) =
    match v with
    | Int _
    | Bool _
    | String _
    | Char _
    | Unit
    | Raw_ptr _
    | Offset _
    | Type _
    | Ref _
    | Code _
    | Sealed_expr _ -> ()
    | _ when List.exists !visited_vals ~f:(fun x -> phys_equal x v) -> ()
    | _ ->
      visited_vals := v :: !visited_vals;
      (match v with
       | Tuple vs | Construct (_, vs) | Dynamic_exn { args = vs; _ } ->
         List.iter vs ~f:scan_value
       | Box inner | Poly_variant (_, inner) -> scan_value inner
       | Record (_, arr) -> Array.iter arr ~f:scan_value
       | Poly_record map -> Map.iter map ~f:scan_value
       | Array buf ->
         (match Treewalk.Value.Array_buf.backing_array buf with
          | Some data -> Array.iter data ~f:scan_value
          | None ->
            let len = Treewalk.Value.Array_buf.length buf in
            for i = 0 to len - 1 do
              scan_value (Treewalk.Value.Array_buf.get_unchecked buf i)
            done)
       | Ptr { cell = Slot slot; _ } ->
         (match slot.value with
          | This inner -> scan_value inner
          | Null -> ())
       | Ptr { cell = Element { data; _ }; _ } -> Array.iter data ~f:scan_value
       | Package slots ->
         Array.iter slots ~f:(function
           | Treewalk.Value.Val inner -> scan_value inner
           | Mut slot ->
             (match slot.value with
              | This inner -> scan_value inner
              | Null -> ())
           | Exn _ -> ())
       | Function { body; env; _ } ->
         scan_expr body;
         Treewalk.Env.iter env ~f:(fun ~ident:_ ~value -> scan_value value)
       | Coroutine co ->
         List.iter (Suspension_plan.exprs co.plan) ~f:scan_expr;
         List.iter (Suspension_plan.bindings co.plan) ~f:(fun binding ->
           scan_expr binding.body);
         Treewalk.Env.iter co.env ~f:(fun ~ident:_ ~value -> scan_value value);
         (match co.state with
          | Suspended { live; _ } ->
            List.iter live ~f:(fun (_, slot) ->
              match slot.value with
              | This inner -> scan_value inner
              | Null -> ())
          | Start | Running | Done -> ())
       | Prim { applied; _ }
       | Intrinsic { applied; _ }
       | External { applied; _ } -> List.iter applied ~f:scan_value
       | Int _
       | Bool _
       | String _
       | Char _
       | Unit
       | Raw_ptr _
       | Offset _
       | Type _
       | Ref _
       | Code _
       | Sealed_expr _ -> ())
  and scan_var_ref ~is_cell ~is_exn_tag (vr : Typed.Var_ref.t) =
    match vr with
    | Bound (Toplevel tid) | Persistent (Toplevel tid) | By_symbol tid ->
      enqueue_tid tid
    | Persistent (Local id) -> enqueue_persistent ~is_cell ~is_exn_tag id
    | Bound (Local _) | Free _ | Prim _ | Intrinsic _ -> ()
  and scan_pat (p : Typed.Pattern.t) =
    match p.desc with
    | Dynamic_exception { tag; args; _ } ->
      (match tag with
       | Local vr -> scan_var_ref ~is_cell:false ~is_exn_tag:true vr
       | Package_slot { pkg; _ } ->
         scan_var_ref ~is_cell:false ~is_exn_tag:false pkg);
      List.iter args ~f:scan_pat
    | Tuple ps | Array { items = ps; _ } | Construct (_, ps) | Error ps ->
      List.iter ps ~f:scan_pat
    | Deref inner | Poly_variant (_, Some inner) -> scan_pat inner
    | Record fields -> List.iter fields ~f:(fun (_, p) -> scan_pat p)
    | Poly_record { fields; _ } ->
      List.iter fields ~f:(fun (_, p) -> scan_pat p)
    | Or (p1, p2) ->
      scan_pat p1;
      scan_pat p2
    | Any | Var _ | Lit _ | Poly_variant (_, None) -> ()
  and scan_expr (e : Typed.Expr.t) =
    match e.desc with
    | Quote _ | Splice _ -> ()
    | Toplevel_splice { expansion; _ } -> scan_expr expansion
    | Settled_splice s -> scan_expr (Typed.Expr.Settled_splice.settled_exn s)
    | Var (vr, _) -> scan_var_ref ~is_cell:false ~is_exn_tag:false vr
    | Assign (vr, _, rhs) ->
      scan_var_ref ~is_cell:true ~is_exn_tag:false vr;
      scan_expr rhs
    | Addr place ->
      (match place_root_var_ref place with
       | Some (Persistent (Local id)) ->
         enqueue_persistent ~is_cell:true ~is_exn_tag:false id
       | _ -> ());
      scan_expr place
    | Store (place, rhs) ->
      (match place_root_var_ref place with
       | Some (Persistent (Local id)) ->
         enqueue_persistent ~is_cell:true ~is_exn_tag:false id
       | _ -> ());
      scan_expr place;
      scan_expr rhs
    | Pack { slots; _ } ->
      List.iter slots ~f:(function
        | Typed.Expr.Pack_slot.Val v -> scan_expr v
        | Mut (Toplevel tid) -> enqueue_tid tid
        | Mut (Local id) ->
          if Option.is_some (Treewalk.find_slot treewalk ~ident:id)
          then enqueue_persistent ~is_cell:true ~is_exn_tag:false id
        | Mut (Package_slot { pkg; _ }) -> scan_expr pkg
        | Exn (Static _) -> ()
        | Exn (Local vr) -> scan_var_ref ~is_cell:false ~is_exn_tag:true vr
        | Exn (Package_slot { pkg; _ }) -> scan_expr pkg)
    | Dynamic_exn_construct { source; args; _ } ->
      (match source with
       | Static _ -> ()
       | Local vr -> scan_var_ref ~is_cell:false ~is_exn_tag:true vr
       | Package_slot { pkg; _ } -> scan_expr pkg);
      List.iter args ~f:scan_expr
    | Match { scrutinee; cases; exception_cases } ->
      scan_expr scrutinee;
      List.iter cases ~f:(fun (p, arm) ->
        scan_pat p;
        scan_expr arm);
      List.iter exception_cases ~f:(fun (p, arm) ->
        scan_pat p;
        scan_expr arm)
    | Coroutine { arg; _ } ->
      scan_pat arg;
      Typed.Expr.iter_children e ~f:(fun _ sub -> scan_expr sub)
    | _ -> Typed.Expr.iter_children e ~f:(fun _ sub -> scan_expr sub)
  in
  List.iter eval_order ~f:enqueue_tid;
  List.iter expect_tests ~f:scan_expr;
  while not (Queue.is_empty tid_queue) do
    let tid = Queue.dequeue_exn tid_queue in
    match Hashtbl.find by_id tid with
    | Some top -> scan_expr top.body
    | None -> ()
  done;
  ( by_id
  , Queue.to_list reachable_order
  , Queue.to_list persistent_order
  , persistent_cells
  , persistent_exn_tags )
;;

let cant_size ~(loc : Loc.t) ~ty error =
  Or_error.error_s
    [%message
      "Stag.Layout.size_of: the JavaScript backend can't size this type"
        ~loc:(Loc.to_string loc : string)
        ~ty:(Type.to_string_hum ty : string)
        (error : Error.t)]
;;

let atom_expr (ctx : Fn_ctx.t) ~loc ~ty atom =
  match List.Assoc.find ctx.sizes atom ~equal:Js_size.Atom.equal with
  | Some expr -> Ok expr
  | None ->
    cant_size
      ~loc
      ~ty
      (Error.create_s [%message "no instance fixes it" (atom : Js_size.Atom.t)])
;;

let rec render_size ctx ~loc ~ty (size : Js_size.Size.t) : Expr.t Or_error.t =
  let open Or_error.Let_syntax in
  let all sizes =
    List.map sizes ~f:(render_size ctx ~loc ~ty) |> Or_error.all
  in
  match size with
  | Const bytes -> Ok (Expr.Bigint (Int64.of_int bytes))
  | Atom atom -> atom_expr ctx ~loc ~ty atom
  | Sum sizes ->
    let%map exprs = all sizes in
    List.reduce_exn exprs ~f:(fun a b -> Expr.Binop (Add, a, b))
  | Max sizes ->
    let%map exprs = all sizes in
    Expr.Call (Expr.Ident (Ident.of_string "$sizeMax"), exprs)
  | If_present (var, size) ->
    let%map present = atom_expr ctx ~loc ~ty (Present var)
    and size = render_size ctx ~loc ~ty size in
    Expr.Ternary (present, size, Expr.Bigint 0L)
;;

(* The size of a value of [ty]: fixed, or computed from the dictionaries of the
   enclosing binders. *)
let size_expr (env : Env.t) (ctx : Fn_ctx.t) ~(loc : Loc.t) (ty : Type.ty)
  : Expr.t Or_error.t
  =
  match Layout_needs.size env.layout_needs ty with
  | Ok size -> render_size ctx ~loc ~ty size
  | Error error -> cant_size ~loc ~ty error
;;

(* The dictionary [binder] takes at the reference [at] to it. *)
let dicts_at (env : Env.t) (ctx : Fn_ctx.t) binder ~(at : Typed.Expr.t) =
  let loc = at.loc
  and ty = at.ty in
  match Layout_needs.at_reference env.layout_needs binder ~instance:ty with
  | Error error -> cant_size ~loc ~ty error
  | Ok values ->
    List.map values ~f:(fun (value : Layout_needs.Value.t) ->
      match value with
      | Size size -> render_size ctx ~loc ~ty size
      | Present present -> Ok (Expr.Bool present)
      | Atom atom -> atom_expr ctx ~loc ~ty atom)
    |> Or_error.all
;;

(* [binder]'s dictionary parameters, fresh in [scope], and [ctx] with them. *)
let bind_dicts (env : Env.t) (ctx : Fn_ctx.t) ~scope binder =
  let atoms = Layout_needs.dictionary env.layout_needs binder in
  let params =
    List.map atoms ~f:(fun _ -> Mangle.Scope.fresh_ident scope "size")
  in
  ( params
  , { ctx with
      sizes =
        List.map2_exn atoms params ~f:(fun atom p -> atom, Expr.Ident p)
        @ ctx.sizes
    } )
;;

let rec emit_expr (env : Env.t) (ctx : Fn_ctx.t) (expr : Typed.Expr.t)
  : (Stmt.t list * Expr.t) Or_error.t
  =
  let expr = unwrap_transparent expr in
  let expr = Option.value (Typed.Expr.bind_held_instances expr) ~default:expr in
  match expr.desc with
  | Lit (Int n) -> Ok ([], Expr.Bigint n)
  | Lit (Bool b) -> Ok ([], Expr.Bool b)
  | Lit (String s) -> Ok ([], Expr.String s)
  | Lit (Char c) -> Ok ([], Expr.Int (Char.to_int c))
  | Lit Unit -> Ok ([], Expr.Undefined)
  | Var (vr, _) -> resolve_var_ref ~at:expr env ctx vr
  | Marked (Nontail, inner) -> emit_expr env ctx inner
  | Tuple es ->
    let%map pre, vs = emit_expr_list env ctx es in
    pre, Expr.Array vs
  | Array es ->
    let%map pre, vs = emit_expr_list env ctx es in
    pre, Expr.Call (Expr.Ident (Ident.of_string "$arrLit"), [ Expr.Array vs ])
  | Index (arr, idx) ->
    let%map pre, vs = emit_expr_list env ctx [ arr; idx ] in
    pre, Expr.Call (Expr.Ident (Ident.of_string "$arrGet"), vs)
  | Index_set (arr, idx, v) ->
    let%map pre, vs = emit_expr_list env ctx [ arr; idx; v ] in
    ( pre
      @ [ Stmt.Expr (Expr.Call (Expr.Ident (Ident.of_string "$arrSet"), vs)) ]
    , Expr.Undefined )
  | Deref p ->
    let%map pre, pv = emit_expr env ctx p in
    pre, Expr.Call (Expr.Ident (Ident.of_string "$deref"), [ pv ])
  | Addr place ->
    (match Type.of_box (Type.canonical_ty expr.ty) with
     | Some _ ->
       let%map pre, v = emit_expr env ctx place in
       pre, Expr.Call (Expr.Ident (Ident.of_string "$box"), [ v ])
     | None -> emit_place env ctx place)
  | Offset path_expr ->
    let rec steps (e : Typed.Expr.t) acc =
      let e = unwrap_transparent e in
      match e.desc with
      | Field (inner, f) -> steps inner (Expr.String (field_name f) :: acc)
      | Poly_field (inner, label) -> steps inner (Expr.String label :: acc)
      | Offset_base -> Ok acc
      | _ ->
        Or_error.error_s
          [%message
            "Stag_js.Emit: unexpected node in Offset" (e : Typed.Expr.t)]
    in
    let%map ks = steps path_expr [] in
    [], Expr.Array ks
  | Offset_base -> Or_error.error_string "Stag_js.Emit: bare Offset_base"
  | At_offset (p, off) ->
    let%map pre, vs = emit_expr_list env ctx [ p; off ] in
    pre, Expr.Call (Expr.Ident (Ident.of_string "$atOffset"), vs)
  | Store (target, value) ->
    let%bind pre_p, pl = emit_place env ctx target in
    let pl_id = Fn_ctx.fresh_tmp ctx "$pl" in
    let%map pre_v, v = emit_expr env ctx value in
    ( pre_p
      @ [ Stmt.Const (pl_id, pl) ]
      @ pre_v
      @ [ Stmt.Expr
            (Expr.Call
               (Expr.Ident (Ident.of_string "$store"), [ Expr.Ident pl_id; v ]))
        ]
    , Expr.Undefined )
  | Construct (ctor, args) ->
    let%map pre, vs = emit_expr_list env ctx args in
    if Typed.Constructor_ref.is_exception ctor
    then (
      let tag = static_exn_tag_expr ctor.name in
      ( pre
      , Expr.Call
          (Expr.Ident (Ident.of_string "$makeExn"), [ tag; Expr.Array vs ]) ))
    else (
      let props =
        ("$tag", Expr.String ctor.name.name)
        :: List.mapi vs ~f:(fun i v -> sprintf "_%d" i, v)
      in
      pre, Expr.Object props)
  | Record { record = _; fields } ->
    let%map pre, vs = emit_expr_list env ctx (List.map fields ~f:snd) in
    let props = List.map2_exn fields vs ~f:(fun (f, _) v -> field_name f, v) in
    pre, Expr.Object props
  | Field (e, f) ->
    let%map pre, v = emit_expr env ctx e in
    pre, Expr.Field (v, field_name f)
  | Record_update { record = _; expr = base; fields } ->
    let%map pre, vs = emit_expr_list env ctx (base :: List.map fields ~f:snd) in
    let base_v, field_vs =
      match vs with
      | b :: rest -> b, rest
      | [] -> assert false
    in
    let props =
      List.map2_exn fields field_vs ~f:(fun (f, _) v -> field_name f, v)
    in
    pre, Expr.Object_spread (base_v, props)
  | Poly_record fields ->
    if List.is_empty fields
    then
      Ok
        ( []
        , Expr.Call
            ( Expr.Field (Expr.Ident (Ident.of_string "Object"), "create")
            , [ Expr.Null ] ) )
    else (
      let%map pre, vs = emit_expr_list env ctx (List.map fields ~f:snd) in
      let props = List.map2_exn fields vs ~f:(fun (k, _) v -> k, v) in
      ( pre
      , Expr.Call
          (Expr.Ident (Ident.of_string "$polyObj"), [ Expr.Object props ]) ))
  | Poly_field (e, label) ->
    let%map pre, v = emit_expr env ctx e in
    pre, Expr.Field (v, label)
  | Poly_extend (fields, base) ->
    (* Fields are evaluated BEFORE base! *)
    let%map pre, vs =
      emit_expr_list env ctx (List.map fields ~f:snd @ [ base ])
    in
    let n = List.length fields in
    let field_vs = List.take vs n in
    let base_v = List.last_exn vs in
    let props = List.map2_exn fields field_vs ~f:(fun (k, _) v -> k, v) in
    ( pre
    , Expr.Call
        ( Expr.Ident (Ident.of_string "$polyExtend")
        , [ Expr.Object props; base_v ] ) )
  | Poly_restrict (e, label) ->
    let%map pre, v = emit_expr env ctx e in
    ( pre
    , Expr.Call
        (Expr.Ident (Ident.of_string "$polyRestrict"), [ v; Expr.String label ])
    )
  | Poly_update (base, updates) ->
    (* Base is evaluated BEFORE updates! *)
    let%map pre, vs =
      emit_expr_list env ctx (base :: List.map updates ~f:snd)
    in
    let base_v, upd_vs =
      match vs with
      | b :: rest -> b, rest
      | [] -> assert false
    in
    let props = List.map2_exn updates upd_vs ~f:(fun (k, _) v -> k, v) in
    ( pre
    , Expr.Call
        ( Expr.Ident (Ident.of_string "$polyUpdate")
        , [ base_v; Expr.Object props ] ) )
  | Poly_variant (tag, None) ->
    Ok ([], Expr.Object [ "$poly", Expr.String tag; "$v", Expr.Undefined ])
  | Poly_variant (tag, Some e) ->
    let%map pre, v = emit_expr env ctx e in
    pre, Expr.Object [ "$poly", Expr.String tag; "$v", v ]
  | Pack { slots; slot_kinds = _ } ->
    let%map pre_lists, slot_exprs =
      List.map slots ~f:(fun slot ->
        match slot with
        | Typed.Expr.Pack_slot.Val e -> emit_expr env ctx e
        | Mut (Local id) ->
          (match Map.find ctx.ident_map id with
           | Some js_id -> Ok ([], Expr.Ident js_id)
           | None ->
             let%map lifted = lift_persistent env id in
             [], Expr.Ident lifted.js_ident)
        | Mut (Toplevel tid) ->
          (match Hashtbl.find env.toplevel_info tid with
           | Some (Mut { js_force; _ }) ->
             Ok ([], Expr.Call (Expr.Ident js_force, []))
           | _ ->
             Or_error.error_s
               [%message
                 "Stag_js.Emit: expected Mut toplevel in Pack"
                   (tid : Typed.Toplevel_ident.t)])
        | Mut (Package_slot { pkg; index; _ }) ->
          let%map pre, p = emit_expr env ctx pkg in
          pre, Expr.Index (p, Expr.Int index)
        | Exn (Static cn) -> Ok ([], static_exn_tag_expr cn)
        | Exn (Local vr) -> resolve_var_ref env ctx vr
        | Exn (Package_slot { pkg; index; _ }) ->
          let%map pre, p = emit_expr env ctx pkg in
          pre, Expr.Index (p, Expr.Int index))
      |> Or_error.all
      >>| List.unzip
    in
    (* Ensure left-to-right evaluation of pack slots when later slots have side
       effects. *)
    let pre = Queue.create () in
    let final_exprs =
      List.map2_exn pre_lists slot_exprs ~f:(fun p e ->
        List.iter p ~f:(Queue.enqueue pre);
        if is_pure_js_literal e
        then e
        else (
          let tmp = Fn_ctx.fresh_tmp ctx "$pk" in
          Queue.enqueue pre (Stmt.Const (tmp, e));
          Expr.Ident tmp))
    in
    Queue.to_list pre, Expr.Array final_exprs
  | Package_get { pkg; index; _ } ->
    let%map pre, p = emit_expr env ctx pkg in
    pre, Expr.Index (p, Expr.Int index)
  | Package_get_mut { pkg; index; _ } ->
    let%map pre, p = emit_expr env ctx pkg in
    pre, Expr.Field (Expr.Index (p, Expr.Int index), "$v")
  | Package_set_mut { pkg; index; value; _ } ->
    let%map pre, vs = emit_expr_list env ctx [ pkg; value ] in
    (match vs with
     | [ p; v ] ->
       ( pre
         @ [ Stmt.Assign (Expr.Field (Expr.Index (p, Expr.Int index), "$v"), v)
           ]
       , Expr.Undefined )
     | _ -> assert false)
  | Package_addr { pkg; index; slot_kinds; _ } ->
    let%map pre, p = emit_expr env ctx pkg in
    let slot_expr = Expr.Index (p, Expr.Int index) in
    let ptr_expr =
      match List.nth slot_kinds index with
      | Some { kind = Val _ | Unsized_val _; _ } ->
        Expr.Call
          ( Expr.Ident (Ident.of_string "$ptr")
          , [ Expr.Call (Expr.Ident (Ident.of_string "$cell"), [ slot_expr ]) ]
          )
      | Some { kind = Mut _ | Unsized_mut _; _ } ->
        Expr.Call (Expr.Ident (Ident.of_string "$ptr"), [ slot_expr ])
      | Some { kind = Exn; _ } | None ->
        Expr.Call
          ( Expr.Ident (Ident.of_string "$runtimeError")
          , [ Expr.String "Package_addr: slot is not a value or mutable" ] )
    in
    pre, ptr_expr
  | Package_addr_mut { pkg; index; _ } ->
    let%map pre, p = emit_expr env ctx pkg in
    ( pre
    , Expr.Call
        (Expr.Ident (Ident.of_string "$ptr"), [ Expr.Index (p, Expr.Int index) ])
    )
  | Fresh_exn { name } ->
    Ok
      ( []
      , Expr.Call
          ( Expr.Ident (Ident.of_string "$freshExn")
          , [ Expr.String (Canonical_name.to_string_hum name) ] ) )
  | Dynamic_exn_construct { source; args; _ } ->
    let%bind pre_tag, tag_expr =
      match source with
      | Static cn -> Ok ([], static_exn_tag_expr cn)
      | Local vr -> resolve_var_ref env ctx vr
      | Package_slot { pkg; index; _ } ->
        let%map pre, p = emit_expr env ctx pkg in
        pre, Expr.Index (p, Expr.Int index)
    in
    let tag_stmts, tag_expr =
      if List.is_empty args || is_pure_js_literal tag_expr
      then pre_tag, tag_expr
      else (
        let tmp = Fn_ctx.fresh_tmp ctx "$tag" in
        pre_tag @ [ Stmt.Const (tmp, tag_expr) ], Expr.Ident tmp)
    in
    let%map pre_args, arg_vs = emit_expr_list env ctx args in
    ( tag_stmts @ pre_args
    , Expr.Call
        ( Expr.Ident (Ident.of_string "$makeExn")
        , [ tag_expr; Expr.Array arg_vs ] ) )
  | Fun { args; body; _ } ->
    let args = Nonempty_list.to_list args in
    let snap_stmts, inner_ctx = snapshot_mutable_scope ctx ~bound:args body in
    let%map fn_expr = emit_closure_expr env inner_ctx ~args ~body in
    snap_stmts, fn_expr
  | Coroutine { id; arg; body; unboxed_closure; reached; instances; held; _ } ->
    let instances = Typed.Expr.Instance_slot.held_idents_exn instances held in
    let plan =
      Suspension_plan.create
        ~id
        ~arg
        ~body
        ~reached
        ~instances
        ~unboxed_closure
        ~stamps:(Treewalk.stamps env.treewalk)
        ~level:0
    in
    let cap_ids = Suspension_plan.captures plan in
    let cap_cell_set = ref Typed.Ident.Set.empty in
    let%bind cap_pre_lists, cap_exprs =
      List.map cap_ids ~f:(fun cap_id ->
        match Map.find ctx.ident_map cap_id with
        | Some js_id ->
          if Set.mem ctx.cell_idents cap_id
          then (
            cap_cell_set := Set.add !cap_cell_set cap_id;
            Ok ([], Expr.Ident js_id))
          else if not
                    (List.is_empty
                       (Layout_needs.dictionary
                          env.layout_needs
                          (Typed.Binder.Local cap_id)))
          then
            (* Each use in the coroutine applies its dictionary. *)
            Ok ([], Expr.Ident js_id)
          else resolve_var_ref env ctx (Bound (Local cap_id))
        | None ->
          let%map lifted = lift_persistent env cap_id in
          if lifted.is_cell then cap_cell_set := Set.add !cap_cell_set cap_id;
          [], Expr.Ident lifted.js_ident)
      |> Or_error.all
      >>| List.unzip
    in
    let%map step_name, step_stmts =
      compile_coroutine_plan
        ~outer:ctx
        env
        ~capture_is_cell:(Set.mem !cap_cell_set)
        plan
    in
    ( List.concat cap_pre_lists @ step_stmts
    , Expr.Object
        [ "$step", Expr.Ident step_name
        ; "$state", Expr.Int 0
        ; "$cap", Expr.Array cap_exprs
        ; "$live", Expr.Null
        ] )
  | Coroutine_frame { op; frame; captures; live } ->
    let%bind pre_fr, fr_expr = emit_expr env ctx frame in
    let fr_id = Fn_ctx.fresh_tmp ctx "$fr" in
    let emit_opt = function
      | None -> Ok ([], Expr.Null)
      | Some e -> emit_expr env ctx e
    in
    let%bind cap_pres, cap_exprs =
      List.map captures ~f:emit_opt |> Or_error.all >>| List.unzip
    in
    let%map live_pres, live_exprs =
      List.map live ~f:(fun row ->
        let%map ps, es =
          List.map row ~f:emit_opt |> Or_error.all >>| List.unzip
        in
        List.concat ps, Expr.Array es)
      |> Or_error.all
      >>| List.unzip
    in
    let helper =
      match op with
      | Copy -> "$coCopy"
      | Free -> "$coFree"
    in
    let call_expr =
      Expr.Call
        ( Expr.Ident (Ident.of_string helper)
        , [ Expr.Ident fr_id; Expr.Array cap_exprs; Expr.Array live_exprs ] )
    in
    let pre =
      pre_fr
      @ [ Stmt.Const (fr_id, fr_expr) ]
      @ List.concat cap_pres
      @ List.concat live_pres
    in
    (match op with
     | Copy -> pre, call_expr
     | Free -> pre @ [ Stmt.Expr call_expr ], Expr.Undefined)
  | External { symbol; kind } ->
    let%map v = emit_js_extern_value ~symbol ~kind ~applied:[] in
    [], v
  | Type _ ->
    (match Type_util.type_value_target env.runtime_types expr.ty with
     | Some ty ->
       let%map size = size_expr env ctx ~loc:expr.loc ty in
       [], Expr.Object [ "$type", Expr.Bool true; "$bytes", size ]
     | None ->
       Or_error.error_s
         [%message
           "Stag_js.Emit: a type value not of type Stag.Type.t"
             ~loc:(Loc.to_string expr.loc : string)
             ~ty:(Type.to_string_hum expr.ty : string)])
  | Quote _ | Splice _ -> Ok ([], Expr.Object [ "$meta", Expr.Bool true ])
  | Error _ ->
    Ok
      ( [ Stmt.Expr
            (Expr.Call
               ( Expr.Ident (Ident.of_string "$reachedError")
               , [ Expr.String (Loc.to_string expr.loc) ] ))
        ]
      , Expr.Undefined )
  | Expect expected ->
    let index = Queue.length env.expect_points in
    Queue.enqueue env.expect_points expected;
    Ok
      ( [ Stmt.Expr
            (Expr.Call
               ( Expr.Ident (Ident.of_string "$testMarker")
               , [ Expr.String (sprintf "expect %d" index) ] ))
        ]
      , Expr.Undefined )
  | Yield _ | Yield_from _ ->
    Or_error.error_s
      [%message
        "Stag_js.Emit: Yield/Yield_from outside coroutine plan"
          ~loc:(expr.loc : Loc.t)]
  | App _ -> emit_app_expr env ctx expr
  | Assign _ | Let _ | Let_mut _ | Seq _ | Match _ ->
    let res_id = Fn_ctx.fresh_tmp ctx "$v" in
    let%map stmts = emit_stmt env ctx ~dest:(Dest.Assign res_id) expr in
    Stmt.Let (res_id, None) :: stmts, Expr.Ident res_id
  | Annotated _
  | Marked _
  | In_viewpoint _
  | Toplevel_splice _
  | Settled_splice _ -> assert false

and emit_expr_list env ctx (exprs : Typed.Expr.t list)
  : (Stmt.t list * Expr.t list) Or_error.t
  =
  match exprs with
  | [] -> Ok ([], [])
  | [ e ] ->
    let%map pre, v = emit_expr env ctx e in
    pre, [ v ]
  | _ ->
    let n = List.length exprs in
    let arr = Array.of_list exprs in
    let suffix_pure = Array.create ~len:n true in
    for i = n - 2 downto 0 do
      suffix_pure.(i) <- suffix_pure.(i + 1) && is_side_effect_free arr.(i + 1)
    done;
    let pre = Queue.create () in
    let%map vs =
      List.mapi exprs ~f:(fun i e ->
        let%map p, v = emit_expr env ctx e in
        List.iter p ~f:(Queue.enqueue pre);
        if suffix_pure.(i) || is_pure_js_literal v
        then v
        else (
          let tmp = Fn_ctx.fresh_tmp ctx "$a" in
          Queue.enqueue pre (Stmt.Const (tmp, v));
          Expr.Ident tmp))
      |> Or_error.all
    in
    Queue.to_list pre, vs

and emit_place env ctx (place : Typed.Expr.t)
  : (Stmt.t list * Expr.t) Or_error.t
  =
  let rec peel_fields (e : Typed.Expr.t) acc =
    let e = unwrap_transparent e in
    match e.desc with
    | Field (inner, f) -> peel_fields inner (Expr.String (field_name f) :: acc)
    | Poly_field (inner, label) -> peel_fields inner (Expr.String label :: acc)
    | _ -> e, acc
  in
  let base, fields = peel_fields place [] in
  let%map pre, base_ptr =
    match base.desc with
    | Deref p ->
      let%map pre, pv = emit_expr env ctx p in
      let ptr_expr =
        match Type.of_box (Type.canonical_ty p.ty) with
        | Some _ ->
          Expr.Call
            ( Expr.Ident (Ident.of_string "$ptr")
            , [ Expr.Call
                  ( Expr.Ident (Ident.of_string "$cell")
                  , [ Expr.Field (pv, "$box") ] )
              ] )
        | None -> Expr.Call (Expr.Ident (Ident.of_string "$derefPlace"), [ pv ])
      in
      pre, ptr_expr
    | Index (arr, idx) ->
      let%map pre, vs = emit_expr_list env ctx [ arr; idx ] in
      pre, Expr.Call (Expr.Ident (Ident.of_string "$arrElemPtr"), vs)
    | Var (Bound (Local id), _) ->
      if Set.mem ctx.cell_idents id
      then (
        match Map.find ctx.ident_map id with
        | Some js_id ->
          Ok
            ( []
            , Expr.Call
                (Expr.Ident (Ident.of_string "$ptr"), [ Expr.Ident js_id ]) )
        | None ->
          Or_error.error_s
            [%message
              "Stag_js.Emit: unbound local in Addr" (id : Typed.Ident.t)])
      else (
        let%map pre, v = resolve_var_ref ~at:base env ctx (Bound (Local id)) in
        ( pre
        , Expr.Call
            ( Expr.Ident (Ident.of_string "$ptr")
            , [ Expr.Call (Expr.Ident (Ident.of_string "$cell"), [ v ]) ] ) ))
    | Var (Persistent (Local id), _) ->
      let%map lifted = lift_persistent env id in
      if lifted.is_cell
      then
        ( []
        , Expr.Call
            (Expr.Ident (Ident.of_string "$ptr"), [ Expr.Ident lifted.js_ident ])
        )
      else
        ( []
        , Expr.Call
            ( Expr.Ident (Ident.of_string "$ptr")
            , [ Expr.Call
                  ( Expr.Ident (Ident.of_string "$cell")
                  , [ Expr.Ident lifted.js_ident ] )
              ] ) )
    | Var ((Bound (Toplevel tid) | Persistent (Toplevel tid) | By_symbol tid), _)
      ->
      (match Hashtbl.find env.toplevel_info tid with
       | Some (Mut { js_force; _ }) ->
         Ok
           ( []
           , Expr.Call
               ( Expr.Ident (Ident.of_string "$ptr")
               , [ Expr.Call (Expr.Ident js_force, []) ] ) )
       | Some _ ->
         let%map pre, v = resolve_var_ref ~at:base env ctx (By_symbol tid) in
         ( pre
         , Expr.Call
             ( Expr.Ident (Ident.of_string "$ptr")
             , [ Expr.Call (Expr.Ident (Ident.of_string "$cell"), [ v ]) ] ) )
       | None ->
         Or_error.error_s
           [%message
             "Stag_js.Emit: unknown toplevel in Addr"
               (tid : Typed.Toplevel_ident.t)])
    | Package_get_mut { pkg; index; _ } ->
      let%map pre, p = emit_expr env ctx pkg in
      ( pre
      , Expr.Call
          ( Expr.Ident (Ident.of_string "$ptr")
          , [ Expr.Index (p, Expr.Int index) ] ) )
    | _ ->
      Or_error.error_s
        [%message
          "Stag_js.Emit: unsupported place expression" (base : Typed.Expr.t)]
  in
  if List.is_empty fields
  then pre, base_ptr
  else
    ( pre
    , Expr.Call
        ( Expr.Ident (Ident.of_string "$atOffset")
        , [ base_ptr; Expr.Array fields ] ) )

and lift_persistent env (id : Typed.Ident.t) : Persistent.Lifted.t Or_error.t =
  Persistent.lift_ident
    (get_persistent env)
    ~is_cell:(Hash_set.mem env.persistent_cells id)
    ~is_exn_tag:(Hash_set.mem env.persistent_exn_tags id)
    id

(* [binder]'s value at the reference [at]: its definition [raw] applied to its
   dictionary, if it takes one. *)
and with_dicts env ctx binder ~raw ~at =
  match at with
  | None ->
    Or_error.error_s
      [%message
        "Stag_js.Emit: a reference to code that takes sizes, at no type"
          (binder : Typed.Binder.t)]
  | Some at ->
    let%map dicts = dicts_at env ctx binder ~at in
    (match Layout_needs.arity env.Env.layout_needs binder with
     | 0 -> Expr.Call (raw, dicts)
     | arity -> curry_call raw ~arity:(List.length dicts + arity) ~applied:dicts)

(* A reference to a binder that takes a dictionary applies it, however the
   binder is held. *)
and resolve_var_ref ?at env (ctx : Fn_ctx.t) (vr : Typed.Var_ref.t)
  : (Stmt.t list * Expr.t) Or_error.t
  =
  let binder : Typed.Binder.t option =
    match vr with
    | Bound binder | Persistent binder -> Some binder
    | By_symbol tid -> Some (Toplevel tid)
    | Free _ | Prim _ | Intrinsic _ -> None
  in
  match binder with
  | Some binder
    when not
           (List.is_empty (Layout_needs.dictionary env.Env.layout_needs binder))
    ->
    let%bind pre, raw = resolve_dictionary_fn env ctx vr in
    let%map v = with_dicts env ctx binder ~raw ~at in
    pre, v
  | Some _ | None -> resolve_plain_var_ref env ctx vr

(* The definition of a binder that takes a dictionary: a function of it. *)
and resolve_dictionary_fn env (ctx : Fn_ctx.t) (vr : Typed.Var_ref.t)
  : (Stmt.t list * Expr.t) Or_error.t
  =
  let missing () =
    Or_error.error_s
      [%message
        "Stag_js.Emit: code that takes sizes, not emitted as a function of them"
          (vr : Typed.Var_ref.t)]
  in
  match vr with
  | Bound (Local id) | Persistent (Local id) ->
    (match Map.find ctx.ident_map id with
     | Some js_id -> Ok ([], Expr.Ident js_id)
     | None ->
       (match vr with
        | Persistent _ ->
          let%map lifted = lift_persistent env id in
          [], Expr.Ident lifted.js_ident
        | _ -> missing ()))
  | Bound (Toplevel tid) | Persistent (Toplevel tid) | By_symbol tid ->
    (match Hashtbl.find env.toplevel_info tid with
     | Some (Fn { js_name; _ } | Instances { js_name; _ }) ->
       Ok ([], Expr.Ident js_name)
     | _ -> missing ())
  | Free _ | Prim _ | Intrinsic _ -> missing ()

and resolve_plain_var_ref env (ctx : Fn_ctx.t) (vr : Typed.Var_ref.t)
  : (Stmt.t list * Expr.t) Or_error.t
  =
  match vr with
  | Bound (Local id) ->
    (match Map.find ctx.known_local_fns id with
     | Some (js_id, arity) ->
       Ok ([], curry_call (Expr.Ident js_id) ~arity ~applied:[])
     | None ->
       (match Map.find ctx.ident_map id with
        | Some js_id ->
          if Set.mem ctx.cell_idents id
          then Ok ([], Expr.Field (Expr.Ident js_id, "$v"))
          else Ok ([], Expr.Ident js_id)
        | None ->
          Or_error.error_s
            [%message "Stag_js.Emit: unbound local ident" (id : Typed.Ident.t)]))
  | Persistent (Local id) ->
    (match Map.find ctx.ident_map id with
     | Some js_id ->
       if Set.mem ctx.cell_idents id
       then Ok ([], Expr.Field (Expr.Ident js_id, "$v"))
       else Ok ([], Expr.Ident js_id)
     | None ->
       let%map lifted = lift_persistent env id in
       if lifted.is_cell
       then [], Expr.Field (Expr.Ident lifted.js_ident, "$v")
       else [], Expr.Ident lifted.js_ident)
  | Bound (Toplevel tid) | Persistent (Toplevel tid) | By_symbol tid ->
    (match Hashtbl.find env.toplevel_info tid with
     | Some (Fn { js_name; arity; top = _ }) ->
       Ok ([], curry_call (Expr.Ident js_name) ~arity ~applied:[])
     | Some (Js_extern_fn { js_name; js_sig; _ }) ->
       Ok ([], curry_call (Expr.Ident js_name) ~arity:js_sig.arity ~applied:[])
     | Some (Js_extern_val { symbol }) ->
       Ok
         ( []
         , Expr.Call
             (Expr.Ident (Ident.of_string "$getExt"), [ Expr.String symbol ]) )
     | Some (Prim_alias { js_name; _ })
     | Some (Intrinsic_alias { js_name; _ })
     | Some (Const_val { js_name; _ }) -> Ok ([], Expr.Ident js_name)
     | Some (Instances _) ->
       Or_error.error_s
         [%message
           "Stag_js.Emit: a value that takes sizes, without them"
             (tid : Typed.Toplevel_ident.t)]
     | Some (Lazy_val { js_force; _ }) ->
       Ok ([], Expr.Call (Expr.Ident js_force, []))
     | Some (Mut { js_force; _ }) ->
       Ok ([], Expr.Field (Expr.Call (Expr.Ident js_force, []), "$v"))
     | None ->
       Or_error.error_s
         [%message
           "Stag_js.Emit: unknown toplevel ident" (tid : Typed.Toplevel_ident.t)])
  | Prim prim -> Ok ([], Prim_emit.emit_curried prim ~applied:[])
  | Intrinsic intr ->
    Ok
      ( []
      , Intrinsic_emit.emit_curried
          ~runtime_types:env.runtime_types
          intr
          ~applied:[] )
  | Free name ->
    Or_error.errorf "Stag_js.Emit: free variable %S in runtime code" name

and emit_app_expr env ctx (expr : Typed.Expr.t)
  : (Stmt.t list * Expr.t) Or_error.t
  =
  let head, args = collect_app_spine expr [] in
  emit_call_expr env ctx ~head ~args

and emit_extra_apps_expr
  env
  ctx
  (fn_expr : Expr.t)
  (extra_args : Typed.Expr.t list)
  : (Stmt.t list * Expr.t) Or_error.t
  =
  match extra_args with
  | [] -> Ok ([], fn_expr)
  | _ ->
    let pre = Queue.create () in
    let cur = ref fn_expr in
    let%map () =
      List.fold_result extra_args ~init:() ~f:(fun () arg_e ->
        let fn_tmp = Fn_ctx.fresh_tmp ctx "$f" in
        Queue.enqueue pre (Stmt.Const (fn_tmp, !cur));
        let%map p, av = emit_expr env ctx arg_e in
        List.iter p ~f:(Queue.enqueue pre);
        cur
        := Expr.Call
             ( Expr.Ident (Ident.of_string "$run")
             , [ Expr.Call (Expr.Ident fn_tmp, [ av ]) ] ))
    in
    Queue.to_list pre, !cur

and resolve_call_head (env : Env.t) (ctx : Fn_ctx.t) (head : Typed.Expr.t) =
  let head = unwrap_transparent head in
  match head.desc with
  | Var (Prim p, _) -> `Prim p
  | Var (Intrinsic intr, _) -> `Intrinsic intr
  | External { symbol; kind = Js js_sig } -> `Js_extern (symbol, js_sig)
  | Var (Bound (Local id), _) ->
    (match Map.find ctx.known_local_fns id with
     | Some (js_name, arity) ->
       (match dicts_at env ctx (Local id) ~at:head with
        | Ok dicts -> `Known_fn (js_name, arity, dicts)
        | Error error -> `Error error)
     | None -> `Unknown)
  | Var ((Bound (Toplevel tid) | Persistent (Toplevel tid) | By_symbol tid), _)
    ->
    (match Hashtbl.find env.toplevel_info tid with
     | Some (Prim_alias { prim; _ }) -> `Prim prim
     | Some (Intrinsic_alias { intrinsic; _ }) -> `Intrinsic intrinsic
     | Some (Js_extern_fn { symbol; js_sig; _ }) -> `Js_extern (symbol, js_sig)
     | Some (Js_extern_val { symbol }) ->
       `Js_extern
         (symbol, { Js_signature.arity = 0; unit_arg = false; arg_shapes = [] })
     | Some (Fn { js_name; arity; top = _ }) ->
       (match dicts_at env ctx (Toplevel tid) ~at:head with
        | Ok dicts -> `Known_fn (js_name, arity, dicts)
        | Error error -> `Error error)
     | _ -> `Unknown)
  | _ -> `Unknown

and emit_call_expr env ctx ~(head : Typed.Expr.t) ~(args : Typed.Expr.t list)
  : (Stmt.t list * Expr.t) Or_error.t
  =
  let head = unwrap_transparent head in
  let k = List.length args in
  match resolve_call_head env ctx head with
  | `Error error -> Error error
  | `Prim prim ->
    let arity = Prim.arity prim in
    if k = arity
    then (
      let%map pre, vs = emit_expr_list env ctx args in
      let pre =
        match Prim.kind prim, vs with
        | (Flush | Read_line | Read_all_stdin | Argv), [ v ]
          when not (is_side_effect_free_js_expr v) -> pre @ [ Stmt.Expr v ]
        | _ -> pre
      in
      pre, Prim_emit.emit_saturated prim vs)
    else if k < arity
    then (
      let%map pre, vs = emit_expr_list env ctx args in
      let bind_stmts, bound_vs =
        List.map vs ~f:(fun v ->
          if is_pure_js_literal v
          then [], v
          else (
            let tmp = Fn_ctx.fresh_tmp ctx "$pa" in
            [ Stmt.Const (tmp, v) ], Expr.Ident tmp))
        |> List.unzip
      in
      ( pre @ List.concat bind_stmts
      , Prim_emit.emit_curried prim ~applied:bound_vs ))
    else (
      let #(first, rest) = List.split_n args arity in
      let%bind pre1, vs = emit_expr_list env ctx first in
      let res = Prim_emit.emit_saturated prim vs in
      let%map pre2, final = emit_extra_apps_expr env ctx res rest in
      pre1 @ pre2, final)
  | `Intrinsic intr ->
    let arity = Intrinsic.arity intr in
    if k = arity
    then (
      let arg_tys = List.map args ~f:(fun a -> a.ty) in
      let%map pre, vs = emit_expr_list env ctx args in
      let pre_intr, res =
        Intrinsic_emit.emit_saturated
          ~runtime_types:env.runtime_types
          ~arg_tys
          intr
          vs
      in
      pre @ pre_intr, res)
    else if k < arity
    then (
      let%map pre, vs = emit_expr_list env ctx args in
      let bind_stmts, bound_vs =
        List.map vs ~f:(fun v ->
          if is_pure_js_literal v
          then [], v
          else (
            let tmp = Fn_ctx.fresh_tmp ctx "$pa" in
            [ Stmt.Const (tmp, v) ], Expr.Ident tmp))
        |> List.unzip
      in
      ( pre @ List.concat bind_stmts
      , Intrinsic_emit.emit_curried
          ~runtime_types:env.runtime_types
          intr
          ~applied:bound_vs ))
    else (
      let #(first, rest) = List.split_n args arity in
      let arg_tys = List.map first ~f:(fun a -> a.ty) in
      let%bind pre1, vs = emit_expr_list env ctx first in
      let pre_intr, res =
        Intrinsic_emit.emit_saturated
          ~runtime_types:env.runtime_types
          ~arg_tys
          intr
          vs
      in
      let%map pre2, final = emit_extra_apps_expr env ctx res rest in
      pre1 @ pre_intr @ pre2, final)
  | `Js_extern (symbol, js_sig) ->
    let arity = js_sig.arity in
    if arity = 0
    then (
      let pre0, v0 = emit_js_extern_call ~symbol ~js_sig [] in
      let%map pre_rest, final = emit_extra_apps_expr env ctx v0 args in
      pre0 @ pre_rest, final)
    else if k = arity
    then (
      let%map pre, vs = emit_expr_list env ctx args in
      let pre_call, call_expr = emit_js_extern_call ~symbol ~js_sig vs in
      pre @ pre_call, call_expr)
    else if k < arity
    then (
      let%bind pre, vs = emit_expr_list env ctx args in
      let bind_stmts, bound_vs =
        List.map vs ~f:(fun v ->
          if is_pure_js_literal v
          then [], v
          else (
            let tmp = Fn_ctx.fresh_tmp ctx "$pa" in
            [ Stmt.Const (tmp, v) ], Expr.Ident tmp))
        |> List.unzip
      in
      let%map v =
        emit_js_extern_value ~symbol ~kind:(Js js_sig) ~applied:bound_vs
      in
      pre @ List.concat bind_stmts, v)
    else (
      let #(first, rest) = List.split_n args arity in
      let%bind pre1, vs = emit_expr_list env ctx first in
      let pre_call, res = emit_js_extern_call ~symbol ~js_sig vs in
      let%map pre2, final = emit_extra_apps_expr env ctx res rest in
      pre1 @ pre_call @ pre2, final)
  | `Known_fn (js_name, arity, dicts) ->
    if k = arity
    then (
      let%map pre, vs = emit_expr_list env ctx args in
      ( pre
      , Expr.Call
          ( Expr.Ident (Ident.of_string "$run")
          , [ Expr.Call (Expr.Ident js_name, dicts @ vs) ] ) ))
    else if k < arity
    then (
      let%map pre, vs = emit_expr_list env ctx args in
      let bind_stmts, bound_vs =
        List.map vs ~f:(fun v ->
          if is_pure_js_literal v
          then [], v
          else (
            let tmp = Fn_ctx.fresh_tmp ctx "$pa" in
            [ Stmt.Const (tmp, v) ], Expr.Ident tmp))
        |> List.unzip
      in
      ( pre @ List.concat bind_stmts
      , curry_call
          (Expr.Ident js_name)
          ~arity:(List.length dicts + arity)
          ~applied:(dicts @ bound_vs) ))
    else (
      let #(first, rest) = List.split_n args arity in
      let%bind pre1, vs = emit_expr_list env ctx first in
      let res =
        Expr.Call
          ( Expr.Ident (Ident.of_string "$run")
          , [ Expr.Call (Expr.Ident js_name, dicts @ vs) ] )
      in
      let%map pre2, final = emit_extra_apps_expr env ctx res rest in
      pre1 @ pre2, final)
  | `Unknown ->
    let%bind pre_h, hv = emit_expr env ctx head in
    let%map pre_rest, final = emit_extra_apps_expr env ctx hv args in
    pre_h @ pre_rest, final

and deliver (dest : Dest.t) (expr : Expr.t) : Stmt.t list =
  match dest with
  | Return -> [ Stmt.Return (Some expr) ]
  | Assign id -> [ Stmt.Assign (Expr.Ident id, expr) ]
  | Drop -> if is_pure_js_literal expr then [] else [ Stmt.Expr expr ]

and emit_stmt env (ctx : Fn_ctx.t) ~(dest : Dest.t) (expr : Typed.Expr.t)
  : Stmt.t list Or_error.t
  =
  let expr = unwrap_transparent expr in
  match expr.desc with
  | Marked (Nontail, inner) ->
    let%map pre, v = emit_expr env ctx inner in
    pre @ deliver dest v
  | Seq (e1, e2) ->
    let%bind s1 = emit_stmt env ctx ~dest:Drop e1 in
    let%map s2 = emit_stmt env ctx ~dest e2 in
    s1 @ s2
  | Assign (vr, _, rhs) ->
    let%bind pre, v = emit_expr env ctx rhs in
    let%map assign_stmt =
      match vr with
      | Bound (Local id) ->
        (match Map.find ctx.ident_map id with
         | Some js_id ->
           if Set.mem ctx.cell_idents id
           then Ok (Stmt.Assign (Expr.Field (Expr.Ident js_id, "$v"), v))
           else Ok (Stmt.Assign (Expr.Ident js_id, v))
         | None ->
           Or_error.error_s
             [%message
               "Stag_js.Emit: unbound local in Assign" (id : Typed.Ident.t)])
      | Persistent (Local id) ->
        let%map lifted = lift_persistent env id in
        Stmt.Assign (Expr.Field (Expr.Ident lifted.js_ident, "$v"), v)
      | Bound (Toplevel tid) | Persistent (Toplevel tid) | By_symbol tid ->
        (match Hashtbl.find env.toplevel_info tid with
         | Some (Mut { js_force; _ }) ->
           if is_pure_js_literal v
           then
             Ok
               (Stmt.Assign
                  (Expr.Field (Expr.Call (Expr.Ident js_force, []), "$v"), v))
           else (
             let tmp = Fn_ctx.fresh_tmp ctx "$v" in
             Ok
               (Stmt.Block
                  [ Stmt.Const (tmp, v)
                  ; Stmt.Assign
                      ( Expr.Field (Expr.Call (Expr.Ident js_force, []), "$v")
                      , Expr.Ident tmp )
                  ]))
         | _ ->
           Or_error.error_s
             [%message
               "Stag_js.Emit: Assign to non-mut toplevel"
                 (tid : Typed.Toplevel_ident.t)])
      | Free _ | Prim _ | Intrinsic _ ->
        Or_error.error_s
          [%message
            "Stag_js.Emit: invalid Assign target" (vr : Typed.Var_ref.t)]
    in
    let assign_stmts =
      match assign_stmt with
      | Stmt.Block xs -> xs
      | s -> [ s ]
    in
    pre @ assign_stmts @ deliver dest Expr.Undefined
  | Let { ident; args; generalized; body; in_; _ } ->
    (match Layout_needs.Binding.of_let ident ~generalized ~args ~body with
     | Elided -> emit_stmt env ctx ~dest in_
     | Function { params; body } ->
       emit_let_function
         env
         ctx
         ~dest
         ~ident
         ~args:(Nonempty_list.to_list params)
         ~body
         ~in_
     | Value -> emit_let_value env ctx ~dest ~ident ~body ~in_)
  | Let_mut { ident; body; in_; _ } ->
    let js_id =
      Mangle.Scope.fresh_ident ctx.scope (Typed.Ident.to_string ident)
    in
    let is_cell = mut_needs_cell ident in_ in
    let%bind pre, v = emit_expr env ctx body in
    let decl =
      if is_cell
      then
        Stmt.Const
          (js_id, Expr.Call (Expr.Ident (Ident.of_string "$cell"), [ v ]))
      else Stmt.Let (js_id, Some v)
    in
    let inner_ctx =
      { ctx with
        ident_map = Map.set ctx.ident_map ~key:ident ~data:js_id
      ; cell_idents =
          (if is_cell then Set.add ctx.cell_idents ident else ctx.cell_idents)
      }
    in
    let%map s_in = emit_stmt env inner_ctx ~dest in_ in
    pre @ (decl :: s_in)
  | Match { scrutinee; cases; exception_cases = [] } ->
    (* Clean [if/else] fast path for boolean matches. *)
    (match cases with
     | [ ({ desc = Lit (Bool true); _ }, then_e)
       ; ({ desc = Lit (Bool false) | Any; _ }, else_e)
       ] ->
       let%bind pre, cond = emit_expr env ctx scrutinee in
       let%bind s_then = emit_stmt env ctx ~dest then_e in
       let%map s_else = emit_stmt env ctx ~dest else_e in
       pre @ [ Stmt.If { cond; then_ = s_then; else_ = s_else } ]
     | [ ({ desc = Lit (Bool false); _ }, else_e)
       ; ({ desc = Lit (Bool true) | Any; _ }, then_e)
       ] ->
       let%bind pre, cond = emit_expr env ctx scrutinee in
       let%bind s_then = emit_stmt env ctx ~dest then_e in
       let%map s_else = emit_stmt env ctx ~dest else_e in
       pre @ [ Stmt.If { cond; then_ = s_then; else_ = s_else } ]
     | _ ->
       let%bind pre, scrut_expr = emit_expr env ctx scrutinee in
       let scrut_id, scrut_decl =
         match scrut_expr with
         | Expr.Ident id -> id, []
         | _ ->
           let tmp = Fn_ctx.fresh_tmp ctx "$s" in
           tmp, [ Stmt.Const (tmp, scrut_expr) ]
       in
       let%map match_stmts =
         emit_match_cases
           env
           ctx
           ~dest
           ~scrut:scrut_id
           ~cases
           ~on_fail:
             [ Stmt.Expr
                 (Expr.Call
                    ( Expr.Ident (Ident.of_string "$matchFailure")
                    , [ Expr.String (Loc.to_string expr.loc) ] ))
             ]
       in
       pre @ scrut_decl @ match_stmts)
  | Match { scrutinee; cases; exception_cases } ->
    (* Scrutinee runs inside [try] in NON-tail position; arms run OUTSIDE [try]
       in [dest] (preserving tail position). *)
    let s_id = Fn_ctx.fresh_tmp ctx "$s" in
    let exn_id = Fn_ctx.fresh_tmp ctx "$exn" in
    let has_exn_id = Fn_ctx.fresh_tmp ctx "$hasExn" in
    let catch_id = Fn_ctx.fresh_tmp ctx "$e" in
    let%bind scrut_stmts = emit_stmt env ctx ~dest:(Assign s_id) scrutinee in
    let%bind exn_match =
      emit_match_cases
        env
        ctx
        ~dest
        ~scrut:exn_id
        ~cases:exception_cases
        ~on_fail:[ Stmt.Throw (Expr.Ident exn_id) ]
    in
    let%map val_match =
      emit_match_cases
        env
        ctx
        ~dest
        ~scrut:s_id
        ~cases
        ~on_fail:
          [ Stmt.Expr
              (Expr.Call
                 ( Expr.Ident (Ident.of_string "$matchFailure")
                 , [ Expr.String (Loc.to_string expr.loc) ] ))
          ]
    in
    [ Stmt.Let (s_id, None)
    ; Stmt.Let (exn_id, None)
    ; Stmt.Let (has_exn_id, Some (Expr.Bool false))
    ; Stmt.Try
        { body = scrut_stmts
        ; catch =
            Some
              ( catch_id
              , [ Stmt.If
                    { cond =
                        Expr.Unop
                          ( Not
                          , Expr.Binop
                              ( Instanceof
                              , Expr.Ident catch_id
                              , Expr.Ident (Ident.of_string "$Exn") ) )
                    ; then_ = [ Stmt.Throw (Expr.Ident catch_id) ]
                    ; else_ = []
                    }
                ; Stmt.Assign (Expr.Ident exn_id, Expr.Ident catch_id)
                ; Stmt.Assign (Expr.Ident has_exn_id, Expr.Bool true)
                ] )
        ; finally = None
        }
    ; Stmt.If
        { cond = Expr.Ident has_exn_id; then_ = exn_match; else_ = val_match }
    ]
  | App _ when Dest.equal dest Return -> emit_tail_app env ctx expr
  | _ ->
    let%map pre, v = emit_expr env ctx expr in
    pre @ deliver dest v

and emit_let_function env ctx ~dest ~ident ~args ~body ~in_ =
  let%bind js_id, fn_stmts = emit_local_function env ctx ~ident ~args ~body in
  let arity = List.length args in
  let in_ctx =
    { ctx with
      ident_map = Map.set ctx.ident_map ~key:ident ~data:js_id
    ; known_local_fns =
        Map.set ctx.known_local_fns ~key:ident ~data:(js_id, arity)
    }
  in
  let%map s_in = emit_stmt env in_ctx ~dest in_ in
  fn_stmts @ s_in

and emit_let_value env ctx ~dest ~ident ~body ~in_ =
  if ident.wildcard
  then (
    let%bind s1 = emit_stmt env ctx ~dest:Drop body in
    let%map s2 = emit_stmt env ctx ~dest in_ in
    s1 @ s2)
  else (
    let js_id =
      Mangle.Scope.fresh_ident ctx.scope (Typed.Ident.to_string ident)
    in
    (* Bound before [body], which may refer to it within closures. *)
    let ctx =
      { ctx with ident_map = Map.set ctx.ident_map ~key:ident ~data:js_id }
    in
    let%bind bind_stmts =
      match (unwrap_transparent body).desc with
      | _
        when not
               (List.is_empty
                  (Layout_needs.dictionary
                     env.layout_needs
                     (Typed.Binder.Local ident))) ->
        let snap_stmts, body_ctx = snapshot_mutable_scope ctx ~bound:[] body in
        let%map v =
          emit_instances env body_ctx (Typed.Binder.Local ident) ~body
        in
        snap_stmts @ [ Stmt.Const (js_id, v) ]
      | Let _ | Let_mut _ | Seq _ | Match _ | Assign _ ->
        let%map s = emit_stmt env ctx ~dest:(Assign js_id) body in
        Stmt.Let (js_id, None) :: s
      | _ ->
        let%map pre, v = emit_expr env ctx body in
        pre @ [ Stmt.Const (js_id, v) ]
    in
    let%map s_in = emit_stmt env ctx ~dest in_ in
    bind_stmts @ s_in)

and emit_tail_app env ctx (expr : Typed.Expr.t) : Stmt.t list Or_error.t =
  let head, args = collect_app_spine expr [] in
  let head = unwrap_transparent head in
  let k = List.length args in
  (* 1. Direct saturated self-tail-call -> parallel reassign + continue! *)
  let is_self_call =
    match ctx.self_tail with
    | None -> false
    | Some st ->
      k = st.arity
      &&
        (match head.desc with
        | Var ((Bound b | Persistent b), _) -> Typed.Binder.equal b st.binder
        | Var (By_symbol tid, _) ->
          Typed.Binder.equal (Typed.Binder.Toplevel tid) st.binder
        | _ -> false)
  in
  if is_self_call
  then (
    let st = Option.value_exn ctx.self_tail in
    let%bind dicts = dicts_at env ctx st.binder ~at:head in
    let%map pre, vs = emit_expr_list env ctx args in
    let vs = dicts @ vs in
    let param_set =
      String.Set.of_list (List.map st.params ~f:Ident.to_string)
    in
    let temps, assigns =
      List.filter_map
        (List.zip_exn (List.zip_exn st.params st.current) vs)
        ~f:(fun ((param, current), v) ->
          match v with
          | Expr.Ident id when Ident.equal id param || Ident.equal id current ->
            None
          | _ -> Some (param, v))
      |> List.map ~f:(fun (param, v) ->
        match v with
        | Expr.Bigint _
        | Expr.Int _
        | Expr.Bool _
        | Expr.String _
        | Expr.Null
        | Expr.Undefined -> None, Stmt.Assign (Expr.Ident param, v)
        | Expr.Ident id when not (Set.mem param_set (Ident.to_string id)) ->
          None, Stmt.Assign (Expr.Ident param, v)
        | _ ->
          let tmp = Fn_ctx.fresh_tmp ctx "$t" in
          ( Some (Stmt.Const (tmp, v))
          , Stmt.Assign (Expr.Ident param, Expr.Ident tmp) ))
      |> List.unzip
    in
    pre @ List.filter_opt temps @ assigns @ [ Stmt.Continue ])
  else (
    match resolve_call_head env ctx head with
    | `Error error -> Error error
    | `Prim prim ->
      let arity = Prim.arity prim in
      if k <= arity
      then (
        let%map pre, v = emit_call_expr env ctx ~head ~args in
        pre @ [ Stmt.Return (Some v) ])
      else (
        let #(first, rest) = List.split_n args arity in
        let%bind pre1, vs = emit_expr_list env ctx first in
        let res = Prim_emit.emit_saturated prim vs in
        let%map pre2 = emit_tail_extra_apps env ctx res rest in
        pre1 @ pre2)
    | `Intrinsic Assume_global when k = 1 ->
      emit_stmt env ctx ~dest:Return (List.hd_exn args)
    | `Intrinsic intr ->
      let arity = Intrinsic.arity intr in
      if k <= arity
      then (
        let%map pre, v = emit_call_expr env ctx ~head ~args in
        pre @ [ Stmt.Return (Some v) ])
      else (
        let #(first, rest) = List.split_n args arity in
        let arg_tys = List.map first ~f:(fun a -> a.ty) in
        let%bind pre1, vs = emit_expr_list env ctx first in
        let pre_intr, res =
          Intrinsic_emit.emit_saturated
            ~runtime_types:env.runtime_types
            ~arg_tys
            intr
            vs
        in
        let%map pre2 = emit_tail_extra_apps env ctx res rest in
        pre1 @ pre_intr @ pre2)
    | `Js_extern (symbol, js_sig) ->
      let arity = js_sig.arity in
      if arity = 0
      then (
        let pre0, v0 = emit_js_extern_call ~symbol ~js_sig [] in
        let%map pre_rest = emit_tail_extra_apps env ctx v0 args in
        pre0 @ pre_rest)
      else if k <= arity
      then (
        let%map pre, v = emit_call_expr env ctx ~head ~args in
        pre @ [ Stmt.Return (Some v) ])
      else (
        let #(first, rest) = List.split_n args arity in
        let%bind pre1, vs = emit_expr_list env ctx first in
        let pre_call, res = emit_js_extern_call ~symbol ~js_sig vs in
        let%map pre2 = emit_tail_extra_apps env ctx res rest in
        pre1 @ pre_call @ pre2)
    | `Known_fn (js_name, arity, dicts) when k = arity ->
      let%map pre, vs = emit_expr_list env ctx args in
      pre
      @ [ Stmt.Return
            (Some
               (Expr.New
                  ( Expr.Ident (Ident.of_string "$Bounce")
                  , [ Expr.Ident js_name; Expr.Array (dicts @ vs) ] )))
        ]
    | `Known_fn (js_name, arity, dicts) when k > arity ->
      let #(first, rest) = List.split_n args arity in
      let%bind pre1, vs = emit_expr_list env ctx first in
      let first_res =
        Expr.Call
          ( Expr.Ident (Ident.of_string "$run")
          , [ Expr.Call (Expr.Ident js_name, dicts @ vs) ] )
      in
      let%map pre2 = emit_tail_extra_apps env ctx first_res rest in
      pre1 @ pre2
    | `Known_fn _ ->
      (* Partial application (< arity): returns a closure directly. *)
      let%map pre, v = emit_call_expr env ctx ~head ~args in
      pre @ [ Stmt.Return (Some v) ]
    | `Unknown ->
      (* Unknown callable: evaluate head, then apply args with final bounce. *)
      let%bind pre_h, hv = emit_expr env ctx head in
      let%map pre_rest = emit_tail_extra_apps env ctx hv args in
      pre_h @ pre_rest)

and emit_tail_extra_apps env ctx (fn_expr : Expr.t) (args : Typed.Expr.t list)
  : Stmt.t list Or_error.t
  =
  match args with
  | [] -> Ok [ Stmt.Return (Some fn_expr) ]
  | [ last_arg ] ->
    let fn_id, fn_decl =
      if is_side_effect_free last_arg
      then fn_expr, []
      else (
        let tmp = Fn_ctx.fresh_tmp ctx "$f" in
        Expr.Ident tmp, [ Stmt.Const (tmp, fn_expr) ])
    in
    let%map pre, av = emit_expr env ctx last_arg in
    fn_decl
    @ pre
    @ [ Stmt.Return
          (Some
             (Expr.New
                ( Expr.Ident (Ident.of_string "$Bounce")
                , [ fn_id; Expr.Array [ av ] ] )))
      ]
  | arg :: rest ->
    let fn_tmp = Fn_ctx.fresh_tmp ctx "$f" in
    let%bind pre, av = emit_expr env ctx arg in
    let next_fn =
      Expr.Call
        ( Expr.Ident (Ident.of_string "$run")
        , [ Expr.Call (Expr.Ident fn_tmp, [ av ]) ] )
    in
    let%map rest_stmts = emit_tail_extra_apps env ctx next_fn rest in
    (Stmt.Const (fn_tmp, fn_expr) :: pre) @ rest_stmts

and emit_match_cases env ctx ~dest ~(scrut : Ident.t) ~cases ~on_fail
  : Stmt.t list Or_error.t
  =
  let bound_map = ref ctx.ident_map in
  let bind_ident (id : Typed.Ident.t) =
    match Map.find !bound_map id with
    | Some js_id -> js_id
    | None ->
      let js_id =
        Mangle.Scope.fresh_ident ctx.scope (Typed.Ident.to_string id)
      in
      bound_map := Map.set !bound_map ~key:id ~data:js_id;
      js_id
  in
  let%bind compiled_cases =
    List.map cases ~f:(fun (pat, arm) ->
      (* Pre-allocate unique JS idents for all pattern binders of this arm. *)
      let arm_ident_map =
        List.fold
          (Typed.Pattern.idents pat)
          ~init:ctx.ident_map
          ~f:(fun acc id ->
            if id.wildcard
            then acc
            else (
              let js_id = bind_ident id in
              Map.set acc ~key:id ~data:js_id))
      in
      let arm_ctx = { ctx with ident_map = arm_ident_map } in
      let%map arm_stmts = emit_stmt env arm_ctx ~dest arm in
      pat, arm_stmts)
    |> Or_error.all
  in
  let pat_ctx =
    { Pattern.Context.resolve_var_ref = (fun vr -> resolve_var_ref env ctx vr)
    ; bind_ident
    ; fresh_tmp = Fn_ctx.fresh_tmp ctx
    }
  in
  Pattern.compile_match_cases
    pat_ctx
    ~bind_mode:Const
    ~scrut
    ~cases:compiled_cases
    ~on_fail
    ~arms_always_exit:(Dest.equal dest Return)

and snapshot_mutable_scope
  (ctx : Fn_ctx.t)
  ~(bound : Typed.Ident.t list)
  (body : Typed.Expr.t)
  : Stmt.t list * Fn_ctx.t
  =
  if Set.is_empty ctx.mutable_scope_idents
  then [], ctx
  else (
    let free =
      Captures.run_time_free_locals
        ~bound:(Typed.Ident.Set.of_list bound)
        ~in_scope:(Set.mem ctx.mutable_scope_idents)
        body
    in
    let snaps, ident_map =
      List.fold free ~init:([], ctx.ident_map) ~f:(fun (stmts, imap) id ->
        match Map.find imap id with
        | None -> stmts, imap
        | Some old_js ->
          let snap_js =
            Mangle.Scope.fresh_ident ctx.scope (Typed.Ident.to_string id)
          in
          ( Stmt.Const (snap_js, Expr.Ident old_js) :: stmts
          , Map.set imap ~key:id ~data:snap_js ))
    in
    ( List.rev snaps
    , { ctx with ident_map; mutable_scope_idents = Typed.Ident.Set.empty } ))

(* [let ident args = body]: the JS name it is bound to, and the statements
   binding it. *)
and emit_local_function env ctx ~ident ~args ~body =
  let js_id =
    Mangle.Scope.fresh_ident ctx.scope (Typed.Ident.to_string ident)
  in
  let arity = List.length args in
  let snap_stmts, body_ctx =
    snapshot_mutable_scope ctx ~bound:(ident :: args) body
  in
  let body_ctx =
    { body_ctx with
      ident_map = Map.set body_ctx.ident_map ~key:ident ~data:js_id
    ; known_local_fns =
        Map.set body_ctx.known_local_fns ~key:ident ~data:(js_id, arity)
    }
  in
  let%map fn_stmt =
    emit_named_function
      env
      body_ctx
      ~name:js_id
      ~self_binder:(Typed.Binder.Local ident)
      ~args
      ~body
  in
  js_id, snap_stmts @ [ fn_stmt ]

and emit_local_binding
  env
  ctx
  ({ ident; args; body; generalized; _ } : Suspension_plan.Stmt.Binding.t)
  =
  match Layout_needs.Binding.of_let ident ~generalized ~args ~body with
  | Elided -> Ok ([], Expr.Undefined)
  | Value ->
    (match Layout_needs.dictionary env.Env.layout_needs (Local ident) with
     | [] -> emit_expr env ctx body
     | _ :: _ ->
       let snap_stmts, body_ctx = snapshot_mutable_scope ctx ~bound:[] body in
       let%map v =
         emit_instances env body_ctx (Typed.Binder.Local ident) ~body
       in
       snap_stmts, v)
  | Function { params; body } ->
    let%map js_id, stmts =
      emit_local_function
        env
        ctx
        ~ident
        ~args:(Nonempty_list.to_list params)
        ~body
    in
    stmts, Expr.Ident js_id

(* A value that takes a dictionary: evaluated once per instance. *)
and emit_instances env (outer_ctx : Fn_ctx.t) binder ~body =
  let scope = Mangle.Scope.copy outer_ctx.scope in
  let dicts, dicts_ctx = bind_dicts env outer_ctx ~scope binder in
  let ctx =
    { dicts_ctx with
      scope
    ; mutable_scope_idents = Typed.Ident.Set.empty
    ; self_tail = None
    ; tmp_counter = ref 0
    }
  in
  let%map body_stmts = emit_stmt env ctx ~dest:Return body in
  Expr.Call
    ( Expr.Ident (Ident.of_string "$instances")
    , [ Expr.Arrow { params = dicts; body = Arrow_body.Block body_stmts } ] )

and emit_named_function
  env
  (outer_ctx : Fn_ctx.t)
  ~(name : Ident.t)
  ~(self_binder : Typed.Binder.t)
  ~(args : Typed.Ident.t list)
  ~(body : Typed.Expr.t)
  : Stmt.t Or_error.t
  =
  let arity = List.length args in
  let has_loop = has_self_tail_call ~self_id:self_binder ~arity body in
  let fn_scope = Mangle.Scope.copy outer_ctx.scope in
  let need_iter_copy = has_loop && any_param_captured args body in
  let param_ids =
    List.mapi args ~f:(fun i id ->
      if need_iter_copy
      then Ident.of_string (sprintf "$arg%d" i)
      else if id.wildcard
      then Mangle.Scope.fresh_ident fn_scope "_"
      else Mangle.Scope.fresh_ident fn_scope (Typed.Ident.to_string id))
  in
  let iter_decls, ident_map =
    if need_iter_copy
    then
      List.fold2_exn
        args
        param_ids
        ~init:([], outer_ctx.ident_map)
        ~f:(fun (decls, imap) id p_js ->
          if id.wildcard
          then decls, imap
          else (
            let local_js =
              Mangle.Scope.fresh_ident fn_scope (Typed.Ident.to_string id)
            in
            ( Stmt.Const (local_js, Expr.Ident p_js) :: decls
            , Map.set imap ~key:id ~data:local_js )))
    else
      ( []
      , List.fold2_exn
          args
          param_ids
          ~init:outer_ctx.ident_map
          ~f:(fun imap id p_js ->
            if id.wildcard then imap else Map.set imap ~key:id ~data:p_js) )
  in
  (* A loop's iteration holds its own sizes, as its arguments, for what it
     captures. *)
  let dicts, dicts_ctx = bind_dicts env outer_ctx ~scope:fn_scope self_binder in
  let dict_params, dict_decls =
    if has_loop && not (List.is_empty dicts)
    then (
      let params =
        List.map dicts ~f:(fun _ -> Mangle.Scope.fresh_ident fn_scope "size")
      in
      ( params
      , List.map2_exn dicts params ~f:(fun local p ->
          Stmt.Const (local, Expr.Ident p)) ))
    else dicts, []
  in
  let body_ctx =
    { Fn_ctx.scope = fn_scope
    ; ident_map
    ; cell_idents = outer_ctx.cell_idents
    ; known_local_fns = outer_ctx.known_local_fns
    ; mutable_scope_idents = Typed.Ident.Set.empty
    ; self_tail =
        (if has_loop
         then
           Some
             { Self_tail.binder = self_binder
             ; params = dict_params @ param_ids
             ; current =
                 dicts
                 @ List.map2_exn args param_ids ~f:(fun id p ->
                   Map.find ident_map id |> Option.value ~default:p)
             ; arity
             }
         else None)
    ; tmp_counter = ref 0
    ; sizes = dicts_ctx.sizes
    }
  in
  let%map body_stmts = emit_stmt env body_ctx ~dest:Return body in
  let fn_body =
    if has_loop
    then
      [ Stmt.While
          { cond = Expr.Bool true
          ; body = dict_decls @ List.rev iter_decls @ body_stmts
          }
      ]
    else body_stmts
  in
  Stmt.Function { name; params = dict_params @ param_ids; body = fn_body }

and emit_closure_expr
  env
  (outer_ctx : Fn_ctx.t)
  ~(args : Typed.Ident.t list)
  ~(body : Typed.Expr.t)
  : Expr.t Or_error.t
  =
  let fn_scope = Mangle.Scope.copy outer_ctx.scope in
  let param_ids =
    List.map args ~f:(fun id ->
      if id.wildcard
      then Mangle.Scope.fresh_ident fn_scope "_"
      else Mangle.Scope.fresh_ident fn_scope (Typed.Ident.to_string id))
  in
  let ident_map =
    List.fold2_exn args param_ids ~init:outer_ctx.ident_map ~f:(fun imap id p ->
      if id.wildcard then imap else Map.set imap ~key:id ~data:p)
  in
  let body_ctx =
    { Fn_ctx.scope = fn_scope
    ; ident_map
    ; cell_idents = outer_ctx.cell_idents
    ; known_local_fns = outer_ctx.known_local_fns
    ; mutable_scope_idents = Typed.Ident.Set.empty
    ; self_tail = None
    ; tmp_counter = ref 0
    ; sizes = outer_ctx.sizes
    }
  in
  let%map body_stmts = emit_stmt env body_ctx ~dest:Return body in
  let innermost_body =
    match body_stmts with
    | [ Stmt.Return (Some e) ] -> Arrow_body.Expr e
    | _ -> Arrow_body.Block body_stmts
  in
  match List.rev param_ids with
  | [] -> assert false
  | last :: rest_rev ->
    let inner = Expr.Arrow { params = [ last ]; body = innermost_body } in
    List.fold rest_rev ~init:inner ~f:(fun acc p ->
      Expr.Arrow { params = [ p ]; body = Arrow_body.Expr acc })

(* Which values of a frame of the literal [id] are in it, if some are not (are
   [Static]): the [Copy] and [Free] instances of a frame are of its stored ones,
   in order. Kept on the literal's step function, which every frame of it refers
   to. *)
and stored_mask (env : Env.t) id : Expr.t option Or_error.t =
  match Frames.find_literal (Runtime_types.frames env.runtime_types) id with
  | None ->
    Or_error.error_s
      [%message "A coroutine's literal is unknown" (id : Coroutine_id.t)]
  | Some (decl : Frame_decl.t) ->
    let held = Array.of_list decl.held in
    let is_stored index = Frame_decl.Held.is_stored held.(index) in
    let all_stored =
      List.for_all decl.layout.captures ~f:is_stored
      && List.for_all decl.layout.live ~f:(List.for_all ~f:is_stored)
    in
    let mask indices =
      Expr.Array
        (List.map indices ~f:(fun index -> Expr.Bool (is_stored index)))
    in
    Ok
      (Option.some_if
         (not all_stored)
         (Expr.Object
            [ "cap", mask decl.layout.captures
            ; "live", Expr.Array (List.map decl.layout.live ~f:mask)
            ]))

(* A coroutine's step function: hoisted to the toplevel, unless [outer] has
   dictionaries, whose sizes its code may read: then it is the statements
   returned, where the coroutine is made. *)
and compile_coroutine_plan
  ?outer
  (env : Env.t)
  ~capture_is_cell
  (plan : Suspension_plan.t)
  : (Ident.t * Stmt.t list) Or_error.t
  =
  let n = env.co_counter in
  env.co_counter <- n + 1;
  let step_name = Ident.of_string (sprintf "$co_step_%d" n) in
  let sizes =
    match outer with
    | Some (outer : Fn_ctx.t) -> outer.sizes
    | None -> []
  in
  let step_scope =
    match outer with
    | Some outer when not (List.is_empty sizes) -> Mangle.Scope.copy outer.scope
    | Some _ | None -> Mangle.Scope.copy env.top_scope
  in
  let step_tmp_counter = ref 0 in
  let mk_ctx ~cell_idents ~mutable_scope_idents ~ident_map =
    { Fn_ctx.scope = step_scope
    ; ident_map
    ; cell_idents
    ; known_local_fns = Typed.Ident.Map.empty
    ; mutable_scope_idents
    ; self_tail = None
    ; tmp_counter = step_tmp_counter
    ; sizes
    }
  in
  let hooks : Coroutine.Hooks.t =
    { emit_expr =
        (fun ~cell_idents ~mutable_scope_idents ~ident_map e ->
          emit_expr env (mk_ctx ~cell_idents ~mutable_scope_idents ~ident_map) e)
    ; emit_expr_drop =
        (fun ~cell_idents ~mutable_scope_idents ~ident_map e ->
          emit_stmt
            env
            (mk_ctx ~cell_idents ~mutable_scope_idents ~ident_map)
            ~dest:Drop
            e)
    ; emit_binding =
        (fun ~cell_idents ~mutable_scope_idents ~ident_map binding ->
          emit_local_binding
            env
            (mk_ctx ~cell_idents ~mutable_scope_idents ~ident_map)
            binding)
    ; resolve_var_ref =
        (fun ~cell_idents ~ident_map vr ->
          resolve_var_ref
            env
            (mk_ctx
               ~cell_idents
               ~mutable_scope_idents:Typed.Ident.Set.empty
               ~ident_map)
            vr)
    }
  in
  let%bind fn_stmt =
    Coroutine.compile_plan
      ~hooks
      ~scope:step_scope
      ~tmp_counter:step_tmp_counter
      ~step_name
      ~capture_is_cell
      plan
  in
  let%map stored = stored_mask env (Suspension_plan.coroutine_id plan) in
  let stmts =
    fn_stmt
    :: Option.to_list
         (Option.map stored ~f:(fun stored ->
            Stmt.Assign (Expr.Field (Expr.Ident step_name, "$stored"), stored)))
  in
  if List.is_empty sizes
  then (
    List.iter stmts ~f:(Queue.enqueue env.extra_top_fns);
    step_name, [])
  else step_name, stmts
;;

let is_pure_const_toplevel_body (e : Typed.Expr.t) =
  match (unwrap_transparent e).desc with
  | Lit _ | Type _ | Fresh_exn _ | Fun _ -> true
  | _ -> false
;;

let toplevel_base_name (tid : Typed.Toplevel_ident.t) : string =
  let cn = Typed.Toplevel_ident.name tid in
  Canonical_name.to_string_hum cn
;;

let emit_program
  ?expect_tests
  ~(program : Typed.Program.t)
  ~(eval_order : Typed.Toplevel_ident.t list)
  ~(treewalk : Treewalk.t)
  ~(runtime_types : Runtime_types.t)
  ()
  : (Program.t * string Located.t list) Or_error.t
  =
  let ( by_id
      , reachable_tids
      , persistent_ids
      , persistent_cells
      , persistent_exn_tags )
    =
    reachability
      ~program
      ~eval_order
      ~expect_tests:(Option.value expect_tests ~default:[])
      ~treewalk
  in
  let layout_needs =
    Layout_needs.compute
      runtime_types
      ~fresh_id:(fun () -> Treewalk.fresh_type_id treewalk)
      (List.filter_map reachable_tids ~f:(Hashtbl.find by_id))
  in
  let top_scope = Mangle.Scope.create () in
  let toplevel_info = Typed.Toplevel_ident.Table.create () in
  List.iter reachable_tids ~f:(fun tid ->
    match Hashtbl.find by_id tid with
    | None -> ()
    | Some top ->
      let base = toplevel_base_name tid in
      let info : Toplevel_info.t =
        match top.kind with
        | Function args ->
          let js_name = Mangle.Scope.fresh_ident top_scope base in
          Fn { js_name; arity = Nonempty_list.length args; top }
        | Mut ->
          let js_cell = Mangle.Scope.fresh_ident top_scope base in
          let cell_s = Ident.to_string js_cell in
          Mut
            { js_cell
            ; js_state = Ident.of_string (sprintf "$st_%s" cell_s)
            ; js_err = Ident.of_string (sprintf "$err_%s" cell_s)
            ; js_force = Ident.of_string (sprintf "$force_%s" cell_s)
            ; top
            }
        | Value ->
          let u = unwrap_transparent top.body in
          (match u.desc with
           | Var (Prim prim, _) ->
             let js_name = Mangle.Scope.fresh_ident top_scope base in
             Prim_alias { js_name; prim }
           | Var (Intrinsic intrinsic, _) ->
             let js_name = Mangle.Scope.fresh_ident top_scope base in
             Intrinsic_alias { js_name; intrinsic }
           | External { symbol; kind = Js js_sig } when js_sig.arity = 0 ->
             Js_extern_val { symbol }
           | External { symbol; kind = Js js_sig } when js_sig.arity >= 1 ->
             let js_name = Mangle.Scope.fresh_ident top_scope base in
             Js_extern_fn { js_name; symbol; js_sig }
           | _
             when not
                    (List.is_empty
                       (Layout_needs.dictionary
                          layout_needs
                          (Typed.Binder.Toplevel tid))) ->
             let js_name = Mangle.Scope.fresh_ident top_scope base in
             Instances { js_name; top }
           | _ when is_pure_const_toplevel_body u ->
             let js_name = Mangle.Scope.fresh_ident top_scope base in
             Const_val { js_name; top }
           | _ ->
             let js_val = Mangle.Scope.fresh_ident top_scope base in
             let val_s = Ident.to_string js_val in
             Lazy_val
               { js_val
               ; js_state = Ident.of_string (sprintf "$st_%s" val_s)
               ; js_err = Ident.of_string (sprintf "$err_%s" val_s)
               ; js_force = Ident.of_string (sprintf "$force_%s" val_s)
               ; top
               })
      in
      Hashtbl.set toplevel_info ~key:tid ~data:info);
  let env : Env.t =
    { treewalk
    ; runtime_types
    ; top_scope
    ; toplevel_info
    ; persistent_cells
    ; persistent_exn_tags
    ; persistent = None
    ; extra_top_fns = Queue.create ()
    ; co_counter = 0
    ; expect_points = Queue.create ()
    ; layout_needs
    }
  in
  let persistent_hooks : Persistent.Hooks.t =
    { takes_dictionary =
        (fun ident value ->
          (match value with
           | Function { body; _ } ->
             Layout_needs.lifted layout_needs ident ~body
           | _ -> ());
          not
            (List.is_empty (Layout_needs.dictionary layout_needs (Local ident))))
    ; emit_closure =
        (fun ~dictionary ~cell_idents ~ident_map ~args ~body ->
          let scope = Mangle.Scope.copy top_scope in
          Map.iter ident_map ~f:(Mangle.Scope.reserve scope);
          let ctx =
            { Fn_ctx.scope
            ; ident_map
            ; cell_idents
            ; known_local_fns = Typed.Ident.Map.empty
            ; mutable_scope_idents = Typed.Ident.Set.empty
            ; self_tail = None
            ; tmp_counter = ref 0
            ; sizes = []
            }
          in
          match dictionary with
          | None -> emit_closure_expr env ctx ~args ~body
          | Some ident ->
            let dicts, ctx = bind_dicts env ctx ~scope (Local ident) in
            let%map closure = emit_closure_expr env ctx ~args ~body in
            Expr.Arrow { params = dicts; body = Arrow_body.Expr closure })
    ; compile_coroutine_plan =
        (fun ~capture_is_cell plan ->
          let%map step_name, (_ : Stmt.t list) =
            compile_coroutine_plan env ~capture_is_cell plan
          in
          step_name)
    ; emit_prim_value =
        (fun prim ~applied -> Prim_emit.emit_curried prim ~applied)
    ; emit_intrinsic_value =
        (fun intr ~applied ->
          Intrinsic_emit.emit_curried ~runtime_types intr ~applied)
    ; emit_external_value = emit_js_extern_value
    ; static_exn_tag_expr
    }
  in
  env.persistent
  <- Some (Persistent.create ~treewalk ~runtime_types ~hooks:persistent_hooks);
  let%bind () =
    List.fold_result persistent_ids ~init:() ~f:(fun () id ->
      let%map (_ : Persistent.Lifted.t) = lift_persistent env id in
      ())
  in
  let top_fn_stmts = Queue.create () in
  let top_const_stmts = Queue.create () in
  let top_lazy_stmts = Queue.create () in
  let empty_ctx () =
    { Fn_ctx.scope = Mangle.Scope.copy top_scope
    ; ident_map = Typed.Ident.Map.empty
    ; cell_idents = Typed.Ident.Set.empty
    ; known_local_fns = Typed.Ident.Map.empty
    ; mutable_scope_idents = Typed.Ident.Set.empty
    ; self_tail = None
    ; tmp_counter = ref 0
    ; sizes = []
    }
  in
  let emit_lazy_force ~tid ~js_state ~js_err ~js_force ~result_expr ~init_stmts =
    let name_str = Typed.Toplevel_ident.to_string tid in
    let cycle_msg =
      sprintf
        "%s is used before its value is defined (a value may not depend on \
         itself)"
        name_str
    in
    let from_main_id = Ident.of_string "$fromMain" in
    let err_param = Ident.of_string "$e" in
    let fail_handler err_expr =
      [ Stmt.If
          { cond = Expr.Ident from_main_id
          ; then_ = [ Stmt.Throw err_expr ]
          ; else_ = []
          }
      ; Stmt.If
          { cond =
              Expr.Binop
                (Instanceof, err_expr, Expr.Ident (Ident.of_string "$Exn"))
          ; then_ =
              [ Stmt.Expr
                  (Expr.Call
                     ( Expr.Ident (Ident.of_string "$runtimeError")
                     , [ Expr.Binop
                           ( Add
                           , Expr.String
                               (sprintf "Initialization of %s raised " name_str)
                           , Expr.Call
                               ( Expr.Ident (Ident.of_string "$formatExnBrief")
                               , [ err_expr ] ) )
                       ] ))
              ]
          ; else_ = []
          }
      ; Stmt.Throw err_expr
      ]
    in
    Stmt.Function
      { name = js_force
      ; params = [ from_main_id ]
      ; body =
          [ Stmt.If
              { cond = Expr.Binop (Eq, Expr.Ident js_state, Expr.Int 2)
              ; then_ = [ Stmt.Return (Some result_expr) ]
              ; else_ = []
              }
          ; Stmt.If
              { cond = Expr.Binop (Eq, Expr.Ident js_state, Expr.Int 3)
              ; then_ = fail_handler (Expr.Ident js_err)
              ; else_ = []
              }
          ; Stmt.If
              { cond = Expr.Binop (Eq, Expr.Ident js_state, Expr.Int 1)
              ; then_ =
                  [ Stmt.Expr
                      (Expr.Call
                         ( Expr.Ident (Ident.of_string "$runtimeError")
                         , [ Expr.String cycle_msg ] ))
                  ]
              ; else_ = []
              }
          ; Stmt.Assign (Expr.Ident js_state, Expr.Int 1)
          ; Stmt.Try
              { body =
                  init_stmts
                  @ [ Stmt.Assign (Expr.Ident js_state, Expr.Int 2)
                    ; Stmt.Return (Some result_expr)
                    ]
              ; catch =
                  Some
                    ( err_param
                    , [ Stmt.Assign (Expr.Ident js_state, Expr.Int 3)
                      ; Stmt.Assign (Expr.Ident js_err, Expr.Ident err_param)
                      ]
                      @ fail_handler (Expr.Ident err_param) )
              ; finally = None
              }
          ]
      }
  in
  let%bind () =
    List.fold_result reachable_tids ~init:() ~f:(fun () tid ->
      match Hashtbl.find toplevel_info tid with
      | None -> Ok ()
      | Some (Fn { js_name; arity = _; top }) ->
        let args =
          match top.kind with
          | Function a -> Nonempty_list.to_list a
          | Value | Mut -> assert false
        in
        let%map fn_stmt =
          emit_named_function
            env
            (empty_ctx ())
            ~name:js_name
            ~self_binder:(Typed.Binder.Toplevel tid)
            ~args
            ~body:top.body
        in
        Queue.enqueue top_fn_stmts fn_stmt
      | Some (Js_extern_fn { js_name; symbol; js_sig }) ->
        let params =
          List.init js_sig.arity ~f:(fun i ->
            Ident.of_string (sprintf "$a%d" i))
        in
        let pre, call_expr =
          emit_js_extern_call
            ~symbol
            ~js_sig
            (List.map params ~f:(fun p -> Expr.Ident p))
        in
        Queue.enqueue
          top_fn_stmts
          (Stmt.Function
             { name = js_name
             ; params
             ; body = pre @ [ Stmt.Return (Some call_expr) ]
             });
        Ok ()
      | Some (Js_extern_val _) -> Ok ()
      | Some (Prim_alias { js_name; prim }) ->
        Queue.enqueue
          top_const_stmts
          (Stmt.Const (js_name, Prim_emit.emit_curried prim ~applied:[]));
        Ok ()
      | Some (Intrinsic_alias { js_name; intrinsic }) ->
        Queue.enqueue
          top_const_stmts
          (Stmt.Const
             ( js_name
             , Intrinsic_emit.emit_curried ~runtime_types intrinsic ~applied:[]
             ));
        Ok ()
      | Some (Instances { js_name; top }) ->
        let%map v =
          emit_instances
            env
            (empty_ctx ())
            (Typed.Binder.Toplevel tid)
            ~body:top.body
        in
        Queue.enqueue top_fn_stmts (Stmt.Const (js_name, v))
      | Some (Const_val { js_name; top }) ->
        let%map pre, v = emit_expr env (empty_ctx ()) top.body in
        List.iter pre ~f:(Queue.enqueue top_const_stmts);
        Queue.enqueue top_const_stmts (Stmt.Const (js_name, v))
      | Some (Lazy_val { js_val; js_state; js_err; js_force; top }) ->
        let%map body_stmts =
          emit_stmt env (empty_ctx ()) ~dest:(Assign js_val) top.body
        in
        Queue.enqueue top_lazy_stmts (Stmt.Let (js_state, Some (Expr.Int 0)));
        Queue.enqueue top_lazy_stmts (Stmt.Let (js_val, None));
        Queue.enqueue top_lazy_stmts (Stmt.Let (js_err, None));
        Queue.enqueue
          top_lazy_stmts
          (emit_lazy_force
             ~tid
             ~js_state
             ~js_err
             ~js_force
             ~result_expr:(Expr.Ident js_val)
             ~init_stmts:body_stmts)
      | Some (Mut { js_cell; js_state; js_err; js_force; top }) ->
        let ctx = empty_ctx () in
        let tmp_v = Fn_ctx.fresh_tmp ctx "$init" in
        let%map body_stmts = emit_stmt env ctx ~dest:(Assign tmp_v) top.body in
        Queue.enqueue top_lazy_stmts (Stmt.Let (js_state, Some (Expr.Int 0)));
        Queue.enqueue top_lazy_stmts (Stmt.Let (js_err, None));
        Queue.enqueue
          top_lazy_stmts
          (Stmt.Const
             ( js_cell
             , Expr.Call
                 (Expr.Ident (Ident.of_string "$cell"), [ Expr.Undefined ]) ));
        Queue.enqueue
          top_lazy_stmts
          (emit_lazy_force
             ~tid
             ~js_state
             ~js_err
             ~js_force
             ~result_expr:(Expr.Ident js_cell)
             ~init_stmts:
               ((Stmt.Let (tmp_v, None) :: body_stmts)
                @ [ Stmt.Assign
                      (Expr.Field (Expr.Ident js_cell, "$v"), Expr.Ident tmp_v)
                  ])))
  in
  let main_stmts =
    List.filter_map eval_order ~f:(fun tid ->
      match Hashtbl.find toplevel_info tid with
      | Some (Lazy_val { js_force; _ }) | Some (Mut { js_force; _ }) ->
        Some (Stmt.Expr (Expr.Call (Expr.Ident js_force, [ Expr.Bool true ])))
      | Some
          ( Fn _
          | Js_extern_fn _
          | Js_extern_val _
          | Prim_alias _
          | Intrinsic_alias _
          | Const_val _
          | Instances _ )
      | None -> None)
  in
  let main = Expr.Arrow { params = []; body = Arrow_body.Block main_stmts } in
  let%map run_main =
    match expect_tests with
    | None ->
      Ok
        (Stmt.Expr
           (Expr.Call (Expr.Ident (Ident.of_string "$runMain"), [ main ])))
    | Some tests ->
      let%map tests =
        List.map tests ~f:(fun test ->
          let ctx = empty_ctx () in
          let%map body = emit_stmt env ctx ~dest:Return test in
          Expr.Arrow { params = []; body = Arrow_body.Block body })
        |> Or_error.all
      in
      Stmt.Expr
        (Expr.Call
           (Expr.Ident (Ident.of_string "$runTests"), [ main; Expr.Array tests ]))
  in
  ( Queue.to_list top_fn_stmts
    @ Queue.to_list env.extra_top_fns
    @ Persistent.stmts (get_persistent env)
    @ Queue.to_list top_const_stmts
    @ Queue.to_list top_lazy_stmts
    @ [ run_main ]
  , Queue.to_list env.expect_points )
;;
