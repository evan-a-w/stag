open! Import
open Or_error.Let_syntax
open Js_ast

module Bind_mode = struct
  type t =
    | Const
    | Assign
end

module Context = struct
  type t =
    { resolve_var_ref : Typed.Var_ref.t -> (Stmt.t list * Expr.t) Or_error.t
    ; bind_ident : Typed.Ident.t -> Ident.t
    ; fresh_tmp : string -> Ident.t
    }
end

module Compiled = struct
  type t =
    | Always of Stmt.t list
    | Single_if of Expr.t * Stmt.t list
    | Fallthrough of Stmt.t list

  let to_stmts = function
    | Always stmts | Fallthrough stmts -> stmts
    | Single_if (cond, then_) -> [ Stmt.If { cond; then_; else_ = [] } ]
  ;;

  let guard cond = function
    | Always stmts -> Single_if (cond, stmts)
    | Single_if (c2, stmts) -> Single_if (Expr.Binop (And, cond, c2), stmts)
    | Fallthrough stmts ->
      Fallthrough [ Stmt.If { cond; then_ = stmts; else_ = [] } ]
  ;;

  let prepend prefix t =
    if List.is_empty prefix
    then t
    else (
      match t with
      | Always stmts -> Always (prefix @ stmts)
      | Single_if (cond, then_) ->
        Fallthrough (prefix @ [ Stmt.If { cond; then_; else_ = [] } ])
      | Fallthrough stmts -> Fallthrough (prefix @ stmts))
  ;;
end

let emit_bind (mode : Bind_mode.t) (id : Ident.t) (rhs : Expr.t) =
  match mode with
  | Const -> Stmt.Const (id, rhs)
  | Assign -> Stmt.Assign (Expr.Ident id, rhs)
;;

let ensure_ident (ctx : Context.t) (scrut : Expr.t) =
  match scrut with
  | Expr.Ident _ -> [], scrut
  | _ ->
    let tmp = ctx.fresh_tmp "$p" in
    [ Stmt.Const (tmp, scrut) ], Expr.Ident tmp
;;

let field_name (f : Typed.Field_ref.t) = f.record.fields.(f.index).name

let rec compile_pat
  (ctx : Context.t)
  ~(bind_mode : Bind_mode.t)
  ~(scrut : Expr.t)
  (pat : Typed.Pattern.t)
  ~(on_match : Compiled.t)
  : Compiled.t Or_error.t
  =
  match pat.desc with
  | Any | Lit Unit -> Ok on_match
  | Error _ ->
    Ok
      (Compiled.Always
         [ Stmt.Expr
             (Expr.Call
                ( Expr.Ident (Ident.of_string "$reachedError")
                , [ Expr.String (Loc.to_string pat.loc) ] ))
         ])
  | Var id ->
    if id.wildcard
    then Ok on_match
    else
      Ok
        (Compiled.prepend
           [ emit_bind bind_mode (ctx.bind_ident id) scrut ]
           on_match)
  | Lit (Int n) ->
    Ok (Compiled.guard (Expr.Binop (Eq, scrut, Expr.Bigint n)) on_match)
  | Lit (Bool true) -> Ok (Compiled.guard scrut on_match)
  | Lit (Bool false) -> Ok (Compiled.guard (Expr.Unop (Not, scrut)) on_match)
  | Lit (String s) ->
    Ok (Compiled.guard (Expr.Binop (Eq, scrut, Expr.String s)) on_match)
  | Lit (Char c) ->
    Ok
      (Compiled.guard
         (Expr.Binop (Eq, scrut, Expr.Int (Char.to_int c)))
         on_match)
  | Tuple pats ->
    let bind_stmts, scrut =
      if List.length pats > 1 then ensure_ident ctx scrut else [], scrut
    in
    let%map body =
      compile_sub_pats
        ctx
        ~bind_mode
        (List.mapi pats ~f:(fun i p -> Expr.Index (scrut, Expr.Int i), p))
        ~on_match
    in
    Compiled.prepend bind_stmts body
  | Array { items; open_ } ->
    let bind_stmts, scrut = ensure_ident ctx scrut in
    let n = List.length items in
    let len_op : Binop.t = if open_ then Ge else Eq in
    let cond = Expr.Binop (len_op, Expr.Field (scrut, "$len"), Expr.Int n) in
    let buf_expr = Expr.Field (scrut, "$buf") in
    let%map body =
      compile_sub_pats
        ctx
        ~bind_mode
        (List.mapi items ~f:(fun i p -> Expr.Index (buf_expr, Expr.Int i), p))
        ~on_match
    in
    Compiled.prepend bind_stmts (Compiled.guard cond body)
  | Deref inner ->
    let d = ctx.fresh_tmp "$d" in
    let%map body =
      compile_pat ctx ~bind_mode ~scrut:(Expr.Ident d) inner ~on_match
    in
    Compiled.prepend
      [ Stmt.Const
          (d, Expr.Call (Expr.Ident (Ident.of_string "$deref"), [ scrut ]))
      ]
      body
  | Construct (ctor, args) ->
    let bind_stmts, scrut =
      if Typed.Constructor_ref.is_exception ctor || not (List.is_empty args)
      then ensure_ident ctx scrut
      else [], scrut
    in
    if Typed.Constructor_ref.is_exception ctor
    then (
      let cond =
        Expr.Binop
          ( And
          , Expr.Binop (Instanceof, scrut, Expr.Ident (Ident.of_string "$Exn"))
          , Expr.Binop
              ( Eq
              , Expr.Field (scrut, "$exnTag")
              , Expr.String (Canonical_name.to_string ctor.name) ) )
      in
      let args_expr = Expr.Field (scrut, "$args") in
      let%map body =
        compile_sub_pats
          ctx
          ~bind_mode
          (List.mapi args ~f:(fun i p -> Expr.Index (args_expr, Expr.Int i), p))
          ~on_match
      in
      Compiled.prepend bind_stmts (Compiled.guard cond body))
    else (
      let cond =
        Expr.Binop (Eq, Expr.Field (scrut, "$tag"), Expr.String ctor.name.name)
      in
      let%map body =
        compile_sub_pats
          ctx
          ~bind_mode
          (List.mapi args ~f:(fun i p -> Expr.Field (scrut, sprintf "_%d" i), p))
          ~on_match
      in
      Compiled.prepend bind_stmts (Compiled.guard cond body))
  | Record fields ->
    let bind_stmts, scrut =
      if List.length fields > 1 then ensure_ident ctx scrut else [], scrut
    in
    let%map body =
      compile_sub_pats
        ctx
        ~bind_mode
        (List.map fields ~f:(fun (f, p) -> Expr.Field (scrut, field_name f), p))
        ~on_match
    in
    Compiled.prepend bind_stmts body
  | Poly_variant (tag, pat_opt) ->
    let bind_stmts, scrut =
      if Option.is_some pat_opt then ensure_ident ctx scrut else [], scrut
    in
    let cond = Expr.Binop (Eq, Expr.Field (scrut, "$poly"), Expr.String tag) in
    let%map body =
      match pat_opt with
      | None -> Ok on_match
      | Some inner ->
        compile_pat
          ctx
          ~bind_mode
          ~scrut:(Expr.Field (scrut, "$v"))
          inner
          ~on_match
    in
    Compiled.prepend bind_stmts (Compiled.guard cond body)
  | Poly_record { fields; rest } ->
    let bind_stmts, scrut = ensure_ident ctx scrut in
    let after_fields =
      match rest with
      | Closed | Open -> on_match
      | Bind id ->
        if id.wildcard
        then on_match
        else (
          let excluded =
            Expr.Array (List.map fields ~f:(fun (k, _) -> Expr.String k))
          in
          let rest_expr =
            Expr.Call
              (Expr.Ident (Ident.of_string "$polyRest"), [ scrut; excluded ])
          in
          Compiled.prepend
            [ emit_bind bind_mode (ctx.bind_ident id) rest_expr ]
            on_match)
    in
    let%map body =
      compile_sub_pats
        ctx
        ~bind_mode
        (List.map fields ~f:(fun (k, p) -> Expr.Field (scrut, k), p))
        ~on_match:after_fields
    in
    Compiled.prepend bind_stmts body
  | Dynamic_exception { tag; arg_tys = _; modalities = _; args } ->
    let bind_stmts, scrut = ensure_ident ctx scrut in
    let%bind tag_stmts, tag_expr =
      match tag with
      | Local vr -> ctx.resolve_var_ref vr
      | Package_slot { pkg; index; slot_kinds = _ } ->
        let%map pkg_stmts, pkg_expr = ctx.resolve_var_ref pkg in
        pkg_stmts, Expr.Index (pkg_expr, Expr.Int index)
    in
    let cond =
      Expr.Binop
        ( And
        , Expr.Binop (Instanceof, scrut, Expr.Ident (Ident.of_string "$Exn"))
        , Expr.Binop
            (Eq, Expr.Field (scrut, "$exnTag"), Expr.Field (tag_expr, "$exnTag"))
        )
    in
    let args_expr = Expr.Field (scrut, "$args") in
    let%map body =
      compile_sub_pats
        ctx
        ~bind_mode
        (List.mapi args ~f:(fun i p -> Expr.Index (args_expr, Expr.Int i), p))
        ~on_match
    in
    Compiled.prepend (bind_stmts @ tag_stmts) (Compiled.guard cond body)
  | Or (p1, p2) ->
    let bind_stmts, scrut = ensure_ident ctx scrut in
    let bound_idents =
      Typed.Pattern.idents p1 |> List.filter ~f:(fun id -> not id.wildcard)
    in
    let decls =
      match bind_mode with
      | Const ->
        List.map bound_idents ~f:(fun id -> Stmt.Let (ctx.bind_ident id, None))
      | Assign -> []
    in
    let ok_id = ctx.fresh_tmp "$or" in
    let set_ok =
      Compiled.Always [ Stmt.Assign (Expr.Ident ok_id, Expr.Bool true) ]
    in
    let%bind s1 =
      compile_pat ctx ~bind_mode:Assign ~scrut p1 ~on_match:set_ok
    in
    let%bind s2 =
      compile_pat ctx ~bind_mode:Assign ~scrut p2 ~on_match:set_ok
    in
    let stmts =
      bind_stmts
      @ decls
      @ [ Stmt.Let (ok_id, Some (Expr.Bool false)) ]
      @ Compiled.to_stmts s1
      @ [ Stmt.If
            { cond = Expr.Unop (Not, Expr.Ident ok_id)
            ; then_ = Compiled.to_stmts s2
            ; else_ = []
            }
        ; Stmt.If
            { cond = Expr.Ident ok_id
            ; then_ = Compiled.to_stmts on_match
            ; else_ = []
            }
        ]
    in
    Ok (Compiled.Fallthrough stmts)

and compile_sub_pats ctx ~bind_mode pairs ~on_match =
  List.fold_right pairs ~init:(Ok on_match) ~f:(fun (sub_scrut, sub_pat) acc ->
    let%bind acc in
    compile_pat ctx ~bind_mode ~scrut:sub_scrut sub_pat ~on_match:acc)
;;

let compile_match_cases
  ctx
  ~bind_mode
  ~(scrut : Ident.t)
  ~cases
  ~on_fail
  ~arms_always_exit
  =
  let scrut_expr = Expr.Ident scrut in
  if arms_always_exit
  then (
    let rec go = function
      | [] -> Ok on_fail
      | (pat, arm_stmts) :: rest ->
        let%bind compiled =
          compile_pat
            ctx
            ~bind_mode
            ~scrut:scrut_expr
            pat
            ~on_match:(Compiled.Always arm_stmts)
        in
        (match compiled with
         | Always stmts -> Ok stmts
         | Single_if (cond, then_) ->
           let%map else_ = go rest in
           [ Stmt.If { cond; then_; else_ } ]
         | Fallthrough stmts ->
           let%map rest_stmts = go rest in
           stmts @ rest_stmts)
    in
    go cases)
  else (
    (* Try a clean if/else-if chain; fall back to [$m] flag only when a case
       produces a [Fallthrough] before subsequent cases. *)
    let rec go_chain = function
      | [] -> Ok (Some on_fail)
      | (pat, arm_stmts) :: rest ->
        let%bind compiled =
          compile_pat
            ctx
            ~bind_mode
            ~scrut:scrut_expr
            pat
            ~on_match:(Compiled.Always arm_stmts)
        in
        (match compiled with
         | Always stmts -> Ok (Some stmts)
         | Single_if (cond, then_) ->
           let%map rest_opt = go_chain rest in
           Option.map rest_opt ~f:(fun else_ ->
             [ Stmt.If { cond; then_; else_ } ])
         | Fallthrough _ -> Ok None)
    in
    let%bind chained = go_chain cases in
    match chained with
    | Some stmts -> Ok stmts
    | None ->
      let matched = ctx.fresh_tmp "$m" in
      let rec go_flagged ~first = function
        | [] ->
          if first
          then Ok on_fail
          else
            Ok
              [ Stmt.If
                  { cond = Expr.Unop (Not, Expr.Ident matched)
                  ; then_ = on_fail
                  ; else_ = []
                  }
              ]
        | (pat, arm_stmts) :: rest ->
          let arm_with_flag =
            Stmt.Assign (Expr.Ident matched, Expr.Bool true) :: arm_stmts
          in
          let%bind compiled =
            compile_pat
              ctx
              ~bind_mode
              ~scrut:scrut_expr
              pat
              ~on_match:(Compiled.Always arm_with_flag)
          in
          let stmts = Compiled.to_stmts compiled in
          let wrapped =
            if first
            then stmts
            else
              [ Stmt.If
                  { cond = Expr.Unop (Not, Expr.Ident matched)
                  ; then_ = stmts
                  ; else_ = []
                  }
              ]
          in
          (match compiled with
           | Always _ -> Ok wrapped
           | Single_if _ | Fallthrough _ ->
             let%map rest_stmts = go_flagged ~first:false rest in
             wrapped @ rest_stmts)
      in
      let%map body = go_flagged ~first:true cases in
      Stmt.Let (matched, Some (Expr.Bool false)) :: body)
;;
