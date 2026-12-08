open! Import
open Or_error.Let_syntax

module Ctx = struct
  type t =
    { stamps : Stamp_counter.t
    ; budget : Budget.t
    ; find_ident_info : Typed.Ident.t -> Typed.Ident_info.t
    ; add_ident_info : ident:Typed.Ident.t -> info:Typed.Ident_info.t -> unit
    }
end

module Traverse_or_error = Typed.Expr.Traverse (struct
    type 'a t = 'a Or_error.t

    let return = Or_error.return

    let bind x ~(f @ local) =
      match x with
      | Ok x -> f x
      | Error _ as error -> error
    ;;
  end)

let map_children ~depth (expr : Typed.Expr.t) ~(f @ local) =
  Traverse_or_error.map_children expr ~f:(fun child expr ->
    f ~depth:(depth + child.depth) expr)
  [@nontail]
;;

let fresh_like (ctx : Ctx.t) (ident : Typed.Ident.t) ~info =
  let fresh = Typed.Ident.refresh ctx.stamps ident in
  ctx.add_ident_info ~ident:fresh ~info;
  fresh
;;

let instantiate
  (ctx : Ctx.t)
  (code : Typed.Expr.t)
  ~code_viewpoint
  ~splice_viewpoint
  ~entry
  =
  let renames = Typed.Ident.Table.create () in
  (* An or-pattern binds each of its idents on both sides. *)
  let fresh ident =
    Hashtbl.find_or_add renames ident ~default:(fun () ->
      fresh_like ctx ident ~info:(ctx.find_ident_info ident))
  in
  (* A persistent local the code does not bind is one embedded in it, bound
     outside it to its value; any other is bound in the code. *)
  let rename_binder ~persistent : Typed.Binder.t -> Typed.Binder.t = function
    | Local ident ->
      (match Hashtbl.find renames ident with
       | Some ident -> Local ident
       | None when persistent -> Local ident
       | None ->
         raise_s
           [%message
             "Code_instantiate.instantiate: a local the code does not bind"
               (ident : Typed.Ident.t)])
    | Toplevel _ as binder -> binder
  in
  let rename_annots =
    List.map ~f:(fun (ident, annot) -> Hashtbl.find_exn renames ident, annot)
  in
  let rec pattern ({ desc; _ } as node : Typed.Pattern.t) =
    let desc : Typed.Pattern.t Typed.Pattern.Desc.t =
      match desc with
      | (Any | Lit _) as desc -> desc
      | Var ident -> Var (fresh ident)
      | Tuple patterns -> Tuple (List.map patterns ~f:pattern)
      | Array { items; open_ } ->
        Array { items = List.map items ~f:pattern; open_ }
      | Deref inner -> Deref (pattern inner)
      | Error patterns -> Error (List.map patterns ~f:pattern)
      | Or (left, right) -> Or (pattern left, pattern right)
      | Construct (constructor, patterns) ->
        Construct (constructor, List.map patterns ~f:pattern)
      | Record fields ->
        Record (List.map fields ~f:(fun (field, p) -> field, pattern p))
      | Poly_variant (tag, arg) -> Poly_variant (tag, Option.map arg ~f:pattern)
      | Poly_record { fields; rest } ->
        let fields = List.map fields ~f:(fun (label, p) -> label, pattern p) in
        let rest : Typed.Pattern.Rest.t =
          match rest with
          | (Closed | Open) as rest -> rest
          | Bind ident -> Bind (fresh ident)
        in
        Poly_record { fields; rest }
    in
    { node with desc }
  in
  let rec go ~depth (expr : Typed.Expr.t) =
    Budget.step ctx.budget ~loc:expr.loc ~f:(fun () -> go_step ~depth expr)
    [@nontail]
  and go_step ~depth (expr : Typed.Expr.t) =
    match expr.desc with
    | Var (Free name, _) when depth = 0 ->
      (match entry name with
       | Some (var_ref, views) ->
         let replaced = { expr with desc = Var (var_ref, views) } in
         if Module_path.equal code_viewpoint splice_viewpoint
         then Ok replaced
         else
           Ok
             { expr with
               desc =
                 In_viewpoint
                   { viewpoint = splice_viewpoint
                   ; sealed_ty = None
                   ; expr = replaced
                   }
             }
       | None -> Ok expr)
    | _ ->
      let desc : Typed.Expr.t Typed.Expr.Desc.t =
        match expr.desc with
        | Assign (Free name, views, value) when depth = 0 ->
          let var_ref, views =
            Option.value (entry name) ~default:(Typed.Var_ref.Free name, views)
          in
          Assign (var_ref, views, value)
        | Var (Bound binder, views) ->
          Var (Bound (rename_binder ~persistent:false binder), views)
        | Var (Persistent binder, views) ->
          Var (Persistent (rename_binder ~persistent:true binder), views)
        | Assign (Bound binder, views, value) ->
          Assign (Bound (rename_binder ~persistent:false binder), views, value)
        | Assign (Persistent binder, views, value) ->
          Assign
            (Persistent (rename_binder ~persistent:true binder), views, value)
        | Let_mut let_ -> Let_mut { let_ with ident = fresh let_.ident }
        | Let let_ ->
          let ident = fresh let_.ident in
          let args = List.map let_.args ~f:fresh in
          Let { let_ with ident; args; annots = rename_annots let_.annots }
        | Fun fun_ ->
          let args = Nonempty_list.map fun_.args ~f:fresh in
          Fun { fun_ with args; annots = rename_annots fun_.annots }
        | Match { scrutinee; cases; exception_cases } ->
          let rename = List.map ~f:(fun (p, body) -> pattern p, body) in
          Match
            { scrutinee
            ; cases = rename cases
            ; exception_cases = rename exception_cases
            }
        | Splice { code; subs = Implicit providers } ->
          Splice
            { code
            ; subs =
                Implicit
                  (Map.map
                     providers
                     ~f:
                       (Typed.Provider.map_binder
                          ~f:(rename_binder ~persistent:false)))
            }
        | desc -> desc
      in
      map_children ~depth { expr with desc } ~f:go
  in
  go ~depth:0 code
;;

(* [code], spliced at [level] with [subs]. *)
let splice_code
  (ctx : Ctx.t)
  (code : Typed.Expr.t)
  ~code_viewpoint
  ~splice_viewpoint
  ~sealed_ty
  ~loc
  ~(subs : Typed.Expr.t Typed.Expr.Subs.t)
  ~level
  =
  let wrap instantiated =
    if Module_path.equal code_viewpoint splice_viewpoint
    then instantiated
    else
      { Typed.Expr.desc =
          In_viewpoint
            { viewpoint = code_viewpoint
            ; sealed_ty = Some sealed_ty
            ; expr = instantiated
            }
      ; ty = sealed_ty
      ; loc
      ; made = Typed.Expr.Made.none
      }
  in
  match subs with
  | Implicit providers ->
    let%map code =
      instantiate ctx code ~code_viewpoint ~splice_viewpoint ~entry:(fun name ->
        Map.find providers name
        |> Option.bind ~f:Typed.Provider.binder
        |> Option.map ~f:(fun binder -> Typed.Var_ref.Bound binder, []))
    in
    wrap code
  | Explicit subs ->
    (* A variable is substituted as itself, so that the code assigns it if it is
       mutable, and reads its value when it does. *)
    let subs =
      List.map subs ~f:(fun (name, (sub : Typed.Expr.t)) ->
        match sub.desc with
        | Var (((Bound _ | Persistent _ | By_symbol _) as var_ref), views) ->
          name, First (var_ref, views)
        | _ ->
          ( name
          , Second
              ( fresh_like
                  ctx
                  (Typed.Ident.create ~name ~stamp:0)
                  ~info:{ Typed.Ident_info.ty = sub.ty; level; mode = None }
              , sub ) ))
    in
    let entries =
      String.Map.of_alist_reduce
        (List.map subs ~f:(fun (name, sub) ->
           ( name
           , match sub with
             | First entry -> entry
             | Second ((ident : Typed.Ident.t), _) ->
               Typed.Var_ref.Bound (Local ident), [] )))
        ~f:(fun first _ -> first)
    in
    let%map code =
      instantiate
        ctx
        code
        ~code_viewpoint
        ~splice_viewpoint
        ~entry:(Map.find entries)
    in
    let code = wrap code in
    let subs =
      List.filter_map subs ~f:(fun (name, sub) ->
        Either.Second.to_option sub
        |> Option.map ~f:(fun (ident, sub) -> name, ident, sub))
    in
    List.fold_right subs ~init:code ~f:(fun (_, ident, sub) in_ ->
      { Typed.Expr.desc =
          Let
            { ident
            ; args = []
            ; annots = []
            ; result_annot = None
            ; mode = None
            ; generalized = false
            ; body = sub
            ; in_
            }
      ; ty = in_.ty
      ; loc = in_.loc
      ; made = Typed.Expr.Made.none
      })
;;

let in_viewpoint ~viewpoint (expr : Typed.Expr.t) : Typed.Expr.t =
  { desc = In_viewpoint { viewpoint; sealed_ty = None; expr }
  ; ty = expr.ty
  ; loc = expr.loc
  ; made = Typed.Expr.Made.none
  }
;;

let toplevel_splice ctx code ~code_viewpoint ~splice_viewpoint ~entry =
  let%map instantiated =
    instantiate ctx code ~code_viewpoint ~splice_viewpoint ~entry
  in
  if Module_path.equal code_viewpoint splice_viewpoint
  then instantiated
  else in_viewpoint ~viewpoint:code_viewpoint instantiated
;;

module Binders = struct
  type t =
    | Keep
    | Remove

  let rec has_quote (expr : Typed.Expr.t) =
    match expr.desc with
    | Quote _ -> true
    | _ ->
      Typed.Expr.fold_children expr ~init:false ~f:(fun found _ child ->
        found || has_quote child)
  ;;

  let after_run checked = if has_quote checked then Keep else Remove
end

let with_run_copy
  (ctx : Ctx.t)
  code
  ~viewpoint
  ~level
  ~compile_time
  ~remove_ident_info
  ~f
  =
  let run_level =
    if compile_time then Int.min (-1) (level - 1) else level - 1
  in
  let delta = level - run_level in
  let binders = Queue.create () in
  let ctx =
    { ctx with
      add_ident_info =
        (fun ~ident ~(info : Typed.Ident_info.t) ->
          Queue.enqueue binders ident;
          ctx.add_ident_info
            ~ident
            ~info:{ info with level = info.level - delta })
    }
  in
  let remove () = Queue.iter binders ~f:remove_ident_info in
  match
    let%bind copy =
      instantiate
        ctx
        code
        ~code_viewpoint:viewpoint
        ~splice_viewpoint:viewpoint
        ~entry:(fun _ -> None)
    in
    f (in_viewpoint ~viewpoint copy) ~run_level
  with
  | exception exn ->
    remove ();
    raise exn
  | Ok (result, Binders.Keep) -> Ok result
  | Ok (result, Remove) ->
    remove ();
    Ok result
  | Error _ as error ->
    remove ();
    error
;;
