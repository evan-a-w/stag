open! Import
open Or_error.Let_syntax

module Ctx = struct
  type t =
    { stamps : Stamp_counter.t
    ; budget : Budget.t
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

(* How a copy's binders get their infos: from the code's, or from the check that
   owns them, which checks the copy. *)
module Binders = struct
  type t =
    | Copied
    | Owned of Typed.Ident.Owner.t
end

let instantiate_with
  ?(captured = Typed.Ident.Map.empty)
  ?(keep_unbound = false)
  ~(binders : Binders.t)
  (ctx : Ctx.t)
  (code : Typed.Expr.t)
  ~code_viewpoint
  ~splice_viewpoint
  ~entry
  =
  let renames = Typed.Ident.Table.create () in
  let exception Missing_info of Error.t in
  (* An or-pattern binds each of its idents on both sides. *)
  let fresh ident =
    Hashtbl.find_or_add renames ident ~default:(fun () ->
      match binders with
      | Owned owner -> Typed.Ident.refresh ~owner ctx.stamps ident
      | Copied ->
        (match Typed.Ident.info ident with
         | Ok info -> Typed.Ident.refresh ~info ctx.stamps ident
         | Error error -> raise (Missing_info error)))
  in
  (* A persistent local the code does not bind is one embedded in it, bound
     outside it to its value, as [captured] renames it; any other is bound in
     the code. *)
  let rename_binder ~persistent : Typed.Binder.t -> Typed.Binder.t = function
    | Local ident ->
      (match Hashtbl.find renames ident with
       | Some ident -> Local ident
       | None when persistent || keep_unbound ->
         Local (Option.value (Map.find captured ident) ~default:ident)
       | None ->
         raise_s
           [%message
             "Code_instantiate.instantiate: a local the code does not bind"
               (ident : Typed.Ident.t)])
    | Toplevel _ as binder -> binder
  in
  let rename_var_ref ~depth : Typed.Var_ref.t -> Typed.Var_ref.t = function
    | Bound binder -> Bound (rename_binder ~persistent:false binder)
    | Persistent binder -> Persistent (rename_binder ~persistent:true binder)
    | Free name when depth = 0 ->
      (match entry name with
       | Some (var_ref, _) -> var_ref
       | None -> Free name)
    | (Free _ | By_symbol _ | Prim _ | Intrinsic _) as vr -> vr
  in
  let rename_local_ident ident =
    match Hashtbl.find renames ident with
    | Some ident -> ident
    | None ->
      (match Map.find captured ident with
       | Some ident -> ident
       | None when keep_unbound -> ident
       | None ->
         raise_s
           [%message
             "Code_instantiate.instantiate: a local the code does not bind"
               (ident : Typed.Ident.t)])
  in
  let rename_annots =
    List.map ~f:(fun (ident, annot) -> Hashtbl.find_exn renames ident, annot)
  in
  let rec pattern ~depth ({ desc; _ } as node : Typed.Pattern.t) =
    let pat = pattern ~depth in
    let desc : Typed.Pattern.t Typed.Pattern.Desc.t =
      match desc with
      | (Any | Lit _) as desc -> desc
      | Var ident -> Var (fresh ident)
      | Tuple patterns -> Tuple (List.map patterns ~f:pat)
      | Array { items; open_ } -> Array { items = List.map items ~f:pat; open_ }
      | Deref inner -> Deref (pat inner)
      | Error patterns -> Error (List.map patterns ~f:pat)
      | Or (left, right) -> Or (pat left, pat right)
      | Construct (constructor, patterns) ->
        Construct (constructor, List.map patterns ~f:pat)
      | Record fields ->
        Record (List.map fields ~f:(fun (field, p) -> field, pat p))
      | Poly_variant (tag, arg) -> Poly_variant (tag, Option.map arg ~f:pat)
      | Poly_record { fields; rest } ->
        let fields = List.map fields ~f:(fun (label, p) -> label, pat p) in
        let rest : Typed.Pattern.Rest.t =
          match rest with
          | (Closed | Open) as rest -> rest
          | Bind ident -> Bind (fresh ident)
        in
        Poly_record { fields; rest }
      | Dynamic_exception { tag; arg_tys; modalities; args } ->
        let tag : Typed.Exn_tag_ref.t =
          match tag with
          | Local tag_ref -> Local (rename_var_ref ~depth tag_ref)
          | Package_slot { pkg; index; slot_kinds } ->
            Package_slot { pkg = rename_var_ref ~depth pkg; index; slot_kinds }
        in
        Dynamic_exception
          { tag; arg_tys; modalities; args = List.map args ~f:pat }
    in
    { node with desc }
  in
  let rec go ~depth (expr : Typed.Expr.t) =
    match expr.desc with
    | Settled_splice settled ->
      (* Transparent, not a step of its own. *)
      go ~depth (Typed.Expr.Settled_splice.settled_exn settled)
    | _ ->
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
        | Coroutine coroutine ->
          Coroutine
            { coroutine with
              arg = pattern ~depth coroutine.arg
            ; reached = List.map coroutine.reached ~f:rename_local_ident
            ; instances =
                List.map
                  (Typed.Expr.Instance_slot.may_hold
                     coroutine.instances
                     coroutine.held)
                  ~f:(fun slot ->
                    let ident =
                      match slot.value with
                      | Some _ -> fresh slot.ident
                      | None -> rename_local_ident slot.ident
                    in
                    { slot with ident })
            }
        | Match { scrutinee; cases; exception_cases } ->
          let rename = List.map ~f:(fun (p, body) -> pattern ~depth p, body) in
          Match
            { scrutinee
            ; cases = rename cases
            ; exception_cases = rename exception_cases
            }
        | Pack { slots; slot_kinds } ->
          let slots =
            List.map slots ~f:(function
              | Typed.Expr.Pack_slot.Mut (Local ident) ->
                Typed.Expr.Pack_slot.Mut (Local (rename_local_ident ident))
              | Exn (Local tag_ref) ->
                Exn (Local (rename_var_ref ~depth tag_ref))
              | ( Val _
                | Mut (Toplevel _ | Package_slot _)
                | Exn (Static _ | Package_slot _) ) as slot -> slot)
          in
          Pack { slots; slot_kinds }
        | Dynamic_exn_construct { source = Local tag_ref; modalities; args } ->
          Dynamic_exn_construct
            { source = Local (rename_var_ref ~depth tag_ref); modalities; args }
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
  try go ~depth:0 code with
  | Missing_info error -> Error error
;;

let instantiate ctx code = instantiate_with ~binders:Copied ctx code

let refresh stamps expr =
  instantiate_with
    ~keep_unbound:true
    ~binders:Copied
    { stamps; budget = Budget.create Limits.unlimited }
    expr
    ~code_viewpoint:(Module_path.program [])
    ~splice_viewpoint:(Module_path.program [])
    ~entry:(fun _ -> None)
  |> Or_error.ok_exn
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
              ( Typed.Ident.fresh
                  ctx.stamps
                  name
                  ~info:
                    { Typed.Ident_info.ty = sub.ty
                    ; level
                    ; mode = None
                    ; polymorphic = false
                    }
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
            ; yielding = false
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

let toplevel_splice ctx code ~owner ~code_viewpoint ~splice_viewpoint ~entry =
  let%map instantiated =
    instantiate_with
      ~binders:(Owned owner)
      ctx
      code
      ~code_viewpoint
      ~splice_viewpoint
      ~entry
  in
  if Module_path.equal code_viewpoint splice_viewpoint
  then instantiated
  else in_viewpoint ~viewpoint:code_viewpoint instantiated
;;

let with_run_copy
  (ctx : Ctx.t)
  code
  ~captured
  ~viewpoint
  ~level
  ~compile_time
  ~f
  =
  let run_level =
    if compile_time then Int.min (-1) (level - 1) else level - 1
  in
  let owner = Typed.Ident.Owner.create () in
  let%bind captured =
    List.map captured ~f:(fun ident ->
      let%map info = Typed.Ident.info ident in
      (* The check gives the copy its mode. *)
      ( ident
      , Typed.Ident.refresh
          ~owner
          ~info:{ info with mode = None }
          ctx.stamps
          ident ))
    |> Or_error.all
    |> Or_error.map ~f:Typed.Ident.Map.of_alist_exn
  in
  let%bind copy =
    instantiate_with
      ~captured
      ~binders:(Owned owner)
      ctx
      code
      ~code_viewpoint:viewpoint
      ~splice_viewpoint:viewpoint
      ~entry:(fun _ -> None)
  in
  f (in_viewpoint ~viewpoint copy) ~run_level ~owner ~captured
;;
