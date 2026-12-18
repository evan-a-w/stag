open! Import
open Or_error.Let_syntax
open Js_ast

module Hooks = struct
  type t =
    { emit_expr :
        cell_idents:Typed.Ident.Set.t
        -> mutable_scope_idents:Typed.Ident.Set.t
        -> ident_map:Ident.t Typed.Ident.Map.t
        -> Typed.Expr.t
        -> (Stmt.t list * Expr.t) Or_error.t
    ; emit_expr_drop :
        cell_idents:Typed.Ident.Set.t
        -> mutable_scope_idents:Typed.Ident.Set.t
        -> ident_map:Ident.t Typed.Ident.Map.t
        -> Typed.Expr.t
        -> Stmt.t list Or_error.t
    ; emit_binding :
        cell_idents:Typed.Ident.Set.t
        -> mutable_scope_idents:Typed.Ident.Set.t
        -> ident_map:Ident.t Typed.Ident.Map.t
        -> Suspension_plan.Stmt.Binding.t
        -> (Stmt.t list * Expr.t) Or_error.t
    ; resolve_var_ref :
        cell_idents:Typed.Ident.Set.t
        -> ident_map:Ident.t Typed.Ident.Map.t
        -> Typed.Var_ref.t
        -> (Stmt.t list * Expr.t) Or_error.t
    }
end

let rec place_root_local (expr : Typed.Expr.t) : Typed.Ident.t option =
  let expr = Typed.Expr.unwrap expr in
  match expr.desc with
  | Var ((Bound (Local id) | Persistent (Local id)), _) -> Some id
  | Field (inner, _) | Poly_field (inner, _) -> place_root_local inner
  | _ -> None
;;

let local_cell_idents (plan : Suspension_plan.t) : Typed.Ident.Set.t =
  let let_muts = Typed.Ident.Hash_set.create () in
  List.iter (Suspension_plan.blocks plan) ~f:(fun block ->
    List.iter block.stmts ~f:(function
      | Declare ident | Let_mut { ident; _ } -> Hash_set.add let_muts ident
      | Initialise _ | Let _ | Drop _ | Let_binding _ -> ()));
  let cells = Typed.Ident.Hash_set.create () in
  Hash_set.iter let_muts ~f:(fun id ->
    if Suspension_plan.is_shared_cell plan id then Hash_set.add cells id);
  let mark_if_mut id = if Hash_set.mem let_muts id then Hash_set.add cells id in
  let rec walk (expr : Typed.Expr.t) =
    (match expr.desc with
     | Addr place -> Option.iter (place_root_local place) ~f:mark_if_mut
     | Store (place, _) -> Option.iter (place_root_local place) ~f:mark_if_mut
     | Pack { slots; _ } ->
       List.iter slots ~f:(function
         | Typed.Expr.Pack_slot.Mut (Local id) -> mark_if_mut id
         | Val _ | Mut (Toplevel _ | Package_slot _) | Exn _ -> ())
     | Fun { body; _ } ->
       Typed.Expr.iter_own_refs body ~f:(function
         | Binder (Local id) -> mark_if_mut id
         | Binder (Toplevel _) | Free _ -> ());
       let rec walk_nested e =
         Typed.Expr.iter_own_refs e ~f:(function
           | Binder (Local id) -> mark_if_mut id
           | Binder (Toplevel _) | Free _ -> ());
         Typed.Expr.iter_children e ~f:(fun _ sub -> walk_nested sub)
       in
       walk_nested body
     | Let { args = _ :: _; body; _ } ->
       let rec walk_nested e =
         Typed.Expr.iter_own_refs e ~f:(function
           | Binder (Local id) -> mark_if_mut id
           | Binder (Toplevel _) | Free _ -> ());
         Typed.Expr.iter_children e ~f:(fun _ sub -> walk_nested sub)
       in
       walk_nested body
     | Coroutine { body; reached; _ } ->
       List.iter reached ~f:mark_if_mut;
       let rec walk_nested e =
         Typed.Expr.iter_own_refs e ~f:(function
           | Binder (Local id) -> mark_if_mut id
           | Binder (Toplevel _) | Free _ -> ());
         Typed.Expr.iter_children e ~f:(fun _ sub -> walk_nested sub)
       in
       walk_nested body
     | _ -> ());
    Typed.Expr.iter_children expr ~f:(fun _ sub -> walk sub)
  in
  List.iter (Suspension_plan.exprs plan) ~f:walk;
  List.iter
    (Suspension_plan.bindings plan)
    ~f:(fun (binding : Suspension_plan.Stmt.Binding.t) ->
      let rec walk_nested e =
        Typed.Expr.iter_own_refs e ~f:(function
          | Binder (Local id) -> mark_if_mut id
          | Binder (Toplevel _) | Free _ -> ());
        Typed.Expr.iter_children e ~f:(fun _ sub -> walk_nested sub)
      in
      match binding.args with
      | [] -> walk binding.body
      | _ :: _ -> walk_nested binding.body);
  Typed.Ident.Set.of_hash_set cells
;;

let collect_local_idents (plan : Suspension_plan.t) : Typed.Ident.t list =
  let seen = Typed.Ident.Hash_set.create () in
  let order = Queue.create () in
  let add id =
    if (not id.Typed.Ident.wildcard) && not (Hash_set.mem seen id)
    then (
      Hash_set.add seen id;
      Queue.enqueue order id)
  in
  List.iter (Suspension_plan.blocks plan) ~f:(fun block ->
    List.iter block.params ~f:add;
    List.iter block.stmts ~f:(fun stmt ->
      Option.iter (Suspension_plan.Stmt.binds stmt) ~f:add);
    (match block.terminator with
     | Match { cases; _ } ->
       List.iter cases ~f:(fun (pat, _) ->
         List.iter (Typed.Pattern.idents pat) ~f:add)
     | Return _ | Jump _ | Suspend _ -> ());
    List.iter block.handlers ~f:(fun handler ->
      List.iter handler.cases ~f:(fun (pat, _) ->
        List.iter (Typed.Pattern.idents pat) ~f:add)));
  Queue.to_list order
;;

let compile_plan
  ~(hooks : Hooks.t)
  ~scope
  ~tmp_counter
  ~step_name
  ~capture_is_cell
  (plan : Suspension_plan.t)
  : Stmt.t Or_error.t
  =
  let frame_id = Ident.of_string "$frame" in
  let arg_id = Ident.of_string "$arg" in
  let st_id = Ident.of_string "$st" in
  let pc_id = Ident.of_string "$pc" in
  let live_id = Ident.of_string "$live" in
  let fresh_tmp prefix =
    let n = !tmp_counter in
    incr tmp_counter;
    Ident.of_string (sprintf "%s%d" prefix n)
  in
  let captures = Suspension_plan.captures plan in
  let local_idents = collect_local_idents plan in
  let local_cells = local_cell_idents plan in
  let ident_map = ref Typed.Ident.Map.empty in
  let bind_ident (id : Typed.Ident.t) =
    match Map.find !ident_map id with
    | Some js_id -> js_id
    | None ->
      let js_id = Mangle.Scope.fresh_ident scope (Typed.Ident.to_string id) in
      ident_map := Map.set !ident_map ~key:id ~data:js_id;
      js_id
  in
  let cap_bindings = List.mapi captures ~f:(fun i id -> i, id, bind_ident id) in
  let local_bindings = List.map local_idents ~f:(fun id -> id, bind_ident id) in
  let cell_idents =
    List.fold captures ~init:local_cells ~f:(fun acc id ->
      if capture_is_cell id then Set.add acc id else acc)
  in
  let mutable_scope_idents = Typed.Ident.Set.of_list local_idents in
  let current_ident_map () = !ident_map in
  let pat_ctx =
    { Pattern.Context.resolve_var_ref =
        (fun vr ->
          hooks.resolve_var_ref
            ~cell_idents
            ~ident_map:(current_ident_map ())
            vr)
    ; bind_ident
    ; fresh_tmp
    }
  in
  let emit_expr e =
    hooks.emit_expr
      ~cell_idents
      ~mutable_scope_idents
      ~ident_map:(current_ident_map ())
      e
  in
  (* A value referring to itself within its closures is bound to a constant they
     read, rather than to the frame's variable, which they would read before it
     is assigned. *)
  let let_value ident ~body ~emit =
    let%map pre, v =
      if Typed.Expr.refers_to_itself ~ident body
      then (
        let self =
          Mangle.Scope.fresh_ident scope (Typed.Ident.to_string ident)
        in
        let%map pre, v =
          emit
            ~mutable_scope_idents:(Set.remove mutable_scope_idents ident)
            ~ident_map:(Map.set (current_ident_map ()) ~key:ident ~data:self)
        in
        pre @ [ Stmt.Const (self, v) ], Expr.Ident self)
      else emit ~mutable_scope_idents ~ident_map:(current_ident_map ())
    in
    pre @ [ Stmt.Assign (Expr.Ident (bind_ident ident), v) ]
  in
  let emit_expr_drop e =
    hooks.emit_expr_drop
      ~cell_idents
      ~mutable_scope_idents
      ~ident_map:(current_ident_map ())
      e
  in
  let compile_block (block : Suspension_plan.Block.t) =
    let%bind stmt_lists =
      List.map block.stmts ~f:(fun (stmt : Suspension_plan.Stmt.t) ->
        match stmt with
        | Declare ident ->
          Ok
            [ Stmt.Assign
                ( Expr.Ident (bind_ident ident)
                , Expr.Call
                    (Expr.Ident (Ident.of_string "$cell"), [ Expr.Undefined ])
                )
            ]
        | Initialise { ident; value } ->
          let%map pre, v = emit_expr value in
          pre
          @ [ Stmt.Assign (Expr.Field (Expr.Ident (bind_ident ident), "$v"), v)
            ]
        | Drop e -> emit_expr_drop e
        | Let { ident; value } ->
          if ident.wildcard
          then emit_expr_drop value
          else
            let_value
              ident
              ~body:value
              ~emit:(fun ~mutable_scope_idents ~ident_map ->
                hooks.emit_expr
                  ~cell_idents
                  ~mutable_scope_idents
                  ~ident_map
                  value)
        | Let_binding binding ->
          let_value
            binding.ident
            ~body:binding.body
            ~emit:(fun ~mutable_scope_idents ~ident_map ->
              hooks.emit_binding
                ~cell_idents
                ~mutable_scope_idents
                ~ident_map
                binding)
        | Let_mut { ident; value } ->
          let%map pre, v = emit_expr value in
          let rhs =
            if Set.mem local_cells ident
            then Expr.Call (Expr.Ident (Ident.of_string "$cell"), [ v ])
            else v
          in
          pre @ [ Stmt.Assign (Expr.Ident (bind_ident ident), rhs) ])
      |> Or_error.all
    in
    let%bind term_stmts =
      match block.terminator with
      | Return e ->
        let%map pre, v = emit_expr e in
        let ret_val = fresh_tmp "$ret" in
        pre
        @ [ Stmt.Const (ret_val, v)
          ; Stmt.Assign (Expr.Field (Expr.Ident frame_id, "$state"), Expr.Int 2)
          ; Stmt.Assign (Expr.Field (Expr.Ident frame_id, "$live"), Expr.Null)
          ; Stmt.Return
              (Some
                 (Expr.Object
                    [ "$tag", Expr.String "Return"; "_0", Expr.Ident ret_val ]))
          ]
      | Suspend { value; resume; loc = _ } ->
        let%map pre, v = emit_expr value in
        let susp = Suspension_plan.suspension plan ~resume in
        let yield_val = fresh_tmp "$yld" in
        let live_arr =
          Expr.Array
            (List.map susp.live ~f:(fun id -> Expr.Ident (bind_ident id)))
        in
        pre
        @ [ Stmt.Const (yield_val, v)
          ; Stmt.Assign
              ( Expr.Field (Expr.Ident frame_id, "$state")
              , Expr.Int (3 + susp.index) )
          ; Stmt.Assign (Expr.Field (Expr.Ident frame_id, "$live"), live_arr)
          ; Stmt.Return
              (Some
                 (Expr.Object
                    [ "$tag", Expr.String "Yield"; "_0", Expr.Ident yield_val ]))
          ]
      | Jump { target; args } ->
        let target_block = Suspension_plan.block plan target in
        let%map evaled =
          List.map args ~f:(fun arg ->
            let%map pre, v = emit_expr arg in
            let tmp = fresh_tmp "$j" in
            pre @ [ Stmt.Const (tmp, v) ], tmp)
          |> Or_error.all
        in
        let pre_stmts = List.concat_map evaled ~f:fst in
        let assign_stmts =
          List.map2_exn target_block.params evaled ~f:(fun param (_, tmp) ->
            if param.wildcard
            then None
            else
              Some (Stmt.Assign (Expr.Ident (bind_ident param), Expr.Ident tmp)))
          |> List.filter_opt
        in
        pre_stmts
        @ assign_stmts
        @ [ Stmt.Assign
              ( Expr.Ident pc_id
              , Expr.Int (Suspension_plan.Block_id.to_int target) )
          ; Stmt.Continue
          ]
      | Match { scrutinee; cases } ->
        let%bind pre, scrut_expr = emit_expr scrutinee in
        let scrut_tmp = fresh_tmp "$ms" in
        let pat_cases =
          List.map cases ~f:(fun (pat, target) ->
            ( pat
            , [ Stmt.Assign
                  ( Expr.Ident pc_id
                  , Expr.Int (Suspension_plan.Block_id.to_int target) )
              ; Stmt.Continue
              ] ))
        in
        let on_fail =
          [ Stmt.Expr
              (Expr.Call
                 ( Expr.Ident (Ident.of_string "$matchFailure")
                 , [ Expr.String (Loc.to_string scrutinee.loc) ] ))
          ]
        in
        let%map match_stmts =
          Pattern.compile_match_cases
            pat_ctx
            ~bind_mode:Assign
            ~scrut:scrut_tmp
            ~cases:pat_cases
            ~on_fail
            ~arms_always_exit:true
        in
        pre @ (Stmt.Const (scrut_tmp, scrut_expr) :: match_stmts)
    in
    let body_stmts = List.concat stmt_lists @ term_stmts in
    let%map wrapped_body =
      match block.handlers with
      | [] -> Ok body_stmts
      | handlers ->
        let exn_id = fresh_tmp "$exn" in
        let handler_cases =
          List.concat_map handlers ~f:(fun (h : Suspension_plan.Handler.t) ->
            List.map h.cases ~f:(fun (pat, target) ->
              ( pat
              , [ Stmt.Assign
                    ( Expr.Ident pc_id
                    , Expr.Int (Suspension_plan.Block_id.to_int target) )
                ; Stmt.Continue
                ] )))
        in
        let%map match_exn =
          Pattern.compile_match_cases
            pat_ctx
            ~bind_mode:Assign
            ~scrut:exn_id
            ~cases:handler_cases
            ~on_fail:[ Stmt.Throw (Expr.Ident exn_id) ]
            ~arms_always_exit:true
        in
        [ Stmt.Try
            { body = body_stmts
            ; catch =
                Some
                  ( exn_id
                  , Stmt.If
                      { cond =
                          Expr.Unop
                            ( Not
                            , Expr.Binop
                                ( Instanceof
                                , Expr.Ident exn_id
                                , Expr.Ident (Ident.of_string "$Exn") ) )
                      ; then_ = [ Stmt.Throw (Expr.Ident exn_id) ]
                      ; else_ = []
                      }
                    :: match_exn )
            ; finally = None
            }
        ]
    in
    ( Expr.Int (Suspension_plan.Block_id.to_int block.id)
    , [ Stmt.Block wrapped_body ] )
  in
  let%map block_cases =
    List.map (Suspension_plan.blocks plan) ~f:compile_block |> Or_error.all
  in
  let start_id = Suspension_plan.start plan in
  let start_block = Suspension_plan.block plan start_id in
  let start_stmts =
    Stmt.Assign
      (Expr.Ident pc_id, Expr.Int (Suspension_plan.Block_id.to_int start_id))
    ::
    (match start_block.params with
     | [ p ] when not p.wildcard ->
       [ Stmt.Assign (Expr.Ident (bind_ident p), Expr.Ident arg_id) ]
     | _ -> [])
  in
  let susp_cases =
    List.map (Suspension_plan.suspensions plan) ~f:(fun susp ->
      let restore_live =
        List.mapi susp.live ~f:(fun i id ->
          Stmt.Assign
            ( Expr.Ident (bind_ident id)
            , Expr.Index (Expr.Ident live_id, Expr.Int i) ))
      in
      let resume_block = Suspension_plan.block plan susp.resume in
      let bind_resume_arg =
        match resume_block.params with
        | [ p ] when not p.wildcard ->
          [ Stmt.Assign (Expr.Ident (bind_ident p), Expr.Ident arg_id) ]
        | _ -> []
      in
      ( Expr.Int (3 + susp.index)
      , restore_live
        @ [ Stmt.Assign
              ( Expr.Ident pc_id
              , Expr.Int (Suspension_plan.Block_id.to_int susp.resume) )
          ]
        @ bind_resume_arg
        @ [ Stmt.Break ] ))
  in
  let cap_decls =
    List.map cap_bindings ~f:(fun (i, _, js_id) ->
      Stmt.Const
        ( js_id
        , Expr.Index (Expr.Field (Expr.Ident frame_id, "$cap"), Expr.Int i) ))
  in
  let local_decls =
    List.map local_bindings ~f:(fun (_, js_id) -> Stmt.Let (js_id, None))
  in
  let dispatch_stmt =
    match susp_cases with
    | [] ->
      Stmt.If
        { cond = Expr.Binop (Eq, Expr.Ident st_id, Expr.Int 0)
        ; then_ = start_stmts
        ; else_ =
            [ Stmt.Throw
                (Expr.Call
                   ( Expr.Ident (Ident.of_string "$makeExn")
                   , [ Expr.Ident (Ident.of_string "$exnCoroutineDone") ] ))
            ]
        }
    | _ ->
      Stmt.If
        { cond = Expr.Binop (Eq, Expr.Ident st_id, Expr.Int 0)
        ; then_ = start_stmts
        ; else_ =
            [ Stmt.Const (live_id, Expr.Field (Expr.Ident frame_id, "$live"))
            ; Stmt.Assign (Expr.Field (Expr.Ident frame_id, "$live"), Expr.Null)
            ; Stmt.Switch
                { expr = Expr.Ident st_id
                ; cases = susp_cases
                ; default =
                    Some
                      [ Stmt.Throw
                          (Expr.Call
                             ( Expr.Ident (Ident.of_string "$makeExn")
                             , [ Expr.Ident
                                   (Ident.of_string "$exnCoroutineDone")
                               ] ))
                      ]
                }
            ]
        }
  in
  let outer_err_id = Ident.of_string "$err" in
  let loop_stmt =
    Stmt.Try
      { body =
          [ Stmt.While
              { cond = Expr.Bool true
              ; body =
                  [ Stmt.Switch
                      { expr = Expr.Ident pc_id
                      ; cases = block_cases
                      ; default = None
                      }
                  ]
              }
          ]
      ; catch =
          Some
            ( outer_err_id
            , [ Stmt.Assign
                  (Expr.Field (Expr.Ident frame_id, "$state"), Expr.Int 2)
              ; Stmt.Assign
                  (Expr.Field (Expr.Ident frame_id, "$live"), Expr.Null)
              ; Stmt.Throw (Expr.Ident outer_err_id)
              ] )
      ; finally = None
      }
  in
  let header_stmts =
    [ Stmt.Const (st_id, Expr.Field (Expr.Ident frame_id, "$state"))
    ; Stmt.If
        { cond = Expr.Binop (Eq, Expr.Ident st_id, Expr.Int 1)
        ; then_ =
            [ Stmt.Throw
                (Expr.Call
                   ( Expr.Ident (Ident.of_string "$makeExn")
                   , [ Expr.Ident (Ident.of_string "$exnCoroutineRunning") ] ))
            ]
        ; else_ = []
        }
    ; Stmt.If
        { cond = Expr.Binop (Eq, Expr.Ident st_id, Expr.Int 2)
        ; then_ =
            [ Stmt.Throw
                (Expr.Call
                   ( Expr.Ident (Ident.of_string "$makeExn")
                   , [ Expr.Ident (Ident.of_string "$exnCoroutineDone") ] ))
            ]
        ; else_ = []
        }
    ; Stmt.Assign (Expr.Field (Expr.Ident frame_id, "$state"), Expr.Int 1)
    ]
  in
  Stmt.Function
    { name = step_name
    ; params = [ frame_id; arg_id ]
    ; body =
        header_stmts
        @ cap_decls
        @ local_decls
        @ [ Stmt.Let (pc_id, None); dispatch_stmt; loop_stmt ]
    }
;;
