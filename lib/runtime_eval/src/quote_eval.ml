open! Import
open Or_error.Let_syntax
open Type_layout_util
module Addr = Memory.Addr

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

let map_fields fields ~(f @ local) =
  List.fold_result fields ~init:[] ~f:(fun acc (key, expr) ->
    let%map expr = f expr in
    (key, expr) :: acc)
  >>| List.rev
;;

let fresh_like ~stamps ~add_ident_info (ident : Typed.Ident.t) ~info =
  let fresh = Typed.Ident.fresh stamps ident.name in
  add_ident_info ~ident:fresh ~info;
  fresh
;;

let instantiate
  ~stamps
  ~budget
  ~find_ident_info
  ~add_ident_info
  ~code_viewpoint
  ~splice_viewpoint
  (code : Typed.Expr.t)
  ~entry
  =
  let renames = Typed.Ident.Table.create () in
  let fresh ident =
    Hashtbl.find_or_add renames ident ~default:(fun () ->
      fresh_like ~stamps ~add_ident_info ident ~info:(find_ident_info ident))
  in
  let rename_binder ~persistent : Typed.Binder.t -> Typed.Binder.t = function
    | Local ident ->
      (match Hashtbl.find renames ident with
       | Some ident -> Local ident
       | None when persistent -> Local ident
       | None ->
         raise_s
           [%message
             "Quote_eval.instantiate: a local the code does not bind"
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
    Budget.step budget ~loc:expr.loc ~f:(fun () -> go_step ~depth expr)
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

let splice_code
  ~stamps
  ~budget
  ~find_ident_info
  ~add_ident_info
  ~code_viewpoint
  ~splice_viewpoint
  ~sealed_ty
  ~loc
  (code : Typed.Expr.t)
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
      instantiate
        ~stamps
        ~budget
        ~find_ident_info
        ~add_ident_info
        ~code_viewpoint
        ~splice_viewpoint
        code
        ~entry:(fun name ->
          Map.find providers name
          |> Option.bind ~f:Typed.Provider.binder
          |> Option.map ~f:(fun binder -> Typed.Var_ref.Bound binder, []))
    in
    wrap code
  | Explicit subs ->
    let subs =
      List.map subs ~f:(fun (name, (sub : Typed.Expr.t)) ->
        match sub.desc with
        | Var (((Bound _ | Persistent _ | By_symbol _) as var_ref), views) ->
          name, First (var_ref, views)
        | _ ->
          ( name
          , Second
              ( fresh_like
                  ~stamps
                  ~add_ident_info
                  (Typed.Ident.create ~name ~stamp:0)
                  ~info:{ Typed.Ident_info.ty = sub.ty; level }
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
        ~stamps
        ~budget
        ~find_ident_info
        ~add_ident_info
        ~code_viewpoint
        ~splice_viewpoint
        code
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

let eval_quote
  ~state
  ~runtime_types
  ~stamps
  ~budget
  ~(find_ident_info : Typed.Ident.t -> Typed.Ident_info.t)
  ~add_ident_info
  ~find_persistent
  ~frame_s
  ~frame_p
  ~env_s
  ~env_p
  ~self_closure
  ~body
  ~viewpoint
  ~(captures : Compiled.Quote_capture.t array)
  ~level
  ~eval_splice
  ~splice_sealed_ty
  ~dst_p
  =
  let capture_map =
    Array.fold
      captures
      ~init:Typed.Ident.Map.empty
      ~f:(fun acc (cap : Compiled.Quote_capture.t) ->
        Map.set acc ~key:cap.ident ~data:cap)
  in
  let rt = Runtime_state.rt state in
  let pushed_roots = ref 0 in
  let root_addr addr =
    if not (Addr.is_non_pointer addr)
    then (
      let slot = Rt.shadow_push rt ~slots:1 in
      incr pushed_roots;
      Memory.store_addr slot addr)
  in
  let root_ptrs (ptrs : Addr.t array) =
    for i = 0 to Array.length ptrs - 1 do
      root_addr ptrs.(i)
    done
  in
  let rec materialize_capture (cap : Compiled.Quote_capture.t)
    : Runtime_objects.Persistent_entry.t Or_error.t
    =
    match cap.kind with
    | Value { src; is_cell; ty; capture_ty } ->
      let snap =
        match src, is_cell with
        | Self_closure, false ->
          { Runtime_objects.Value_snapshot.ty
          ; layout = Slot.ptr_layout
          ; scalars = Bytes.create 0
          ; ptrs = [| self_closure |]
          }
        | Self_closure, true ->
          raise_s [%message "Quote_eval: Self_closure cannot be a cell"]
        | Local slot, false ->
          Runtime_objects.Value_snapshot.of_memory
            ~ty
            ~layout:slot.layout
            ~src_s:(Addr.add frame_s slot.scalar_offset)
            ~src_p:(Addr.add frame_p (slot.ptr_index * 8))
        | Local slot, true ->
          let cell_addr =
            Memory.load_addr (Addr.add frame_p (slot.ptr_index * 8))
          in
          let content_layout = layout_of_ty_exn runtime_types ty in
          Runtime_objects.Value_snapshot.of_memory
            ~ty
            ~layout:content_layout
            ~src_s:cell_addr
            ~src_p:(Layout_mem.block_ptrs content_layout cell_addr)
        | Outer_capture place, false ->
          Runtime_objects.Value_snapshot.of_memory
            ~ty
            ~layout:place.layout
            ~src_s:(Addr.add env_s place.scalar_offset)
            ~src_p:(Addr.add env_p (place.ptr_index * 8))
        | Outer_capture place, true ->
          let cell_addr =
            Memory.load_addr (Addr.add env_p (place.ptr_index * 8))
          in
          let content_layout = layout_of_ty_exn runtime_types ty in
          Runtime_objects.Value_snapshot.of_memory
            ~ty
            ~layout:content_layout
            ~src_s:cell_addr
            ~src_p:(Layout_mem.block_ptrs content_layout cell_addr)
      in
      root_ptrs snap.ptrs;
      Ok (Runtime_objects.Persistent_entry.Value { snap; capture_ty })
    | Fn { fn_id; ty; capture_ty } ->
      let block =
        Runtime_state.alloc_closure_block
          state
          ~placement:Heap
          ~fn_id
          ~env_layout:Slot.unit_layout
      in
      root_addr block;
      Ok
        (Runtime_objects.Persistent_entry.Value
           { snap =
               { ty
               ; layout = Slot.ptr_layout
               ; scalars = Bytes.create 0
               ; ptrs = [| block |]
               }
           ; capture_ty
           })
    | Generic_fn
        { params; body; partials; made; scheme; captures; parent_subst } ->
      let%map captures =
        Array.to_list captures
        |> List.fold_result ~init:[] ~f:(fun acc sub_cap ->
          let%map entry = materialize_capture sub_cap in
          (sub_cap.ident, entry) :: acc)
        >>| List.rev
      in
      Runtime_objects.Persistent_entry.Poly_fn
        { ident = cap.ident
        ; params
        ; body
        ; partials
        ; made
        ; scheme
        ; captures
        ; parent_subst
        ; level
        }
    | Generic_value { body; scheme; captures; parent_subst } ->
      let%map captures =
        Array.to_list captures
        |> List.fold_result ~init:[] ~f:(fun acc sub_cap ->
          let%map entry = materialize_capture sub_cap in
          (sub_cap.ident, entry) :: acc)
        >>| List.rev
      in
      Runtime_objects.Persistent_entry.Poly_value
        { body; scheme; captures; parent_subst; level }
    | Persistent persistent_ident | Persistent_value { persistent_ident; _ } ->
      (match find_persistent persistent_ident with
       | Some entry -> Ok entry
       | None ->
         Or_error.error_s
           [%message
             "Quote_eval: missing persistent capture"
               (persistent_ident : Typed.Ident.t)])
  in
  let lookup_persistent_entry ident =
    match Map.find capture_map ident with
    | Some cap -> materialize_capture cap
    | None ->
      (match find_persistent ident with
       | Some entry -> Ok entry
       | None ->
         Or_error.error_s
           [%message
             "Quote_eval: unbound persistent local" (ident : Typed.Ident.t)])
  in
  let renames = Typed.Ident.Table.create () in
  let persistent = ref Typed.Ident.Map.empty in
  let add_persistent_entry ~ident ~entry =
    persistent := Map.set !persistent ~key:ident ~data:entry
  in
  let splice_idx = ref 0 in
  let rec build ~viewpoint ~depth (expr : Typed.Expr.t) =
    Budget.step budget ~loc:expr.loc ~f:(fun () ->
      build_step ~viewpoint ~depth expr)
    [@nontail]
  and build_step ~viewpoint ~depth (expr : Typed.Expr.t) =
    match expr.desc with
    | Var (Persistent (Local ident), views)
      when (find_ident_info ident).level <= level ->
      let%map renamed =
        match Hashtbl.find renames ident with
        | Some renamed -> Ok renamed
        | None ->
          let%map entry = lookup_persistent_entry ident in
          let orig_info = find_ident_info ident in
          let info =
            match entry with
            | Value { snap = _; capture_ty } ->
              { orig_info with ty = capture_ty }
            | Poly_fn { scheme; parent_subst; _ }
            | Poly_value { scheme; parent_subst; _ } ->
              let ty =
                Mono_type.Subst.instantiate parent_subst ~fresh_id scheme
              in
              { orig_info with ty }
          in
          let renamed = fresh_like ~stamps ~add_ident_info ident ~info in
          Hashtbl.set renames ~key:ident ~data:renamed;
          add_persistent_entry ~ident:renamed ~entry;
          renamed
      in
      { expr with desc = Var (Persistent (Local renamed), views) }
    | Splice { code = _; subs } when depth = 1 ->
      let idx = !splice_idx in
      incr splice_idx;
      let slot = Rt.shadow_push rt ~slots:1 in
      incr pushed_roots;
      let%bind () = eval_splice idx ~dst_p:slot in
      let code_addr = Memory.load_addr slot in
      let%bind ({ expr = code_expr
                ; persistent = code_persistent
                ; level = _
                ; viewpoint = code_viewpoint
                }
                 : Runtime_objects.Code.t)
        =
        match
          Runtime_state.get_handle
            state
            Runtime_objects.Code.handle_kind
            code_addr
        with
        | Some code -> Ok code
        | None ->
          Or_error.error_s
            [%message "Quote_eval: splice did not evaluate to a code value"]
      in
      let%bind (subs : Typed.Expr.t Typed.Expr.Subs.t) =
        match subs with
        | Explicit subs ->
          let%map subs = map_fields subs ~f:(build ~viewpoint ~depth) in
          Typed.Expr.Subs.Explicit subs
        | Implicit _ -> Ok subs
      in
      Map.iteri code_persistent ~f:(fun ~key ~data ->
        add_persistent_entry ~ident:key ~entry:data);
      splice_code
        ~stamps
        ~budget
        ~find_ident_info
        ~add_ident_info
        ~code_viewpoint
        ~splice_viewpoint:viewpoint
        ~sealed_ty:(splice_sealed_ty idx)
        ~loc:expr.loc
        code_expr
        ~subs
        ~level:(level + 1)
    | Quote { body = inner_body; viewpoint = inner_vp } ->
      let%map inner_body =
        build ~viewpoint:inner_vp ~depth:(depth + 1) inner_body
      in
      { expr with desc = Quote { body = inner_body; viewpoint = inner_vp } }
    | _ -> map_children ~depth expr ~f:(fun ~depth -> build ~viewpoint ~depth)
  in
  Exn.protect
    ~finally:(fun () ->
      for _ = 1 to !pushed_roots do
        Rt.shadow_pop_frame rt
      done)
    ~f:(fun () ->
      let%map built = build ~viewpoint ~depth:1 body in
      let handle =
        Runtime_state.alloc_handle
          state
          Runtime_objects.Code.handle_kind
          { expr = built
          ; persistent = !persistent
          ; level = level + 1
          ; viewpoint
          }
      in
      Memory.store_addr dst_p handle)
;;
