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

let eval_quote
  ~state
  ~runtime_types
  ~stamps
  ~budget
  ~(find_ident_info : Typed.Ident.t -> Typed.Ident_info.t Or_error.t)
  ~held_infos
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
    | Value { src; is_cell; ty; capture_ty; capture_modes } ->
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
      Ok
        (Runtime_objects.Persistent_entry.Value
           { snap; capture_ty; capture_modes })
    | Fn { fn_id; ty; capture_ty; capture_modes } ->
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
           ; capture_modes
           })
    | Generic_fn
        { params; body; partials; made; scheme; mode; captures; parent_subst }
      ->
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
        ; mode
        ; captures
        ; parent_subst
        ; level
        }
    | Generic_value { body; scheme; mode; captures; parent_subst } ->
      let%map captures =
        Array.to_list captures
        |> List.fold_result ~init:[] ~f:(fun acc sub_cap ->
          let%map entry = materialize_capture sub_cap in
          (sub_cap.ident, entry) :: acc)
        >>| List.rev
      in
      Runtime_objects.Persistent_entry.Poly_value
        { body; scheme; mode; captures; parent_subst; level }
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
  let infos = ref held_infos in
  let add_ident_info ~ident ~info =
    infos := Map.set !infos ~key:ident ~data:info
  in
  let find_ident_info ident =
    match Map.find !infos ident with
    | Some info -> Ok info
    | None -> find_ident_info ident
  in
  let persistent = ref Typed.Ident.Map.empty in
  let add_persistent_entry ~ident ~entry =
    persistent := Map.set !persistent ~key:ident ~data:entry
  in
  let splice_idx = ref 0 in
  let rec build ~viewpoint ~depth (expr : Typed.Expr.t) =
    match expr.desc with
    | Settled_splice settled ->
      (* Transparent, not a step of its own. *)
      build ~viewpoint ~depth (Typed.Expr.Settled_splice.settled_exn settled)
    | _ ->
      Budget.step budget ~loc:expr.loc ~f:(fun () ->
        build_step ~viewpoint ~depth expr)
      [@nontail]
  and build_step ~viewpoint ~depth (expr : Typed.Expr.t) =
    match expr.desc with
    | Var (Persistent (Local ident), views) ->
      let%bind orig_info = find_ident_info ident in
      if orig_info.level > level
      then Ok expr
      else (
        let%map renamed =
          match Hashtbl.find renames ident with
          | Some renamed -> Ok renamed
          | None ->
            let%map entry = lookup_persistent_entry ident in
            let info =
              match entry with
              | Value { snap = _; capture_ty; capture_modes = _ } ->
                { orig_info with ty = capture_ty }
              | Poly_fn { scheme; parent_subst; _ }
              | Poly_value { scheme; parent_subst; _ } ->
                let ty =
                  Mono_type.Subst.instantiate parent_subst ~fresh_id scheme
                in
                { orig_info with ty }
            in
            let renamed = Typed.Ident.refresh stamps ident in
            add_ident_info ~ident:renamed ~info;
            Hashtbl.set renames ~key:ident ~data:renamed;
            add_persistent_entry ~ident:renamed ~entry;
            renamed
        in
        { expr with desc = Var (Persistent (Local renamed), views) })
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
                ; infos = code_infos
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
      Map.iteri code_infos ~f:(fun ~key ~data ->
        add_ident_info ~ident:key ~info:data);
      Code_instantiate.splice_code
        { stamps; budget; find_ident_info; add_ident_info }
        code_expr
        ~code_viewpoint
        ~splice_viewpoint:viewpoint
        ~sealed_ty:(splice_sealed_ty idx)
        ~loc:expr.loc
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
          ; infos = !infos
          }
      in
      Memory.store_addr dst_p handle)
;;
