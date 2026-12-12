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
        { self
        ; params
        ; body
        ; partials
        ; made
        ; scheme
        ; mode
        ; owner
        ; viewpoint
        ; captures
        ; parent_subst
        } ->
      let%map captures =
        Array.to_list captures
        |> List.fold_result ~init:[] ~f:(fun acc sub_cap ->
          let%map entry = materialize_capture sub_cap in
          (sub_cap.ident, entry) :: acc)
        >>| List.rev
      in
      Runtime_objects.Persistent_entry.Poly_fn
        { ident = self
        ; params
        ; body
        ; partials
        ; made
        ; scheme
        ; mode
        ; owner
        ; viewpoint
        ; captures
        ; parent_subst
        ; level
        }
    | Generic_value
        { body; scheme; mode; owner; viewpoint; captures; parent_subst } ->
      let%map captures =
        Array.to_list captures
        |> List.fold_result ~init:[] ~f:(fun acc sub_cap ->
          let%map entry = materialize_capture sub_cap in
          (sub_cap.ident, entry) :: acc)
        >>| List.rev
      in
      Runtime_objects.Persistent_entry.Poly_value
        { body; scheme; mode; owner; viewpoint; captures; parent_subst; level }
    | Persistent_value { persistent_ident; _ } ->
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
    match expr.desc with
    | Settled_splice settled ->
      (* Transparent, not a step of its own. *)
      build ~viewpoint ~depth (Typed.Expr.Settled_splice.settled_exn settled)
    | _ ->
      Budget.step budget ~loc:expr.loc ~f:(fun () ->
        build_step ~viewpoint ~depth expr)
      [@nontail]
  and embed_persistent ident =
    let%bind orig_info = Typed.Ident.info ident in
    if orig_info.level > level
    then Ok None
    else (
      let%map renamed =
        match Hashtbl.find renames ident with
        | Some renamed -> Ok renamed
        | None ->
          let%map entry = lookup_persistent_entry ident in
          let info =
            match entry with
            | Value { snap = _; capture_ty; capture_modes } ->
              { orig_info with
                ty = Captures.Modes.fix capture_modes capture_ty ~id:fresh_id
              }
            | Poly_fn { scheme; parent_subst; _ }
            | Poly_value { scheme; parent_subst; _ } ->
              let ty =
                Mono_type.Subst.instantiate parent_subst ~fresh_id scheme
              in
              { orig_info with ty }
          in
          let renamed = Typed.Ident.refresh stamps ident ~info in
          Hashtbl.set renames ~key:ident ~data:renamed;
          add_persistent_entry ~ident:renamed ~entry;
          renamed
      in
      Some renamed)
  and embed_var_ref (vr : Typed.Var_ref.t) : Typed.Var_ref.t Or_error.t =
    match vr with
    | Persistent (Local ident) ->
      (match%map embed_persistent ident with
       | Some renamed -> Typed.Var_ref.Persistent (Local renamed)
       | None -> vr)
    | _ -> Ok vr
  and build_pat (p : Typed.Pattern.t) : Typed.Pattern.t Or_error.t =
    let map_list xs ~f =
      List.fold_result xs ~init:[] ~f:(fun acc x ->
        let%map y = f x in
        y :: acc)
      >>| List.rev
    in
    match p.desc with
    | Dynamic_exception { tag; arg_tys; modalities; args } ->
      let%bind tag =
        match tag with
        | Local vr ->
          let%map vr = embed_var_ref vr in
          Typed.Exn_tag_ref.Local vr
        | Package_slot { pkg; index; slot_kinds } ->
          let%map pkg = embed_var_ref pkg in
          Typed.Exn_tag_ref.Package_slot { pkg; index; slot_kinds }
      in
      let%map args = map_list args ~f:build_pat in
      { p with desc = Dynamic_exception { tag; arg_tys; modalities; args } }
    | Tuple ps ->
      let%map ps = map_list ps ~f:build_pat in
      { p with desc = Tuple ps }
    | Array { items; open_ } ->
      let%map items = map_list items ~f:build_pat in
      { p with desc = Array { items; open_ } }
    | Deref inner ->
      let%map inner = build_pat inner in
      { p with desc = Deref inner }
    | Construct (ctor, ps) ->
      let%map ps = map_list ps ~f:build_pat in
      { p with desc = Construct (ctor, ps) }
    | Record fields ->
      let%map fields = map_fields fields ~f:build_pat in
      { p with desc = Record fields }
    | Poly_variant (tag, Some arg) ->
      let%map arg = build_pat arg in
      { p with desc = Poly_variant (tag, Some arg) }
    | Poly_record { fields; rest } ->
      let%map fields = map_fields fields ~f:build_pat in
      { p with desc = Poly_record { fields; rest } }
    | Or (l, r) ->
      let%bind l = build_pat l in
      let%map r = build_pat r in
      { p with desc = Or (l, r) }
    | Error ps ->
      let%map ps = map_list ps ~f:build_pat in
      { p with desc = Error ps }
    | Any | Var _ | Lit _ | Poly_variant (_, None) -> Ok p
  and build_step ~viewpoint ~depth (expr : Typed.Expr.t) =
    match expr.desc with
    | Var (Persistent (Local ident), views) ->
      (match%map embed_persistent ident with
       | None -> expr
       | Some renamed ->
         { expr with desc = Var (Persistent (Local renamed), views) })
    | Pack { slots; slot_kinds } ->
      let map_list xs ~f =
        List.fold_result xs ~init:[] ~f:(fun acc x ->
          let%map y = f x in
          y :: acc)
        >>| List.rev
      in
      let%map slots =
        map_list slots ~f:(function
          | Typed.Expr.Pack_slot.Val e ->
            let%map e = build ~viewpoint ~depth e in
            Typed.Expr.Pack_slot.Val e
          | Mut (Package_slot s) ->
            let%map pkg = build ~viewpoint ~depth s.pkg in
            Typed.Expr.Pack_slot.Mut (Package_slot { s with pkg })
          | Mut (Local _ | Toplevel _) as slot -> Ok slot
          | Exn (Static _) as slot -> Ok slot
          | Exn (Local vr) ->
            let%map vr = embed_var_ref vr in
            Typed.Expr.Pack_slot.Exn (Local vr)
          | Exn (Package_slot s) ->
            let%map pkg = build ~viewpoint ~depth s.pkg in
            Typed.Expr.Pack_slot.Exn (Package_slot { s with pkg }))
      in
      { expr with desc = Pack { slots; slot_kinds } }
    | Dynamic_exn_construct { source; modalities; args } ->
      let map_list xs ~f =
        List.fold_result xs ~init:[] ~f:(fun acc x ->
          let%map y = f x in
          y :: acc)
        >>| List.rev
      in
      let%bind source =
        match source with
        | Static _ as s -> Ok s
        | Local vr ->
          let%map vr = embed_var_ref vr in
          Typed.Expr.Exn_source.Local vr
        | Package_slot s ->
          let%map pkg = build ~viewpoint ~depth s.pkg in
          Typed.Expr.Exn_source.Package_slot { s with pkg }
      in
      let%map args = map_list args ~f:(build ~viewpoint ~depth) in
      { expr with desc = Dynamic_exn_construct { source; modalities; args } }
    | Match { scrutinee; cases; exception_cases } ->
      let build_cases cs =
        List.fold_result cs ~init:[] ~f:(fun acc (p, body) ->
          let%bind p = build_pat p in
          let%map body = build ~viewpoint ~depth body in
          (p, body) :: acc)
        >>| List.rev
      in
      let%bind scrutinee = build ~viewpoint ~depth scrutinee in
      let%bind cases = build_cases cases in
      let%map exception_cases = build_cases exception_cases in
      { expr with desc = Match { scrutinee; cases; exception_cases } }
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
      Code_instantiate.splice_code
        { stamps; budget }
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
          }
      in
      Memory.store_addr dst_p handle)
;;
