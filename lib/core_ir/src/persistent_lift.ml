open! Import
open Or_error.Let_syntax
open Lower_ctx
module Addr = Memory.Addr

module Callable_chains = struct
  type t =
    { prim : Prim.t -> (Fn_id.t array * Static_id.t) Or_error.t
    ; intrinsic :
        intrinsic:Intrinsic.t
        -> intrinsic_info:Compiled.Intrinsic_info.t option
        -> param_layouts:Layout.t array
        -> result_layout:Layout.t
        -> (Fn_id.t array * Static_id.t) Or_error.t
    ; extern :
        symbol:string
        -> signature:C_signature.t
        -> (Fn_id.t array * Static_id.t) Or_error.t
    }
end

module Static_visit_key = struct
  module T = struct
    type t = Nativeint.t * Mono_type.Key.t
    [@@deriving compare, equal, hash, sexp_of]
  end

  include T
  include Hashable.Make_plain (T)
end

type t =
  { eval_lower : Eval_lower.t
  ; state : Runtime_state.t option
  ; prepared : Runtime_objects.Value_snapshot.t Compiled.Global_id.Table.t
  ; temp_roots : Stag_runtime_eval.Root_table.Id.t Queue.t
  ; static_visited : Static_id.t Static_visit_key.Table.t
  ; dyn_nodes : (Global_id.t * Fn_id.t) Static_visit_key.Table.t
  ; ptr_blocks : (Type.ty * int) Nativeint.Table.t
  (** The type of the [ptr]s to the start of each heap block a persisted one
      points to, with the pointee's size, so a pointer into one is lifted into
      the lifted block. *)
  ; mutable next_dyn_node_id : int
  }

let create ~eval_lower ~state =
  { eval_lower
  ; state
  ; prepared = Compiled.Global_id.Table.create ()
  ; temp_roots = Queue.create ()
  ; static_visited = Static_visit_key.Table.create ()
  ; dyn_nodes = Static_visit_key.Table.create ()
  ; ptr_blocks = Nativeint.Table.create ()
  ; next_dyn_node_id = 0
  }
;;

let cleanup t =
  match t.state with
  | None -> Queue.clear t.temp_roots
  | Some state ->
    Queue.iter t.temp_roots ~f:(Runtime_state.unregister_root state);
    Queue.clear t.temp_roots
;;

let runtime_types t = Eval_lower.runtime_types t.eval_lower

let require_state t ~what =
  match t.state with
  | Some state -> Ok state
  | None ->
    Or_error.error_s
      [%message
        "Core_ir.Persistent_lift: Runtime_state.t is required to lower \
         persistent values with pointers or reencoding"
          (what : string)]
;;

let c_arg_ty : C_signature.Arg.t -> Type.ty = function
  | Int | C_int _ -> Type.int
  | Bool -> Type.bool
  | Char -> Type.char
  | String -> Type.string
  | Raw_ptr -> Type.raw_ptr
;;

let read_bytes_i64_le buf off : int64 =
  let acc = ref 0L in
  for i = 7 downto 0 do
    let byte = Char.to_int (Bytes.get buf (off + i)) |> Int64.of_int in
    acc := Int64.bit_or (Int64.shift_left !acc 8) byte
  done;
  !acc
;;

let scalar_words_of_bytes buf =
  let len = Bytes.length buf in
  assert (len % 8 = 0);
  Array.init (len / 8) ~f:(fun i ->
    Static_data.Word.Int64 (read_bytes_i64_le buf (i * 8)))
;;

let read_padded_scalars ~src_s ~scalar_bytes =
  let padded = round_up_word scalar_bytes in
  let buf = Bytes.make padded '\000' in
  if scalar_bytes > 0
  then (
    let raw = Layout_mem.read_bytes src_s ~len:scalar_bytes in
    Bytes.blit ~src:raw ~src_pos:0 ~dst:buf ~dst_pos:0 ~len:scalar_bytes);
  buf
;;

let peel_arrows rt_types ~count ty =
  let rec go remaining cur acc =
    if remaining = 0
    then Ok (Array.of_list (List.rev acc), cur)
    else (
      match Type_layout_util.expand_ty rt_types cur with
      | TArrow (arg_ty, res_ty, _) -> go (remaining - 1) res_ty (arg_ty :: acc)
      | other ->
        Or_error.error_s
          [%message
            "Persistent_lift: expected arrow type"
              ~ty:(Type.to_string_hum other : string)])
  in
  go count ty []
;;

let intrinsic_partial_signature
  rt_types
  ~(intrinsic : Intrinsic.t)
  ~applied_count
  ~remaining_ty
  =
  let total_arity = Intrinsic.arity intrinsic in
  let rem_count = total_arity - applied_count in
  let%bind rem_param_tys, result_ty =
    peel_arrows rt_types ~count:rem_count remaining_ty
  in
  let%bind applied_tys =
    match intrinsic, applied_count with
    | Array_get, 1 -> Ok [| Type.array result_ty |]
    | Array_set, 1 -> Ok [| Type.array rem_param_tys.(1) |]
    | Array_set, 2 -> Ok [| Type.array rem_param_tys.(0); Type.int |]
    | Array_make, 1 -> Ok [| Type.int |]
    | Array_push, 1 -> Ok [| Type.array rem_param_tys.(0) |]
    | _, _ ->
      Or_error.error_s
        [%message
          "Persistent_lift: unexpected intrinsic partial application"
            (intrinsic : Intrinsic.t)
            (applied_count : int)]
  in
  let all_param_tys = Array.append applied_tys rem_param_tys in
  let%bind param_layouts =
    Array.to_list all_param_tys
    |> List.map ~f:(Type_layout_util.layout_of_ty rt_types)
    |> Or_error.all
    >>| Array.of_list
  in
  let%map result_layout = Type_layout_util.layout_of_ty rt_types result_ty in
  applied_tys, param_layouts, result_layout
;;

let callable_partial_frame (arg_layouts : Layout.t array) =
  let fb = Frame_layout.Builder.create () in
  let _env = Frame_layout.Builder.alloc fb Eval_slot.unit_layout in
  let arg_slots = Array.map arg_layouts ~f:(Frame_layout.Builder.alloc fb) in
  let frame = Frame_layout.Builder.finalize fb in
  arg_slots, frame
;;

let field_ty_of_env_field (ty, is_cell) = if is_cell then Type.ptr ty else ty

let prepare_snapshot t (g : Compiled.Global.t) ~ident
  : Runtime_objects.Value_snapshot.t Or_error.t
  =
  match Hashtbl.find t.prepared g.id with
  | Some snap -> Ok snap
  | None ->
    let%bind snap =
      match Eval_lower.persistent_entry t.eval_lower ident with
      | Some (Value snap) -> Ok snap
      | Some (Poly_fn _ | Poly_value _) ->
        Or_error.error_s
          [%message
            "Persistent_lift: expected Value persistent entry"
              (g.name : string)
              (ident : Typed.Ident.t)]
      | None ->
        Or_error.error_s
          [%message
            "Persistent_lift: missing persistent entry"
              (g.name : string)
              (ident : Typed.Ident.t)]
    in
    let rt_types = runtime_types t in
    let src_ty = Type_layout_util.expand_ty rt_types snap.ty in
    let dst_ty = Type_layout_util.expand_ty rt_types g.ty in
    let src_key = Mono_type.Subst.key_of_concrete_ty src_ty in
    let dst_key = Mono_type.Subst.key_of_concrete_ty dst_ty in
    let%map final_snap =
      if Mono_type.Key.equal src_key dst_key
      then Ok snap
      else (
        let%bind state = require_state t ~what:(sprintf "reencode %s" g.name) in
        Runtime_state.with_snapshot
          state
          snap
          ~f:(fun ~scalars:src_s ~ptrs:src_p ->
            Runtime_state.with_temp_value
              state
              g.layout
              ~f:(fun ~scalars:dst_s ~ptrs:dst_p ->
                let%map () =
                  Value_reencode.reencode
                    ~state
                    ~runtime_types:rt_types
                    ~src_ty
                    ~src_layout:snap.layout
                    ~src_s
                    ~src_p
                    ~dst_ty
                    ~dst_layout:g.layout
                    ~dst_s
                    ~dst_p
                in
                let new_snap =
                  Runtime_objects.Value_snapshot.of_memory
                    ~ty:g.ty
                    ~layout:g.layout
                    ~src_s:dst_s
                    ~src_p:dst_p
                in
                if Array.length new_snap.ptrs > 0
                then (
                  let rid = Runtime_state.register_root state new_snap.ptrs in
                  Queue.enqueue t.temp_roots rid);
                new_snap)))
    in
    Hashtbl.set t.prepared ~key:g.id ~data:final_snap;
    final_snap
;;

let collect_reachable_fns
  t
  (g : Compiled.Global.t)
  ~ident
  ~(mark_fn : Compiled.Fn_id.t -> unit)
  : unit Or_error.t
  =
  let%bind snap = prepare_snapshot t g ~ident in
  if Layout.ptr_words snap.layout = 0
  then Ok ()
  else (
    let%bind state = require_state t ~what:(sprintf "scan %s" g.name) in
    let rt_types = runtime_types t in
    let resolver = Runtime_types.resolver rt_types in
    (* By type too: an interior [box] can be at the address of its block, or of
       another part of it. *)
    let visited = Static_visit_key.Hash_set.create () in
    let visit_addr ~ty addr =
      let w =
        ( Type_layout_util.addr_to_nativeint addr
        , Mono_type.Subst.key_of_concrete_ty ty )
      in
      if Hash_set.mem visited w
      then false
      else (
        Hash_set.add visited w;
        true)
    in
    let rec walk_value ~ty ~layout ~src_s ~src_p : unit Or_error.t =
      if Layout.ptr_words layout = 0
      then Ok ()
      else (
        let ty = Type_layout_util.expand_ty rt_types ty in
        match ty with
        | TCon ("string", [])
        | TCon ("int", [])
        | TCon ("bool", [])
        | TCon ("char", [])
        | TCon ("unit", [])
        | TVar _ | TCode _ -> Ok ()
        | TCon (name, []) when String.equal name Type.raw_ptr_name -> Ok ()
        | TCon (name, _)
          when String.equal name Type_layout_util.stag_type_name
               || Set.mem Type_layout_util.ref_type_names name -> Ok ()
        | TCon (name, args)
          when String.equal name Type.box_name
               || String.equal name Runtime_types.ptr_name ->
          let addr = Memory.load_addr src_p in
          if Addr.is_non_pointer addr || not (visit_addr ~ty addr)
          then Ok ()
          else (
            let elem_ty =
              Type_layout_util.extract_single_ty_arg args |> Option.value_exn
            in
            let%bind elem_layout =
              Type_layout_util.layout_of_ty rt_types elem_ty
            in
            (* Of the types a pointer to the start of a block is seen at, the
               largest is the block's: the others point to its first field. *)
            let size =
              Layout.scalar_bytes elem_layout
              + (8 * Layout.ptr_words elem_layout)
            in
            if String.equal name Runtime_types.ptr_name
               && Addr.equal
                    (Rt.heap_block_start (Runtime_state.rt state) addr)
                    addr
            then
              Hashtbl.update
                t.ptr_blocks
                (Type_layout_util.addr_to_nativeint addr)
                ~f:(function
                | Some (_, recorded) as existing when recorded >= size ->
                  Option.value_exn existing
                | Some _ | None -> ty, size);
            walk_value
              ~ty:elem_ty
              ~layout:elem_layout
              ~src_s:addr
              ~src_p:(Layout_mem.block_ptrs elem_layout addr))
        | TCon (name, args) when String.equal name Type.array_name ->
          let hdr = Memory.load_addr src_p in
          if Addr.is_non_pointer hdr || not (visit_addr ~ty hdr)
          then Ok ()
          else (
            let elem_ty =
              Type_layout_util.extract_single_ty_arg args |> Option.value_exn
            in
            let%bind elem_layout =
              Type_layout_util.layout_of_ty rt_types elem_ty
            in
            let len = Array_mem.length hdr in
            let cap = Array_mem.capacity hdr in
            let data_ptr = Array_mem.data_ptr hdr in
            if len = 0 || Layout.ptr_words elem_layout = 0
            then Ok ()
            else (
              let rec loop i =
                if i >= len
                then Ok ()
                else (
                  let es = Array_mem.elem_scalars ~elem_layout ~data_ptr i in
                  let ep = Array_mem.elem_ptrs ~elem_layout ~cap ~data_ptr i in
                  let%bind () =
                    walk_value
                      ~ty:elem_ty
                      ~layout:elem_layout
                      ~src_s:es
                      ~src_p:ep
                  in
                  loop (i + 1))
              in
              loop 0))
        | TCon ("exn", []) ->
          let addr = Memory.load_addr src_p in
          if Addr.is_non_pointer addr || not (visit_addr ~ty addr)
          then Ok ()
          else (
            let exn_id = Runtime_objects.exn_id addr in
            let desc =
              Runtime_objects.Exn_table.find
                (Runtime_state.exn_table state)
                exn_id
            in
            let p_s = Runtime_objects.exn_payload_scalars addr in
            let p_p =
              Runtime_objects.exn_payload_ptrs desc.payload_layout addr
            in
            Array.foldi desc.arg_tys ~init:(Ok ()) ~f:(fun i acc arg_ty ->
              let%bind () = acc in
              let place = Layout.place desc.payload_layout [ Field i ] in
              walk_value
                ~ty:arg_ty
                ~layout:place.layout
                ~src_s:(Addr.add p_s place.scalar_offset)
                ~src_p:(Addr.add p_p (place.ptr_index * 8))))
        | TArrow _ ->
          let addr = Memory.load_addr src_p in
          if Addr.is_non_pointer addr || not (visit_addr ~ty addr)
          then Ok ()
          else (
            match Header.kind (Header.load addr) with
            | Handle ->
              (match
                 Runtime_state.get_handle
                   state
                   Runtime_objects.Callable.handle_kind
                   addr
               with
               | Some (Prim { prim; applied }) ->
                 let arg_tys = Prim.args prim in
                 List.foldi applied ~init:(Ok ()) ~f:(fun i acc snap ->
                   let%bind () = acc in
                   let arg_ty = List.nth_exn arg_tys i in
                   Runtime_state.with_snapshot
                     state
                     snap
                     ~f:(fun ~scalars ~ptrs ->
                       walk_value
                         ~ty:arg_ty
                         ~layout:snap.layout
                         ~src_s:scalars
                         ~src_p:ptrs))
               | Some (External { signature; applied; _ }) ->
                 List.foldi applied ~init:(Ok ()) ~f:(fun i acc snap ->
                   let%bind () = acc in
                   let arg_ty = c_arg_ty (List.nth_exn signature.args i) in
                   Runtime_state.with_snapshot
                     state
                     snap
                     ~f:(fun ~scalars ~ptrs ->
                       walk_value
                         ~ty:arg_ty
                         ~layout:snap.layout
                         ~src_s:scalars
                         ~src_p:ptrs))
               | Some (Intrinsic _) -> Ok ()
               | None ->
                 Or_error.error_string
                   "Persistent_lift.collect_reachable_fns: unexpected handle \
                    for arrow type")
            | Scanned ->
              let tag = Runtime_objects.closure_tag addr in
              if tag >= 0
              then (
                let fn_id = Compiled.Fn_id.of_int tag in
                mark_fn fn_id;
                let fn = Eval_lower.fn t.eval_lower fn_id in
                let env_s = Runtime_objects.closure_env_scalars addr in
                let env_p =
                  Runtime_objects.closure_env_ptrs fn.env_layout addr
                in
                walk_env_fields fn ~env_s ~env_p)
              else (
                match
                  Runtime_objects.Partial_table.find_entry
                    (Runtime_state.partial_table state)
                    (-(tag + 1))
                with
                | Fn desc ->
                  mark_fn desc.fn_id;
                  let fn = Eval_lower.fn t.eval_lower desc.fn_id in
                  let p_s = Runtime_objects.Partial_desc.payload_scalars addr in
                  let p_p =
                    Runtime_objects.Partial_desc.payload_ptrs desc addr
                  in
                  let env_s = Addr.add p_s desc.env_slot.scalar_offset in
                  let env_p = Addr.add p_p (desc.env_slot.ptr_index * 8) in
                  let%bind () = walk_env_fields fn ~env_s ~env_p in
                  Array.foldi
                    desc.arg_slots
                    ~init:(Ok ())
                    ~f:(fun i acc (slot : Eval_slot.t) ->
                      let%bind () = acc in
                      walk_value
                        ~ty:fn.param_tys.(i)
                        ~layout:slot.layout
                        ~src_s:(Addr.add p_s slot.scalar_offset)
                        ~src_p:(Addr.add p_p (slot.ptr_index * 8)))
                | Intrinsic desc ->
                  let%bind applied_tys, _, _ =
                    intrinsic_partial_signature
                      rt_types
                      ~intrinsic:desc.intrinsic
                      ~applied_count:(Array.length desc.arg_slots)
                      ~remaining_ty:ty
                  in
                  let p_s =
                    Runtime_objects.Intrinsic_partial_desc.payload_scalars addr
                  in
                  let p_p =
                    Runtime_objects.Intrinsic_partial_desc.payload_ptrs
                      desc
                      addr
                  in
                  Array.foldi
                    desc.arg_slots
                    ~init:(Ok ())
                    ~f:(fun i acc (slot : Eval_slot.t) ->
                      let%bind () = acc in
                      walk_value
                        ~ty:applied_tys.(i)
                        ~layout:slot.layout
                        ~src_s:(Addr.add p_s slot.scalar_offset)
                        ~src_p:(Addr.add p_p (slot.ptr_index * 8))))
            | Bytes | Free ->
              Or_error.error_string
                "Persistent_lift.collect_reachable_fns: unexpected block kind \
                 for arrow type")
        | TTuple elem_tys ->
          List.foldi elem_tys ~init:(Ok ()) ~f:(fun i acc elem_ty ->
            let%bind () = acc in
            let place = Layout.place layout [ Field i ] in
            walk_value
              ~ty:elem_ty
              ~layout:place.layout
              ~src_s:(Addr.add src_s place.scalar_offset)
              ~src_p:(Addr.add src_p (place.ptr_index * 8)))
        | TRecord { row; _ } ->
          let entries = Mono_type.Subst.sorted_concrete_row_entries row in
          List.foldi entries ~init:(Ok ()) ~f:(fun i acc (_, field_ty) ->
            let%bind () = acc in
            let place = Layout.place layout [ Field i ] in
            walk_value
              ~ty:field_ty
              ~layout:place.layout
              ~src_s:(Addr.add src_s place.scalar_offset)
              ~src_p:(Addr.add src_p (place.ptr_index * 8)))
        | TVariant { row; _ } ->
          let entries = Mono_type.Subst.sorted_concrete_row_entries row in
          let disc = Layout.discriminant layout |> Option.value_exn in
          let case = Layout_mem.read_discriminant disc ~src_s ~src_p in
          let _, payload_ty = List.nth_exn entries case in
          let place = Layout.place layout [ Case case; Field 0 ] in
          walk_value
            ~ty:payload_ty
            ~layout:place.layout
            ~src_s:(Addr.add src_s place.scalar_offset)
            ~src_p:(Addr.add src_p (place.ptr_index * 8))
        | TCon (type_name, args) ->
          let decl =
            Runtime_types.Resolver.find resolver type_name |> Option.value_exn
          in
          let subst = Type_layout_util.subst_decl_params decl args in
          (match decl.kind with
           | Record fields ->
             List.foldi
               fields
               ~init:(Ok ())
               ~f:(fun i acc (field : Signature.Field.t) ->
                 let%bind () = acc in
                 let place = Layout.place layout [ Field i ] in
                 walk_value
                   ~ty:(subst field.ty)
                   ~layout:place.layout
                   ~src_s:(Addr.add src_s place.scalar_offset)
                   ~src_p:(Addr.add src_p (place.ptr_index * 8)))
           | Variant ctors ->
             let disc = Layout.discriminant layout |> Option.value_exn in
             let case = Layout_mem.read_discriminant disc ~src_s ~src_p in
             let ctor = List.nth_exn ctors case in
             List.foldi ctor.args ~init:(Ok ()) ~f:(fun j acc arg_ty ->
               let%bind () = acc in
               let place = Layout.place layout [ Case case; Field j ] in
               walk_value
                 ~ty:(subst arg_ty)
                 ~layout:place.layout
                 ~src_s:(Addr.add src_s place.scalar_offset)
                 ~src_p:(Addr.add src_p (place.ptr_index * 8)))
           | Alias _ | Abstract -> Ok ()))
    and walk_env_fields (fn : Compiled.Fn.t) ~env_s ~env_p =
      Array.foldi fn.env_fields ~init:(Ok ()) ~f:(fun i acc field ->
        let%bind () = acc in
        let place = Layout.place fn.env_layout [ Field i ] in
        walk_value
          ~ty:(field_ty_of_env_field field)
          ~layout:place.layout
          ~src_s:(Addr.add env_s place.scalar_offset)
          ~src_p:(Addr.add env_p (place.ptr_index * 8)))
    in
    Runtime_state.with_snapshot state snap ~f:(fun ~scalars ~ptrs ->
      walk_value ~ty:g.ty ~layout:g.layout ~src_s:scalars ~src_p:ptrs))
;;

let is_pure_static_graph ~eval_lower ~state ~rt_types ~ty ~layout ~src_s ~src_p =
  let resolver = Runtime_types.resolver rt_types in
  let visited = Static_visit_key.Hash_set.create () in
  let rec go ~ty ~layout ~src_s ~src_p : bool =
    if Layout.ptr_words layout = 0
    then true
    else (
      let ty = Type_layout_util.expand_ty rt_types ty in
      match ty with
      | TCon ("string", [])
      | TCon ("int", [])
      | TCon ("bool", [])
      | TCon ("char", [])
      | TCon ("unit", [])
      | TVar _ -> true
      | TCon (name, []) when String.equal name Type.raw_ptr_name -> true
      | TCon (name, _)
        when String.equal name Type_layout_util.stag_type_name
             || Set.mem Type_layout_util.ref_type_names name -> true
      | TCode _ -> false
      | TCon (name, _)
        when String.equal name Runtime_types.ptr_name
             || String.equal name Type.array_name -> false
      | TCon (name, args) when String.equal name Type.box_name ->
        let addr = Memory.load_addr src_p in
        if Addr.is_non_pointer addr
        then true
        else (
          let w =
            ( Type_layout_util.addr_to_nativeint addr
            , Mono_type.Subst.key_of_concrete_ty ty )
          in
          if Hash_set.mem visited w
          then true
          else (
            Hash_set.add visited w;
            let elem_ty =
              Type_layout_util.extract_single_ty_arg args |> Option.value_exn
            in
            let elem_layout =
              Type_layout_util.layout_of_ty_exn rt_types elem_ty
            in
            go
              ~ty:elem_ty
              ~layout:elem_layout
              ~src_s:addr
              ~src_p:(Layout_mem.block_ptrs elem_layout addr)))
      | TCon ("exn", []) ->
        let addr = Memory.load_addr src_p in
        if Addr.is_non_pointer addr
        then true
        else (
          let w =
            ( Type_layout_util.addr_to_nativeint addr
            , Mono_type.Subst.key_of_concrete_ty ty )
          in
          if Hash_set.mem visited w
          then true
          else (
            Hash_set.add visited w;
            let desc =
              Runtime_objects.Exn_table.find
                (Runtime_state.exn_table state)
                (Runtime_objects.exn_id addr)
            in
            let p_s = Runtime_objects.exn_payload_scalars addr in
            let p_p =
              Runtime_objects.exn_payload_ptrs desc.payload_layout addr
            in
            Array.for_alli desc.arg_tys ~f:(fun i arg_ty ->
              let place = Layout.place desc.payload_layout [ Field i ] in
              go
                ~ty:arg_ty
                ~layout:place.layout
                ~src_s:(Addr.add p_s place.scalar_offset)
                ~src_p:(Addr.add p_p (place.ptr_index * 8)))))
      | TArrow _ ->
        let addr = Memory.load_addr src_p in
        if Addr.is_non_pointer addr
        then true
        else (
          let w =
            ( Type_layout_util.addr_to_nativeint addr
            , Mono_type.Subst.key_of_concrete_ty ty )
          in
          if Hash_set.mem visited w
          then true
          else (
            Hash_set.add visited w;
            match Header.kind (Header.load addr) with
            | Handle ->
              (match
                 Runtime_state.get_handle
                   state
                   Runtime_objects.Callable.handle_kind
                   addr
               with
               | Some (Prim { prim; applied }) ->
                 let arg_tys = Prim.args prim in
                 List.for_alli applied ~f:(fun i snap ->
                   let arg_ty = List.nth_exn arg_tys i in
                   Runtime_state.with_snapshot
                     state
                     snap
                     ~f:(fun ~scalars ~ptrs ->
                       go
                         ~ty:arg_ty
                         ~layout:snap.layout
                         ~src_s:scalars
                         ~src_p:ptrs))
               | Some (External { signature; applied; _ }) ->
                 List.for_alli applied ~f:(fun i snap ->
                   let arg_ty = c_arg_ty (List.nth_exn signature.args i) in
                   Runtime_state.with_snapshot
                     state
                     snap
                     ~f:(fun ~scalars ~ptrs ->
                       go
                         ~ty:arg_ty
                         ~layout:snap.layout
                         ~src_s:scalars
                         ~src_p:ptrs))
               | Some (Intrinsic _) -> true
               | None -> false)
            | Scanned ->
              let tag = Runtime_objects.closure_tag addr in
              if tag >= 0
              then (
                let fn = Eval_lower.fn eval_lower (Compiled.Fn_id.of_int tag) in
                let env_s = Runtime_objects.closure_env_scalars addr in
                let env_p =
                  Runtime_objects.closure_env_ptrs fn.env_layout addr
                in
                env_fields_pure fn ~env_s ~env_p)
              else (
                match
                  Runtime_objects.Partial_table.find_entry
                    (Runtime_state.partial_table state)
                    (-(tag + 1))
                with
                | Fn desc ->
                  let fn = Eval_lower.fn eval_lower desc.fn_id in
                  let p_s = Runtime_objects.Partial_desc.payload_scalars addr in
                  let p_p =
                    Runtime_objects.Partial_desc.payload_ptrs desc addr
                  in
                  let env_s = Addr.add p_s desc.env_slot.scalar_offset in
                  let env_p = Addr.add p_p (desc.env_slot.ptr_index * 8) in
                  env_fields_pure fn ~env_s ~env_p
                  && Array.for_alli desc.arg_slots ~f:(fun i slot ->
                    go
                      ~ty:fn.param_tys.(i)
                      ~layout:slot.layout
                      ~src_s:(Addr.add p_s slot.scalar_offset)
                      ~src_p:(Addr.add p_p (slot.ptr_index * 8)))
                | Intrinsic desc ->
                  (match
                     intrinsic_partial_signature
                       rt_types
                       ~intrinsic:desc.intrinsic
                       ~applied_count:(Array.length desc.arg_slots)
                       ~remaining_ty:ty
                   with
                   | Error _ -> false
                   | Ok (applied_tys, _, _) ->
                     let p_s =
                       Runtime_objects.Intrinsic_partial_desc.payload_scalars
                         addr
                     in
                     let p_p =
                       Runtime_objects.Intrinsic_partial_desc.payload_ptrs
                         desc
                         addr
                     in
                     Array.for_alli desc.arg_slots ~f:(fun i slot ->
                       go
                         ~ty:applied_tys.(i)
                         ~layout:slot.layout
                         ~src_s:(Addr.add p_s slot.scalar_offset)
                         ~src_p:(Addr.add p_p (slot.ptr_index * 8)))))
            | Bytes | Free -> false))
      | TTuple elem_tys ->
        List.for_alli elem_tys ~f:(fun i elem_ty ->
          let place = Layout.place layout [ Field i ] in
          go
            ~ty:elem_ty
            ~layout:place.layout
            ~src_s:(Addr.add src_s place.scalar_offset)
            ~src_p:(Addr.add src_p (place.ptr_index * 8)))
      | TRecord { row; _ } ->
        let entries = Mono_type.Subst.sorted_concrete_row_entries row in
        List.for_alli entries ~f:(fun i (_, field_ty) ->
          let place = Layout.place layout [ Field i ] in
          go
            ~ty:field_ty
            ~layout:place.layout
            ~src_s:(Addr.add src_s place.scalar_offset)
            ~src_p:(Addr.add src_p (place.ptr_index * 8)))
      | TVariant { row; _ } ->
        let entries = Mono_type.Subst.sorted_concrete_row_entries row in
        let disc = Layout.discriminant layout |> Option.value_exn in
        let case = Layout_mem.read_discriminant disc ~src_s ~src_p in
        let _, payload_ty = List.nth_exn entries case in
        let place = Layout.place layout [ Case case; Field 0 ] in
        go
          ~ty:payload_ty
          ~layout:place.layout
          ~src_s:(Addr.add src_s place.scalar_offset)
          ~src_p:(Addr.add src_p (place.ptr_index * 8))
      | TCon (type_name, args) ->
        let decl =
          Runtime_types.Resolver.find resolver type_name |> Option.value_exn
        in
        let subst = Type_layout_util.subst_decl_params decl args in
        (match decl.kind with
         | Record fields ->
           List.for_alli fields ~f:(fun i (field : Signature.Field.t) ->
             let place = Layout.place layout [ Field i ] in
             go
               ~ty:(subst field.ty)
               ~layout:place.layout
               ~src_s:(Addr.add src_s place.scalar_offset)
               ~src_p:(Addr.add src_p (place.ptr_index * 8)))
         | Variant ctors ->
           let disc = Layout.discriminant layout |> Option.value_exn in
           let case = Layout_mem.read_discriminant disc ~src_s ~src_p in
           let ctor = List.nth_exn ctors case in
           List.for_alli ctor.args ~f:(fun j arg_ty ->
             let place = Layout.place layout [ Case case; Field j ] in
             go
               ~ty:(subst arg_ty)
               ~layout:place.layout
               ~src_s:(Addr.add src_s place.scalar_offset)
               ~src_p:(Addr.add src_p (place.ptr_index * 8)))
         | Alias _ | Abstract -> true))
  and env_fields_pure (fn : Compiled.Fn.t) ~env_s ~env_p =
    Array.for_alli fn.env_fields ~f:(fun i (field_ty, is_cell) ->
      if is_cell
      then false
      else (
        let place = Layout.place fn.env_layout [ Field i ] in
        go
          ~ty:field_ty
          ~layout:place.layout
          ~src_s:(Addr.add env_s place.scalar_offset)
          ~src_p:(Addr.add env_p (place.ptr_index * 8))))
  in
  go ~ty ~layout ~src_s ~src_p
;;

let init_non_ptr_words_static ~src_p ~count ~ptrs ~ptr_off =
  for i = 0 to count - 1 do
    let addr = Memory.load_addr (Addr.add src_p (i * 8)) in
    if Addr.is_non_pointer addr
    then (
      let w = Nativeint.to_int_exn (Type_layout_util.addr_to_nativeint addr) in
      ptrs.(ptr_off + i)
      <- (if w = 0
          then Static_data.Ptr_word.Null
          else Static_data.Ptr_word.Tag w))
  done
;;

let init_non_ptr_words_dyn b ~src_p ~count ~dst_p =
  for i = 0 to count - 1 do
    let addr = Memory.load_addr (Addr.add src_p (i * 8)) in
    if Addr.is_non_pointer addr
    then (
      let w = Nativeint.to_int_exn (Type_layout_util.addr_to_nativeint addr) in
      let v =
        if w = 0
        then Builder.null_ptr b Gc
        else
          Builder.emit_val
            b
            (Ptr Gc)
            (Int_to_ptr { value = Builder.const_int b w; addr_space = Gc })
      in
      Builder.store b ~ptr:dst_p ~offset:(i * 8) ~value:v (Ptr Gc))
    else
      Builder.store
        b
        ~ptr:dst_p
        ~offset:(i * 8)
        ~value:(Builder.null_ptr b Gc)
        (Ptr Gc)
  done
;;

let lower_persistent_global
  t
  ~(prog : Prog_ctx.t)
  ~(static_lift : Static_lift.t)
  ~(callable_chains : Callable_chains.t)
  (g : Compiled.Global.t)
  ~ident
  ~data_g
  ~state_g
  ~init_fn
  : unit Or_error.t
  =
  let%bind snap = prepare_snapshot t g ~ident in
  let rt_types = runtime_types t in
  let resolver = Runtime_types.resolver rt_types in
  let b =
    Builder.create
      ~id:init_fn
      ~name:
        (sprintf
           "init_persistent_%s_%d"
           g.name
           (Compiled.Global_id.to_int g.id))
      ~ret:None
  in
  let entry_bb, _ = Builder.new_block b () in
  Builder.switch_to b entry_bb;
  let state_addr = Builder.emit_val b (Ptr Raw) (Global_scalar_addr state_g) in
  let cur_state = Builder.load b ~ptr:state_addr ~offset:0 I8 in
  let done_bb, _ = Builder.new_block b () in
  let run_bb, _ = Builder.new_block b () in
  let is_done = Builder.icmp b Eq cur_state (Builder.const_i8 b 2) in
  Builder.terminate
    b
    (Branch
       { cond = is_done
       ; then_ = done_bb
       ; then_args = []
       ; else_ = run_bb
       ; else_args = []
       });
  Builder.switch_to b done_bb;
  Builder.terminate b (Return None);
  Builder.switch_to b run_bb;
  let%map () =
    if Layout.ptr_words g.layout = 0
    then (
      let sb = Layout.scalar_bytes g.layout in
      if sb > 0
      then (
        let sid = Prog_ctx.intern_bytes prog (Bytes.to_string snap.scalars) in
        let src_gc = Builder.emit_val b (Ptr Gc) (Static_addr sid) in
        let src_raw = Builder.as_raw b src_gc in
        let dst_raw =
          Builder.emit_val b (Ptr Raw) (Global_scalar_addr data_g)
        in
        Builder.memcpy_const b ~dst:dst_raw ~src:src_raw ~bytes:sb);
      Ok ())
    else (
      let%bind state = require_state t ~what:(sprintf "lower %s" g.name) in
      let emit_scalar_copy b ~src_s ~scalar_bytes ~dst_s =
        if scalar_bytes > 0
        then (
          let raw = Layout_mem.read_bytes src_s ~len:scalar_bytes in
          let sid = Prog_ctx.intern_bytes prog (Bytes.to_string raw) in
          let src_gc = Builder.emit_val b (Ptr Gc) (Static_addr sid) in
          let src_raw = Builder.as_raw b src_gc in
          Builder.memcpy_const b ~dst:dst_s ~src:src_raw ~bytes:scalar_bytes)
      in
      (* --- Pure-static emission into immortal Static_data --- *)
      let rec emit_static_ptr_val ~ty ~addr : Static_id.t Or_error.t =
        let ty = Type_layout_util.expand_ty rt_types ty in
        let key =
          ( Type_layout_util.addr_to_nativeint addr
          , Mono_type.Subst.key_of_concrete_ty ty )
        in
        match Hashtbl.find t.static_visited key with
        | Some sid -> Ok sid
        | None ->
          (match ty with
           | TCon ("string", []) ->
             let s = Runtime_state.read_string addr in
             let sid = Prog_ctx.intern_bytes prog s in
             Hashtbl.set t.static_visited ~key ~data:sid;
             Ok sid
           | TCon (name, _)
             when String.equal name Type_layout_util.stag_type_name ->
             (match
                Runtime_state.get_handle
                  state
                  Runtime_objects.Type_val.handle_kind
                  addr
              with
              | Some ty_expr ->
                let sid = Static_lift.emit_type_val static_lift ty_expr in
                Hashtbl.set t.static_visited ~key ~data:sid;
                Ok sid
              | None ->
                Or_error.error_string
                  "Persistent_lift: expected Type_val handle")
           | TCon (name, _) when Set.mem Type_layout_util.ref_type_names name ->
             (match
                Runtime_state.get_handle
                  state
                  Runtime_objects.Decl_ref_val.handle_kind
                  addr
              with
              | Some decl_ref ->
                let sid = Static_lift.emit_decl_ref static_lift decl_ref in
                Hashtbl.set t.static_visited ~key ~data:sid;
                Ok sid
              | None ->
                Or_error.error_string
                  "Persistent_lift: expected Decl_ref_val handle")
           | TCon (name, args) when String.equal name Type.box_name ->
             let elem_ty =
               Type_layout_util.extract_single_ty_arg args |> Option.value_exn
             in
             let%bind elem_layout =
               Type_layout_util.layout_of_ty rt_types elem_ty
             in
             let sid = Prog_ctx.reserve_static_id prog in
             Hashtbl.set t.static_visited ~key ~data:sid;
             let sb = Layout.scalar_bytes elem_layout in
             let pw = Layout.ptr_words elem_layout in
             let scalars = read_padded_scalars ~src_s:addr ~scalar_bytes:sb in
             let ptrs = Array.create ~len:pw Static_data.Ptr_word.Null in
             let src_p = Layout_mem.block_ptrs elem_layout addr in
             init_non_ptr_words_static ~src_p ~count:pw ~ptrs ~ptr_off:0;
             let%map () =
               emit_static_inline
                 ~ty:elem_ty
                 ~layout:elem_layout
                 ~src_s:addr
                 ~src_p
                 ~ptrs
                 ~ptr_off:0
             in
             Prog_ctx.define_static
               prog
               sid
               (Scanned
                  { scalar_words = scalar_words_of_bytes scalars
                  ; ptr_words = ptrs
                  });
             sid
           | TCon ("exn", []) ->
             let desc =
               Runtime_objects.Exn_table.find
                 (Runtime_state.exn_table state)
                 (Runtime_objects.exn_id addr)
             in
             let core_exn_id = Prog_ctx.intern_exn prog desc.name in
             let sid = Prog_ctx.reserve_static_id prog in
             Hashtbl.set t.static_visited ~key ~data:sid;
             let p_s = Runtime_objects.exn_payload_scalars addr in
             let p_p =
               Runtime_objects.exn_payload_ptrs desc.payload_layout addr
             in
             let sb = Layout.scalar_bytes desc.payload_layout in
             let pw = Layout.ptr_words desc.payload_layout in
             let payload_scalars =
               read_padded_scalars ~src_s:p_s ~scalar_bytes:sb
             in
             let scalar_words =
               Array.append
                 [| Static_data.Word.Int64 (Int64.of_int core_exn_id) |]
                 (scalar_words_of_bytes payload_scalars)
             in
             let ptrs = Array.create ~len:pw Static_data.Ptr_word.Null in
             init_non_ptr_words_static ~src_p:p_p ~count:pw ~ptrs ~ptr_off:0;
             let%map () =
               Array.foldi desc.arg_tys ~init:(Ok ()) ~f:(fun i acc arg_ty ->
                 let%bind () = acc in
                 let place = Layout.place desc.payload_layout [ Field i ] in
                 emit_static_inline
                   ~ty:arg_ty
                   ~layout:place.layout
                   ~src_s:(Addr.add p_s place.scalar_offset)
                   ~src_p:(Addr.add p_p (place.ptr_index * 8))
                   ~ptrs
                   ~ptr_off:place.ptr_index)
             in
             Prog_ctx.define_static
               prog
               sid
               (Scanned { scalar_words; ptr_words = ptrs });
             sid
           | TArrow _ -> emit_static_arrow ~ty ~addr ~visit_key:key
           | other ->
             Or_error.error_s
               [%message
                 "Persistent_lift: cannot emit static block for type"
                   ~ty:(Type.to_string_hum other : string)])
      and emit_static_arrow ~ty ~addr ~visit_key : Static_id.t Or_error.t =
        match Header.kind (Header.load addr) with
        | Handle ->
          (match
             Runtime_state.get_handle
               state
               Runtime_objects.Callable.handle_kind
               addr
           with
           | Some (Prim { prim; applied }) ->
             let%bind apply_ids, static_closure = callable_chains.prim prim in
             if List.is_empty applied
             then (
               Hashtbl.set t.static_visited ~key:visit_key ~data:static_closure;
               Ok static_closure)
             else (
               let arg_tys = Prim.args prim in
               emit_static_applied_snapshots
                 ~visit_key
                 ~apply_fn_id:apply_ids.(List.length applied)
                 ~arg_tys:(Array.of_list arg_tys)
                 ~applied)
           | Some (External { symbol; signature; applied; _ }) ->
             let%bind apply_ids, static_closure =
               callable_chains.extern ~symbol ~signature
             in
             if List.is_empty applied
             then (
               Hashtbl.set t.static_visited ~key:visit_key ~data:static_closure;
               Ok static_closure)
             else (
               let arg_tys = Array.of_list_map signature.args ~f:c_arg_ty in
               emit_static_applied_snapshots
                 ~visit_key
                 ~apply_fn_id:apply_ids.(List.length applied)
                 ~arg_tys
                 ~applied)
           | Some (Intrinsic { intrinsic; intrinsic_info }) ->
             let%bind param_tys, result_ty =
               peel_arrows rt_types ~count:(Intrinsic.arity intrinsic) ty
             in
             let%bind param_layouts =
               Array.to_list param_tys
               |> List.map ~f:(Type_layout_util.layout_of_ty rt_types)
               |> Or_error.all
               >>| Array.of_list
             in
             let%bind result_layout =
               Type_layout_util.layout_of_ty rt_types result_ty
             in
             let%map _apply_ids, static_closure =
               callable_chains.intrinsic
                 ~intrinsic
                 ~intrinsic_info
                 ~param_layouts
                 ~result_layout
             in
             Hashtbl.set t.static_visited ~key:visit_key ~data:static_closure;
             static_closure
           | None ->
             Or_error.error_string
               "Persistent_lift: unexpected handle for arrow type")
        | Scanned ->
          let tag = Runtime_objects.closure_tag addr in
          if tag >= 0
          then (
            let fn_id = Compiled.Fn_id.of_int tag in
            let fn = Eval_lower.fn t.eval_lower fn_id in
            let info = Hashtbl.find_exn prog.eval_fn_map fn_id in
            match info.static_closure with
            | Some sid when not info.has_env ->
              Hashtbl.set t.static_visited ~key:visit_key ~data:sid;
              Ok sid
            | _ ->
              let sid = Prog_ctx.reserve_static_id prog in
              Hashtbl.set t.static_visited ~key:visit_key ~data:sid;
              let env_s = Runtime_objects.closure_env_scalars addr in
              let env_p = Runtime_objects.closure_env_ptrs fn.env_layout addr in
              let sb = Layout.scalar_bytes fn.env_layout in
              let pw = Layout.ptr_words fn.env_layout in
              let env_scalars =
                read_padded_scalars ~src_s:env_s ~scalar_bytes:sb
              in
              let scalar_words =
                Array.append
                  [| Static_data.Word.Fn_addr info.apply_ids.(0) |]
                  (scalar_words_of_bytes env_scalars)
              in
              let ptrs = Array.create ~len:pw Static_data.Ptr_word.Null in
              init_non_ptr_words_static ~src_p:env_p ~count:pw ~ptrs ~ptr_off:0;
              let%map () =
                emit_static_env_fields fn ~env_s ~env_p ~ptrs ~ptr_off:0
              in
              Prog_ctx.define_static
                prog
                sid
                (Scanned { scalar_words; ptr_words = ptrs });
              sid)
          else (
            match
              Runtime_objects.Partial_table.find_entry
                (Runtime_state.partial_table state)
                (-(tag + 1))
            with
            | Fn desc ->
              let fn = Eval_lower.fn t.eval_lower desc.fn_id in
              let info = Hashtbl.find_exn prog.eval_fn_map desc.fn_id in
              let sid = Prog_ctx.reserve_static_id prog in
              Hashtbl.set t.static_visited ~key:visit_key ~data:sid;
              let p_s = Runtime_objects.Partial_desc.payload_scalars addr in
              let p_p = Runtime_objects.Partial_desc.payload_ptrs desc addr in
              let sb = desc.payload_layout.scalar_bytes in
              let pw = desc.payload_layout.ptr_words in
              let payload_scalars =
                read_padded_scalars ~src_s:p_s ~scalar_bytes:sb
              in
              let scalar_words =
                Array.append
                  [| Static_data.Word.Fn_addr
                       info.apply_ids.(desc.applied_count)
                  |]
                  (scalar_words_of_bytes payload_scalars)
              in
              let ptrs = Array.create ~len:pw Static_data.Ptr_word.Null in
              init_non_ptr_words_static ~src_p:p_p ~count:pw ~ptrs ~ptr_off:0;
              let env_s = Addr.add p_s desc.env_slot.scalar_offset in
              let env_p = Addr.add p_p (desc.env_slot.ptr_index * 8) in
              let%bind () =
                emit_static_env_fields
                  fn
                  ~env_s
                  ~env_p
                  ~ptrs
                  ~ptr_off:desc.env_slot.ptr_index
              in
              let%map () =
                Array.foldi desc.arg_slots ~init:(Ok ()) ~f:(fun i acc slot ->
                  let%bind () = acc in
                  emit_static_inline
                    ~ty:fn.param_tys.(i)
                    ~layout:slot.layout
                    ~src_s:(Addr.add p_s slot.scalar_offset)
                    ~src_p:(Addr.add p_p (slot.ptr_index * 8))
                    ~ptrs
                    ~ptr_off:slot.ptr_index)
              in
              Prog_ctx.define_static
                prog
                sid
                (Scanned { scalar_words; ptr_words = ptrs });
              sid
            | Intrinsic desc ->
              let k = Array.length desc.arg_slots in
              let%bind applied_tys, param_layouts, result_layout =
                intrinsic_partial_signature
                  rt_types
                  ~intrinsic:desc.intrinsic
                  ~applied_count:k
                  ~remaining_ty:ty
              in
              let%bind apply_ids, _ =
                callable_chains.intrinsic
                  ~intrinsic:desc.intrinsic
                  ~intrinsic_info:desc.intrinsic_info
                  ~param_layouts
                  ~result_layout
              in
              let sid = Prog_ctx.reserve_static_id prog in
              Hashtbl.set t.static_visited ~key:visit_key ~data:sid;
              let p_s =
                Runtime_objects.Intrinsic_partial_desc.payload_scalars addr
              in
              let p_p =
                Runtime_objects.Intrinsic_partial_desc.payload_ptrs desc addr
              in
              let sb = desc.payload_layout.scalar_bytes in
              let pw = desc.payload_layout.ptr_words in
              let payload_scalars =
                read_padded_scalars ~src_s:p_s ~scalar_bytes:sb
              in
              let scalar_words =
                Array.append
                  [| Static_data.Word.Fn_addr apply_ids.(k) |]
                  (scalar_words_of_bytes payload_scalars)
              in
              let ptrs = Array.create ~len:pw Static_data.Ptr_word.Null in
              init_non_ptr_words_static ~src_p:p_p ~count:pw ~ptrs ~ptr_off:0;
              let%map () =
                Array.foldi desc.arg_slots ~init:(Ok ()) ~f:(fun i acc slot ->
                  let%bind () = acc in
                  emit_static_inline
                    ~ty:applied_tys.(i)
                    ~layout:slot.layout
                    ~src_s:(Addr.add p_s slot.scalar_offset)
                    ~src_p:(Addr.add p_p (slot.ptr_index * 8))
                    ~ptrs
                    ~ptr_off:slot.ptr_index)
              in
              Prog_ctx.define_static
                prog
                sid
                (Scanned { scalar_words; ptr_words = ptrs });
              sid)
        | Bytes | Free ->
          Or_error.error_string
            "Persistent_lift: unexpected block kind for arrow"
      and emit_static_applied_snapshots
        ~visit_key
        ~apply_fn_id
        ~arg_tys
        ~applied
        =
        let applied_arr = Array.of_list applied in
        let arg_layouts =
          Array.map
            applied_arr
            ~f:(fun (s : Runtime_objects.Value_snapshot.t) -> s.layout)
        in
        let arg_slots, frame = callable_partial_frame arg_layouts in
        let sid = Prog_ctx.reserve_static_id prog in
        Hashtbl.set t.static_visited ~key:visit_key ~data:sid;
        let scalars = Bytes.make frame.scalar_bytes '\000' in
        let ptrs =
          Array.create ~len:frame.ptr_words Static_data.Ptr_word.Null
        in
        let%map () =
          Array.foldi applied_arr ~init:(Ok ()) ~f:(fun i acc snap ->
            let%bind () = acc in
            let slot = arg_slots.(i) in
            let sb = Bytes.length snap.scalars in
            if sb > 0
            then
              Bytes.blit
                ~src:snap.scalars
                ~src_pos:0
                ~dst:scalars
                ~dst_pos:slot.scalar_offset
                ~len:sb;
            Runtime_state.with_snapshot state snap ~f:(fun ~scalars:s ~ptrs:p ->
              init_non_ptr_words_static
                ~src_p:p
                ~count:(Layout.ptr_words slot.layout)
                ~ptrs
                ~ptr_off:slot.ptr_index;
              emit_static_inline
                ~ty:arg_tys.(i)
                ~layout:slot.layout
                ~src_s:s
                ~src_p:p
                ~ptrs
                ~ptr_off:slot.ptr_index))
        in
        let scalar_words =
          Array.append
            [| Static_data.Word.Fn_addr apply_fn_id |]
            (scalar_words_of_bytes scalars)
        in
        Prog_ctx.define_static
          prog
          sid
          (Scanned { scalar_words; ptr_words = ptrs });
        sid
      and emit_static_env_fields
        (fn : Compiled.Fn.t)
        ~env_s
        ~env_p
        ~ptrs
        ~ptr_off
        =
        Array.foldi
          fn.env_fields
          ~init:(Ok ())
          ~f:(fun i acc (field_ty, is_cell) ->
            let%bind () = acc in
            if is_cell
            then
              Or_error.error_string
                "Persistent_lift: mutable cell in static closure env"
            else (
              let place = Layout.place fn.env_layout [ Field i ] in
              emit_static_inline
                ~ty:field_ty
                ~layout:place.layout
                ~src_s:(Addr.add env_s place.scalar_offset)
                ~src_p:(Addr.add env_p (place.ptr_index * 8))
                ~ptrs
                ~ptr_off:(ptr_off + place.ptr_index)))
      and emit_static_inline ~ty ~layout ~src_s ~src_p ~ptrs ~ptr_off
        : unit Or_error.t
        =
        if Layout.ptr_words layout = 0
        then Ok ()
        else (
          let ty = Type_layout_util.expand_ty rt_types ty in
          match ty with
          | TCon ("string", []) | TCon ("exn", []) | TArrow _ ->
            let addr = Memory.load_addr src_p in
            if Addr.is_non_pointer addr
            then Ok ()
            else (
              let%map sid = emit_static_ptr_val ~ty ~addr in
              ptrs.(ptr_off) <- Static_data.Ptr_word.Static_addr sid)
          | TCon (name, _)
            when String.equal name Type_layout_util.stag_type_name
                 || Set.mem Type_layout_util.ref_type_names name
                 || String.equal name Type.box_name ->
            let addr = Memory.load_addr src_p in
            if Addr.is_non_pointer addr
            then Ok ()
            else (
              let%map sid = emit_static_ptr_val ~ty ~addr in
              ptrs.(ptr_off) <- Static_data.Ptr_word.Static_addr sid)
          | TTuple elem_tys ->
            List.foldi elem_tys ~init:(Ok ()) ~f:(fun i acc elem_ty ->
              let%bind () = acc in
              let place = Layout.place layout [ Field i ] in
              emit_static_inline
                ~ty:elem_ty
                ~layout:place.layout
                ~src_s:(Addr.add src_s place.scalar_offset)
                ~src_p:(Addr.add src_p (place.ptr_index * 8))
                ~ptrs
                ~ptr_off:(ptr_off + place.ptr_index))
          | TRecord { row; _ } ->
            let entries = Mono_type.Subst.sorted_concrete_row_entries row in
            List.foldi entries ~init:(Ok ()) ~f:(fun i acc (_, field_ty) ->
              let%bind () = acc in
              let place = Layout.place layout [ Field i ] in
              emit_static_inline
                ~ty:field_ty
                ~layout:place.layout
                ~src_s:(Addr.add src_s place.scalar_offset)
                ~src_p:(Addr.add src_p (place.ptr_index * 8))
                ~ptrs
                ~ptr_off:(ptr_off + place.ptr_index))
          | TVariant { row; _ } ->
            let entries = Mono_type.Subst.sorted_concrete_row_entries row in
            let disc = Layout.discriminant layout |> Option.value_exn in
            let case = Layout_mem.read_discriminant disc ~src_s ~src_p in
            let _, payload_ty = List.nth_exn entries case in
            let place = Layout.place layout [ Case case; Field 0 ] in
            emit_static_inline
              ~ty:payload_ty
              ~layout:place.layout
              ~src_s:(Addr.add src_s place.scalar_offset)
              ~src_p:(Addr.add src_p (place.ptr_index * 8))
              ~ptrs
              ~ptr_off:(ptr_off + place.ptr_index)
          | TCon (type_name, args) ->
            let decl =
              Runtime_types.Resolver.find resolver type_name |> Option.value_exn
            in
            let subst = Type_layout_util.subst_decl_params decl args in
            (match decl.kind with
             | Record fields ->
               List.foldi
                 fields
                 ~init:(Ok ())
                 ~f:(fun i acc (field : Signature.Field.t) ->
                   let%bind () = acc in
                   let place = Layout.place layout [ Field i ] in
                   emit_static_inline
                     ~ty:(subst field.ty)
                     ~layout:place.layout
                     ~src_s:(Addr.add src_s place.scalar_offset)
                     ~src_p:(Addr.add src_p (place.ptr_index * 8))
                     ~ptrs
                     ~ptr_off:(ptr_off + place.ptr_index))
             | Variant ctors ->
               let disc = Layout.discriminant layout |> Option.value_exn in
               let case = Layout_mem.read_discriminant disc ~src_s ~src_p in
               let ctor = List.nth_exn ctors case in
               List.foldi ctor.args ~init:(Ok ()) ~f:(fun j acc arg_ty ->
                 let%bind () = acc in
                 let place = Layout.place layout [ Case case; Field j ] in
                 emit_static_inline
                   ~ty:(subst arg_ty)
                   ~layout:place.layout
                   ~src_s:(Addr.add src_s place.scalar_offset)
                   ~src_p:(Addr.add src_p (place.ptr_index * 8))
                   ~ptrs
                   ~ptr_off:(ptr_off + place.ptr_index))
             | Alias _ | Abstract -> Ok ())
          | other ->
            Or_error.error_s
              [%message
                "Persistent_lift: unsupported inline static type"
                  ~ty:(Type.to_string_hum other : string)])
      in
      (* --- Dynamic emission via shared lazy ensure_persistent_node_<k> helpers
         (falls back to Static_data for any pure-static sub-block). Sharing
         memoisation in [t.dyn_nodes] across all persistent globals preserves
         cross-global mutable aliasing (shared ptrs, let-mut cells, arrays,
         closures) and cyclic graphs. --- *)
      let with_dyn_node ~node_key f : Fn_id.t Or_error.t =
        match Hashtbl.find t.dyn_nodes node_key with
        | Some (_g_node, ensure_fn) -> Ok ensure_fn
        | None ->
          let node_idx = t.next_dyn_node_id in
          t.next_dyn_node_id <- node_idx + 1;
          let g_node =
            Prog_ctx.add_global
              prog
              ~name:(sprintf "persistent_node_%d" node_idx)
              ~scalar_bytes:0
              ~scalar_align:1
              ~ptr_words:1
              ~mutable_:true
          in
          let ensure_fn = Prog_ctx.reserve_fn_id prog in
          Hashtbl.set t.dyn_nodes ~key:node_key ~data:(g_node, ensure_fn);
          let nb =
            Builder.create
              ~id:ensure_fn
              ~name:(sprintf "ensure_persistent_node_%d" node_idx)
              ~ret:(Some (Ptr Gc))
          in
          let entry_bb, _ = Builder.new_block nb () in
          let ret_bb, _ = Builder.new_block nb () in
          let init_bb, _ = Builder.new_block nb () in
          Builder.switch_to nb entry_bb;
          let node_slot =
            Builder.emit_val nb (Ptr Raw) (Global_ptr_addr g_node)
          in
          let existing = Builder.load nb ~ptr:node_slot ~offset:0 (Ptr Gc) in
          let is_null = Builder.icmp nb Eq existing (Builder.null_ptr nb Gc) in
          Builder.terminate
            nb
            (Branch
               { cond = is_null
               ; then_ = init_bb
               ; then_args = []
               ; else_ = ret_bb
               ; else_args = []
               });
          Builder.switch_to nb ret_bb;
          Builder.terminate nb (Return (Some existing));
          Builder.switch_to nb init_bb;
          let%map () = f nb ~node_slot in
          let res = Builder.load nb ~ptr:node_slot ~offset:0 (Ptr Gc) in
          Builder.terminate nb (Return (Some res));
          Prog_ctx.define_fn prog (Builder.finalize nb ~entry:entry_bb);
          ensure_fn
      in
      let enclosing_ptr_block ~ty ~addr =
        match Type_layout_util.expand_ty rt_types ty with
        | TCon (name, _) as ty when String.equal name Runtime_types.ptr_name ->
          let start = Rt.heap_block_start (Runtime_state.rt state) addr in
          if Addr.is_null start
          then None
          else (
            let start = Type_layout_util.addr_to_nativeint start in
            match Hashtbl.find t.ptr_blocks start with
            | Some (block_ty, _)
              when not
                     (Addr.equal (Type_layout_util.addr_of_nativeint start) addr
                      && Mono_type.Key.equal
                           (Mono_type.Subst.key_of_concrete_ty block_ty)
                           (Mono_type.Subst.key_of_concrete_ty ty)) ->
              Some (start, block_ty)
            | Some _ | None -> None)
        | _ -> None
      in
      let rec emit_dyn_ptr_val b ~ty ~layout ~src_s ~src_p : Vreg.t Or_error.t =
        let addr = Memory.load_addr src_p in
        if Addr.is_non_pointer addr
        then (
          let w =
            Nativeint.to_int_exn (Type_layout_util.addr_to_nativeint addr)
          in
          if w = 0
          then Ok (Builder.null_ptr b Gc)
          else
            Ok
              (Builder.emit_val
                 b
                 (Ptr Gc)
                 (Int_to_ptr { value = Builder.const_int b w; addr_space = Gc })))
        else if is_pure_static_graph
                  ~eval_lower:t.eval_lower
                  ~state
                  ~rt_types
                  ~ty
                  ~layout
                  ~src_s
                  ~src_p
        then (
          let%map sid = emit_static_ptr_val ~ty ~addr in
          Builder.emit_val b (Ptr Gc) (Static_addr sid))
        else (
          match enclosing_ptr_block ~ty ~addr with
          | Some (start, block_ty) ->
            let node_key =
              ( start
              , Mono_type.Subst.key_of_concrete_ty
                  (Type_layout_util.expand_ty rt_types block_ty) )
            in
            let%map ensure_fn =
              ensure_dyn_node
                ~ty:block_ty
                ~addr:(Type_layout_util.addr_of_nativeint start)
                ~node_key
            in
            let block =
              Builder.emit_val
                b
                (Ptr Gc)
                (Direct_call { callee = ensure_fn; args = [] })
            in
            Builder.ptr_add_const
              b
              Gc
              block
              (Nativeint.to_int_exn
                 (Nativeint.( - )
                    (Type_layout_util.addr_to_nativeint addr)
                    start))
          | None ->
            (* By type too, as [static_visited]. *)
            let node_key =
              ( Type_layout_util.addr_to_nativeint addr
              , Mono_type.Subst.key_of_concrete_ty
                  (Type_layout_util.expand_ty rt_types ty) )
            in
            let%map ensure_fn = ensure_dyn_node ~ty ~addr ~node_key in
            Builder.emit_val
              b
              (Ptr Gc)
              (Direct_call { callee = ensure_fn; args = [] }))
      and ensure_dyn_node ~ty ~addr ~node_key : Fn_id.t Or_error.t =
        match Hashtbl.find t.dyn_nodes node_key with
        | Some (_g_node, ensure_fn) -> Ok ensure_fn
        | None ->
          let ty = Type_layout_util.expand_ty rt_types ty in
          (match ty with
           | TCode _ ->
             (match
                Runtime_state.get_handle
                  state
                  Runtime_objects.Code.handle_kind
                  addr
              with
              | None ->
                Or_error.error_string "Persistent_lift: expected Code handle"
              | Some { expr; persistent = _ } ->
                let%bind tmpl_sid, tmpl_len, static_ptrs_opt =
                  Static_lift.emit_quote_template
                    static_lift
                    ~for_quote:false
                    expr
                in
                with_dyn_node ~node_key (fun nb ~node_slot ->
                  let tmpl_ptr =
                    Builder.emit_val nb (Ptr Gc) (Static_addr tmpl_sid)
                  in
                  let static_ptrs_v =
                    match static_ptrs_opt with
                    | None -> Builder.null_ptr nb Gc
                    | Some sid -> Builder.emit_val nb (Ptr Gc) (Static_addr sid)
                  in
                  let handle =
                    Builder.emit_val
                      nb
                      (Ptr Gc)
                      (Runtime_call
                         { fn = Quote_deserialize
                         ; args =
                             [ tmpl_ptr
                             ; Builder.const_int nb tmpl_len
                             ; static_ptrs_v
                             ]
                         })
                  in
                  Builder.store
                    nb
                    ~ptr:node_slot
                    ~offset:0
                    ~value:handle
                    (Ptr Gc);
                  Ok ()))
           | TCon (name, args)
             when String.equal name Type.box_name
                  || String.equal name Runtime_types.ptr_name ->
             let elem_ty =
               Type_layout_util.extract_single_ty_arg args |> Option.value_exn
             in
             let%bind elem_layout =
               Type_layout_util.layout_of_ty rt_types elem_ty
             in
             let sb = Layout.scalar_bytes elem_layout in
             let sw = round_up_word sb / 8 in
             let pw = Layout.ptr_words elem_layout in
             let src_p = Layout_mem.block_ptrs elem_layout addr in
             with_dyn_node ~node_key (fun nb ~node_slot ->
               let hdr =
                 Builder.const_i64
                   nb
                   (header_scanned_i64 ~size_words:(sw + pw) ~scalar_words:sw)
               in
               let blk =
                 Builder.emit_val nb (Ptr Gc) (Gc_alloc { header = hdr })
               in
               let blk_raw = Builder.as_raw nb blk in
               let dst_p = Builder.ptr_add_const nb Raw blk_raw (sw * 8) in
               emit_scalar_copy nb ~src_s:addr ~scalar_bytes:sb ~dst_s:blk_raw;
               if pw > 0 then init_non_ptr_words_dyn nb ~src_p ~count:pw ~dst_p;
               (* Publish into the global root before populating children so GC
                  tracing and cyclic self-references see a valid block. *)
               Builder.store nb ~ptr:node_slot ~offset:0 ~value:blk (Ptr Gc);
               if pw > 0
               then
                 emit_dyn_inline_ptrs
                   nb
                   ~ty:elem_ty
                   ~layout:elem_layout
                   ~src_s:addr
                   ~src_p
                   ~dst_p
               else Ok ())
           | TCon (name, args) when String.equal name Type.array_name ->
             let elem_ty =
               Type_layout_util.extract_single_ty_arg args |> Option.value_exn
             in
             let%bind elem_layout =
               Type_layout_util.layout_of_ty rt_types elem_ty
             in
             let len = Array_mem.length addr in
             let src_cap = Array_mem.capacity addr in
             let data_ptr = Array_mem.data_ptr addr in
             let scalar_stride = Layout.scalar_bytes elem_layout in
             let ptr_stride = Layout.ptr_words elem_layout in
             with_dyn_node ~node_key (fun nb ~node_slot ->
               let hdr_word =
                 Builder.const_i64
                   nb
                   (header_scanned_i64 ~size_words:3 ~scalar_words:2)
               in
               let arr_hdr =
                 Builder.emit_val nb (Ptr Gc) (Gc_alloc { header = hdr_word })
               in
               let hdr_raw = Builder.as_raw nb arr_hdr in
               Builder.store
                 nb
                 ~ptr:hdr_raw
                 ~offset:0
                 ~value:(Builder.const_int nb len)
                 I64;
               Builder.store
                 nb
                 ~ptr:hdr_raw
                 ~offset:8
                 ~value:(Builder.const_int nb len)
                 I64;
               Builder.store
                 nb
                 ~ptr:hdr_raw
                 ~offset:16
                 ~value:(Builder.null_ptr nb Gc)
                 (Ptr Gc);
               Builder.store nb ~ptr:node_slot ~offset:0 ~value:arr_hdr (Ptr Gc);
               if len = 0 || (scalar_stride = 0 && ptr_stride = 0)
               then Ok ()
               else (
                 let buf_sw =
                   Array_mem.buf_scalar_words ~elem_layout ~cap:len
                 in
                 let buf_pw = len * ptr_stride in
                 let buf_hdr =
                   Builder.const_i64
                     nb
                     (header_scanned_i64
                        ~size_words:(buf_sw + buf_pw)
                        ~scalar_words:buf_sw)
                 in
                 let buf =
                   Builder.emit_val nb (Ptr Gc) (Gc_alloc { header = buf_hdr })
                 in
                 let buf_sh = Builder.alloc_shadow_slots nb 1 in
                 Builder.emit_void
                   nb
                   (Shadow_store { slot = buf_sh; value = buf });
                 let buf_raw = Builder.as_raw nb buf in
                 if buf_pw > 0
                 then (
                   let p_base =
                     Builder.ptr_add_const nb Raw buf_raw (buf_sw * 8)
                   in
                   Builder.memzero_ptrs_const nb ~dst:p_base ~count:buf_pw);
                 let hdr_v =
                   Builder.load nb ~ptr:node_slot ~offset:0 (Ptr Gc)
                 in
                 let hdr_v_raw = Builder.as_raw nb hdr_v in
                 Builder.store nb ~ptr:hdr_v_raw ~offset:16 ~value:buf (Ptr Gc);
                 let rec loop i =
                   if i >= len
                   then Ok ()
                   else (
                     let es = Array_mem.elem_scalars ~elem_layout ~data_ptr i in
                     let ep =
                       Array_mem.elem_ptrs ~elem_layout ~cap:src_cap ~data_ptr i
                     in
                     let cur_buf =
                       Builder.emit_val nb (Ptr Gc) (Shadow_load buf_sh)
                     in
                     let cur_buf_raw = Builder.as_raw nb cur_buf in
                     let dst_s =
                       if scalar_stride = 0
                       then Builder.null_ptr nb Raw
                       else
                         Builder.ptr_add_const
                           nb
                           Raw
                           cur_buf_raw
                           (i * scalar_stride)
                     in
                     let dst_p =
                       if ptr_stride = 0
                       then Builder.null_ptr nb Raw
                       else
                         Builder.ptr_add_const
                           nb
                           Raw
                           cur_buf_raw
                           ((buf_sw + (i * ptr_stride)) * 8)
                     in
                     let%bind () =
                       emit_dyn_inline
                         nb
                         ~ty:elem_ty
                         ~layout:elem_layout
                         ~src_s:es
                         ~src_p:ep
                         ~dst_s
                         ~dst_p
                     in
                     loop (i + 1))
                 in
                 loop 0))
           | TCon ("exn", []) ->
             let desc =
               Runtime_objects.Exn_table.find
                 (Runtime_state.exn_table state)
                 (Runtime_objects.exn_id addr)
             in
             let core_exn_id = Prog_ctx.intern_exn prog desc.name in
             let p_s = Runtime_objects.exn_payload_scalars addr in
             let p_p =
               Runtime_objects.exn_payload_ptrs desc.payload_layout addr
             in
             let sb = Layout.scalar_bytes desc.payload_layout in
             let sw = round_up_word sb / 8 in
             let pw = Layout.ptr_words desc.payload_layout in
             with_dyn_node ~node_key (fun nb ~node_slot ->
               let hdr =
                 Builder.const_i64
                   nb
                   (header_scanned_i64
                      ~size_words:(1 + sw + pw)
                      ~scalar_words:(1 + sw))
               in
               let blk =
                 Builder.emit_val nb (Ptr Gc) (Gc_alloc { header = hdr })
               in
               let blk_raw = Builder.as_raw nb blk in
               Builder.store
                 nb
                 ~ptr:blk_raw
                 ~offset:0
                 ~value:(Builder.const_int nb core_exn_id)
                 I64;
               let dst_s_base = Builder.ptr_add_const nb Raw blk_raw 8 in
               let dst_p_base =
                 Builder.ptr_add_const nb Raw blk_raw ((1 + sw) * 8)
               in
               emit_scalar_copy nb ~src_s:p_s ~scalar_bytes:sb ~dst_s:dst_s_base;
               init_non_ptr_words_dyn nb ~src_p:p_p ~count:pw ~dst_p:dst_p_base;
               Builder.store nb ~ptr:node_slot ~offset:0 ~value:blk (Ptr Gc);
               Array.foldi desc.arg_tys ~init:(Ok ()) ~f:(fun i acc arg_ty ->
                 let%bind () = acc in
                 let place = Layout.place desc.payload_layout [ Field i ] in
                 emit_dyn_inline_ptrs
                   nb
                   ~ty:arg_ty
                   ~layout:place.layout
                   ~src_s:(Addr.add p_s place.scalar_offset)
                   ~src_p:(Addr.add p_p (place.ptr_index * 8))
                   ~dst_p:
                     (Builder.ptr_add_const
                        nb
                        Raw
                        dst_p_base
                        (place.ptr_index * 8))))
           | TArrow _ -> ensure_dyn_arrow ~ty ~addr ~node_key
           | other ->
             Or_error.error_s
               [%message
                 "Persistent_lift: cannot emit dynamic block for type"
                   ~ty:(Type.to_string_hum other : string)])
      and ensure_dyn_arrow ~ty ~addr ~node_key : Fn_id.t Or_error.t =
        match Header.kind (Header.load addr) with
        | Handle ->
          (* Prim.Base_type.t and C_signature.Arg.t only permit immutable/static
             argument types, and unapplied Intrinsic handles carry no arguments,
             so every valid Callable handle satisfies [is_pure_static_graph] and
             is emitted statically via [emit_static_arrow]. *)
          Or_error.error_string
            "Persistent_lift: unreachable dynamic Callable handle"
        | Scanned ->
          let tag = Runtime_objects.closure_tag addr in
          if tag >= 0
          then (
            let fn_id = Compiled.Fn_id.of_int tag in
            let fn = Eval_lower.fn t.eval_lower fn_id in
            let info = Hashtbl.find_exn prog.eval_fn_map fn_id in
            let env_s = Runtime_objects.closure_env_scalars addr in
            let env_p = Runtime_objects.closure_env_ptrs fn.env_layout addr in
            let sb = Layout.scalar_bytes fn.env_layout in
            let sw = round_up_word sb / 8 in
            let pw = Layout.ptr_words fn.env_layout in
            with_dyn_node ~node_key (fun nb ~node_slot ->
              let hdr =
                Builder.const_i64
                  nb
                  (header_scanned_i64
                     ~size_words:(1 + sw + pw)
                     ~scalar_words:(1 + sw))
              in
              let blk =
                Builder.emit_val nb (Ptr Gc) (Gc_alloc { header = hdr })
              in
              let blk_raw = Builder.as_raw nb blk in
              let fn_ptr =
                Builder.emit_val nb (Ptr Raw) (Fn_addr info.apply_ids.(0))
              in
              Builder.store nb ~ptr:blk_raw ~offset:0 ~value:fn_ptr (Ptr Raw);
              let dst_s = Builder.ptr_add_const nb Raw blk_raw 8 in
              let dst_p = Builder.ptr_add_const nb Raw blk_raw ((1 + sw) * 8) in
              emit_scalar_copy nb ~src_s:env_s ~scalar_bytes:sb ~dst_s;
              init_non_ptr_words_dyn nb ~src_p:env_p ~count:pw ~dst_p;
              Builder.store nb ~ptr:node_slot ~offset:0 ~value:blk (Ptr Gc);
              emit_dyn_env_fields nb fn ~env_s ~env_p ~dst_p))
          else (
            match
              Runtime_objects.Partial_table.find_entry
                (Runtime_state.partial_table state)
                (-(tag + 1))
            with
            | Fn desc ->
              let fn = Eval_lower.fn t.eval_lower desc.fn_id in
              let info = Hashtbl.find_exn prog.eval_fn_map desc.fn_id in
              let p_s = Runtime_objects.Partial_desc.payload_scalars addr in
              let p_p = Runtime_objects.Partial_desc.payload_ptrs desc addr in
              let sb = desc.payload_layout.scalar_bytes in
              let sw = sb / 8 in
              let pw = desc.payload_layout.ptr_words in
              with_dyn_node ~node_key (fun nb ~node_slot ->
                let hdr =
                  Builder.const_i64
                    nb
                    (header_scanned_i64
                       ~size_words:(1 + sw + pw)
                       ~scalar_words:(1 + sw))
                in
                let blk =
                  Builder.emit_val nb (Ptr Gc) (Gc_alloc { header = hdr })
                in
                let blk_raw = Builder.as_raw nb blk in
                let fn_ptr =
                  Builder.emit_val
                    nb
                    (Ptr Raw)
                    (Fn_addr info.apply_ids.(desc.applied_count))
                in
                Builder.store nb ~ptr:blk_raw ~offset:0 ~value:fn_ptr (Ptr Raw);
                let dst_s = Builder.ptr_add_const nb Raw blk_raw 8 in
                let dst_p =
                  Builder.ptr_add_const nb Raw blk_raw ((1 + sw) * 8)
                in
                emit_scalar_copy nb ~src_s:p_s ~scalar_bytes:sb ~dst_s;
                init_non_ptr_words_dyn nb ~src_p:p_p ~count:pw ~dst_p;
                Builder.store nb ~ptr:node_slot ~offset:0 ~value:blk (Ptr Gc);
                let env_s = Addr.add p_s desc.env_slot.scalar_offset in
                let env_p = Addr.add p_p (desc.env_slot.ptr_index * 8) in
                let%bind () =
                  emit_dyn_env_fields
                    nb
                    fn
                    ~env_s
                    ~env_p
                    ~dst_p:
                      (Builder.ptr_add_const
                         nb
                         Raw
                         dst_p
                         (desc.env_slot.ptr_index * 8))
                in
                Array.foldi desc.arg_slots ~init:(Ok ()) ~f:(fun i acc slot ->
                  let%bind () = acc in
                  emit_dyn_inline_ptrs
                    nb
                    ~ty:fn.param_tys.(i)
                    ~layout:slot.layout
                    ~src_s:(Addr.add p_s slot.scalar_offset)
                    ~src_p:(Addr.add p_p (slot.ptr_index * 8))
                    ~dst_p:
                      (Builder.ptr_add_const nb Raw dst_p (slot.ptr_index * 8))))
            | Intrinsic desc ->
              let k = Array.length desc.arg_slots in
              let%bind applied_tys, param_layouts, result_layout =
                intrinsic_partial_signature
                  rt_types
                  ~intrinsic:desc.intrinsic
                  ~applied_count:k
                  ~remaining_ty:ty
              in
              let%bind apply_ids, _ =
                callable_chains.intrinsic
                  ~intrinsic:desc.intrinsic
                  ~intrinsic_info:desc.intrinsic_info
                  ~param_layouts
                  ~result_layout
              in
              let p_s =
                Runtime_objects.Intrinsic_partial_desc.payload_scalars addr
              in
              let p_p =
                Runtime_objects.Intrinsic_partial_desc.payload_ptrs desc addr
              in
              let sb = desc.payload_layout.scalar_bytes in
              let sw = sb / 8 in
              let pw = desc.payload_layout.ptr_words in
              with_dyn_node ~node_key (fun nb ~node_slot ->
                let hdr =
                  Builder.const_i64
                    nb
                    (header_scanned_i64
                       ~size_words:(1 + sw + pw)
                       ~scalar_words:(1 + sw))
                in
                let blk =
                  Builder.emit_val nb (Ptr Gc) (Gc_alloc { header = hdr })
                in
                let blk_raw = Builder.as_raw nb blk in
                let fn_ptr =
                  Builder.emit_val nb (Ptr Raw) (Fn_addr apply_ids.(k))
                in
                Builder.store nb ~ptr:blk_raw ~offset:0 ~value:fn_ptr (Ptr Raw);
                let dst_s = Builder.ptr_add_const nb Raw blk_raw 8 in
                let dst_p =
                  Builder.ptr_add_const nb Raw blk_raw ((1 + sw) * 8)
                in
                emit_scalar_copy nb ~src_s:p_s ~scalar_bytes:sb ~dst_s;
                init_non_ptr_words_dyn nb ~src_p:p_p ~count:pw ~dst_p;
                Builder.store nb ~ptr:node_slot ~offset:0 ~value:blk (Ptr Gc);
                Array.foldi desc.arg_slots ~init:(Ok ()) ~f:(fun i acc slot ->
                  let%bind () = acc in
                  emit_dyn_inline_ptrs
                    nb
                    ~ty:applied_tys.(i)
                    ~layout:slot.layout
                    ~src_s:(Addr.add p_s slot.scalar_offset)
                    ~src_p:(Addr.add p_p (slot.ptr_index * 8))
                    ~dst_p:
                      (Builder.ptr_add_const nb Raw dst_p (slot.ptr_index * 8)))))
        | Bytes | Free ->
          Or_error.error_string "Persistent_lift: unexpected block kind"
      and emit_dyn_env_fields b (fn : Compiled.Fn.t) ~env_s ~env_p ~dst_p =
        Array.foldi fn.env_fields ~init:(Ok ()) ~f:(fun i acc field ->
          let%bind () = acc in
          let place = Layout.place fn.env_layout [ Field i ] in
          emit_dyn_inline_ptrs
            b
            ~ty:(field_ty_of_env_field field)
            ~layout:place.layout
            ~src_s:(Addr.add env_s place.scalar_offset)
            ~src_p:(Addr.add env_p (place.ptr_index * 8))
            ~dst_p:(Builder.ptr_add_const b Raw dst_p (place.ptr_index * 8)))
      and emit_dyn_inline b ~ty ~layout ~src_s ~src_p ~dst_s ~dst_p
        : unit Or_error.t
        =
        let sb = Layout.scalar_bytes layout in
        let pw = Layout.ptr_words layout in
        emit_scalar_copy b ~src_s ~scalar_bytes:sb ~dst_s;
        if pw > 0
        then (
          init_non_ptr_words_dyn b ~src_p ~count:pw ~dst_p;
          emit_dyn_inline_ptrs b ~ty ~layout ~src_s ~src_p ~dst_p)
        else Ok ()
      and emit_dyn_inline_ptrs b ~ty ~layout ~src_s ~src_p ~dst_p
        : unit Or_error.t
        =
        if Layout.ptr_words layout = 0
        then Ok ()
        else (
          let ty = Type_layout_util.expand_ty rt_types ty in
          match ty with
          | TCon ("string", []) | TCon ("exn", []) | TCode _ | TArrow _ ->
            let addr = Memory.load_addr src_p in
            if Addr.is_non_pointer addr
            then Ok ()
            else (
              let%map v = emit_dyn_ptr_val b ~ty ~layout ~src_s ~src_p in
              Builder.store b ~ptr:dst_p ~offset:0 ~value:v (Ptr Gc))
          | TCon (name, _)
            when String.equal name Type_layout_util.stag_type_name
                 || Set.mem Type_layout_util.ref_type_names name
                 || String.equal name Type.box_name
                 || String.equal name Runtime_types.ptr_name
                 || String.equal name Type.array_name ->
            let addr = Memory.load_addr src_p in
            if Addr.is_non_pointer addr
            then Ok ()
            else (
              let%map v = emit_dyn_ptr_val b ~ty ~layout ~src_s ~src_p in
              Builder.store b ~ptr:dst_p ~offset:0 ~value:v (Ptr Gc))
          | TTuple elem_tys ->
            List.foldi elem_tys ~init:(Ok ()) ~f:(fun i acc elem_ty ->
              let%bind () = acc in
              let place = Layout.place layout [ Field i ] in
              emit_dyn_inline_ptrs
                b
                ~ty:elem_ty
                ~layout:place.layout
                ~src_s:(Addr.add src_s place.scalar_offset)
                ~src_p:(Addr.add src_p (place.ptr_index * 8))
                ~dst_p:(Builder.ptr_add_const b Raw dst_p (place.ptr_index * 8)))
          | TRecord { row; _ } ->
            let entries = Mono_type.Subst.sorted_concrete_row_entries row in
            List.foldi entries ~init:(Ok ()) ~f:(fun i acc (_, field_ty) ->
              let%bind () = acc in
              let place = Layout.place layout [ Field i ] in
              emit_dyn_inline_ptrs
                b
                ~ty:field_ty
                ~layout:place.layout
                ~src_s:(Addr.add src_s place.scalar_offset)
                ~src_p:(Addr.add src_p (place.ptr_index * 8))
                ~dst_p:(Builder.ptr_add_const b Raw dst_p (place.ptr_index * 8)))
          | TVariant { row; _ } ->
            let entries = Mono_type.Subst.sorted_concrete_row_entries row in
            let disc = Layout.discriminant layout |> Option.value_exn in
            let case = Layout_mem.read_discriminant disc ~src_s ~src_p in
            let _, payload_ty = List.nth_exn entries case in
            let place = Layout.place layout [ Case case; Field 0 ] in
            emit_dyn_inline_ptrs
              b
              ~ty:payload_ty
              ~layout:place.layout
              ~src_s:(Addr.add src_s place.scalar_offset)
              ~src_p:(Addr.add src_p (place.ptr_index * 8))
              ~dst_p:(Builder.ptr_add_const b Raw dst_p (place.ptr_index * 8))
          | TCon (type_name, args) ->
            let decl =
              Runtime_types.Resolver.find resolver type_name |> Option.value_exn
            in
            let subst = Type_layout_util.subst_decl_params decl args in
            (match decl.kind with
             | Record fields ->
               List.foldi
                 fields
                 ~init:(Ok ())
                 ~f:(fun i acc (field : Signature.Field.t) ->
                   let%bind () = acc in
                   let place = Layout.place layout [ Field i ] in
                   emit_dyn_inline_ptrs
                     b
                     ~ty:(subst field.ty)
                     ~layout:place.layout
                     ~src_s:(Addr.add src_s place.scalar_offset)
                     ~src_p:(Addr.add src_p (place.ptr_index * 8))
                     ~dst_p:
                       (Builder.ptr_add_const b Raw dst_p (place.ptr_index * 8)))
             | Variant ctors ->
               let disc = Layout.discriminant layout |> Option.value_exn in
               let case = Layout_mem.read_discriminant disc ~src_s ~src_p in
               let ctor = List.nth_exn ctors case in
               List.foldi ctor.args ~init:(Ok ()) ~f:(fun j acc arg_ty ->
                 let%bind () = acc in
                 let place = Layout.place layout [ Case case; Field j ] in
                 emit_dyn_inline_ptrs
                   b
                   ~ty:(subst arg_ty)
                   ~layout:place.layout
                   ~src_s:(Addr.add src_s place.scalar_offset)
                   ~src_p:(Addr.add src_p (place.ptr_index * 8))
                   ~dst_p:
                     (Builder.ptr_add_const b Raw dst_p (place.ptr_index * 8)))
             | Alias _ | Abstract -> Ok ())
          | other ->
            Or_error.error_s
              [%message
                "Persistent_lift: unsupported dynamic inline type"
                  ~ty:(Type.to_string_hum other : string)])
      in
      let dst_s =
        if Layout.scalar_bytes g.layout = 0
        then Builder.null_ptr b Raw
        else Builder.emit_val b (Ptr Raw) (Global_scalar_addr data_g)
      in
      let dst_p =
        if Layout.ptr_words g.layout = 0
        then Builder.null_ptr b Raw
        else Builder.emit_val b (Ptr Raw) (Global_ptr_addr data_g)
      in
      Runtime_state.with_snapshot state snap ~f:(fun ~scalars ~ptrs ->
        emit_dyn_inline
          b
          ~ty:g.ty
          ~layout:g.layout
          ~src_s:scalars
          ~src_p:ptrs
          ~dst_s
          ~dst_p))
  in
  Builder.store b ~ptr:state_addr ~offset:0 ~value:(Builder.const_i8 b 2) I8;
  Builder.terminate b (Return None);
  Prog_ctx.define_fn prog (Builder.finalize b ~entry:entry_bb)
;;
