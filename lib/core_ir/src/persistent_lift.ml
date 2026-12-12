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

module Dyn_node_key = struct
  module T = struct
    type t =
      | Value of Static_visit_key.t
      | Block of Nativeint.t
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
  ; dyn_nodes : (Global_id.t * Fn_id.t) Dyn_node_key.Table.t
  ; blocks : Persisted_block.t Nativeint.Table.t
  (** By start address: the heap blocks persisted [ptr]s and arrays point into. *)
  ; mutable next_dyn_node_id : int
  }

let create ~eval_lower ~state =
  { eval_lower
  ; state
  ; prepared = Compiled.Global_id.Table.create ()
  ; temp_roots = Queue.create ()
  ; static_visited = Static_visit_key.Table.create ()
  ; dyn_nodes = Dyn_node_key.Table.create ()
  ; blocks = Nativeint.Table.create ()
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

let package_slots_and_layout rt_types (psig : Type.package_sig) =
  Type_layout_util.register_package_sig_types rt_types psig;
  let slots = Type.package_slots psig in
  let%map pkg_layout = Type_layout_util.package_layout rt_types slots in
  slots, pkg_layout
;;

let write_i64_le buf off (v : int64) =
  for i = 0 to 7 do
    let byte =
      Int64.shift_right_logical v (i * 8)
      |> Int64.bit_and 0xffL
      |> Int64.to_int_exn
    in
    Bytes.set buf (off + i) (Char.of_int_exn byte)
  done
;;

(* Calls [f] on each pointer word of a value, with the type of the value it
   holds and that value's layout. *)
let iter_ptr_leaves rt_types ~ty ~layout ~src_s ~src_p ~f : unit Or_error.t =
  let resolver = Runtime_types.resolver rt_types in
  let rec go ~ty ~layout ~src_s ~src_p =
    if Layout.ptr_words layout = 0
    then Ok ()
    else (
      let ty = Type_layout_util.expand_ty rt_types ty in
      let part ~ty ~(place : Layout.Place.t) =
        go
          ~ty
          ~layout:place.layout
          ~src_s:(Addr.add src_s place.scalar_offset)
          ~src_p:(Addr.add src_p (place.ptr_index * 8))
      in
      match ty with
      | TCode _ | TArrow _ | TPackage _ -> f ~ty ~layout src_p
      | TTuple elem_tys ->
        List.foldi elem_tys ~init:(Ok ()) ~f:(fun i acc ty ->
          let%bind () = acc in
          part ~ty ~place:(Layout.place layout [ Field i ]))
      | TRecord { row; _ } ->
        let entries = Mono_type.Subst.sorted_concrete_row_entries row in
        List.foldi entries ~init:(Ok ()) ~f:(fun i acc (_, ty) ->
          let%bind () = acc in
          part ~ty ~place:(Layout.place layout [ Field i ]))
      | TVariant { row; _ } ->
        let entries = Mono_type.Subst.sorted_concrete_row_entries row in
        let disc = Layout.discriminant layout |> Option.value_exn in
        let case = Layout_mem.read_discriminant disc ~src_s ~src_p in
        let _, ty = List.nth_exn entries case in
        part ~ty ~place:(Layout.place layout [ Case case; Field 0 ])
      | TCon (type_name, args) ->
        (match Builtin_type.find_kind type_name, args with
         | Some (String | Exn), [] | Some (Box | Ptr | Array), _ ->
           f ~ty ~layout src_p
         | ( ( Some
                 ( Int
                 | Bool
                 | Char
                 | Unit
                 | String
                 | Exn
                 | Exn_tag
                 | Error
                 | Offset
                 | Raw_ptr )
             | None )
           , args ) ->
           (match Prelude_type.find type_name with
            | Some
                ( Stag_type
                | Type_ref
                | Constructor_ref
                | Field_ref
                | Value_ref
                | Module_ref
                | Sealed_expr ) -> f ~ty ~layout src_p
            | Some (List | Option) | None ->
              let decl =
                Runtime_types.Resolver.find resolver type_name
                |> Option.value_exn
              in
              let subst = Type_layout_util.subst_decl_params decl args in
              (match decl.kind with
               | Record fields ->
                 List.foldi
                   fields
                   ~init:(Ok ())
                   ~f:(fun i acc (field : Signature.Field.t) ->
                     let%bind () = acc in
                     part
                       ~ty:(subst field.ty)
                       ~place:(Layout.place layout [ Field i ]))
               | Variant ctors ->
                 let disc = Layout.discriminant layout |> Option.value_exn in
                 let case = Layout_mem.read_discriminant disc ~src_s ~src_p in
                 let ctor = List.nth_exn ctors case in
                 List.foldi ctor.args ~init:(Ok ()) ~f:(fun j acc arg_ty ->
                   let%bind () = acc in
                   part
                     ~ty:(subst arg_ty)
                     ~place:(Layout.place layout [ Case case; Field j ]))
               | Alias _ | Abstract -> Ok ())))
      | other ->
        Or_error.error_s
          [%message
            "Persistent_lift: unsupported pointer-holding type"
              ~ty:(Type.to_string_hum other : string)])
  in
  go ~ty ~layout ~src_s ~src_p
;;

(* Whether an unboxed value of [ty] may contain any [Builtin_type.Kind.Exn_tag]
   scalar leaf (without crossing a pointer boundary). *)
let ty_may_contain_exn_tag rt_types ty =
  let resolver = Runtime_types.resolver rt_types in
  let rec go ~active_cons ~active_nodes ty =
    match Type_layout_util.expand_ty rt_types ty with
    | TVar _ | TCode _ | TArrow _ | TPackage _ -> false
    | TTuple elem_tys -> List.exists elem_tys ~f:(go ~active_cons ~active_nodes)
    | TRecord { id; row } | TVariant { id; row } ->
      if Set.mem active_nodes id
      then false
      else (
        let active_nodes = Set.add active_nodes id in
        Mono_type.Subst.sorted_concrete_row_entries row
        |> List.exists ~f:(fun (_, field_ty) ->
          go ~active_cons ~active_nodes field_ty))
    | TCon (type_name, args) ->
      (match Builtin_type.find_kind type_name with
       | Some Exn_tag -> true
       | Some
           ( Int
           | Bool
           | Char
           | Unit
           | String
           | Exn
           | Error
           | Ptr
           | Array
           | Box
           | Offset
           | Raw_ptr ) -> false
       | None ->
         (match Prelude_type.find type_name with
          | Some
              ( Stag_type
              | Type_ref
              | Constructor_ref
              | Field_ref
              | Value_ref
              | Module_ref
              | Sealed_expr ) -> false
          | Some (List | Option) | None ->
            if Set.mem active_cons type_name
            then false
            else (
              match Runtime_types.Resolver.find resolver type_name with
              | None -> false
              | Some decl ->
                let active_cons = Set.add active_cons type_name in
                let subst = Type_layout_util.subst_decl_params decl args in
                (match decl.kind with
                 | Record fields ->
                   List.exists fields ~f:(fun (field : Signature.Field.t) ->
                     go ~active_cons ~active_nodes (subst field.ty))
                 | Variant ctors ->
                   List.exists ctors ~f:(fun ctor ->
                     List.exists ctor.args ~f:(fun arg_ty ->
                       go ~active_cons ~active_nodes (subst arg_ty)))
                 | Alias _ | Abstract -> false))))
  in
  go ~active_cons:Canonical_name.Set.empty ~active_nodes:Int.Set.empty ty
;;

(* Calls [f] on the scalar address of each inline [Builtin_type.Kind.Exn_tag]
   leaf within a value (without crossing pointer boundaries). *)
let iter_exn_tag_leaves rt_types ~ty ~layout ~src_s ~src_p ~f : unit Or_error.t =
  let resolver = Runtime_types.resolver rt_types in
  let rec go ~ty ~layout ~src_s ~src_p =
    if Layout.scalar_bytes layout = 0
    then Ok ()
    else (
      let ty = Type_layout_util.expand_ty rt_types ty in
      let part ~ty ~(place : Layout.Place.t) =
        go
          ~ty
          ~layout:place.layout
          ~src_s:(Addr.add src_s place.scalar_offset)
          ~src_p:(Addr.add src_p (place.ptr_index * 8))
      in
      match ty with
      | TVar _ | TCode _ | TArrow _ | TPackage _ -> Ok ()
      | TTuple elem_tys ->
        List.foldi elem_tys ~init:(Ok ()) ~f:(fun i acc ty ->
          let%bind () = acc in
          part ~ty ~place:(Layout.place layout [ Field i ]))
      | TRecord { row; _ } ->
        let entries = Mono_type.Subst.sorted_concrete_row_entries row in
        List.foldi entries ~init:(Ok ()) ~f:(fun i acc (_, ty) ->
          let%bind () = acc in
          part ~ty ~place:(Layout.place layout [ Field i ]))
      | TVariant { row; _ } ->
        let entries = Mono_type.Subst.sorted_concrete_row_entries row in
        let disc = Layout.discriminant layout |> Option.value_exn in
        let case = Layout_mem.read_discriminant disc ~src_s ~src_p in
        let _, ty = List.nth_exn entries case in
        part ~ty ~place:(Layout.place layout [ Case case; Field 0 ])
      | TCon (type_name, args) ->
        (match Builtin_type.find_kind type_name, args with
         | Some Exn_tag, [] -> f src_s
         | ( Some
               ( Int
               | Bool
               | Char
               | Unit
               | String
               | Exn
               | Exn_tag
               | Error
               | Ptr
               | Array
               | Box
               | Offset
               | Raw_ptr )
           , _ ) -> Ok ()
         | None, args ->
           (match Prelude_type.find type_name with
            | Some
                ( Stag_type
                | Type_ref
                | Constructor_ref
                | Field_ref
                | Value_ref
                | Module_ref
                | Sealed_expr ) -> Ok ()
            | Some (List | Option) | None ->
              let decl =
                Runtime_types.Resolver.find resolver type_name
                |> Option.value_exn
              in
              let subst = Type_layout_util.subst_decl_params decl args in
              (match decl.kind with
               | Record fields ->
                 List.foldi
                   fields
                   ~init:(Ok ())
                   ~f:(fun i acc (field : Signature.Field.t) ->
                     let%bind () = acc in
                     part
                       ~ty:(subst field.ty)
                       ~place:(Layout.place layout [ Field i ]))
               | Variant ctors ->
                 let disc = Layout.discriminant layout |> Option.value_exn in
                 let case = Layout_mem.read_discriminant disc ~src_s ~src_p in
                 let ctor = List.nth_exn ctors case in
                 List.foldi ctor.args ~init:(Ok ()) ~f:(fun j acc arg_ty ->
                   let%bind () = acc in
                   part
                     ~ty:(subst arg_ty)
                     ~place:(Layout.place layout [ Case case; Field j ]))
               | Alias _ | Abstract -> Ok ()))))
  in
  go ~ty ~layout ~src_s ~src_p
;;

let prepare_snapshot t (g : Compiled.Global.t) ~ident
  : Runtime_objects.Value_snapshot.t Or_error.t
  =
  match Hashtbl.find t.prepared g.id with
  | Some snap -> Ok snap
  | None ->
    let%bind snap =
      match Eval_lower.persistent_entry t.eval_lower ident with
      | Some (Value { snap; capture_ty = _ }) -> Ok snap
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
      else
        Or_error.error_s
          [%message
            "Persistent_lift: embedded value used at another type than it was \
             made at"
              (g.name : string)
              ~made_at:(Type.to_string_hum src_ty : string)
              ~used_at:(Type.to_string_hum dst_ty : string)]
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
    let heap_block addr =
      let start = Rt.heap_block_start (Runtime_state.rt state) addr in
      if Addr.is_null start
      then None
      else (
        let start = Type_layout_util.addr_to_nativeint start in
        Some
          ( start
          , Hashtbl.find_or_add t.blocks start ~default:Persisted_block.create
          ))
    in
    let add_leaf (start, block) ~at leaf =
      Persisted_block.add_leaf
        block
        ~word:(Addr.diff at (Type_layout_util.addr_of_nativeint start) / 8)
        leaf
    in
    let add_value_leaves block ~ty ~layout ~src_s ~src_p =
      iter_ptr_leaves
        rt_types
        ~ty
        ~layout
        ~src_s
        ~src_p
        ~f:(fun ~ty ~layout:_ at ->
          add_leaf block ~at (Value (Type_layout_util.expand_ty rt_types ty)))
    in
    let rec walk_value ~ty ~layout ~src_s ~src_p : unit Or_error.t =
      if Layout.ptr_words layout = 0
      then Ok ()
      else (
        let ty = Type_layout_util.expand_ty rt_types ty in
        match ty with
        | TVar _ | TCode _ -> Ok ()
        | TPackage psig ->
          let addr = Memory.load_addr src_p in
          if Addr.is_non_pointer addr || not (visit_addr ~ty addr)
          then Ok ()
          else (
            let%bind slots, pkg_layout =
              package_slots_and_layout rt_types psig
            in
            let pkg_p = Layout_mem.block_ptrs pkg_layout addr in
            List.foldi slots ~init:(Ok ()) ~f:(fun i acc { kind; path = _ } ->
              let%bind () = acc in
              let place = Layout.place pkg_layout [ Field i ] in
              match kind with
              | Val slot_ty ->
                walk_value
                  ~ty:slot_ty
                  ~layout:place.layout
                  ~src_s:(Addr.add addr place.scalar_offset)
                  ~src_p:(Addr.add pkg_p (place.ptr_index * 8))
              | Mut slot_ty ->
                walk_value
                  ~ty:(Type.ptr slot_ty)
                  ~layout:Eval_slot.ptr_layout
                  ~src_s:(Addr.null ())
                  ~src_p:(Addr.add pkg_p (place.ptr_index * 8))
              | Exn -> Ok ()))
        | TCon (type_name, args) ->
          let walk_box_or_ptr ~is_ptr args =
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
              let elem_p = Layout_mem.block_ptrs elem_layout addr in
              let%bind () =
                match is_ptr, heap_block addr with
                | true, Some block ->
                  add_value_leaves
                    block
                    ~ty:elem_ty
                    ~layout:elem_layout
                    ~src_s:addr
                    ~src_p:elem_p
                | true, None | false, _ -> Ok ()
              in
              walk_value
                ~ty:elem_ty
                ~layout:elem_layout
                ~src_s:addr
                ~src_p:elem_p)
          in
          (match Builtin_type.find_kind type_name, args with
           | Some (String | Int | Bool | Char | Unit | Raw_ptr | Exn_tag), []
           | Some Offset, _ -> Ok ()
           | Some Box, args -> walk_box_or_ptr ~is_ptr:false args
           | Some Ptr, args -> walk_box_or_ptr ~is_ptr:true args
           | Some Array, args ->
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
               let%bind hdr_block =
                 match heap_block hdr with
                 | Some block -> Ok block
                 | None ->
                   Or_error.error_string
                     "Persistent_lift: array header outside the heap"
               in
               let%bind () =
                 add_leaf
                   hdr_block
                   ~at:(Addr.add hdr Array_mem.data_ptr_offset)
                   Array_buffer
               in
               let buffer_block =
                 if Addr.is_non_pointer data_ptr
                 then None
                 else heap_block data_ptr
               in
               if len = 0 || Layout.ptr_words elem_layout = 0
               then Ok ()
               else (
                 (* Slots past [len] are unreachable: lifted as null. Pointers
                    can't address elements with pointers, which pop and clear
                    zero. *)
                 let rec loop i =
                   if i >= len
                   then Ok ()
                   else (
                     let es = Array_mem.elem_scalars ~elem_layout ~data_ptr i in
                     let ep =
                       Array_mem.elem_ptrs ~elem_layout ~cap ~data_ptr i
                     in
                     let%bind () =
                       match buffer_block with
                       | Some block ->
                         add_value_leaves
                           block
                           ~ty:elem_ty
                           ~layout:elem_layout
                           ~src_s:es
                           ~src_p:ep
                       | None ->
                         Or_error.error_string
                           "Persistent_lift: array buffer outside the heap"
                     in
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
           | Some Exn, [] ->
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
           | ( ( Some
                   ( Int
                   | Bool
                   | Char
                   | Unit
                   | String
                   | Exn
                   | Exn_tag
                   | Error
                   | Raw_ptr )
               | None )
             , args ) ->
             (match Prelude_type.find type_name with
              | Some
                  ( Stag_type
                  | Type_ref
                  | Constructor_ref
                  | Field_ref
                  | Value_ref
                  | Module_ref
                  | Sealed_expr ) -> Ok ()
              | Some (List | Option) | None ->
                let decl =
                  Runtime_types.Resolver.find resolver type_name
                  |> Option.value_exn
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
                 | Alias _ | Abstract -> Ok ())))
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
            ~src_p:(Addr.add src_p (place.ptr_index * 8)))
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
      | TVar _ -> true
      | TCode _ -> false
      | TPackage psig ->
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
            Type_layout_util.register_package_sig_types rt_types psig;
            let slots = Type.package_slots psig in
            let pkg_layout =
              Or_error.ok_exn (Type_layout_util.package_layout rt_types slots)
            in
            let pkg_p = Layout_mem.block_ptrs pkg_layout addr in
            List.for_alli slots ~f:(fun i { kind; path = _ } ->
              match kind with
              | Val slot_ty ->
                let place = Layout.place pkg_layout [ Field i ] in
                go
                  ~ty:slot_ty
                  ~layout:place.layout
                  ~src_s:(Addr.add addr place.scalar_offset)
                  ~src_p:(Addr.add pkg_p (place.ptr_index * 8))
              | Mut _ -> false
              | Exn -> true)))
      | TCon (type_name, args) ->
        (match Builtin_type.find_kind type_name, args with
         | Some (String | Int | Bool | Char | Unit | Raw_ptr | Exn_tag), []
         | Some Offset, _ -> true
         | Some (Ptr | Array), _ -> false
         | Some Box, args ->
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
         | Some Exn, [] ->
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
         | ( ( Some
                 ( Int
                 | Bool
                 | Char
                 | Unit
                 | String
                 | Exn
                 | Exn_tag
                 | Error
                 | Raw_ptr )
             | None )
           , args ) ->
           (match Prelude_type.find type_name with
            | Some
                ( Stag_type
                | Type_ref
                | Constructor_ref
                | Field_ref
                | Value_ref
                | Module_ref
                | Sealed_expr ) -> true
            | Some (List | Option) | None ->
              let decl =
                Runtime_types.Resolver.find resolver type_name
                |> Option.value_exn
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
               | Alias _ | Abstract -> true)))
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
          ~src_p:(Addr.add src_p (place.ptr_index * 8)))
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

let lift_exn_id prog state eval_exn_id : int64 =
  let desc =
    Runtime_objects.Exn_table.find (Runtime_state.exn_table state) eval_exn_id
  in
  if Runtime_objects.is_generative_exn_id eval_exn_id
  then
    Int64.of_int
      (Prog_ctx.intern_fresh_exn
         prog
         ~eval_id:eval_exn_id
         ~name:(Canonical_name.to_string_hum desc.name))
  else Int64.of_int (Prog_ctx.intern_exn prog desc.name)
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
  let is_done =
    Builder.icmp b Eq cur_state (Builder.const_i8 b Global_init_state.evaluated)
  in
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
        let%map bytes =
          if ty_may_contain_exn_tag rt_types g.ty
          then (
            let%bind state =
              require_state t ~what:(sprintf "lower %s" g.name)
            in
            let raw = Bytes.copy snap.scalars in
            let%map () =
              Runtime_state.with_snapshot state snap ~f:(fun ~scalars ~ptrs ->
                iter_exn_tag_leaves
                  rt_types
                  ~ty:g.ty
                  ~layout:g.layout
                  ~src_s:scalars
                  ~src_p:ptrs
                  ~f:(fun at ->
                    let eval_exn_id = Int64_u.to_int (Memory.load_64 at) in
                    let core_exn_id = lift_exn_id prog state eval_exn_id in
                    write_i64_le raw (Addr.diff at scalars) core_exn_id;
                    Ok ()))
            in
            raw)
          else Ok snap.scalars
        in
        let sid = Prog_ctx.intern_bytes prog (Bytes.to_string bytes) in
        let src_gc = Builder.emit_val b (Ptr Gc) (Static_addr sid) in
        let src_raw = Builder.as_raw b src_gc in
        let dst_raw =
          Builder.emit_val b (Ptr Raw) (Global_scalar_addr data_g)
        in
        Builder.memcpy_const b ~dst:dst_raw ~src:src_raw ~bytes:sb)
      else Ok ())
    else (
      let%bind state = require_state t ~what:(sprintf "lower %s" g.name) in
      let emit_scalar_bytes b ~bytes ~dst_s =
        let len = Bytes.length bytes in
        if len > 0
        then (
          let sid = Prog_ctx.intern_bytes prog (Bytes.to_string bytes) in
          let src_gc = Builder.emit_val b (Ptr Gc) (Static_addr sid) in
          let src_raw = Builder.as_raw b src_gc in
          Builder.memcpy_const b ~dst:dst_s ~src:src_raw ~bytes:len)
      in
      let emit_scalar_copy b ~src_s ~scalar_bytes ~dst_s =
        if scalar_bytes > 0
        then (
          let raw = Layout_mem.read_bytes src_s ~len:scalar_bytes in
          emit_scalar_bytes b ~bytes:raw ~dst_s)
      in
      let patch_exn_tags_in_bytes
        ~ty
        ~layout
        ~src_s
        ~src_p
        ~dst_bytes
        ~dst_offset
        : unit Or_error.t
        =
        iter_exn_tag_leaves rt_types ~ty ~layout ~src_s ~src_p ~f:(fun at ->
          let eval_exn_id = Int64_u.to_int (Memory.load_64 at) in
          let core_exn_id = lift_exn_id prog state eval_exn_id in
          write_i64_le dst_bytes (dst_offset + Addr.diff at src_s) core_exn_id;
          Ok ())
      in
      let patch_env_exn_tags_in_bytes
        (fn : Compiled.Fn.t)
        ~env_s
        ~env_p
        ~dst_bytes
        ~dst_offset
        : unit Or_error.t
        =
        Array.foldi
          fn.env_fields
          ~init:(Ok ())
          ~f:(fun i acc (field_ty, is_cell) ->
            let%bind () = acc in
            if is_cell
            then Ok ()
            else (
              let place = Layout.place fn.env_layout [ Field i ] in
              patch_exn_tags_in_bytes
                ~ty:field_ty
                ~layout:place.layout
                ~src_s:(Addr.add env_s place.scalar_offset)
                ~src_p:(Addr.add env_p (place.ptr_index * 8))
                ~dst_bytes
                ~dst_offset:(dst_offset + place.scalar_offset)))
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
           | TCon (name, args) ->
             (match Builtin_type.find_kind name, args with
              | Some String, [] ->
                let s = Runtime_state.read_string addr in
                let sid = Prog_ctx.intern_bytes prog s in
                Hashtbl.set t.static_visited ~key ~data:sid;
                Ok sid
              | Some Box, args ->
                let elem_ty =
                  Type_layout_util.extract_single_ty_arg args
                  |> Option.value_exn
                in
                let%bind elem_layout =
                  Type_layout_util.layout_of_ty rt_types elem_ty
                in
                let sid = Prog_ctx.reserve_static_id prog in
                Hashtbl.set t.static_visited ~key ~data:sid;
                let sb = Layout.scalar_bytes elem_layout in
                let pw = Layout.ptr_words elem_layout in
                let scalars =
                  read_padded_scalars ~src_s:addr ~scalar_bytes:sb
                in
                let ptrs = Array.create ~len:pw Static_data.Ptr_word.Null in
                let src_p = Layout_mem.block_ptrs elem_layout addr in
                init_non_ptr_words_static ~src_p ~count:pw ~ptrs ~ptr_off:0;
                let%bind () =
                  patch_exn_tags_in_bytes
                    ~ty:elem_ty
                    ~layout:elem_layout
                    ~src_s:addr
                    ~src_p
                    ~dst_bytes:scalars
                    ~dst_offset:0
                in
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
              | Some Exn, [] ->
                let eval_exn_id = Runtime_objects.exn_id addr in
                let desc =
                  Runtime_objects.Exn_table.find
                    (Runtime_state.exn_table state)
                    eval_exn_id
                in
                let core_exn_id = lift_exn_id prog state eval_exn_id in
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
                let ptrs = Array.create ~len:pw Static_data.Ptr_word.Null in
                init_non_ptr_words_static ~src_p:p_p ~count:pw ~ptrs ~ptr_off:0;
                let%map () =
                  Array.foldi desc.arg_tys ~init:(Ok ()) ~f:(fun i acc arg_ty ->
                    let%bind () = acc in
                    let place = Layout.place desc.payload_layout [ Field i ] in
                    let arg_s = Addr.add p_s place.scalar_offset in
                    let arg_p = Addr.add p_p (place.ptr_index * 8) in
                    let%bind () =
                      patch_exn_tags_in_bytes
                        ~ty:arg_ty
                        ~layout:place.layout
                        ~src_s:arg_s
                        ~src_p:arg_p
                        ~dst_bytes:payload_scalars
                        ~dst_offset:place.scalar_offset
                    in
                    emit_static_inline
                      ~ty:arg_ty
                      ~layout:place.layout
                      ~src_s:arg_s
                      ~src_p:arg_p
                      ~ptrs
                      ~ptr_off:place.ptr_index)
                in
                let scalar_words =
                  Array.append
                    [| Static_data.Word.Int64 core_exn_id |]
                    (scalar_words_of_bytes payload_scalars)
                in
                Prog_ctx.define_static
                  prog
                  sid
                  (Scanned { scalar_words; ptr_words = ptrs });
                sid
              | ( ( Some
                      ( Int
                      | Bool
                      | Char
                      | Unit
                      | String
                      | Exn
                      | Exn_tag
                      | Error
                      | Ptr
                      | Array
                      | Offset
                      | Raw_ptr )
                  | None )
                , _ ) ->
                (match Prelude_type.find name with
                 | Some Stag_type ->
                   (match
                      Runtime_state.get_handle
                        state
                        Runtime_objects.Type_val.handle_kind
                        addr
                    with
                    | Some ty_expr ->
                      let%map sid =
                        Static_lift.emit_type_val static_lift ty_expr
                      in
                      Hashtbl.set t.static_visited ~key ~data:sid;
                      sid
                    | None ->
                      Or_error.error_string
                        "Persistent_lift: expected Type_val handle")
                 | Some
                     ( Type_ref
                     | Constructor_ref
                     | Field_ref
                     | Value_ref
                     | Module_ref ) ->
                   (match
                      Runtime_state.get_handle
                        state
                        Runtime_objects.Decl_ref_val.handle_kind
                        addr
                    with
                    | Some decl_ref ->
                      let sid =
                        Static_lift.emit_decl_ref static_lift decl_ref
                      in
                      Hashtbl.set t.static_visited ~key ~data:sid;
                      Ok sid
                    | None ->
                      Or_error.error_string
                        "Persistent_lift: expected Decl_ref_val handle")
                 | Some Sealed_expr ->
                   (match
                      Runtime_state.get_handle
                        state
                        Runtime_objects.Sealed_expr_val.handle_kind
                        addr
                    with
                    | Some sealed_expr ->
                      let sid =
                        Static_lift.emit_sealed_expr static_lift sealed_expr
                      in
                      Hashtbl.set t.static_visited ~key ~data:sid;
                      Ok sid
                    | None ->
                      Or_error.error_string
                        "Persistent_lift: expected Sealed_expr_val handle")
                 | Some (List | Option) | None ->
                   Or_error.error_s
                     [%message
                       "Persistent_lift: cannot emit static block for type"
                         ~ty:(Type.to_string_hum ty : string)]))
           | TArrow _ -> emit_static_arrow ~ty ~addr ~visit_key:key
           | TPackage psig ->
             let%bind slots, pkg_layout =
               package_slots_and_layout rt_types psig
             in
             let sid = Prog_ctx.reserve_static_id prog in
             Hashtbl.set t.static_visited ~key ~data:sid;
             let sb = Layout.scalar_bytes pkg_layout in
             let pw = Layout.ptr_words pkg_layout in
             let scalars = read_padded_scalars ~src_s:addr ~scalar_bytes:sb in
             List.iteri slots ~f:(fun i { kind; path = _ } ->
               match kind with
               | Exn ->
                 let place = Layout.place pkg_layout [ Field i ] in
                 let eval_exn_id =
                   Int64_u.to_int
                     (Memory.load_64 (Addr.add addr place.scalar_offset))
                 in
                 let core_exn_id = lift_exn_id prog state eval_exn_id in
                 write_i64_le scalars place.scalar_offset core_exn_id
               | Val _ | Mut _ -> ());
             let ptrs = Array.create ~len:pw Static_data.Ptr_word.Null in
             let src_p = Layout_mem.block_ptrs pkg_layout addr in
             init_non_ptr_words_static ~src_p ~count:pw ~ptrs ~ptr_off:0;
             let%map () =
               List.foldi
                 slots
                 ~init:(Ok ())
                 ~f:(fun i acc { kind; path = _ } ->
                   let%bind () = acc in
                   let place = Layout.place pkg_layout [ Field i ] in
                   match kind with
                   | Val slot_ty ->
                     let slot_s = Addr.add addr place.scalar_offset in
                     let slot_p = Addr.add src_p (place.ptr_index * 8) in
                     let%bind () =
                       patch_exn_tags_in_bytes
                         ~ty:slot_ty
                         ~layout:place.layout
                         ~src_s:slot_s
                         ~src_p:slot_p
                         ~dst_bytes:scalars
                         ~dst_offset:place.scalar_offset
                     in
                     emit_static_inline
                       ~ty:slot_ty
                       ~layout:place.layout
                       ~src_s:slot_s
                       ~src_p:slot_p
                       ~ptrs
                       ~ptr_off:place.ptr_index
                   | Mut _ ->
                     Or_error.error_string
                       "Persistent_lift: Mut slot in static package"
                   | Exn -> Ok ())
             in
             Prog_ctx.define_static
               prog
               sid
               (Scanned
                  { scalar_words = scalar_words_of_bytes scalars
                  ; ptr_words = ptrs
                  });
             sid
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
              let%bind () =
                patch_env_exn_tags_in_bytes
                  fn
                  ~env_s
                  ~env_p
                  ~dst_bytes:env_scalars
                  ~dst_offset:0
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
              let ptrs = Array.create ~len:pw Static_data.Ptr_word.Null in
              init_non_ptr_words_static ~src_p:p_p ~count:pw ~ptrs ~ptr_off:0;
              let env_s = Addr.add p_s desc.env_slot.scalar_offset in
              let env_p = Addr.add p_p (desc.env_slot.ptr_index * 8) in
              let%bind () =
                patch_env_exn_tags_in_bytes
                  fn
                  ~env_s
                  ~env_p
                  ~dst_bytes:payload_scalars
                  ~dst_offset:desc.env_slot.scalar_offset
              in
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
                  let arg_s = Addr.add p_s slot.scalar_offset in
                  let arg_p = Addr.add p_p (slot.ptr_index * 8) in
                  let%bind () =
                    patch_exn_tags_in_bytes
                      ~ty:fn.param_tys.(i)
                      ~layout:slot.layout
                      ~src_s:arg_s
                      ~src_p:arg_p
                      ~dst_bytes:payload_scalars
                      ~dst_offset:slot.scalar_offset
                  in
                  emit_static_inline
                    ~ty:fn.param_tys.(i)
                    ~layout:slot.layout
                    ~src_s:arg_s
                    ~src_p:arg_p
                    ~ptrs
                    ~ptr_off:slot.ptr_index)
              in
              let scalar_words =
                Array.append
                  [| Static_data.Word.Fn_addr
                       info.apply_ids.(desc.applied_count)
                  |]
                  (scalar_words_of_bytes payload_scalars)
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
              let ptrs = Array.create ~len:pw Static_data.Ptr_word.Null in
              init_non_ptr_words_static ~src_p:p_p ~count:pw ~ptrs ~ptr_off:0;
              let%map () =
                Array.foldi desc.arg_slots ~init:(Ok ()) ~f:(fun i acc slot ->
                  let%bind () = acc in
                  let arg_s = Addr.add p_s slot.scalar_offset in
                  let arg_p = Addr.add p_p (slot.ptr_index * 8) in
                  let%bind () =
                    patch_exn_tags_in_bytes
                      ~ty:applied_tys.(i)
                      ~layout:slot.layout
                      ~src_s:arg_s
                      ~src_p:arg_p
                      ~dst_bytes:payload_scalars
                      ~dst_offset:slot.scalar_offset
                  in
                  emit_static_inline
                    ~ty:applied_tys.(i)
                    ~layout:slot.layout
                    ~src_s:arg_s
                    ~src_p:arg_p
                    ~ptrs
                    ~ptr_off:slot.ptr_index)
              in
              let scalar_words =
                Array.append
                  [| Static_data.Word.Fn_addr apply_ids.(k) |]
                  (scalar_words_of_bytes payload_scalars)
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
              let%bind () =
                patch_exn_tags_in_bytes
                  ~ty:arg_tys.(i)
                  ~layout:slot.layout
                  ~src_s:s
                  ~src_p:p
                  ~dst_bytes:scalars
                  ~dst_offset:slot.scalar_offset
              in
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
          let emit_static_leaf () =
            let addr = Memory.load_addr src_p in
            if Addr.is_non_pointer addr
            then Ok ()
            else (
              let%map sid = emit_static_ptr_val ~ty ~addr in
              ptrs.(ptr_off) <- Static_data.Ptr_word.Static_addr sid)
          in
          match ty with
          | TArrow _ | TPackage _ -> emit_static_leaf ()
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
            (match Builtin_type.find_kind type_name, args with
             | Some (String | Exn), [] | Some Box, _ -> emit_static_leaf ()
             | ( ( Some
                     ( Int
                     | Bool
                     | Char
                     | Unit
                     | String
                     | Exn
                     | Exn_tag
                     | Error
                     | Ptr
                     | Array
                     | Offset
                     | Raw_ptr )
                 | None )
               , args ) ->
               (match Prelude_type.find type_name with
                | Some
                    ( Stag_type
                    | Type_ref
                    | Constructor_ref
                    | Field_ref
                    | Value_ref
                    | Module_ref
                    | Sealed_expr ) -> emit_static_leaf ()
                | Some (List | Option) | None ->
                  let decl =
                    Runtime_types.Resolver.find resolver type_name
                    |> Option.value_exn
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
                     let disc =
                       Layout.discriminant layout |> Option.value_exn
                     in
                     let case =
                       Layout_mem.read_discriminant disc ~src_s ~src_p
                     in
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
                   | Alias _ | Abstract -> Ok ())))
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
      let heap_block_start addr =
        let start = Rt.heap_block_start (Runtime_state.rt state) addr in
        if Addr.is_null start
        then None
        else Some (Type_layout_util.addr_to_nativeint start)
      in
      let call_node b fn =
        Builder.emit_val b (Ptr Gc) (Direct_call { callee = fn; args = [] })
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
          let ty = Type_layout_util.expand_ty rt_types ty in
          let is_mutable_block name =
            match Builtin_type.find_kind name with
            | Some (Ptr | Array) -> true
            | Some
                ( Int
                | Bool
                | Char
                | Unit
                | String
                | Exn
                | Exn_tag
                | Error
                | Box
                | Offset
                | Raw_ptr )
            | None -> false
          in
          match ty, heap_block_start addr with
          | TCon (name, _), Some start when is_mutable_block name ->
            emit_block_ref b ~start ~addr
          | _ ->
            (* By type too, as [static_visited]. Also a [ptr] outside the heap:
               to a zero-size value, the shared empty block. *)
            let node_key : Dyn_node_key.t =
              Value
                ( Type_layout_util.addr_to_nativeint addr
                , Mono_type.Subst.key_of_concrete_ty ty )
            in
            let%map ensure_fn = ensure_dyn_node ~ty ~addr ~node_key in
            call_node b ensure_fn)
      and emit_block_ref b ~start ~addr =
        let%map ensure_fn = ensure_block ~start_key:start in
        Builder.ptr_add_const
          b
          Gc
          (call_node b ensure_fn)
          (Addr.diff addr (Type_layout_util.addr_of_nativeint start))
      and ensure_block ~start_key : Fn_id.t Or_error.t =
        let start = Type_layout_util.addr_of_nativeint start_key in
        let node_key : Dyn_node_key.t = Block start_key in
        let%bind block =
          match Hashtbl.find t.blocks start_key with
          | Some block -> Ok block
          | None ->
            Or_error.error_string "Persistent_lift: heap block not collected"
        in
        let pending = Persisted_block.take_pending block in
        match Hashtbl.find t.dyn_nodes node_key with
        | Some (_, ensure_fn) ->
          (* Words first reached by a later [Jit.add]: unsupported, as the
             block's node is built already. *)
          if List.is_empty pending
          then Ok ensure_fn
          else
            Or_error.error_string
              "Persistent_lift: a block lifted before is reached at new words"
        | None ->
          let hdr = Header.load start in
          (match Header.kind hdr with
           (* Pointer-free blocks may be [Bytes]: all scalar words, kept with
              their byte length. Each count is the header's own, so fits. *)
           | Scanned | Bytes ->
             let size_words = Header.size_words hdr in
             let sw = Header.scalar_words hdr in
             let pw = size_words - sw in
             let header =
               match Header.kind hdr with
               | Bytes ->
                 Int64_u.to_int64
                   (Header.to_int64
                      (Header.bytes ~length:(Header.length hdr) Unmarked))
               | _ -> header_scanned_i64 ~size_words ~scalar_words:sw
             in
             with_dyn_node ~node_key (fun nb ~node_slot ->
               let blk =
                 Builder.emit_val
                   nb
                   (Ptr Gc)
                   (Gc_alloc { header = Builder.const_i64 nb header })
               in
               let blk_raw = Builder.as_raw nb blk in
               emit_scalar_copy
                 nb
                 ~src_s:start
                 ~scalar_bytes:(sw * 8)
                 ~dst_s:blk_raw;
               if pw > 0
               then
                 init_non_ptr_words_dyn
                   nb
                   ~src_p:(Addr.add start (sw * 8))
                   ~count:pw
                   ~dst_p:(Builder.ptr_add_const nb Raw blk_raw (sw * 8));
               (* Published before its leaves, as [ensure_dyn_node]. *)
               Builder.store nb ~ptr:node_slot ~offset:0 ~value:blk (Ptr Gc);
               fill_block_leaves nb ~start_key ~blk_raw pending)
           | kind ->
             Or_error.error_s
               [%message
                 "Persistent_lift: unexpected block kind for a pointer"
                   (kind : Header.Kind.t)])
      and fill_block_leaves nb ~start_key ~blk_raw pending =
        List.fold_result pending ~init:() ~f:(fun () (word, leaf) ->
          let at =
            Addr.add (Type_layout_util.addr_of_nativeint start_key) (word * 8)
          in
          let addr = Memory.load_addr at in
          if Addr.is_non_pointer addr
          then Ok ()
          else (
            let%map v =
              match (leaf : Persisted_block.Leaf.t) with
              | Value ty ->
                let%bind layout = Type_layout_util.layout_of_ty rt_types ty in
                emit_dyn_ptr_val nb ~ty ~layout ~src_s:at ~src_p:at
              | Array_buffer ->
                (match heap_block_start addr with
                 | Some start -> emit_block_ref nb ~start ~addr
                 | None ->
                   Or_error.error_string
                     "Persistent_lift: array buffer outside the heap")
            in
            Builder.store nb ~ptr:blk_raw ~offset:(word * 8) ~value:v (Ptr Gc)))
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
              | Some { expr; persistent; level = _; viewpoint = _ }
                when Option.is_some prog.runtime_codegen
                     && not (Map.is_empty persistent) ->
                Or_error.error_string
                  (sprintf
                     "%s: code made at compile time and held in data, \
                      embedding %s from compile time, can't be compiled with \
                      run-time code generation"
                     (Loc.to_string expr.loc)
                     (String.concat
                        ~sep:", "
                        (List.map (Map.keys persistent) ~f:(fun ident ->
                           Typed.Ident.to_string ident))))
              | Some { expr; persistent = _; level = _; viewpoint } ->
                let%bind { Static_lift.Template.bytes = tmpl_sid
                         ; length = tmpl_len
                         ; static_ptrs = static_ptrs_opt
                         }
                  =
                  Static_lift.emit_quote_template
                    static_lift
                    ~for_quote:false
                    ~types:Code_wire.Writer.Types.as_they_are
                    ~viewpoint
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
           (* Boxes, and [ptr]s outside the heap (to a zero-size value): those
              into it are [ensure_block]'s. *)
           | TCon (name, args) ->
             (match Builtin_type.find_kind name, args with
              | Some (Box | Ptr), args ->
                let elem_ty =
                  Type_layout_util.extract_single_ty_arg args
                  |> Option.value_exn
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
                      (header_scanned_i64
                         ~size_words:(sw + pw)
                         ~scalar_words:sw)
                  in
                  let blk =
                    Builder.emit_val nb (Ptr Gc) (Gc_alloc { header = hdr })
                  in
                  let blk_raw = Builder.as_raw nb blk in
                  let dst_p = Builder.ptr_add_const nb Raw blk_raw (sw * 8) in
                  let%bind () =
                    if sb > 0
                    then (
                      let raw = Layout_mem.read_bytes addr ~len:sb in
                      let%map () =
                        patch_exn_tags_in_bytes
                          ~ty:elem_ty
                          ~layout:elem_layout
                          ~src_s:addr
                          ~src_p
                          ~dst_bytes:raw
                          ~dst_offset:0
                      in
                      emit_scalar_bytes nb ~bytes:raw ~dst_s:blk_raw)
                    else Ok ()
                  in
                  if pw > 0
                  then init_non_ptr_words_dyn nb ~src_p ~count:pw ~dst_p;
                  (* Publish into the global root before populating children so
                     GC tracing and cyclic self-references see a valid block. *)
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
              | Some Exn, [] ->
                let eval_exn_id = Runtime_objects.exn_id addr in
                let desc =
                  Runtime_objects.Exn_table.find
                    (Runtime_state.exn_table state)
                    eval_exn_id
                in
                let core_exn_id = lift_exn_id prog state eval_exn_id in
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
                    ~value:(Builder.const_i64 nb core_exn_id)
                    I64;
                  let dst_s_base = Builder.ptr_add_const nb Raw blk_raw 8 in
                  let dst_p_base =
                    Builder.ptr_add_const nb Raw blk_raw ((1 + sw) * 8)
                  in
                  let%bind () =
                    if sb > 0
                    then (
                      let raw = Layout_mem.read_bytes p_s ~len:sb in
                      let%map () =
                        Array.foldi
                          desc.arg_tys
                          ~init:(Ok ())
                          ~f:(fun i acc arg_ty ->
                            let%bind () = acc in
                            let place =
                              Layout.place desc.payload_layout [ Field i ]
                            in
                            patch_exn_tags_in_bytes
                              ~ty:arg_ty
                              ~layout:place.layout
                              ~src_s:(Addr.add p_s place.scalar_offset)
                              ~src_p:(Addr.add p_p (place.ptr_index * 8))
                              ~dst_bytes:raw
                              ~dst_offset:place.scalar_offset)
                      in
                      emit_scalar_bytes nb ~bytes:raw ~dst_s:dst_s_base)
                    else Ok ()
                  in
                  init_non_ptr_words_dyn
                    nb
                    ~src_p:p_p
                    ~count:pw
                    ~dst_p:dst_p_base;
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
              | ( ( Some
                      ( Int
                      | Bool
                      | Char
                      | Unit
                      | String
                      | Exn
                      | Exn_tag
                      | Error
                      | Array
                      | Offset
                      | Raw_ptr )
                  | None )
                , _ ) ->
                Or_error.error_s
                  [%message
                    "Persistent_lift: cannot emit dynamic block for type"
                      ~ty:(Type.to_string_hum ty : string)])
           | TArrow _ -> ensure_dyn_arrow ~ty ~addr ~node_key
           | TPackage psig ->
             let%bind slots, pkg_layout =
               package_slots_and_layout rt_types psig
             in
             let sb = Layout.scalar_bytes pkg_layout in
             let sw = round_up_word sb / 8 in
             let pw = Layout.ptr_words pkg_layout in
             let src_p = Layout_mem.block_ptrs pkg_layout addr in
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
               let dst_p_base = Builder.ptr_add_const nb Raw blk_raw (sw * 8) in
               let%bind () =
                 if sb > 0
                 then (
                   let raw = Layout_mem.read_bytes addr ~len:sb in
                   let%map () =
                     List.foldi
                       slots
                       ~init:(Ok ())
                       ~f:(fun i acc { kind; path = _ } ->
                         let%bind () = acc in
                         let place = Layout.place pkg_layout [ Field i ] in
                         match kind with
                         | Exn ->
                           let eval_exn_id =
                             Int64_u.to_int
                               (Memory.load_64
                                  (Addr.add addr place.scalar_offset))
                           in
                           let core_exn_id =
                             lift_exn_id prog state eval_exn_id
                           in
                           write_i64_le raw place.scalar_offset core_exn_id;
                           Ok ()
                         | Val slot_ty ->
                           patch_exn_tags_in_bytes
                             ~ty:slot_ty
                             ~layout:place.layout
                             ~src_s:(Addr.add addr place.scalar_offset)
                             ~src_p:(Addr.add src_p (place.ptr_index * 8))
                             ~dst_bytes:raw
                             ~dst_offset:place.scalar_offset
                         | Mut _ -> Ok ())
                   in
                   emit_scalar_bytes nb ~bytes:raw ~dst_s:blk_raw)
                 else Ok ()
               in
               init_non_ptr_words_dyn nb ~src_p ~count:pw ~dst_p:dst_p_base;
               Builder.store nb ~ptr:node_slot ~offset:0 ~value:blk (Ptr Gc);
               List.foldi
                 slots
                 ~init:(Ok ())
                 ~f:(fun i acc { kind; path = _ } ->
                   let%bind () = acc in
                   let place = Layout.place pkg_layout [ Field i ] in
                   match kind with
                   | Val slot_ty ->
                     emit_dyn_inline_ptrs
                       nb
                       ~ty:slot_ty
                       ~layout:place.layout
                       ~src_s:(Addr.add addr place.scalar_offset)
                       ~src_p:(Addr.add src_p (place.ptr_index * 8))
                       ~dst_p:
                         (Builder.ptr_add_const
                            nb
                            Raw
                            dst_p_base
                            (place.ptr_index * 8))
                   | Mut slot_ty ->
                     emit_dyn_inline_ptrs
                       nb
                       ~ty:(Type.ptr slot_ty)
                       ~layout:Eval_slot.ptr_layout
                       ~src_s:(Addr.null ())
                       ~src_p:(Addr.add src_p (place.ptr_index * 8))
                       ~dst_p:
                         (Builder.ptr_add_const
                            nb
                            Raw
                            dst_p_base
                            (place.ptr_index * 8))
                   | Exn -> Ok ()))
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
              let%bind () =
                if sb > 0
                then (
                  let raw = Layout_mem.read_bytes env_s ~len:sb in
                  let%map () =
                    patch_env_exn_tags_in_bytes
                      fn
                      ~env_s
                      ~env_p
                      ~dst_bytes:raw
                      ~dst_offset:0
                  in
                  emit_scalar_bytes nb ~bytes:raw ~dst_s)
                else Ok ()
              in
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
                let env_s = Addr.add p_s desc.env_slot.scalar_offset in
                let env_p = Addr.add p_p (desc.env_slot.ptr_index * 8) in
                let%bind () =
                  if sb > 0
                  then (
                    let raw = Layout_mem.read_bytes p_s ~len:sb in
                    let%bind () =
                      patch_env_exn_tags_in_bytes
                        fn
                        ~env_s
                        ~env_p
                        ~dst_bytes:raw
                        ~dst_offset:desc.env_slot.scalar_offset
                    in
                    let%map () =
                      Array.foldi
                        desc.arg_slots
                        ~init:(Ok ())
                        ~f:(fun i acc slot ->
                          let%bind () = acc in
                          patch_exn_tags_in_bytes
                            ~ty:fn.param_tys.(i)
                            ~layout:slot.layout
                            ~src_s:(Addr.add p_s slot.scalar_offset)
                            ~src_p:(Addr.add p_p (slot.ptr_index * 8))
                            ~dst_bytes:raw
                            ~dst_offset:slot.scalar_offset)
                    in
                    emit_scalar_bytes nb ~bytes:raw ~dst_s)
                  else Ok ()
                in
                init_non_ptr_words_dyn nb ~src_p:p_p ~count:pw ~dst_p;
                Builder.store nb ~ptr:node_slot ~offset:0 ~value:blk (Ptr Gc);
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
                let%bind () =
                  if sb > 0
                  then (
                    let raw = Layout_mem.read_bytes p_s ~len:sb in
                    let%map () =
                      Array.foldi
                        desc.arg_slots
                        ~init:(Ok ())
                        ~f:(fun i acc slot ->
                          let%bind () = acc in
                          patch_exn_tags_in_bytes
                            ~ty:applied_tys.(i)
                            ~layout:slot.layout
                            ~src_s:(Addr.add p_s slot.scalar_offset)
                            ~src_p:(Addr.add p_p (slot.ptr_index * 8))
                            ~dst_bytes:raw
                            ~dst_offset:slot.scalar_offset)
                    in
                    emit_scalar_bytes nb ~bytes:raw ~dst_s)
                  else Ok ()
                in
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
        let%bind () =
          if sb > 0
          then (
            let raw = Layout_mem.read_bytes src_s ~len:sb in
            let%map () =
              patch_exn_tags_in_bytes
                ~ty
                ~layout
                ~src_s
                ~src_p
                ~dst_bytes:raw
                ~dst_offset:0
            in
            emit_scalar_bytes b ~bytes:raw ~dst_s)
          else Ok ()
        in
        if pw > 0
        then (
          init_non_ptr_words_dyn b ~src_p ~count:pw ~dst_p;
          emit_dyn_inline_ptrs b ~ty ~layout ~src_s ~src_p ~dst_p)
        else Ok ()
      and emit_dyn_inline_ptrs b ~ty ~layout ~src_s ~src_p ~dst_p
        : unit Or_error.t
        =
        iter_ptr_leaves
          rt_types
          ~ty
          ~layout
          ~src_s
          ~src_p
          ~f:(fun ~ty ~layout at ->
            if Addr.is_non_pointer (Memory.load_addr at)
            then Ok ()
            else (
              let%map v = emit_dyn_ptr_val b ~ty ~layout ~src_s:at ~src_p:at in
              Builder.store
                b
                ~ptr:dst_p
                ~offset:(Addr.diff at src_p)
                ~value:v
                (Ptr Gc)))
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
  Builder.store
    b
    ~ptr:state_addr
    ~offset:0
    ~value:(Builder.const_i8 b Global_init_state.evaluated)
    I8;
  Builder.terminate b (Return None);
  Prog_ctx.define_fn prog (Builder.finalize b ~entry:entry_bb)
;;
