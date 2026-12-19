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
      | Block_ext of Nativeint.t * int
    [@@deriving compare, equal, hash, sexp_of]
  end

  include T
  include Hashable.Make_plain (T)
end

module Block_state = struct
  type t =
    { block : Persisted_block.t
    ; mutable pending_leaves : (int * Persisted_block.Leaf.t) list
    ; mutable pending_exn_tags : int list
    ; mutable generation : int
    ; mutable snapshot : Bytes.t option
    }

  let create () =
    { block = Persisted_block.create ()
    ; pending_leaves = []
    ; pending_exn_tags = []
    ; generation = 0
    ; snapshot = None
    }
  ;;

  let block t = t.block

  let drain_from_block t =
    let new_leaves = Persisted_block.take_pending t.block in
    if not (List.is_empty new_leaves)
    then
      t.pending_leaves
      <- List.merge t.pending_leaves new_leaves ~compare:(fun (a, _) (b, _) ->
           Int.compare a b);
    let new_exn_tags = Persisted_block.take_pending_exn_tags t.block in
    if not (List.is_empty new_exn_tags)
    then
      t.pending_exn_tags
      <- List.merge t.pending_exn_tags new_exn_tags ~compare:Int.compare
  ;;

  let peek_pending t =
    drain_from_block t;
    t.pending_leaves, t.pending_exn_tags
  ;;
end

type t =
  { eval_lower : Eval_lower.t
  ; state : Runtime_state.t option
  ; prepared : Runtime_objects.Value_snapshot.t Compiled.Global_id.Table.t
  ; temp_roots : Stag_runtime_eval.Root_table.Id.t Queue.t
  ; static_visited : Static_id.t Static_visit_key.Table.t
  ; dyn_nodes : (Global_id.t * Fn_id.t) Dyn_node_key.Table.t
  ; blocks : Block_state.t Nativeint.Table.t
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

let read_padded_bytes ~src ~bytes =
  let padded = round_up_word bytes in
  let buf = Bytes.make padded '\000' in
  if bytes > 0
  then (
    let raw = Layout_mem.read_bytes src ~len:bytes in
    Bytes.blit ~src:raw ~src_pos:0 ~dst:buf ~dst_pos:0 ~len:bytes);
  buf
;;

let build_static_words ~buf ~relocs =
  let len = Bytes.length buf in
  assert (len % 8 = 0);
  let n = len / 8 in
  assert (Array.length relocs = n);
  Array.init n ~f:(fun i ->
    match relocs.(i) with
    | Some w -> w
    | None -> Static_data.Word.Int64 (read_bytes_i64_le buf (i * 8)))
;;

let init_ptr_relocs_static ~src ~bitmap ~relocs ~word_off =
  Bitmap.iter_set bitmap ~f:(fun w ->
    let addr = Memory.load_addr (Addr.add src (w * 8)) in
    let word =
      if Addr.is_non_pointer addr
      then (
        let n =
          Nativeint.to_int_exn (Type_layout_util.addr_to_nativeint addr)
        in
        if n = 0 then Static_data.Word.Null else Static_data.Word.Tag n)
      else Static_data.Word.Null
    in
    relocs.(word_off + w) <- Some word)
;;

let sanitize_ptr_words_in_bytes ~src ~bitmap ~dst_bytes ~dst_byte_off =
  Bitmap.iter_set bitmap ~f:(fun w ->
    let addr = Memory.load_addr (Addr.add src (w * 8)) in
    if not (Addr.is_non_pointer addr)
    then write_i64_le dst_bytes (dst_byte_off + (w * 8)) 0L)
;;

let read_type_desc_from_memory desc_addr =
  let size_words = Stag_runtime.Type_desc.Fixed.size_words desc_addr in
  let ptrdata_words = Stag_runtime.Type_desc.Fixed.ptrdata_words desc_addr in
  let bm_words = (ptrdata_words + 63) / 64 in
  let words =
    Array.init bm_words ~f:(fun i ->
      Int64_u.to_int64 (Stag_runtime.Type_desc.Fixed.bitmap_word desc_addr i))
  in
  size_words, Bitmap.of_words words
;;

let read_array_desc_from_memory desc_addr =
  let elem_bytes = Stag_runtime.Type_desc.Array.elem_bytes desc_addr in
  let elem_ptrdata_words =
    Stag_runtime.Type_desc.Array.elem_ptrdata_words desc_addr
  in
  let bm_words = (elem_ptrdata_words + 63) / 64 in
  let words =
    Array.init bm_words ~f:(fun i ->
      Int64_u.to_int64 (Stag_runtime.Type_desc.Array.bitmap_word desc_addr i))
  in
  elem_bytes, Bitmap.of_words words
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
  let fb = Frame_layout.Builder.create ~with_owner:false () in
  let _env = Frame_layout.Builder.alloc fb Eval_slot.unit_layout in
  let arg_slots = Array.map arg_layouts ~f:(Frame_layout.Builder.alloc fb) in
  let frame = Frame_layout.Builder.finalize fb in
  arg_slots, frame
;;

let field_ty_of_env_field (ty, is_cell) = if is_cell then Type.ptr ty else ty

let resolve_package_info ~state ~rt_types ~addr (psig : Type.package_sig)
  : Runtime_state.Package_info.t Or_error.t
  =
  match Runtime_state.find_package state addr with
  | Some info -> Ok info
  | None ->
    Type_layout_util.register_package_sig_types rt_types psig;
    let slots = Type.package_slots psig in
    let%bind pkg_layout =
      Type_layout_util.package_fixed_layout rt_types slots
    in
    let%map info_slots =
      List.foldi slots ~init:(Ok []) ~f:(fun i acc { kind; path = _ } ->
        let%bind acc in
        let place = Layout.place pkg_layout [ Field i ] in
        let%map slot =
          match kind with
          | Val ty -> Ok (Runtime_state.Package_info.Slot.Val { place; ty })
          | Mut ty -> Ok (Mut_ptr { ptr_place = place; ty })
          | Exn -> Ok (Exn { place })
          | Unsized_val _ | Unsized_mut _ ->
            Or_error.error_string
              "Persistent_lift: unregistered package with unsized slot"
        in
        slot :: acc)
      >>| List.rev
      >>| Array.of_list
    in
    { Runtime_state.Package_info.layout = pkg_layout; slots = info_slots }
;;

let resolve_cell_ty_and_layout ~state ~rt_types ~addr elem_ty
  : (Type.ty * Layout.t) Or_error.t
  =
  match Type_layout_util.layout_of_ty rt_types elem_ty with
  | Ok layout -> Ok (elem_ty, layout)
  | Error _ as orig_err ->
    if Addr.equal addr (Rt.empty_block ())
       || Addr.equal addr (Rt.empty_bytes ())
    then Ok (Type.unit, Eval_slot.unit_layout)
    else (
      match Runtime_state.find_cell_ty state addr with
      | Some cell_ty ->
        let%map layout = Type_layout_util.layout_of_ty rt_types cell_ty in
        cell_ty, layout
      | None -> orig_err)
;;

(* The parts of a coroutine's frame at [src] in the state it is in: its resume
   closure, then what that state holds ([Runtime_types.frame_parts]). *)
let frame_parts rt_types ~ty ~layout ~src
  : (Type.ty * Layout.Place.t) list Or_error.t
  =
  let%map parts =
    Runtime_types.frame_parts rt_types ty
    |> Result.map_error
         ~f:
           (Type_layout_util.error_of_runtime_type_error
              ~where:"Persistent_lift: a frame's parts"
              ~ty)
  in
  let union = Layout.place layout [ Field 1 ] in
  let disc = Layout.discriminant union.layout |> Option.value_exn in
  let case =
    Layout_mem.read_discriminant disc ~src:(Addr.add src union.offset)
  in
  (parts.resume, Layout.place layout [ Field 0 ])
  :: List.mapi (List.nth_exn parts.cases case) ~f:(fun i ty ->
    ty, Layout.place layout [ Field 1; Case case; Field i ])
;;

(* Calls [f] on each pointer word of a value, with the type of the value it
   holds and that value's layout. *)
(* A [TFrame] is the type of no value, only of a [TCoroutine]'s frame: given
   one, [frame_parts] is an error ([Not_a_coroutine]). *)
let iter_ptr_leaves rt_types ~ty ~layout ~src ~f : unit Or_error.t =
  let resolver = Runtime_types.resolver rt_types in
  let rec go ~ty ~layout ~src =
    if not (Layout.has_ptrs layout)
    then Ok ()
    else (
      let ty = Type_layout_util.expand_ty rt_types ty in
      let part ~ty ~(place : Layout.Place.t) =
        go ~ty ~layout:place.layout ~src:(Addr.add src place.offset)
      in
      match ty with
      | TCode _ | TArrow _ | TPackage _ | TImplicit _ -> f ~ty ~layout src
      | TCoroutine _ | TFrame _ ->
        let%bind parts = frame_parts rt_types ~ty ~layout ~src in
        List.fold parts ~init:(Ok ()) ~f:(fun acc (ty, place) ->
          let%bind () = acc in
          part ~ty ~place)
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
        let case = Layout_mem.read_discriminant disc ~src in
        let _, ty = List.nth_exn entries case in
        part ~ty ~place:(Layout.place layout [ Case case; Field 0 ])
      | TCon (type_name, args) ->
        (match Builtin_type.find_kind type_name, args with
         | Some (String | Exn), [] | Some (Box | Ptr | Array), _ ->
           f ~ty ~layout src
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
                | Sealed_expr ) -> f ~ty ~layout src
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
                 let case = Layout_mem.read_discriminant disc ~src in
                 let ctor = List.nth_exn ctors case in
                 List.foldi ctor.args ~init:(Ok ()) ~f:(fun j acc arg_ty ->
                   let%bind () = acc in
                   part
                     ~ty:(subst arg_ty)
                     ~place:(Layout.place layout [ Case case; Field j ]))
               | Alias _ | Abstract | Abstract_unsized -> Ok ())))
      | other ->
        Or_error.error_s
          [%message
            "Persistent_lift: unsupported pointer-holding type"
              ~ty:(Type.to_string_hum other : string)])
  in
  go ~ty ~layout ~src
;;

(* Whether an unboxed value of [ty] may contain any [Builtin_type.Kind.Exn_tag]
   scalar leaf (without crossing a pointer boundary). *)
let ty_may_contain_exn_tag rt_types ty =
  let resolver = Runtime_types.resolver rt_types in
  let rec go ~active_cons ~active_nodes ty =
    match Type_layout_util.expand_ty rt_types ty with
    | TVar _ | TCode _ | TArrow _ | TPackage _ | TImplicit _ -> false
    | TCoroutine _ as ty ->
      (match Runtime_types.frame_parts rt_types ty with
       | Ok { resume = _; cases } ->
         List.exists cases ~f:(List.exists ~f:(go ~active_cons ~active_nodes))
       | Error _ -> true)
    | TFrame _ -> true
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
                 | Alias _ | Abstract | Abstract_unsized -> false))))
  in
  go ~active_cons:Canonical_name.Set.empty ~active_nodes:Int.Set.empty ty
;;

(* Calls [f] on the address of each inline [Builtin_type.Kind.Exn_tag] leaf
   within a value (without crossing pointer boundaries). *)
let iter_exn_tag_leaves rt_types ~ty ~layout ~src ~f : unit Or_error.t =
  let resolver = Runtime_types.resolver rt_types in
  let rec go ~ty ~layout ~src =
    if Layout.bytes layout = 0
    then Ok ()
    else (
      let ty = Type_layout_util.expand_ty rt_types ty in
      let part ~ty ~(place : Layout.Place.t) =
        go ~ty ~layout:place.layout ~src:(Addr.add src place.offset)
      in
      match ty with
      | TVar _ | TCode _ | TArrow _ | TPackage _ | TImplicit _ -> Ok ()
      | TCoroutine _ | TFrame _ ->
        let%bind parts = frame_parts rt_types ~ty ~layout ~src in
        List.fold parts ~init:(Ok ()) ~f:(fun acc (ty, place) ->
          let%bind () = acc in
          part ~ty ~place)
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
        let case = Layout_mem.read_discriminant disc ~src in
        let _, ty = List.nth_exn entries case in
        part ~ty ~place:(Layout.place layout [ Case case; Field 0 ])
      | TCon (type_name, args) ->
        (match Builtin_type.find_kind type_name, args with
         | Some Exn_tag, [] -> f src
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
                 let case = Layout_mem.read_discriminant disc ~src in
                 let ctor = List.nth_exn ctors case in
                 List.foldi ctor.args ~init:(Ok ()) ~f:(fun j acc arg_ty ->
                   let%bind () = acc in
                   part
                     ~ty:(subst arg_ty)
                     ~place:(Layout.place layout [ Case case; Field j ]))
               | Alias _ | Abstract | Abstract_unsized -> Ok ()))))
  in
  go ~ty ~layout ~src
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
  if not (Layout.has_ptrs snap.layout)
  then Ok ()
  else (
    let%bind state = require_state t ~what:(sprintf "scan %s" g.name) in
    let rt_types = runtime_types t in
    let resolver = Runtime_types.resolver rt_types in
    (* By type too: an interior [box] can be at the address of its block, or of
       another part of it. *)
    let visited = Static_visit_key.Hash_set.create () in
    let visited_pkg_blocks = Nativeint.Hash_set.create () in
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
          , Hashtbl.find_or_add t.blocks start ~default:Block_state.create
            |> Block_state.block ))
    in
    let add_leaf (start, block) ~at leaf =
      Persisted_block.add_leaf
        block
        ~word:(Addr.diff at (Type_layout_util.addr_of_nativeint start) / 8)
        leaf
    in
    let add_value_leaves block ~ty ~layout ~src =
      iter_ptr_leaves rt_types ~ty ~layout ~src ~f:(fun ~ty ~layout:_ at ->
        add_leaf block ~at (Value (Type_layout_util.expand_ty rt_types ty)))
    in
    let add_exn_tag_leaves (start, block) ~ty ~layout ~src =
      if not (ty_may_contain_exn_tag rt_types ty)
      then Ok ()
      else (
        let start_addr = Type_layout_util.addr_of_nativeint start in
        iter_exn_tag_leaves rt_types ~ty ~layout ~src ~f:(fun at ->
          Persisted_block.add_exn_tag
            block
            ~byte_offset:(Addr.diff at start_addr);
          Ok ()))
    in
    let rec walk_package_block
      ~start_addr
      ~block_opt
      (info : Runtime_state.Package_info.t)
      : unit Or_error.t
      =
      let key = Type_layout_util.addr_to_nativeint start_addr in
      if Hash_set.mem visited_pkg_blocks key
      then Ok ()
      else (
        Hash_set.add visited_pkg_blocks key;
        let record_inline ~ty ~layout ~src =
          match block_opt with
          | None -> Ok ()
          | Some block ->
            let%bind () = add_value_leaves block ~ty ~layout ~src in
            add_exn_tag_leaves block ~ty ~layout ~src
        in
        Array.fold info.slots ~init:(Ok ()) ~f:(fun acc slot ->
          let%bind () = acc in
          match slot with
          | Val { place; ty = slot_ty } ->
            let slot_addr = Addr.add start_addr place.offset in
            let%bind () =
              record_inline ~ty:slot_ty ~layout:place.layout ~src:slot_addr
            in
            walk_value ~ty:slot_ty ~layout:place.layout ~src:slot_addr
          | Unsized_val_inline { ptr_place; trail_place; ty = slot_ty; _ }
          | Mut_inline { ptr_place; trail_place; ty = slot_ty; _ } ->
            let%bind () =
              match block_opt with
              | None -> Ok ()
              | Some block ->
                add_leaf
                  block
                  ~at:(Addr.add start_addr ptr_place.offset)
                  Block_ptr
            in
            let trail_addr = Addr.add start_addr trail_place.offset in
            let%bind () =
              record_inline
                ~ty:slot_ty
                ~layout:trail_place.layout
                ~src:trail_addr
            in
            walk_value ~ty:slot_ty ~layout:trail_place.layout ~src:trail_addr
          | Unsized_val_ptr { ptr_place; ty = slot_ty }
          | Mut_ptr { ptr_place; ty = slot_ty } ->
            let ptr_addr = Addr.add start_addr ptr_place.offset in
            let%bind () =
              match block_opt with
              | None -> Ok ()
              | Some block ->
                add_leaf
                  block
                  ~at:ptr_addr
                  (Value
                     (Type_layout_util.expand_ty rt_types (Type.ptr slot_ty)))
            in
            walk_value
              ~ty:(Type.ptr slot_ty)
              ~layout:Eval_slot.ptr_layout
              ~src:ptr_addr
          | Exn { place } ->
            Option.iter block_opt ~f:(fun (_start, block) ->
              Persisted_block.add_exn_tag block ~byte_offset:place.offset);
            Ok ()))
    and walk_value ~ty ~layout ~src : unit Or_error.t =
      if not (Layout.has_ptrs layout)
      then Ok ()
      else (
        let ty = Type_layout_util.expand_ty rt_types ty in
        match ty with
        | TVar _ | TCode _ | TImplicit _ -> Ok ()
        | TCoroutine _ | TFrame _ ->
          let%bind parts = frame_parts rt_types ~ty ~layout ~src in
          List.fold parts ~init:(Ok ()) ~f:(fun acc (ty, place) ->
            let%bind () = acc in
            walk_value ~ty ~layout:place.layout ~src:(Addr.add src place.offset))
        | TPackage psig ->
          let addr = Memory.load_addr src in
          if Addr.is_non_pointer addr || not (visit_addr ~ty addr)
          then Ok ()
          else (
            let%bind info = resolve_package_info ~state ~rt_types ~addr psig in
            walk_package_block
              ~start_addr:addr
              ~block_opt:(heap_block addr)
              info)
        | TCon (type_name, args) ->
          let walk_box_or_ptr ~is_ptr args =
            let addr = Memory.load_addr src in
            if Addr.is_non_pointer addr || not (visit_addr ~ty addr)
            then Ok ()
            else (
              let elem_ty =
                Type_layout_util.extract_single_ty_arg args |> Option.value_exn
              in
              let block_opt = if is_ptr then heap_block addr else None in
              let pkg_or_cell =
                match block_opt with
                | Some (start, _) ->
                  let start_addr = Type_layout_util.addr_of_nativeint start in
                  (match Runtime_state.find_block_meta state start_addr with
                   | Some (Package info) -> `Package (start, info)
                   | Some (Cell cell_ty) -> `Cell (start, cell_ty)
                   | None -> `Normal)
                | None -> `Normal
              in
              match pkg_or_cell with
              | `Package (start, info) ->
                walk_package_block
                  ~start_addr:(Type_layout_util.addr_of_nativeint start)
                  ~block_opt
                  info
              | (`Cell _ | `Normal) as kind ->
                let%bind walk_ty, walk_layout, walk_src_key =
                  match kind with
                  | `Cell (start, cell_ty) ->
                    (match Type_layout_util.layout_of_ty rt_types elem_ty with
                     | Ok layout ->
                       Ok
                         ( elem_ty
                         , layout
                         , Type_layout_util.addr_to_nativeint addr )
                     | Error _ ->
                       let%map layout =
                         Type_layout_util.layout_of_ty rt_types cell_ty
                       in
                       cell_ty, layout, start)
                  | `Normal ->
                    let%map ty, layout =
                      resolve_cell_ty_and_layout ~state ~rt_types ~addr elem_ty
                    in
                    ty, layout, Type_layout_util.addr_to_nativeint addr
                in
                let walk_src =
                  Type_layout_util.addr_of_nativeint walk_src_key
                in
                let%bind () =
                  match block_opt with
                  | Some block ->
                    let%bind () =
                      add_value_leaves
                        block
                        ~ty:walk_ty
                        ~layout:walk_layout
                        ~src:walk_src
                    in
                    add_exn_tag_leaves
                      block
                      ~ty:walk_ty
                      ~layout:walk_layout
                      ~src:walk_src
                  | None -> Ok ()
                in
                walk_value ~ty:walk_ty ~layout:walk_layout ~src:walk_src)
          in
          (match Builtin_type.find_kind type_name, args with
           | Some (String | Int | Bool | Char | Unit | Raw_ptr | Exn_tag), []
           | Some Offset, _ -> Ok ()
           | Some Box, args -> walk_box_or_ptr ~is_ptr:false args
           | Some Ptr, args -> walk_box_or_ptr ~is_ptr:true args
           | Some Array, args ->
             let hdr = Memory.load_addr src in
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
               let elem_has_ptrs = Layout.has_ptrs elem_layout in
               let elem_may_have_exn_tag =
                 ty_may_contain_exn_tag rt_types elem_ty
               in
               if len = 0 || ((not elem_has_ptrs) && not elem_may_have_exn_tag)
               then Ok ()
               else (
                 (* Slots past [len] are unreachable: lifted as null. Pop and
                    clear zero dead element pointer words. *)
                 let rec loop i =
                   if i >= len
                   then Ok ()
                   else (
                     let elem_addr =
                       Array_mem.elem_addr ~elem_layout ~buf:data_ptr i
                     in
                     let%bind () =
                       match buffer_block with
                       | Some block ->
                         let%bind () =
                           if elem_has_ptrs
                           then
                             add_value_leaves
                               block
                               ~ty:elem_ty
                               ~layout:elem_layout
                               ~src:elem_addr
                           else Ok ()
                         in
                         add_exn_tag_leaves
                           block
                           ~ty:elem_ty
                           ~layout:elem_layout
                           ~src:elem_addr
                       | None ->
                         Or_error.error_string
                           "Persistent_lift: array buffer outside the heap"
                     in
                     let%bind () =
                       if elem_has_ptrs
                       then
                         walk_value
                           ~ty:elem_ty
                           ~layout:elem_layout
                           ~src:elem_addr
                       else Ok ()
                     in
                     loop (i + 1))
                 in
                 loop 0))
           | Some Exn, [] ->
             let addr = Memory.load_addr src in
             if Addr.is_non_pointer addr || not (visit_addr ~ty addr)
             then Ok ()
             else (
               let exn_id = Runtime_objects.exn_id addr in
               let desc =
                 Runtime_objects.Exn_table.find
                   (Runtime_state.exn_table state)
                   exn_id
               in
               let payload = Runtime_objects.exn_payload addr in
               Array.foldi desc.arg_tys ~init:(Ok ()) ~f:(fun i acc arg_ty ->
                 let%bind () = acc in
                 let place = Layout.place desc.payload_layout [ Field i ] in
                 walk_value
                   ~ty:arg_ty
                   ~layout:place.layout
                   ~src:(Addr.add payload place.offset)))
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
                         ~src:(Addr.add src place.offset))
                 | Variant ctors ->
                   let disc = Layout.discriminant layout |> Option.value_exn in
                   let case = Layout_mem.read_discriminant disc ~src in
                   let ctor = List.nth_exn ctors case in
                   List.foldi ctor.args ~init:(Ok ()) ~f:(fun j acc arg_ty ->
                     let%bind () = acc in
                     let place = Layout.place layout [ Case case; Field j ] in
                     walk_value
                       ~ty:(subst arg_ty)
                       ~layout:place.layout
                       ~src:(Addr.add src place.offset))
                 | Alias _ | Abstract | Abstract_unsized -> Ok ())))
        | TArrow _ ->
          let addr = Memory.load_addr src in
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
                   Runtime_state.with_snapshot state snap ~f:(fun ~addr ->
                     walk_value ~ty:arg_ty ~layout:snap.layout ~src:addr))
               | Some (External { symbol; kind = Js _; _ }) ->
                 Or_error.error_s
                   [%message
                     "Cannot compile JS external to native code"
                       (symbol : string)]
               | Some (External { kind = C { signature; _ }; applied; _ }) ->
                 List.foldi applied ~init:(Ok ()) ~f:(fun i acc snap ->
                   let%bind () = acc in
                   let arg_ty = c_arg_ty (List.nth_exn signature.args i) in
                   Runtime_state.with_snapshot state snap ~f:(fun ~addr ->
                     walk_value ~ty:arg_ty ~layout:snap.layout ~src:addr))
               | Some (Intrinsic _) -> Ok ()
               | None ->
                 Or_error.error_string
                   "Persistent_lift.collect_reachable_fns: unexpected handle \
                    for arrow type")
            | Bytes | Inline_bitmap | Desc_fixed ->
              let tag = Runtime_objects.closure_tag addr in
              if tag >= 0
              then (
                let fn_id = Compiled.Fn_id.of_int tag in
                mark_fn fn_id;
                let fn = Eval_lower.fn t.eval_lower fn_id in
                let env = Runtime_objects.closure_env addr in
                walk_env_fields fn ~env)
              else (
                match
                  Runtime_objects.Partial_table.find_entry
                    (Runtime_state.partial_table state)
                    (-(tag + 1))
                with
                | Fn desc ->
                  mark_fn desc.fn_id;
                  let fn = Eval_lower.fn t.eval_lower desc.fn_id in
                  let payload = Runtime_objects.Partial_desc.payload addr in
                  let env = Addr.add payload desc.env_slot.offset in
                  let%bind () = walk_env_fields fn ~env in
                  Array.foldi
                    desc.arg_slots
                    ~init:(Ok ())
                    ~f:(fun i acc (slot : Eval_slot.t) ->
                      let%bind () = acc in
                      walk_value
                        ~ty:fn.param_tys.(i)
                        ~layout:slot.layout
                        ~src:(Addr.add payload slot.offset))
                | Intrinsic desc ->
                  let%bind applied_tys, _, _ =
                    intrinsic_partial_signature
                      rt_types
                      ~intrinsic:desc.intrinsic
                      ~applied_count:(Array.length desc.arg_slots)
                      ~remaining_ty:ty
                  in
                  let payload = Addr.add addr 8 in
                  Array.foldi
                    desc.arg_slots
                    ~init:(Ok ())
                    ~f:(fun i acc (slot : Eval_slot.t) ->
                      let%bind () = acc in
                      walk_value
                        ~ty:applied_tys.(i)
                        ~layout:slot.layout
                        ~src:(Addr.add payload slot.offset)))
            | Ptr_only | Desc_array | Free ->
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
              ~src:(Addr.add src place.offset))
        | TRecord { row; _ } ->
          let entries = Mono_type.Subst.sorted_concrete_row_entries row in
          List.foldi entries ~init:(Ok ()) ~f:(fun i acc (_, field_ty) ->
            let%bind () = acc in
            let place = Layout.place layout [ Field i ] in
            walk_value
              ~ty:field_ty
              ~layout:place.layout
              ~src:(Addr.add src place.offset))
        | TVariant { row; _ } ->
          let entries = Mono_type.Subst.sorted_concrete_row_entries row in
          let disc = Layout.discriminant layout |> Option.value_exn in
          let case = Layout_mem.read_discriminant disc ~src in
          let _, payload_ty = List.nth_exn entries case in
          let place = Layout.place layout [ Case case; Field 0 ] in
          walk_value
            ~ty:payload_ty
            ~layout:place.layout
            ~src:(Addr.add src place.offset))
    and walk_env_fields (fn : Compiled.Fn.t) ~env =
      Array.foldi fn.env_fields ~init:(Ok ()) ~f:(fun i acc field ->
        let%bind () = acc in
        let place = Layout.place fn.env_layout [ Field i ] in
        walk_value
          ~ty:(field_ty_of_env_field field)
          ~layout:place.layout
          ~src:(Addr.add env place.offset))
    in
    Runtime_state.with_snapshot state snap ~f:(fun ~addr ->
      walk_value ~ty:g.ty ~layout:g.layout ~src:addr))
;;

let is_pure_static_graph ~eval_lower ~state ~rt_types ~ty ~layout ~src =
  let resolver = Runtime_types.resolver rt_types in
  let visited = Static_visit_key.Hash_set.create () in
  let rec go ~ty ~layout ~src : bool =
    if not (Layout.has_ptrs layout)
    then true
    else (
      let ty = Type_layout_util.expand_ty rt_types ty in
      match ty with
      | TVar _ | TImplicit _ -> true
      | TCode _ -> false
      | TCoroutine _ | TFrame _ ->
        (match frame_parts rt_types ~ty ~layout ~src with
         | Error _ -> false
         | Ok parts ->
           List.for_all parts ~f:(fun (ty, place) ->
             go ~ty ~layout:place.layout ~src:(Addr.add src place.offset)))
      | TPackage psig ->
        let addr = Memory.load_addr src in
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
            match resolve_package_info ~state ~rt_types ~addr psig with
            | Error _ -> false
            | Ok info ->
              Array.for_all info.slots ~f:(function
                | Val { place; ty = slot_ty } ->
                  go
                    ~ty:slot_ty
                    ~layout:place.layout
                    ~src:(Addr.add addr place.offset)
                | Unsized_val_inline { trail_place; ty = slot_ty; _ } ->
                  go
                    ~ty:slot_ty
                    ~layout:trail_place.layout
                    ~src:(Addr.add addr trail_place.offset)
                | Exn _ -> true
                | Unsized_val_ptr _ | Mut_ptr _ | Mut_inline _ -> false)))
      | TCon (type_name, args) ->
        (match Builtin_type.find_kind type_name, args with
         | Some (String | Int | Bool | Char | Unit | Raw_ptr | Exn_tag), []
         | Some Offset, _ -> true
         | Some (Ptr | Array), _ -> false
         | Some Box, args ->
           let addr = Memory.load_addr src in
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
               match
                 resolve_cell_ty_and_layout ~state ~rt_types ~addr elem_ty
               with
               | Ok (elem_ty, elem_layout) ->
                 go ~ty:elem_ty ~layout:elem_layout ~src:addr
               | Error _ -> false))
         | Some Exn, [] ->
           let addr = Memory.load_addr src in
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
               let payload = Runtime_objects.exn_payload addr in
               Array.for_alli desc.arg_tys ~f:(fun i arg_ty ->
                 let place = Layout.place desc.payload_layout [ Field i ] in
                 go
                   ~ty:arg_ty
                   ~layout:place.layout
                   ~src:(Addr.add payload place.offset))))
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
                     ~src:(Addr.add src place.offset))
               | Variant ctors ->
                 let disc = Layout.discriminant layout |> Option.value_exn in
                 let case = Layout_mem.read_discriminant disc ~src in
                 let ctor = List.nth_exn ctors case in
                 List.for_alli ctor.args ~f:(fun j arg_ty ->
                   let place = Layout.place layout [ Case case; Field j ] in
                   go
                     ~ty:(subst arg_ty)
                     ~layout:place.layout
                     ~src:(Addr.add src place.offset))
               | Alias _ | Abstract | Abstract_unsized -> true)))
      | TArrow _ ->
        let addr = Memory.load_addr src in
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
                   Runtime_state.with_snapshot state snap ~f:(fun ~addr ->
                     go ~ty:arg_ty ~layout:snap.layout ~src:addr))
               | Some (External { kind = Js _; _ }) -> false
               | Some (External { kind = C { signature; _ }; applied; _ }) ->
                 List.for_alli applied ~f:(fun i snap ->
                   let arg_ty = c_arg_ty (List.nth_exn signature.args i) in
                   Runtime_state.with_snapshot state snap ~f:(fun ~addr ->
                     go ~ty:arg_ty ~layout:snap.layout ~src:addr))
               | Some (Intrinsic _) -> true
               | None -> false)
            | Bytes | Inline_bitmap | Desc_fixed ->
              let tag = Runtime_objects.closure_tag addr in
              if tag >= 0
              then (
                let fn = Eval_lower.fn eval_lower (Compiled.Fn_id.of_int tag) in
                let env = Runtime_objects.closure_env addr in
                env_fields_pure fn ~env)
              else (
                match
                  Runtime_objects.Partial_table.find_entry
                    (Runtime_state.partial_table state)
                    (-(tag + 1))
                with
                | Fn desc ->
                  let fn = Eval_lower.fn eval_lower desc.fn_id in
                  let payload = Runtime_objects.Partial_desc.payload addr in
                  let env = Addr.add payload desc.env_slot.offset in
                  env_fields_pure fn ~env
                  && Array.for_alli desc.arg_slots ~f:(fun i slot ->
                    go
                      ~ty:fn.param_tys.(i)
                      ~layout:slot.layout
                      ~src:(Addr.add payload slot.offset))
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
                     let payload = Addr.add addr 8 in
                     Array.for_alli desc.arg_slots ~f:(fun i slot ->
                       go
                         ~ty:applied_tys.(i)
                         ~layout:slot.layout
                         ~src:(Addr.add payload slot.offset))))
            | Ptr_only | Desc_array | Free -> false))
      | TTuple elem_tys ->
        List.for_alli elem_tys ~f:(fun i elem_ty ->
          let place = Layout.place layout [ Field i ] in
          go ~ty:elem_ty ~layout:place.layout ~src:(Addr.add src place.offset))
      | TRecord { row; _ } ->
        let entries = Mono_type.Subst.sorted_concrete_row_entries row in
        List.for_alli entries ~f:(fun i (_, field_ty) ->
          let place = Layout.place layout [ Field i ] in
          go ~ty:field_ty ~layout:place.layout ~src:(Addr.add src place.offset))
      | TVariant { row; _ } ->
        let entries = Mono_type.Subst.sorted_concrete_row_entries row in
        let disc = Layout.discriminant layout |> Option.value_exn in
        let case = Layout_mem.read_discriminant disc ~src in
        let _, payload_ty = List.nth_exn entries case in
        let place = Layout.place layout [ Case case; Field 0 ] in
        go ~ty:payload_ty ~layout:place.layout ~src:(Addr.add src place.offset))
  and env_fields_pure (fn : Compiled.Fn.t) ~env =
    Array.for_alli fn.env_fields ~f:(fun i (field_ty, is_cell) ->
      if is_cell
      then false
      else (
        let place = Layout.place fn.env_layout [ Field i ] in
        go ~ty:field_ty ~layout:place.layout ~src:(Addr.add env place.offset)))
  in
  go ~ty ~layout ~src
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
         ~name:desc.name
         ~arg_tys:desc.arg_tys)
  else Int64.of_int (Prog_ctx.intern_exn ~arg_tys:desc.arg_tys prog desc.name)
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
  let state_addr = Builder.emit_val b (Ptr Raw) (Global_addr state_g) in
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
    if not (Layout.has_ptrs g.layout)
    then (
      let total_bytes = Layout.bytes g.layout in
      if total_bytes > 0
      then (
        let%map bytes =
          if ty_may_contain_exn_tag rt_types g.ty
          then (
            let%bind state =
              require_state t ~what:(sprintf "lower %s" g.name)
            in
            let raw = Bytes.copy snap.bytes in
            let%map () =
              Runtime_state.with_snapshot state snap ~f:(fun ~addr ->
                iter_exn_tag_leaves
                  rt_types
                  ~ty:g.ty
                  ~layout:g.layout
                  ~src:addr
                  ~f:(fun at ->
                    let eval_exn_id = Int64_u.to_int (Memory.load_64 at) in
                    let core_exn_id = lift_exn_id prog state eval_exn_id in
                    write_i64_le raw (Addr.diff at addr) core_exn_id;
                    Ok ()))
            in
            raw)
          else Ok snap.bytes
        in
        let sid = Prog_ctx.intern_bytes prog (Bytes.to_string bytes) in
        let src_gc = Builder.emit_val b (Ptr Gc) (Static_addr sid) in
        let src_raw = Builder.as_raw b src_gc in
        let dst_raw = Builder.emit_val b (Ptr Raw) (Global_addr data_g) in
        Builder.memcpy_const b ~dst:dst_raw ~src:src_raw ~bytes:total_bytes)
      else Ok ())
    else (
      let%bind state = require_state t ~what:(sprintf "lower %s" g.name) in
      let emit_bytes b ~bytes ~dst =
        let len = Bytes.length bytes in
        if len > 0
        then (
          let sid = Prog_ctx.intern_bytes prog (Bytes.to_string bytes) in
          let src_gc = Builder.emit_val b (Ptr Gc) (Static_addr sid) in
          let src_raw = Builder.as_raw b src_gc in
          Builder.memcpy_const b ~dst ~src:src_raw ~bytes:len)
      in
      let patch_exn_tags_in_bytes ~ty ~layout ~src ~dst_bytes ~dst_offset
        : unit Or_error.t
        =
        iter_exn_tag_leaves rt_types ~ty ~layout ~src ~f:(fun at ->
          let eval_exn_id = Int64_u.to_int (Memory.load_64 at) in
          let core_exn_id = lift_exn_id prog state eval_exn_id in
          write_i64_le dst_bytes (dst_offset + Addr.diff at src) core_exn_id;
          Ok ())
      in
      let patch_env_exn_tags_in_bytes
        (fn : Compiled.Fn.t)
        ~env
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
                ~src:(Addr.add env place.offset)
                ~dst_bytes
                ~dst_offset:(dst_offset + place.offset)))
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
                let%bind elem_ty, elem_layout =
                  resolve_cell_ty_and_layout ~state ~rt_types ~addr elem_ty
                in
                let sid = Prog_ctx.reserve_static_id prog in
                Hashtbl.set t.static_visited ~key ~data:sid;
                let total_bytes = Layout.bytes elem_layout in
                let buf = read_padded_bytes ~src:addr ~bytes:total_bytes in
                let relocs = Array.create ~len:(Bytes.length buf / 8) None in
                let ptr_bitmap = Layout.ptr_bitmap elem_layout in
                init_ptr_relocs_static
                  ~src:addr
                  ~bitmap:ptr_bitmap
                  ~relocs
                  ~word_off:0;
                let%bind () =
                  patch_exn_tags_in_bytes
                    ~ty:elem_ty
                    ~layout:elem_layout
                    ~src:addr
                    ~dst_bytes:buf
                    ~dst_offset:0
                in
                let%map () =
                  emit_static_inline
                    ~ty:elem_ty
                    ~layout:elem_layout
                    ~src:addr
                    ~relocs
                    ~byte_off:0
                in
                Prog_ctx.define_static_scanned
                  prog
                  sid
                  ~words:(build_static_words ~buf ~relocs)
                  ~ptr_bitmap;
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
                let payload = Runtime_objects.exn_payload addr in
                let payload_bytes = Layout.bytes desc.payload_layout in
                let buf = read_padded_bytes ~src:payload ~bytes:payload_bytes in
                let relocs = Array.create ~len:(Bytes.length buf / 8) None in
                let payload_bm = Layout.ptr_bitmap desc.payload_layout in
                init_ptr_relocs_static
                  ~src:payload
                  ~bitmap:payload_bm
                  ~relocs
                  ~word_off:0;
                let%map () =
                  Array.foldi desc.arg_tys ~init:(Ok ()) ~f:(fun i acc arg_ty ->
                    let%bind () = acc in
                    let place = Layout.place desc.payload_layout [ Field i ] in
                    let arg_src = Addr.add payload place.offset in
                    let%bind () =
                      patch_exn_tags_in_bytes
                        ~ty:arg_ty
                        ~layout:place.layout
                        ~src:arg_src
                        ~dst_bytes:buf
                        ~dst_offset:place.offset
                    in
                    emit_static_inline
                      ~ty:arg_ty
                      ~layout:place.layout
                      ~src:arg_src
                      ~relocs
                      ~byte_off:place.offset)
                in
                let words =
                  Array.append
                    [| Static_data.Word.Int64 core_exn_id |]
                    (build_static_words ~buf ~relocs)
                in
                Prog_ctx.define_static_scanned
                  prog
                  sid
                  ~words
                  ~ptr_bitmap:(Bitmap.shift payload_bm ~words:1);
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
             let%bind info = resolve_package_info ~state ~rt_types ~addr psig in
             let pkg_layout = info.layout in
             let sid = Prog_ctx.reserve_static_id prog in
             Hashtbl.set t.static_visited ~key ~data:sid;
             let total_bytes = Layout.bytes pkg_layout in
             let buf = read_padded_bytes ~src:addr ~bytes:total_bytes in
             let relocs = Array.create ~len:(Bytes.length buf / 8) None in
             let ptr_bitmap = Layout.ptr_bitmap pkg_layout in
             init_ptr_relocs_static
               ~src:addr
               ~bitmap:ptr_bitmap
               ~relocs
               ~word_off:0;
             Array.iter info.slots ~f:(function
               | Exn { place } ->
                 let eval_exn_id =
                   Int64_u.to_int (Memory.load_64 (Addr.add addr place.offset))
                 in
                 let core_exn_id = lift_exn_id prog state eval_exn_id in
                 write_i64_le buf place.offset core_exn_id
               | Val _
               | Unsized_val_inline _
               | Unsized_val_ptr _
               | Mut_ptr _
               | Mut_inline _ -> ());
             let%map () =
               Array.fold info.slots ~init:(Ok ()) ~f:(fun acc slot ->
                 let%bind () = acc in
                 match slot with
                 | Val { place; ty = slot_ty } ->
                   let slot_src = Addr.add addr place.offset in
                   let%bind () =
                     patch_exn_tags_in_bytes
                       ~ty:slot_ty
                       ~layout:place.layout
                       ~src:slot_src
                       ~dst_bytes:buf
                       ~dst_offset:place.offset
                   in
                   emit_static_inline
                     ~ty:slot_ty
                     ~layout:place.layout
                     ~src:slot_src
                     ~relocs
                     ~byte_off:place.offset
                 | Unsized_val_inline
                     { ptr_place; trail_place; trail_addr_offset; ty = slot_ty }
                   ->
                   assert (ptr_place.offset % 8 = 0);
                   relocs.(ptr_place.offset / 8)
                   <- Some
                        (if trail_addr_offset = 0
                         then Static_data.Word.Static_addr sid
                         else
                           Static_data.Word.Reloc
                             { static_id = sid; offset = trail_addr_offset });
                   let trail_src = Addr.add addr trail_place.offset in
                   let%bind () =
                     patch_exn_tags_in_bytes
                       ~ty:slot_ty
                       ~layout:trail_place.layout
                       ~src:trail_src
                       ~dst_bytes:buf
                       ~dst_offset:trail_place.offset
                   in
                   emit_static_inline
                     ~ty:slot_ty
                     ~layout:trail_place.layout
                     ~src:trail_src
                     ~relocs
                     ~byte_off:trail_place.offset
                 | Mut_ptr _ | Mut_inline _ ->
                   Or_error.error_string
                     "Persistent_lift: mutable slot in static package"
                 | Unsized_val_ptr _ ->
                   Or_error.error_string
                     "Persistent_lift: repacked unsized slot in static package"
                 | Exn _ -> Ok ())
             in
             Prog_ctx.define_static_scanned
               prog
               sid
               ~words:(build_static_words ~buf ~relocs)
               ~ptr_bitmap;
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
           | Some (External { symbol; kind = Js _; _ }) ->
             Or_error.error_s
               [%message
                 "Cannot compile JS external to native code" (symbol : string)]
           | Some (External { symbol; kind = C { signature; _ }; applied; _ })
             ->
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
        | Bytes | Inline_bitmap | Desc_fixed ->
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
              let env = Runtime_objects.closure_env addr in
              let env_bytes = Layout.bytes fn.env_layout in
              let buf = read_padded_bytes ~src:env ~bytes:env_bytes in
              let relocs = Array.create ~len:(Bytes.length buf / 8) None in
              let env_bm = Layout.ptr_bitmap fn.env_layout in
              init_ptr_relocs_static ~src:env ~bitmap:env_bm ~relocs ~word_off:0;
              let%bind () =
                patch_env_exn_tags_in_bytes fn ~env ~dst_bytes:buf ~dst_offset:0
              in
              let%map () = emit_static_env_fields fn ~env ~relocs ~byte_off:0 in
              let words =
                Array.append
                  [| Static_data.Word.Fn_addr info.apply_ids.(0) |]
                  (build_static_words ~buf ~relocs)
              in
              Prog_ctx.define_static_scanned
                prog
                sid
                ~words
                ~ptr_bitmap:(Bitmap.shift env_bm ~words:1);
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
              let payload = Runtime_objects.Partial_desc.payload addr in
              let payload_bytes = desc.payload_layout.bytes in
              let buf = read_padded_bytes ~src:payload ~bytes:payload_bytes in
              let relocs = Array.create ~len:(Bytes.length buf / 8) None in
              let payload_bm = desc.payload_layout.ptr_bitmap in
              init_ptr_relocs_static
                ~src:payload
                ~bitmap:payload_bm
                ~relocs
                ~word_off:0;
              let env = Addr.add payload desc.env_slot.offset in
              let%bind () =
                patch_env_exn_tags_in_bytes
                  fn
                  ~env
                  ~dst_bytes:buf
                  ~dst_offset:desc.env_slot.offset
              in
              let%bind () =
                emit_static_env_fields
                  fn
                  ~env
                  ~relocs
                  ~byte_off:desc.env_slot.offset
              in
              let%map () =
                Array.foldi desc.arg_slots ~init:(Ok ()) ~f:(fun i acc slot ->
                  let%bind () = acc in
                  let arg_src = Addr.add payload slot.offset in
                  let%bind () =
                    patch_exn_tags_in_bytes
                      ~ty:fn.param_tys.(i)
                      ~layout:slot.layout
                      ~src:arg_src
                      ~dst_bytes:buf
                      ~dst_offset:slot.offset
                  in
                  emit_static_inline
                    ~ty:fn.param_tys.(i)
                    ~layout:slot.layout
                    ~src:arg_src
                    ~relocs
                    ~byte_off:slot.offset)
              in
              let words =
                Array.append
                  [| Static_data.Word.Fn_addr
                       info.apply_ids.(desc.applied_count)
                  |]
                  (build_static_words ~buf ~relocs)
              in
              Prog_ctx.define_static_scanned
                prog
                sid
                ~words
                ~ptr_bitmap:(Bitmap.shift payload_bm ~words:1);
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
              let payload = Addr.add addr 8 in
              let payload_bytes = desc.payload_layout.bytes in
              let buf = read_padded_bytes ~src:payload ~bytes:payload_bytes in
              let relocs = Array.create ~len:(Bytes.length buf / 8) None in
              let payload_bm = desc.payload_layout.ptr_bitmap in
              init_ptr_relocs_static
                ~src:payload
                ~bitmap:payload_bm
                ~relocs
                ~word_off:0;
              let%map () =
                Array.foldi desc.arg_slots ~init:(Ok ()) ~f:(fun i acc slot ->
                  let%bind () = acc in
                  let arg_src = Addr.add payload slot.offset in
                  let%bind () =
                    patch_exn_tags_in_bytes
                      ~ty:applied_tys.(i)
                      ~layout:slot.layout
                      ~src:arg_src
                      ~dst_bytes:buf
                      ~dst_offset:slot.offset
                  in
                  emit_static_inline
                    ~ty:applied_tys.(i)
                    ~layout:slot.layout
                    ~src:arg_src
                    ~relocs
                    ~byte_off:slot.offset)
              in
              let words =
                Array.append
                  [| Static_data.Word.Fn_addr apply_ids.(k) |]
                  (build_static_words ~buf ~relocs)
              in
              Prog_ctx.define_static_scanned
                prog
                sid
                ~words
                ~ptr_bitmap:(Bitmap.shift payload_bm ~words:1);
              sid)
        | Ptr_only | Desc_array | Free ->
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
        let buf = Bytes.make frame.bytes '\000' in
        let relocs = Array.create ~len:(frame.bytes / 8) None in
        let%map () =
          Array.foldi applied_arr ~init:(Ok ()) ~f:(fun i acc snap ->
            let%bind () = acc in
            let slot = arg_slots.(i) in
            let len = Bytes.length snap.bytes in
            if len > 0
            then
              Bytes.blit
                ~src:snap.bytes
                ~src_pos:0
                ~dst:buf
                ~dst_pos:slot.offset
                ~len;
            Runtime_state.with_snapshot state snap ~f:(fun ~addr ->
              let slot_bm = Layout.ptr_bitmap slot.layout in
              if not (Bitmap.is_empty slot_bm)
              then (
                assert (slot.offset % 8 = 0);
                init_ptr_relocs_static
                  ~src:addr
                  ~bitmap:slot_bm
                  ~relocs
                  ~word_off:(slot.offset / 8));
              let%bind () =
                patch_exn_tags_in_bytes
                  ~ty:arg_tys.(i)
                  ~layout:slot.layout
                  ~src:addr
                  ~dst_bytes:buf
                  ~dst_offset:slot.offset
              in
              emit_static_inline
                ~ty:arg_tys.(i)
                ~layout:slot.layout
                ~src:addr
                ~relocs
                ~byte_off:slot.offset))
        in
        let words =
          Array.append
            [| Static_data.Word.Fn_addr apply_fn_id |]
            (build_static_words ~buf ~relocs)
        in
        Prog_ctx.define_static_scanned
          prog
          sid
          ~words
          ~ptr_bitmap:(Bitmap.shift frame.ptr_bitmap ~words:1);
        sid
      and emit_static_env_fields (fn : Compiled.Fn.t) ~env ~relocs ~byte_off =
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
                ~src:(Addr.add env place.offset)
                ~relocs
                ~byte_off:(byte_off + place.offset)))
      and emit_static_inline ~ty ~layout ~src ~relocs ~byte_off
        : unit Or_error.t
        =
        if not (Layout.has_ptrs layout)
        then Ok ()
        else (
          let ty = Type_layout_util.expand_ty rt_types ty in
          let emit_static_leaf () =
            assert (byte_off % 8 = 0);
            let addr = Memory.load_addr src in
            if Addr.is_non_pointer addr
            then Ok ()
            else (
              let%map sid = emit_static_ptr_val ~ty ~addr in
              relocs.(byte_off / 8) <- Some (Static_data.Word.Static_addr sid))
          in
          match ty with
          | TArrow _ | TPackage _ | TImplicit _ -> emit_static_leaf ()
          | TCoroutine _ | TFrame _ ->
            let%bind parts = frame_parts rt_types ~ty ~layout ~src in
            List.fold parts ~init:(Ok ()) ~f:(fun acc (ty, place) ->
              let%bind () = acc in
              emit_static_inline
                ~ty
                ~layout:place.layout
                ~src:(Addr.add src place.offset)
                ~relocs
                ~byte_off:(byte_off + place.offset))
          | TTuple elem_tys ->
            List.foldi elem_tys ~init:(Ok ()) ~f:(fun i acc elem_ty ->
              let%bind () = acc in
              let place = Layout.place layout [ Field i ] in
              emit_static_inline
                ~ty:elem_ty
                ~layout:place.layout
                ~src:(Addr.add src place.offset)
                ~relocs
                ~byte_off:(byte_off + place.offset))
          | TRecord { row; _ } ->
            let entries = Mono_type.Subst.sorted_concrete_row_entries row in
            List.foldi entries ~init:(Ok ()) ~f:(fun i acc (_, field_ty) ->
              let%bind () = acc in
              let place = Layout.place layout [ Field i ] in
              emit_static_inline
                ~ty:field_ty
                ~layout:place.layout
                ~src:(Addr.add src place.offset)
                ~relocs
                ~byte_off:(byte_off + place.offset))
          | TVariant { row; _ } ->
            let entries = Mono_type.Subst.sorted_concrete_row_entries row in
            let disc = Layout.discriminant layout |> Option.value_exn in
            let case = Layout_mem.read_discriminant disc ~src in
            let _, payload_ty = List.nth_exn entries case in
            let place = Layout.place layout [ Case case; Field 0 ] in
            emit_static_inline
              ~ty:payload_ty
              ~layout:place.layout
              ~src:(Addr.add src place.offset)
              ~relocs
              ~byte_off:(byte_off + place.offset)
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
                           ~src:(Addr.add src place.offset)
                           ~relocs
                           ~byte_off:(byte_off + place.offset))
                   | Variant ctors ->
                     let disc =
                       Layout.discriminant layout |> Option.value_exn
                     in
                     let case = Layout_mem.read_discriminant disc ~src in
                     let ctor = List.nth_exn ctors case in
                     List.foldi ctor.args ~init:(Ok ()) ~f:(fun j acc arg_ty ->
                       let%bind () = acc in
                       let place = Layout.place layout [ Case case; Field j ] in
                       emit_static_inline
                         ~ty:(subst arg_ty)
                         ~layout:place.layout
                         ~src:(Addr.add src place.offset)
                         ~relocs
                         ~byte_off:(byte_off + place.offset))
                   | Alias _ | Abstract | Abstract_unsized -> Ok ())))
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
      let emit_dyn_node ~node_key ?alias_key f : Fn_id.t Or_error.t =
        let node_idx = t.next_dyn_node_id in
        t.next_dyn_node_id <- node_idx + 1;
        let g_node =
          Prog_ctx.add_global
            prog
            ~name:(sprintf "persistent_node_%d" node_idx)
            ~bytes:8
            ~align:8
            ~ptr_bitmap:(Bitmap.single 0)
            ~mutable_:true
        in
        let ensure_fn = Prog_ctx.reserve_fn_id prog in
        let prev_alias = Option.bind alias_key ~f:(Hashtbl.find t.dyn_nodes) in
        Hashtbl.set t.dyn_nodes ~key:node_key ~data:(g_node, ensure_fn);
        Option.iter alias_key ~f:(fun key ->
          Hashtbl.set t.dyn_nodes ~key ~data:(g_node, ensure_fn));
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
        let node_slot = Builder.emit_val nb (Ptr Raw) (Global_addr g_node) in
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
        match f nb ~node_slot with
        | Ok () ->
          let res = Builder.load nb ~ptr:node_slot ~offset:0 (Ptr Gc) in
          Builder.terminate nb (Return (Some res));
          Prog_ctx.define_fn prog (Builder.finalize nb ~entry:entry_bb);
          Ok ensure_fn
        | Error _ as err ->
          Hashtbl.remove t.dyn_nodes node_key;
          Option.iter alias_key ~f:(fun key ->
            match prev_alias with
            | Some data -> Hashtbl.set t.dyn_nodes ~key ~data
            | None -> Hashtbl.remove t.dyn_nodes key);
          err
      in
      let with_dyn_node ~node_key f : Fn_id.t Or_error.t =
        match Hashtbl.find t.dyn_nodes node_key with
        | Some (_g_node, ensure_fn) -> Ok ensure_fn
        | None -> emit_dyn_node ~node_key f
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
      let rec emit_dyn_ptr_val b ~ty ~layout ~src : Vreg.t Or_error.t =
        let addr = Memory.load_addr src in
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
                  ~src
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
          | TPackage _, Some start -> emit_block_ref b ~start ~addr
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
        let base = call_node b ensure_fn in
        let offset =
          Addr.diff addr (Type_layout_util.addr_of_nativeint start)
        in
        if offset = 0 then base else Builder.ptr_add_const b Gc base offset
      and ensure_block ~start_key : Fn_id.t Or_error.t =
        let start = Type_layout_util.addr_of_nativeint start_key in
        let node_key : Dyn_node_key.t = Block start_key in
        let%bind block_state =
          match Hashtbl.find t.blocks start_key with
          | Some block_state -> Ok block_state
          | None ->
            Or_error.error_string "Persistent_lift: heap block not collected"
        in
        let pending, pending_exn_tags = Block_state.peek_pending block_state in
        match Hashtbl.find t.dyn_nodes node_key with
        | Some (_, prev_ensure_fn) ->
          if List.is_empty pending && List.is_empty pending_exn_tags
          then Ok prev_ensure_fn
          else (
            let%bind snapshot =
              match block_state.snapshot with
              | Some snapshot -> Ok snapshot
              | None ->
                Or_error.error_string
                  "Persistent_lift: missing first-lift snapshot for persisted \
                   block"
            in
            let check_word_unchanged ~what ~byte_off =
              if byte_off < 0 || byte_off + 8 > Bytes.length snapshot
              then
                Or_error.error_s
                  [%message
                    "Persistent_lift: newly discovered word outside persisted \
                     block"
                      (what : string)
                      (byte_off : int)
                      ~block_bytes:(Bytes.length snapshot : int)]
              else (
                let snap_word = read_bytes_i64_le snapshot byte_off in
                let curr_word =
                  Int64_u.to_int64 (Memory.load_64 (Addr.add start byte_off))
                in
                if Int64.equal snap_word curr_word
                then Ok ()
                else
                  Or_error.error_s
                    [%message
                      "Persistent_lift: persisted block was mutated at compile \
                       time after its first lift"
                        (what : string)
                        (byte_off : int)])
            in
            let%bind () =
              List.fold_result pending ~init:() ~f:(fun () (word, _leaf) ->
                check_word_unchanged ~what:"pointer word" ~byte_off:(word * 8))
            in
            let%bind () =
              List.fold_result pending_exn_tags ~init:() ~f:(fun () byte_off ->
                check_word_unchanged ~what:"exn_tag word" ~byte_off)
            in
            let has_live_ptr_leaf =
              List.exists pending ~f:(fun (word, _leaf) ->
                not
                  (Addr.is_non_pointer
                     (Memory.load_addr (Addr.add start (word * 8)))))
            in
            if (not has_live_ptr_leaf) && List.is_empty pending_exn_tags
            then (
              block_state.pending_leaves <- [];
              Ok prev_ensure_fn)
            else (
              let saved_leaves = block_state.pending_leaves in
              let saved_exn_tags = block_state.pending_exn_tags in
              let saved_gen = block_state.generation in
              let gen = saved_gen + 1 in
              block_state.pending_leaves <- [];
              block_state.pending_exn_tags <- [];
              block_state.generation <- gen;
              let ext_key : Dyn_node_key.t = Block_ext (start_key, gen) in
              match
                emit_dyn_node
                  ~node_key:ext_key
                  ~alias_key:node_key
                  (fun nb ~node_slot ->
                     let blk = call_node nb prev_ensure_fn in
                     (* Published before filling leaves so cycles back to this
                        block terminate on the extension node. *)
                     Builder.store
                       nb
                       ~ptr:node_slot
                       ~offset:0
                       ~value:blk
                       (Ptr Gc);
                     let blk_raw = Builder.as_raw nb blk in
                     List.iter pending_exn_tags ~f:(fun byte_off ->
                       let eval_exn_id =
                         Int64_u.to_int
                           (Memory.load_64 (Addr.add start byte_off))
                       in
                       let core_exn_id = lift_exn_id prog state eval_exn_id in
                       Builder.store
                         nb
                         ~ptr:blk_raw
                         ~offset:byte_off
                         ~value:(Builder.const_i64 nb core_exn_id)
                         I64);
                     fill_block_leaves nb ~start_key ~blk_raw pending)
              with
              | Ok _ as ok -> ok
              | Error _ as err ->
                block_state.pending_leaves <- saved_leaves;
                block_state.pending_exn_tags <- saved_exn_tags;
                block_state.generation <- saved_gen;
                err))
        | None ->
          let hdr = Header.load start in
          let patch_recorded_exn_tags ~raw ~raw_base_offset =
            List.iter pending_exn_tags ~f:(fun byte_off ->
              let eval_exn_id =
                Int64_u.to_int (Memory.load_64 (Addr.add start byte_off))
              in
              let core_exn_id = lift_exn_id prog state eval_exn_id in
              write_i64_le raw (byte_off - raw_base_offset) core_exn_id)
          in
          let emit_base ~snapshot f =
            let saved_leaves = block_state.pending_leaves in
            let saved_exn_tags = block_state.pending_exn_tags in
            let saved_snapshot = block_state.snapshot in
            block_state.pending_leaves <- [];
            block_state.pending_exn_tags <- [];
            block_state.snapshot <- Some snapshot;
            match emit_dyn_node ~node_key f with
            | Ok _ as ok -> ok
            | Error _ as err ->
              block_state.pending_leaves <- saved_leaves;
              block_state.pending_exn_tags <- saved_exn_tags;
              block_state.snapshot <- saved_snapshot;
              err
          in
          let alloc_fixed_block
            ~bytes
            ~ptr_bitmap
            ~header_v
            ~snapshot
            nb
            ~node_slot
            =
            let blk =
              Builder.emit_val nb (Ptr Gc) (Gc_alloc { header = header_v })
            in
            let blk_raw = Builder.as_raw nb blk in
            if bytes > 0
            then (
              let raw = Bytes.copy snapshot in
              sanitize_ptr_words_in_bytes
                ~src:start
                ~bitmap:ptr_bitmap
                ~dst_bytes:raw
                ~dst_byte_off:0;
              patch_recorded_exn_tags ~raw ~raw_base_offset:0;
              emit_bytes nb ~bytes:raw ~dst:blk_raw);
            (* Published before its leaves, as [ensure_dyn_node]. *)
            Builder.store nb ~ptr:node_slot ~offset:0 ~value:blk (Ptr Gc);
            fill_block_leaves nb ~start_key ~blk_raw pending
          in
          (match Header.kind hdr with
           | Bytes ->
             let length = Header.length hdr in
             let snapshot = Layout_mem.read_bytes start ~len:length in
             let header_i64 =
               Int64_u.to_int64
                 (Header.to_int64 (Header.bytes ~length Unmarked))
             in
             emit_base ~snapshot (fun nb ~node_slot ->
               alloc_fixed_block
                 ~bytes:length
                 ~ptr_bitmap:Bitmap.empty
                 ~header_v:(Builder.const_i64 nb header_i64)
                 ~snapshot
                 nb
                 ~node_slot)
           | Ptr_only ->
             let size_words = Header.size_words hdr in
             let bytes = size_words * 8 in
             let snapshot = Layout_mem.read_bytes start ~len:bytes in
             let header_i64 =
               Int64_u.to_int64
                 (Header.to_int64 (Header.ptr_only ~size_words Unmarked))
             in
             emit_base ~snapshot (fun nb ~node_slot ->
               alloc_fixed_block
                 ~bytes
                 ~ptr_bitmap:(Bitmap.all_ones size_words)
                 ~header_v:(Builder.const_i64 nb header_i64)
                 ~snapshot
                 nb
                 ~node_slot)
           | Inline_bitmap ->
             let size_words = Header.size_words hdr in
             let bytes = size_words * 8 in
             let snapshot = Layout_mem.read_bytes start ~len:bytes in
             let bm =
               Bitmap.of_words
                 [| Int64_u.to_int64 (Header.inline_bitmap_bits hdr) |]
             in
             let header_i64 =
               Int64_u.to_int64
                 (Header.to_int64 (Header.with_color hdr Unmarked))
             in
             emit_base ~snapshot (fun nb ~node_slot ->
               alloc_fixed_block
                 ~bytes
                 ~ptr_bitmap:bm
                 ~header_v:(Builder.const_i64 nb header_i64)
                 ~snapshot
                 nb
                 ~node_slot)
           | Desc_fixed ->
             let size_words, bm =
               read_type_desc_from_memory (Header.desc_addr hdr)
             in
             let bytes = size_words * 8 in
             let snapshot = Layout_mem.read_bytes start ~len:bytes in
             emit_base ~snapshot (fun nb ~node_slot ->
               let header_v = emit_fixed_header prog nb ~bytes ~ptr_bitmap:bm in
               alloc_fixed_block
                 ~bytes
                 ~ptr_bitmap:bm
                 ~header_v
                 ~snapshot
                 nb
                 ~node_slot)
           | Desc_array ->
             let elem_bytes, elem_bitmap =
               read_array_desc_from_memory (Header.desc_addr hdr)
             in
             let capacity = Int64_u.to_int (Memory.load_64 start) in
             let total_elem_bytes = capacity * elem_bytes in
             let snapshot =
               Layout_mem.read_bytes start ~len:(8 + total_elem_bytes)
             in
             let desc_sid =
               Prog_ctx.intern_array_desc prog ~elem_bytes ~elem_bitmap
             in
             emit_base ~snapshot (fun nb ~node_slot ->
               let desc_v =
                 Builder.emit_val nb (Ptr Raw) (Static_addr desc_sid)
               in
               let blk =
                 Builder.emit_val
                   nb
                   (Ptr Gc)
                   (Gc_alloc_array
                      { desc = desc_v
                      ; capacity = Builder.const_int nb capacity
                      })
               in
               let blk_raw = Builder.as_raw nb blk in
               if capacity > 0 && elem_bytes > 0
               then (
                 let elem_src = Addr.add start 8 in
                 let raw = Bytes.sub snapshot ~pos:8 ~len:total_elem_bytes in
                 for i = 0 to capacity - 1 do
                   let off = i * elem_bytes in
                   sanitize_ptr_words_in_bytes
                     ~src:(Addr.add elem_src off)
                     ~bitmap:elem_bitmap
                     ~dst_bytes:raw
                     ~dst_byte_off:off
                 done;
                 patch_recorded_exn_tags ~raw ~raw_base_offset:8;
                 emit_bytes
                   nb
                   ~bytes:raw
                   ~dst:(Builder.ptr_add_const nb Raw blk_raw 8));
               Builder.store nb ~ptr:node_slot ~offset:0 ~value:blk (Ptr Gc);
               fill_block_leaves nb ~start_key ~blk_raw pending)
           | (Free | Handle) as kind ->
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
                emit_dyn_ptr_val nb ~ty ~layout ~src:at
              | Array_buffer ->
                (match heap_block_start addr with
                 | Some start -> emit_block_ref nb ~start ~addr
                 | None ->
                   Or_error.error_string
                     "Persistent_lift: array buffer outside the heap")
              | Block_ptr ->
                (match heap_block_start addr with
                 | Some start -> emit_block_ref nb ~start ~addr
                 | None ->
                   Or_error.error_string
                     "Persistent_lift: block pointer outside the heap")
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
                let%bind elem_ty, elem_layout =
                  resolve_cell_ty_and_layout ~state ~rt_types ~addr elem_ty
                in
                let elem_bytes = Layout.bytes elem_layout in
                let elem_bm = Layout.ptr_bitmap elem_layout in
                with_dyn_node ~node_key (fun nb ~node_slot ->
                  let hdr = emit_layout_header prog nb elem_layout in
                  let blk =
                    Builder.emit_val nb (Ptr Gc) (Gc_alloc { header = hdr })
                  in
                  let blk_raw = Builder.as_raw nb blk in
                  let%bind () =
                    if elem_bytes > 0
                    then (
                      let raw = Layout_mem.read_bytes addr ~len:elem_bytes in
                      sanitize_ptr_words_in_bytes
                        ~src:addr
                        ~bitmap:elem_bm
                        ~dst_bytes:raw
                        ~dst_byte_off:0;
                      let%map () =
                        patch_exn_tags_in_bytes
                          ~ty:elem_ty
                          ~layout:elem_layout
                          ~src:addr
                          ~dst_bytes:raw
                          ~dst_offset:0
                      in
                      emit_bytes nb ~bytes:raw ~dst:blk_raw)
                    else Ok ()
                  in
                  (* Publish into the global root before populating children so
                     GC tracing and cyclic self-references see a valid block. *)
                  Builder.store nb ~ptr:node_slot ~offset:0 ~value:blk (Ptr Gc);
                  if Layout.has_ptrs elem_layout
                  then
                    emit_dyn_inline_ptrs
                      nb
                      ~ty:elem_ty
                      ~layout:elem_layout
                      ~src:addr
                      ~dst:blk_raw
                  else Ok ())
              | Some Exn, [] ->
                let eval_exn_id = Runtime_objects.exn_id addr in
                let desc =
                  Runtime_objects.Exn_table.find
                    (Runtime_state.exn_table state)
                    eval_exn_id
                in
                let core_exn_id = lift_exn_id prog state eval_exn_id in
                let payload = Runtime_objects.exn_payload addr in
                let payload_bytes = Layout.bytes desc.payload_layout in
                let payload_words = round_up_word payload_bytes / 8 in
                let payload_bm = Layout.ptr_bitmap desc.payload_layout in
                with_dyn_node ~node_key (fun nb ~node_slot ->
                  let hdr =
                    emit_fixed_header
                      prog
                      nb
                      ~bytes:((1 + payload_words) * 8)
                      ~ptr_bitmap:(Bitmap.shift payload_bm ~words:1)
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
                  let dst_payload = Builder.ptr_add_const nb Raw blk_raw 8 in
                  let%bind () =
                    if payload_bytes > 0
                    then (
                      let raw =
                        Layout_mem.read_bytes payload ~len:payload_bytes
                      in
                      sanitize_ptr_words_in_bytes
                        ~src:payload
                        ~bitmap:payload_bm
                        ~dst_bytes:raw
                        ~dst_byte_off:0;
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
                              ~src:(Addr.add payload place.offset)
                              ~dst_bytes:raw
                              ~dst_offset:place.offset)
                      in
                      emit_bytes nb ~bytes:raw ~dst:dst_payload)
                    else Ok ()
                  in
                  Builder.store nb ~ptr:node_slot ~offset:0 ~value:blk (Ptr Gc);
                  Array.foldi desc.arg_tys ~init:(Ok ()) ~f:(fun i acc arg_ty ->
                    let%bind () = acc in
                    let place = Layout.place desc.payload_layout [ Field i ] in
                    emit_dyn_inline_ptrs
                      nb
                      ~ty:arg_ty
                      ~layout:place.layout
                      ~src:(Addr.add payload place.offset)
                      ~dst:
                        (Builder.ptr_add_const nb Raw dst_payload place.offset)))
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
           | TPackage _ ->
             (* Every non-empty heap package lifts through [ensure_block] (via
                [emit_dyn_ptr_val]), and empty zero-size packages satisfy
                [is_pure_static_graph] and lift statically. *)
             Or_error.error_string
               "Persistent_lift: unreachable dynamic TPackage in \
                ensure_dyn_node"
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
        | Bytes | Inline_bitmap | Desc_fixed ->
          let tag = Runtime_objects.closure_tag addr in
          if tag >= 0
          then (
            let fn_id = Compiled.Fn_id.of_int tag in
            let fn = Eval_lower.fn t.eval_lower fn_id in
            let info = Hashtbl.find_exn prog.eval_fn_map fn_id in
            let env = Runtime_objects.closure_env addr in
            let env_bytes = Layout.bytes fn.env_layout in
            let env_words = round_up_word env_bytes / 8 in
            let env_bm = Layout.ptr_bitmap fn.env_layout in
            with_dyn_node ~node_key (fun nb ~node_slot ->
              let hdr =
                emit_fixed_header
                  prog
                  nb
                  ~bytes:((1 + env_words) * 8)
                  ~ptr_bitmap:(Bitmap.shift env_bm ~words:1)
              in
              let blk =
                Builder.emit_val nb (Ptr Gc) (Gc_alloc { header = hdr })
              in
              let blk_raw = Builder.as_raw nb blk in
              let fn_ptr =
                Builder.emit_val nb (Ptr Raw) (Fn_addr info.apply_ids.(0))
              in
              Builder.store nb ~ptr:blk_raw ~offset:0 ~value:fn_ptr (Ptr Raw);
              let dst_env = Builder.ptr_add_const nb Raw blk_raw 8 in
              let%bind () =
                if env_bytes > 0
                then (
                  let raw = Layout_mem.read_bytes env ~len:env_bytes in
                  sanitize_ptr_words_in_bytes
                    ~src:env
                    ~bitmap:env_bm
                    ~dst_bytes:raw
                    ~dst_byte_off:0;
                  let%map () =
                    patch_env_exn_tags_in_bytes
                      fn
                      ~env
                      ~dst_bytes:raw
                      ~dst_offset:0
                  in
                  emit_bytes nb ~bytes:raw ~dst:dst_env)
                else Ok ()
              in
              Builder.store nb ~ptr:node_slot ~offset:0 ~value:blk (Ptr Gc);
              emit_dyn_env_fields nb fn ~env ~dst:dst_env))
          else (
            match
              Runtime_objects.Partial_table.find_entry
                (Runtime_state.partial_table state)
                (-(tag + 1))
            with
            | Fn desc ->
              let fn = Eval_lower.fn t.eval_lower desc.fn_id in
              let info = Hashtbl.find_exn prog.eval_fn_map desc.fn_id in
              let payload = Runtime_objects.Partial_desc.payload addr in
              let payload_bytes = desc.payload_layout.bytes in
              let payload_words = Frame_layout.size_words desc.payload_layout in
              let payload_bm = desc.payload_layout.ptr_bitmap in
              with_dyn_node ~node_key (fun nb ~node_slot ->
                let hdr =
                  emit_fixed_header
                    prog
                    nb
                    ~bytes:((1 + payload_words) * 8)
                    ~ptr_bitmap:(Bitmap.shift payload_bm ~words:1)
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
                let dst_payload = Builder.ptr_add_const nb Raw blk_raw 8 in
                let env = Addr.add payload desc.env_slot.offset in
                let%bind () =
                  if payload_bytes > 0
                  then (
                    let raw =
                      Layout_mem.read_bytes payload ~len:payload_bytes
                    in
                    sanitize_ptr_words_in_bytes
                      ~src:payload
                      ~bitmap:payload_bm
                      ~dst_bytes:raw
                      ~dst_byte_off:0;
                    let%bind () =
                      patch_env_exn_tags_in_bytes
                        fn
                        ~env
                        ~dst_bytes:raw
                        ~dst_offset:desc.env_slot.offset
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
                            ~src:(Addr.add payload slot.offset)
                            ~dst_bytes:raw
                            ~dst_offset:slot.offset)
                    in
                    emit_bytes nb ~bytes:raw ~dst:dst_payload)
                  else Ok ()
                in
                Builder.store nb ~ptr:node_slot ~offset:0 ~value:blk (Ptr Gc);
                let%bind () =
                  emit_dyn_env_fields
                    nb
                    fn
                    ~env
                    ~dst:
                      (Builder.ptr_add_const
                         nb
                         Raw
                         dst_payload
                         desc.env_slot.offset)
                in
                Array.foldi desc.arg_slots ~init:(Ok ()) ~f:(fun i acc slot ->
                  let%bind () = acc in
                  emit_dyn_inline_ptrs
                    nb
                    ~ty:fn.param_tys.(i)
                    ~layout:slot.layout
                    ~src:(Addr.add payload slot.offset)
                    ~dst:(Builder.ptr_add_const nb Raw dst_payload slot.offset)))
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
              let payload = Addr.add addr 8 in
              let payload_bytes = desc.payload_layout.bytes in
              let payload_words = Frame_layout.size_words desc.payload_layout in
              let payload_bm = desc.payload_layout.ptr_bitmap in
              with_dyn_node ~node_key (fun nb ~node_slot ->
                let hdr =
                  emit_fixed_header
                    prog
                    nb
                    ~bytes:((1 + payload_words) * 8)
                    ~ptr_bitmap:(Bitmap.shift payload_bm ~words:1)
                in
                let blk =
                  Builder.emit_val nb (Ptr Gc) (Gc_alloc { header = hdr })
                in
                let blk_raw = Builder.as_raw nb blk in
                let fn_ptr =
                  Builder.emit_val nb (Ptr Raw) (Fn_addr apply_ids.(k))
                in
                Builder.store nb ~ptr:blk_raw ~offset:0 ~value:fn_ptr (Ptr Raw);
                let dst_payload = Builder.ptr_add_const nb Raw blk_raw 8 in
                let%bind () =
                  if payload_bytes > 0
                  then (
                    let raw =
                      Layout_mem.read_bytes payload ~len:payload_bytes
                    in
                    sanitize_ptr_words_in_bytes
                      ~src:payload
                      ~bitmap:payload_bm
                      ~dst_bytes:raw
                      ~dst_byte_off:0;
                    let%map () =
                      Array.foldi
                        desc.arg_slots
                        ~init:(Ok ())
                        ~f:(fun i acc slot ->
                          let%bind () = acc in
                          patch_exn_tags_in_bytes
                            ~ty:applied_tys.(i)
                            ~layout:slot.layout
                            ~src:(Addr.add payload slot.offset)
                            ~dst_bytes:raw
                            ~dst_offset:slot.offset)
                    in
                    emit_bytes nb ~bytes:raw ~dst:dst_payload)
                  else Ok ()
                in
                Builder.store nb ~ptr:node_slot ~offset:0 ~value:blk (Ptr Gc);
                Array.foldi desc.arg_slots ~init:(Ok ()) ~f:(fun i acc slot ->
                  let%bind () = acc in
                  emit_dyn_inline_ptrs
                    nb
                    ~ty:applied_tys.(i)
                    ~layout:slot.layout
                    ~src:(Addr.add payload slot.offset)
                    ~dst:(Builder.ptr_add_const nb Raw dst_payload slot.offset))))
        | Ptr_only | Desc_array | Free ->
          Or_error.error_string "Persistent_lift: unexpected block kind"
      and emit_dyn_env_fields b (fn : Compiled.Fn.t) ~env ~dst =
        Array.foldi fn.env_fields ~init:(Ok ()) ~f:(fun i acc field ->
          let%bind () = acc in
          let place = Layout.place fn.env_layout [ Field i ] in
          emit_dyn_inline_ptrs
            b
            ~ty:(field_ty_of_env_field field)
            ~layout:place.layout
            ~src:(Addr.add env place.offset)
            ~dst:(Builder.ptr_add_const b Raw dst place.offset))
      and emit_dyn_inline b ~ty ~layout ~src ~dst : unit Or_error.t =
        let total_bytes = Layout.bytes layout in
        let%bind () =
          if total_bytes > 0
          then (
            let raw = Layout_mem.read_bytes src ~len:total_bytes in
            sanitize_ptr_words_in_bytes
              ~src
              ~bitmap:(Layout.ptr_bitmap layout)
              ~dst_bytes:raw
              ~dst_byte_off:0;
            let%map () =
              patch_exn_tags_in_bytes
                ~ty
                ~layout
                ~src
                ~dst_bytes:raw
                ~dst_offset:0
            in
            emit_bytes b ~bytes:raw ~dst)
          else Ok ()
        in
        if Layout.has_ptrs layout
        then emit_dyn_inline_ptrs b ~ty ~layout ~src ~dst
        else Ok ()
      and emit_dyn_inline_ptrs b ~ty ~layout ~src ~dst : unit Or_error.t =
        iter_ptr_leaves rt_types ~ty ~layout ~src ~f:(fun ~ty ~layout at ->
          if Addr.is_non_pointer (Memory.load_addr at)
          then Ok ()
          else (
            let%map v = emit_dyn_ptr_val b ~ty ~layout ~src:at in
            Builder.store
              b
              ~ptr:dst
              ~offset:(Addr.diff at src)
              ~value:v
              (Ptr Gc)))
      in
      let dst_raw =
        if Layout.bytes g.layout = 0
        then Builder.null_ptr b Raw
        else Builder.emit_val b (Ptr Raw) (Global_addr data_g)
      in
      Runtime_state.with_snapshot state snap ~f:(fun ~addr ->
        emit_dyn_inline b ~ty:g.ty ~layout:g.layout ~src:addr ~dst:dst_raw))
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
