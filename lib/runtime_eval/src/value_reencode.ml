open! Import
open Or_error.Let_syntax
module Addr = Memory.Addr

module Visited_key = struct
  module T = struct
    type t = Nativeint.t * Mono_type.Key.t
    [@@deriving compare, equal, hash, sexp_of]
  end

  include T
  include Hashable.Make_plain (T)
end

let discriminant_or_error layout ~ty =
  match Layout.discriminant layout with
  | Some disc -> Ok disc
  | None ->
    Or_error.error_s
      [%message
        "Value.reencode: expected union layout"
          ~ty:(Type.to_string_hum ty : string)]
;;

let write_plan_or_error dst_layout ~case ~dst_ty =
  Or_error.try_with (fun () -> Layout.write_plan dst_layout [] ~case)
  |> Or_error.tag_s
       ~tag:
         [%message
           "Value.reencode: cannot construct target case"
             ~dst:(Type.to_string_hum dst_ty : string)
             (case : int)]
;;

let place_or_error layout path ~ty =
  Or_error.try_with (fun () -> Layout.place layout path)
  |> Or_error.tag_s
       ~tag:
         [%message
           "Value.reencode: invalid layout place"
             ~ty:(Type.to_string_hum ty : string)
             (path : Layout.Path.t)]
;;

let reencode
  ~state
  ~runtime_types
  ~src_ty
  ~src_layout
  ~src_s
  ~src_p
  ~dst_ty
  ~dst_layout
  ~dst_s
  ~dst_p
  =
  let resolver = Runtime_types.resolver runtime_types in
  let visited : Nativeint.t Visited_key.Table.t = Visited_key.Table.create () in
  let rec go ~src_ty ~src_layout ~src_s ~src_p ~dst_ty ~dst_layout ~dst_s ~dst_p
    =
    let src_ty = Type_layout_util.expand_ty runtime_types src_ty in
    let dst_ty = Type_layout_util.expand_ty runtime_types dst_ty in
    let src_key = Mono_type.Subst.key_of_concrete_ty src_ty in
    let dst_key = Mono_type.Subst.key_of_concrete_ty dst_ty in
    if Mono_type.Key.equal src_key dst_key
    then (
      Layout_mem.copy src_layout ~src_s ~src_p ~dst_s ~dst_p;
      Ok ())
    else (
      match src_ty, dst_ty with
      | TArrow _, TArrow _ ->
        Or_error.error_s
          [%message
            "Value.reencode: incompatible function types"
              ~src:(Type.to_string_hum src_ty : string)
              ~dst:(Type.to_string_hum dst_ty : string)]
      | TCode _, TCode _ ->
        Layout_mem.copy src_layout ~src_s ~src_p ~dst_s ~dst_p;
        Ok ()
      | TCon (n1, _), TCon (n2, _)
        when String.equal n1 n2
             && (String.equal n1 Type_layout_util.stag_type_name
                 || Set.mem Type_layout_util.ref_type_names n1) ->
        Layout_mem.copy src_layout ~src_s ~src_p ~dst_s ~dst_p;
        Ok ()
      | TTuple src_tys, TTuple dst_tys
        when List.length src_tys = List.length dst_tys ->
        Layout_mem.zero_ptrs dst_p ~count:(Layout.ptr_words dst_layout);
        List.foldi
          (List.zip_exn src_tys dst_tys)
          ~init:(Ok ())
          ~f:(fun i acc (st, dt) ->
            let%bind () = acc in
            let%bind sp = place_or_error src_layout [ Field i ] ~ty:src_ty in
            let%bind dp = place_or_error dst_layout [ Field i ] ~ty:dst_ty in
            go
              ~src_ty:st
              ~src_layout:sp.layout
              ~src_s:(Addr.add src_s sp.scalar_offset)
              ~src_p:(Addr.add src_p (sp.ptr_index * 8))
              ~dst_ty:dt
              ~dst_layout:dp.layout
              ~dst_s:(Addr.add dst_s dp.scalar_offset)
              ~dst_p:(Addr.add dst_p (dp.ptr_index * 8)))
      | TRecord { row = src_row; _ }, TRecord { row = dst_row; _ } ->
        let src_entries = Mono_type.Subst.sorted_concrete_row_entries src_row in
        let dst_entries = Mono_type.Subst.sorted_concrete_row_entries dst_row in
        let src_by_label =
          List.mapi src_entries ~f:(fun i (label, ty) -> label, (i, ty))
          |> String.Map.of_alist_exn
        in
        Layout_mem.zero_ptrs dst_p ~count:(Layout.ptr_words dst_layout);
        List.foldi dst_entries ~init:(Ok ()) ~f:(fun j acc (label, dt) ->
          let%bind () = acc in
          match Map.find src_by_label label with
          | None ->
            Or_error.error_s
              [%message "Value.reencode: missing record field" (label : string)]
          | Some (i, st) ->
            let%bind sp = place_or_error src_layout [ Field i ] ~ty:src_ty in
            let%bind dp = place_or_error dst_layout [ Field j ] ~ty:dst_ty in
            go
              ~src_ty:st
              ~src_layout:sp.layout
              ~src_s:(Addr.add src_s sp.scalar_offset)
              ~src_p:(Addr.add src_p (sp.ptr_index * 8))
              ~dst_ty:dt
              ~dst_layout:dp.layout
              ~dst_s:(Addr.add dst_s dp.scalar_offset)
              ~dst_p:(Addr.add dst_p (dp.ptr_index * 8)))
      | TVariant { row = src_row; _ }, TVariant { row = dst_row; _ } ->
        let src_entries = Mono_type.Subst.sorted_concrete_row_entries src_row in
        let dst_entries = Mono_type.Subst.sorted_concrete_row_entries dst_row in
        let%bind disc = discriminant_or_error src_layout ~ty:src_ty in
        let src_case = Layout_mem.read_discriminant disc ~src_s ~src_p in
        let label, src_payload_ty = List.nth_exn src_entries src_case in
        (match
           List.findi dst_entries ~f:(fun _ (l, _) -> String.equal l label)
         with
         | None ->
           Or_error.error_s
             [%message
               "Value.reencode: variant tag not in target type" (label : string)]
         | Some (dst_case, (_, dst_payload_ty)) ->
           let%bind plan =
             write_plan_or_error dst_layout ~case:dst_case ~dst_ty
           in
           Layout_mem.zero_plan_ptrs plan ~dst_p;
           let%bind sp =
             place_or_error src_layout [ Case src_case; Field 0 ] ~ty:src_ty
           in
           let%bind dp =
             place_or_error dst_layout [ Case dst_case; Field 0 ] ~ty:dst_ty
           in
           let%map () =
             go
               ~src_ty:src_payload_ty
               ~src_layout:sp.layout
               ~src_s:(Addr.add src_s sp.scalar_offset)
               ~src_p:(Addr.add src_p (sp.ptr_index * 8))
               ~dst_ty:dst_payload_ty
               ~dst_layout:dp.layout
               ~dst_s:(Addr.add dst_s dp.scalar_offset)
               ~dst_p:(Addr.add dst_p (dp.ptr_index * 8))
           in
           Layout_mem.write_plan_tag plan ~dst_s ~dst_p)
      | TCon (n1, src_args), TCon (n2, dst_args)
        when String.equal n1 n2
             && (String.equal n1 Runtime_types.ptr_name
                 || String.equal n1 Type.box_name
                 || String.equal n1 Type.array_name) ->
        (match
           ( Type_layout_util.extract_single_ty_arg src_args
           , Type_layout_util.extract_single_ty_arg dst_args )
         with
         | Some src_elem_ty, Some dst_elem_ty ->
           let src_elem_exp =
             Type_layout_util.expand_ty runtime_types src_elem_ty
           in
           let dst_elem_exp =
             Type_layout_util.expand_ty runtime_types dst_elem_ty
           in
           let src_elem_key = Mono_type.Subst.key_of_concrete_ty src_elem_exp in
           let dst_elem_key = Mono_type.Subst.key_of_concrete_ty dst_elem_exp in
           if Mono_type.Key.equal src_elem_key dst_elem_key
           then (
             Memory.store_addr dst_p (Memory.load_addr src_p);
             Ok ())
           else if String.equal n1 Runtime_types.ptr_name
                   || String.equal n1 Type.array_name
           then
             Or_error.error_s
               [%message
                 "Value.reencode: cannot reencode mutable pointer or array \
                  across differing element types"
                   ~src:(Type.to_string_hum src_elem_exp : string)
                   ~dst:(Type.to_string_hum dst_elem_exp : string)]
           else (
             let src_addr = Memory.load_addr src_p in
             let src_word = Type_layout_util.addr_to_nativeint src_addr in
             let visit_key = src_word, dst_elem_key in
             match Hashtbl.find visited visit_key with
             | Some dst_word ->
               Memory.store_addr
                 dst_p
                 (Type_layout_util.addr_of_nativeint dst_word);
               Ok ()
             | None ->
               let%bind src_elem_layout =
                 Type_layout_util.layout_of_ty runtime_types src_elem_exp
               in
               let%bind dst_elem_layout =
                 Type_layout_util.layout_of_ty runtime_types dst_elem_exp
               in
               let rt = Runtime_state.rt state in
               let frame = Rt.shadow_push rt ~slots:2 in
               Exn.protect
                 ~f:(fun () ->
                   Memory.store_addr frame src_addr;
                   let dst_addr =
                     Runtime_state.alloc_heap_block state dst_elem_layout
                   in
                   Memory.store_addr (Addr.add frame 8) dst_addr;
                   Memory.store_addr dst_p dst_addr;
                   Hashtbl.set
                     visited
                     ~key:visit_key
                     ~data:(Type_layout_util.addr_to_nativeint dst_addr);
                   go
                     ~src_ty:src_elem_exp
                     ~src_layout:src_elem_layout
                     ~src_s:src_addr
                     ~src_p:(Layout_mem.block_ptrs src_elem_layout src_addr)
                     ~dst_ty:dst_elem_exp
                     ~dst_layout:dst_elem_layout
                     ~dst_s:dst_addr
                     ~dst_p:(Layout_mem.block_ptrs dst_elem_layout dst_addr))
                 ~finally:(fun () -> Rt.shadow_pop_frame rt))
         | _ ->
           Or_error.error_s
             [%message
               "Value.reencode: malformed ptr/box arguments" (n1 : string)])
      | TCon (n1, src_args), TCon (n2, dst_args) when String.equal n1 n2 ->
        (match Runtime_types.Resolver.find resolver n1 with
         | None ->
           Or_error.error_s
             [%message "Value.reencode: unknown type" (n1 : string)]
         | Some decl ->
           let%bind src_subst =
             Or_error.try_with (fun () ->
               Type_layout_util.subst_decl_params decl src_args)
           in
           let%bind dst_subst =
             Or_error.try_with (fun () ->
               Type_layout_util.subst_decl_params decl dst_args)
           in
           (match decl.kind with
            | Variant constructors ->
              let%bind disc = discriminant_or_error src_layout ~ty:src_ty in
              let case = Layout_mem.read_discriminant disc ~src_s ~src_p in
              let ctor = List.nth_exn constructors case in
              let%bind plan = write_plan_or_error dst_layout ~case ~dst_ty in
              Layout_mem.zero_plan_ptrs plan ~dst_p;
              let%map () =
                List.foldi ctor.args ~init:(Ok ()) ~f:(fun j acc arg_ty ->
                  let%bind () = acc in
                  let%bind sp =
                    place_or_error src_layout [ Case case; Field j ] ~ty:src_ty
                  in
                  let%bind dp =
                    place_or_error dst_layout [ Case case; Field j ] ~ty:dst_ty
                  in
                  go
                    ~src_ty:(src_subst arg_ty)
                    ~src_layout:sp.layout
                    ~src_s:(Addr.add src_s sp.scalar_offset)
                    ~src_p:(Addr.add src_p (sp.ptr_index * 8))
                    ~dst_ty:(dst_subst arg_ty)
                    ~dst_layout:dp.layout
                    ~dst_s:(Addr.add dst_s dp.scalar_offset)
                    ~dst_p:(Addr.add dst_p (dp.ptr_index * 8)))
              in
              Layout_mem.write_plan_tag plan ~dst_s ~dst_p
            | Record fields ->
              Layout_mem.zero_ptrs dst_p ~count:(Layout.ptr_words dst_layout);
              List.foldi
                fields
                ~init:(Ok ())
                ~f:(fun j acc (field : Signature.Field.t) ->
                  let%bind () = acc in
                  let%bind sp =
                    place_or_error src_layout [ Field j ] ~ty:src_ty
                  in
                  let%bind dp =
                    place_or_error dst_layout [ Field j ] ~ty:dst_ty
                  in
                  go
                    ~src_ty:(src_subst field.ty)
                    ~src_layout:sp.layout
                    ~src_s:(Addr.add src_s sp.scalar_offset)
                    ~src_p:(Addr.add src_p (sp.ptr_index * 8))
                    ~dst_ty:(dst_subst field.ty)
                    ~dst_layout:dp.layout
                    ~dst_s:(Addr.add dst_s dp.scalar_offset)
                    ~dst_p:(Addr.add dst_p (dp.ptr_index * 8)))
            | Alias _ | Abstract ->
              Or_error.error_s
                [%message
                  "Value.reencode: unexpected declaration kind" (n1 : string)]))
      | _ ->
        Or_error.error_s
          [%message
            "Value.reencode: incompatible types"
              ~src:(Type.to_string_hum src_ty : string)
              ~dst:(Type.to_string_hum dst_ty : string)])
  in
  go ~src_ty ~src_layout ~src_s ~src_p ~dst_ty ~dst_layout ~dst_s ~dst_p
;;
