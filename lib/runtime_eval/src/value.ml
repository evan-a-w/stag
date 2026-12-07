open! Import
open Type_layout_util
module Addr = Memory.Addr

let live_ptrs state (ptrs : Addr.t array) : Addr.t array =
  let rt = Runtime_state.rt state in
  let n = Array.length ptrs in
  let mutable count = 0 in
  for i = 0 to n - 1 do
    let a = ptrs.(i) in
    if not (Addr.is_non_pointer a)
    then (
      if Rt.data_stack_contains rt a
      then
        raise_s
          [%message
            "Value: cannot capture pointer into Data_stack (region-allocated \
             value)"];
      count <- count + 1)
  done;
  if count = 0
  then [||]
  else if count = n
  then ptrs
  else (
    let out = Array.create ~len:count (Addr.null ()) in
    let mutable pos = 0 in
    for i = 0 to n - 1 do
      let a = ptrs.(i) in
      if not (Addr.is_non_pointer a)
      then (
        out.(pos) <- a;
        pos <- pos + 1)
    done;
    out)
;;

type t =
  { state : Runtime_state.t
  ; runtime_types : Runtime_types.t
  ; snapshot : Runtime_objects.Value_snapshot.t
  ; mutable root_id : Root_table.Id.t option
  ; mutable released : bool
  }

let ensure_alive t =
  if t.released then invalid_arg "Value: cannot use value after Value.release"
;;

let of_snapshot
  ~state
  ~runtime_types
  (snapshot : Runtime_objects.Value_snapshot.t)
  =
  let live = live_ptrs state snapshot.ptrs in
  let root_id =
    if Array.length live = 0
    then None
    else Some (Runtime_state.register_root state live)
  in
  let t = { state; runtime_types; snapshot; root_id; released = false } in
  (match root_id with
   | None -> ()
   | Some _ ->
     Stdlib.Gc.finalise
       (fun v ->
         match v.root_id with
         | None -> ()
         | Some id ->
           v.root_id <- None;
           Runtime_state.defer_unregister_root v.state id)
       t);
  t
;;

let of_memory ~state ~runtime_types ~ty ~layout ~src_s ~src_p =
  let snapshot =
    Runtime_objects.Value_snapshot.of_memory ~ty ~layout ~src_s ~src_p
  in
  of_snapshot ~state ~runtime_types snapshot
;;

let write_to_memory t ~dst_s ~dst_p =
  ensure_alive t;
  Runtime_objects.Value_snapshot.write_to_memory t.snapshot ~dst_s ~dst_p
;;

let release t =
  t.released <- true;
  match t.root_id with
  | None -> ()
  | Some id ->
    t.root_id <- None;
    Runtime_state.unregister_root t.state id
;;

let ty t = t.snapshot.ty
let layout t = t.snapshot.layout

let snapshot t =
  ensure_alive t;
  t.snapshot
;;

let print_budget = 100_000
let max_print_depth = 1024

let sexp_of_mem ~state ~runtime_types ~ty ~layout ~src_s ~src_p : Sexp.t =
  let remaining = ref print_budget in
  let resolver = Runtime_types.resolver runtime_types in
  let rec sexp depth (pointers : Nativeint.t list) ty layout src_s src_p
    : Sexp.t
    =
    if !remaining = 0 || depth >= max_print_depth
    then Atom "<truncated>"
    else (
      decr remaining;
      let sub ~ty ~(place : Layout.Place.t) =
        sexp
          (depth + 1)
          pointers
          ty
          place.layout
          (Addr.add src_s place.scalar_offset)
          (Addr.add src_p (place.ptr_index * 8))
      in
      let expanded = expand_ty runtime_types ty in
      match expanded with
      | TVar _ -> Atom "()"
      | TArrow _ -> Atom "<fun>"
      | TCode _ ->
        let addr = Memory.load_addr src_p in
        (match
           Runtime_state.get_handle state Runtime_objects.Code.handle_kind addr
         with
         | None -> Atom "<code>"
         | Some { expr; persistent; level = _; viewpoint = _ } ->
           List
             (Atom "Code"
              :: Typed.Expr.sexp_of_t expr
              ::
              (if Map.is_empty persistent
               then []
               else
                 [ [%sexp
                     (Map.map
                        persistent
                        ~f:(sexp_persistent (depth + 1) pointers)
                      : Sexp.t Typed.Ident.Map.t)]
                 ])))
      | TTuple tys ->
        List
          (Atom "Tuple"
           :: List.mapi tys ~f:(fun i elem_ty ->
             sub ~ty:elem_ty ~place:(Layout.place layout [ Field i ])))
      | TRecord { row; _ } ->
        let entries = Mono_type.Subst.sorted_concrete_row_entries row in
        let fields =
          List.mapi entries ~f:(fun i (label, field_ty) ->
            let place = Layout.place layout [ Field i ] in
            Sexp.List [ Atom label; sub ~ty:field_ty ~place ])
        in
        Sexp.List fields
      | TVariant { row; _ } ->
        let entries = Mono_type.Subst.sorted_concrete_row_entries row in
        let disc = Layout.discriminant layout |> Option.value_exn in
        let case = Layout_mem.read_discriminant disc ~src_s ~src_p in
        let label, payload_ty = List.nth_exn entries case in
        if is_unit_ty runtime_types payload_ty
        then Atom ("`" ^ label)
        else (
          let place = Layout.place layout [ Case case; Field 0 ] in
          List [ Atom ("`" ^ label); sub ~ty:payload_ty ~place ])
      | TCon (name, args) ->
        (match Builtin_type.find_kind name, args with
         | Some Int, [] ->
           Atom (Int64.to_string (Int64_u.to_int64 (Memory.load_64 src_s)))
         | Some Offset, _ -> Atom "<offset>"
         | Some Raw_ptr, [] ->
           List
             [ Atom "Raw_ptr"
             ; Atom (sprintf "0x%Lx" (Int64_u.to_int64 (Memory.load_64 src_s)))
             ]
         | Some Bool, [] ->
           sexp_of_bool (Layout_mem.load_scalar_int I8 src_s <> 0)
         | Some Char, [] ->
           let c = Char.of_int_exn (Layout_mem.load_scalar_int I8 src_s) in
           List [ Atom "Char"; sexp_of_char c ]
         | Some String, [] ->
           let s = Runtime_state.read_string (Memory.load_addr src_p) in
           List [ Atom "String"; Atom s ]
         | Some Unit, [] -> Atom "()"
         | Some Exn, [] ->
           let addr = Memory.load_addr src_p in
           let id = Runtime_objects.exn_id addr in
           let desc =
             Runtime_objects.Exn_table.find (Runtime_state.exn_table state) id
           in
           let p_s = Runtime_objects.exn_payload_scalars addr in
           let p_p =
             Runtime_objects.exn_payload_ptrs desc.payload_layout addr
           in
           let args =
             Array.to_list
               (Array.mapi desc.arg_tys ~f:(fun i arg_ty ->
                  let place = Layout.place desc.payload_layout [ Field i ] in
                  sexp
                    (depth + 1)
                    pointers
                    arg_ty
                    place.layout
                    (Addr.add p_s place.scalar_offset)
                    (Addr.add p_p (place.ptr_index * 8))))
           in
           List (Atom (Prelude_path.to_string_hum desc.name) :: args)
         | Some Ptr, args ->
           let addr = Memory.load_addr src_p in
           let word = addr_to_nativeint addr in
           if List.exists pointers ~f:(Nativeint.equal word)
           then Atom "<cycle>"
           else (
             let elem_ty = extract_single_ty_arg args |> Option.value_exn in
             let elem_layout = layout_of_ty_exn runtime_types elem_ty in
             List
               [ Atom "Ptr"
               ; sexp
                   (depth + 1)
                   (word :: pointers)
                   elem_ty
                   elem_layout
                   addr
                   (Layout_mem.block_ptrs elem_layout addr)
               ])
         | Some Box, args ->
           let addr = Memory.load_addr src_p in
           let elem_ty = extract_single_ty_arg args |> Option.value_exn in
           let elem_layout = layout_of_ty_exn runtime_types elem_ty in
           List
             [ Atom "Box"
             ; sexp
                 (depth + 1)
                 pointers
                 elem_ty
                 elem_layout
                 addr
                 (Layout_mem.block_ptrs elem_layout addr)
             ]
         | Some Array, args ->
           let hdr = Memory.load_addr src_p in
           let word = addr_to_nativeint hdr in
           if List.exists pointers ~f:(Nativeint.equal word)
           then Atom "<cycle>"
           else (
             let elem_ty = extract_single_ty_arg args |> Option.value_exn in
             let elem_layout = layout_of_ty_exn runtime_types elem_ty in
             let len = Array_mem.length hdr in
             let cap = Array_mem.capacity hdr in
             let data_ptr = Array_mem.data_ptr hdr in
             List
               (Atom "Array"
                :: List.init len ~f:(fun i ->
                  sexp
                    (depth + 1)
                    (word :: pointers)
                    elem_ty
                    elem_layout
                    (Array_mem.elem_scalars ~elem_layout ~data_ptr i)
                    (Array_mem.elem_ptrs ~elem_layout ~cap ~data_ptr i))))
         | ( ( Some (Int | Bool | Char | Unit | String | Exn | Error | Raw_ptr)
             | None )
           , args ) ->
           (match Prelude_type.find name with
            | Some Stag_type ->
              let addr = Memory.load_addr src_p in
              let ty_expr =
                Runtime_state.get_handle
                  state
                  Runtime_objects.Type_val.handle_kind
                  addr
                |> Option.value_exn
              in
              List [ Atom "Type"; Syntax.Type_expr.sexp_of_t ty_expr ]
            | Some (Type_ref | Constructor_ref | Field_ref | Value_ref) ->
              let addr = Memory.load_addr src_p in
              let ref_ =
                Runtime_state.get_handle
                  state
                  Runtime_objects.Decl_ref_val.handle_kind
                  addr
                |> Option.value_exn
              in
              List [ Atom "Ref"; Decl_ref.sexp_of_t ref_ ]
            | Some (List | Option) | None ->
              (match Runtime_types.Resolver.find resolver name with
               | None ->
                 raise_s
                   [%message "Value.sexp_of_t: unknown type" (name : string)]
               | Some decl ->
                 let subst = subst_decl_params decl args in
                 (match decl.kind with
                  | Variant constructors ->
                    let disc = Layout.discriminant layout |> Option.value_exn in
                    let case =
                      Layout_mem.read_discriminant disc ~src_s ~src_p
                    in
                    let ctor = List.nth_exn constructors case in
                    let canon_name = qualify_member ~type_name:name ctor.name in
                    let arg_tys = List.map ctor.args ~f:subst in
                    (match
                       Prelude_type.Constructor.find canon_name, arg_tys
                     with
                     | Some Cons, [ box_ty ] ->
                       let is_box bname =
                         match Builtin_type.find_kind bname with
                         | Some Box -> true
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
                             | Offset
                             | Raw_ptr )
                         | None -> false
                       in
                       (match expand_ty runtime_types box_ty with
                        | TCon (bname, bargs) when is_box bname ->
                          (match extract_single_ty_arg bargs with
                           | Some cell_ty ->
                             (match expand_ty runtime_types cell_ty with
                              | TTuple [ _; _ ] ->
                                let place =
                                  Layout.place layout [ Case case; Field 0 ]
                                in
                                let box_addr =
                                  Memory.load_addr
                                    (Addr.add src_p (place.ptr_index * 8))
                                in
                                let cell_layout =
                                  layout_of_ty_exn runtime_types cell_ty
                                in
                                (match
                                   sexp
                                     (depth + 1)
                                     pointers
                                     cell_ty
                                     cell_layout
                                     box_addr
                                     (Layout_mem.block_ptrs
                                        cell_layout
                                        box_addr)
                                 with
                                 | List (Atom "Tuple" :: values) ->
                                   List (Atom "Cons" :: values)
                                 | payload ->
                                   List
                                     [ Atom "Cons"
                                     ; List [ Atom "Box"; payload ]
                                     ])
                              | _ ->
                                let place =
                                  Layout.place layout [ Case case; Field 0 ]
                                in
                                List [ Atom "Cons"; sub ~ty:box_ty ~place ])
                           | None ->
                             let place =
                               Layout.place layout [ Case case; Field 0 ]
                             in
                             List [ Atom "Cons"; sub ~ty:box_ty ~place ])
                        | _ ->
                          let place =
                            Layout.place layout [ Case case; Field 0 ]
                          in
                          List [ Atom "Cons"; sub ~ty:box_ty ~place ])
                     | _ ->
                       List
                         (Atom (Prelude_path.to_string_hum canon_name)
                          :: List.mapi arg_tys ~f:(fun j arg_ty ->
                            sub
                              ~ty:arg_ty
                              ~place:
                                (Layout.place layout [ Case case; Field j ]))))
                  | Record fields ->
                    List
                      (Atom (Prelude_path.to_string_hum name)
                       :: List.mapi
                            fields
                            ~f:(fun i (field : Signature.Field.t) ->
                              let field_ty = subst field.ty in
                              let place = Layout.place layout [ Field i ] in
                              Sexp.List
                                [ Atom field.name; sub ~ty:field_ty ~place ]))
                  | Alias _ | Abstract ->
                    raise_s
                      [%message
                        "Value.sexp_of_t: unexpected declaration kind"
                          (name : string)])))))
  and sexp_persistent
    depth
    pointers
    (entry : Runtime_objects.Persistent_entry.t)
    =
    match entry with
    | Value { snap; capture_ty = _ } ->
      Runtime_state.with_snapshot state snap ~f:(fun ~scalars ~ptrs ->
        sexp depth pointers snap.ty snap.layout scalars ptrs)
    | Poly_fn _ -> Atom "<fun>"
    | Poly_value _ -> Atom "<poly_value>"
  in
  sexp 0 [] ty layout src_s src_p
;;

let sexp_of_t t =
  ensure_alive t;
  Runtime_state.with_snapshot t.state t.snapshot ~f:(fun ~scalars ~ptrs ->
    sexp_of_mem
      ~state:t.state
      ~runtime_types:t.runtime_types
      ~ty:t.snapshot.ty
      ~layout:t.snapshot.layout
      ~src_s:scalars
      ~src_p:ptrs)
;;

exception Too_long
exception Print_limit

let to_string_hum_mem
  ~max_length
  ~state
  ~runtime_types
  ~ty
  ~layout
  ~src_s
  ~src_p
  =
  let buffer = Buffer.create 64 in
  let depth = ref 0 in
  let remaining = ref print_budget in
  let pointers : Nativeint.t list ref = ref [] in
  let resolver = Runtime_types.resolver runtime_types in
  let add string =
    Buffer.add_string buffer string;
    match max_length with
    | Some max_length when Buffer.length buffer > max_length -> raise Too_long
    | Some _ | None -> ()
  in
  let needs_parens ty layout src_s src_p =
    match expand_ty runtime_types ty with
    | TVariant { row; _ } ->
      let entries = Mono_type.Subst.sorted_concrete_row_entries row in
      let disc = Layout.discriminant layout |> Option.value_exn in
      let case = Layout_mem.read_discriminant disc ~src_s ~src_p in
      let _, payload_ty = List.nth_exn entries case in
      not (is_unit_ty runtime_types payload_ty)
    | TCon (name, args) ->
      (match Builtin_type.find_kind name, args with
       | Some Int, [] -> Int64_u.compare (Memory.load_64 src_s) #0L < 0
       | Some Ptr, _ ->
         let word = addr_to_nativeint (Memory.load_addr src_p) in
         not (List.exists !pointers ~f:(Nativeint.equal word))
       | Some Box, _ -> true
       | ( Some (Bool | Char | String | Unit | Array | Offset | Raw_ptr | Error)
         , _ ) -> false
       | Some Exn, [] ->
         let addr = Memory.load_addr src_p in
         let desc =
           Runtime_objects.Exn_table.find
             (Runtime_state.exn_table state)
             (Runtime_objects.exn_id addr)
         in
         Array.length desc.arg_tys > 0
       | (Some (Int | Exn) | None), _ ->
         (match Prelude_type.find name with
          | Some (Stag_type | Type_ref | Constructor_ref | Field_ref | Value_ref)
            -> false
          | Some (List | Option) | None ->
            (match Runtime_types.Resolver.find resolver name with
             | Some { kind = Variant constructors; _ } ->
               let disc = Layout.discriminant layout |> Option.value_exn in
               let case = Layout_mem.read_discriminant disc ~src_s ~src_p in
               let ctor = List.nth_exn constructors case in
               not (List.is_empty ctor.args)
             | Some _ | None -> false)))
    | _ -> false
  in
  let rec value_ ty layout src_s src_p =
    if !remaining = 0 then raise Print_limit;
    if !depth >= max_print_depth
    then add "<truncated>"
    else (
      incr depth;
      decr remaining;
      print_value ty layout src_s src_p;
      decr depth)
  and print_ctor ~hum_name ~arg_tys ~arg_place ~base_s ~base_p =
    match arg_tys with
    | [] -> add hum_name
    | [ arg_ty ] ->
      let place = arg_place 0 in
      let arg_s = Addr.add base_s place.Layout.Place.scalar_offset in
      let arg_p = Addr.add base_p (place.ptr_index * 8) in
      (match expand_ty runtime_types arg_ty with
       | TTuple _ ->
         add hum_name;
         add " (";
         value_ arg_ty place.layout arg_s arg_p;
         add ")"
       | _ ->
         add hum_name;
         add " ";
         argument arg_ty place.layout arg_s arg_p)
    | _ ->
      add hum_name;
      add " ";
      add "(";
      List.iteri arg_tys ~f:(fun j arg_ty ->
        if j > 0 then add ", ";
        let place = arg_place j in
        value_
          arg_ty
          place.layout
          (Addr.add base_s place.scalar_offset)
          (Addr.add base_p (place.ptr_index * 8)));
      add ")"
  and print_value ty layout src_s src_p =
    match expand_ty runtime_types ty with
    | TVar _ -> add "()"
    | TArrow _ -> add "<fun>"
    | TCode _ -> add "<code>"
    | TTuple tys ->
      add "(";
      List.iteri tys ~f:(fun i elem_ty ->
        if i > 0 then add ", ";
        let place = Layout.place layout [ Field i ] in
        value_
          elem_ty
          place.layout
          (Addr.add src_s place.scalar_offset)
          (Addr.add src_p (place.ptr_index * 8)));
      add ")"
    | TRecord { row; _ } ->
      let entries = Mono_type.Subst.sorted_concrete_row_entries row in
      add "{";
      List.iteri entries ~f:(fun i (label, field_ty) ->
        if i > 0 then add "; ";
        add (sprintf "`%s = " label);
        let place = Layout.place layout [ Field i ] in
        value_
          field_ty
          place.layout
          (Addr.add src_s place.scalar_offset)
          (Addr.add src_p (place.ptr_index * 8)));
      add "}"
    | TVariant { row; _ } ->
      let entries = Mono_type.Subst.sorted_concrete_row_entries row in
      let disc = Layout.discriminant layout |> Option.value_exn in
      let case = Layout_mem.read_discriminant disc ~src_s ~src_p in
      let label, payload_ty = List.nth_exn entries case in
      if is_unit_ty runtime_types payload_ty
      then add ("`" ^ label)
      else (
        add (sprintf "`%s " label);
        let place = Layout.place layout [ Case case; Field 0 ] in
        argument
          payload_ty
          place.layout
          (Addr.add src_s place.scalar_offset)
          (Addr.add src_p (place.ptr_index * 8)))
    | TCon (name, args) ->
      (match Builtin_type.find_kind name, args with
       | Some Int, [] ->
         add (Int64.to_string (Int64_u.to_int64 (Memory.load_64 src_s)))
       | Some Offset, _ -> add "<offset>"
       | Some Raw_ptr, [] ->
         add
           (sprintf "<raw_ptr 0x%Lx>" (Int64_u.to_int64 (Memory.load_64 src_s)))
       | Some Bool, [] ->
         add (Bool.to_string (Layout_mem.load_scalar_int I8 src_s <> 0))
       | Some Char, [] ->
         let c = Char.of_int_exn (Layout_mem.load_scalar_int I8 src_s) in
         add (sprintf "%C" c)
       | Some String, [] ->
         let s = Runtime_state.read_string (Memory.load_addr src_p) in
         add (sprintf "%S" s)
       | Some Unit, [] -> add "()"
       | Some Exn, [] ->
         let addr = Memory.load_addr src_p in
         let desc =
           Runtime_objects.Exn_table.find
             (Runtime_state.exn_table state)
             (Runtime_objects.exn_id addr)
         in
         let p_s = Runtime_objects.exn_payload_scalars addr in
         let p_p = Runtime_objects.exn_payload_ptrs desc.payload_layout addr in
         print_ctor
           ~hum_name:(Prelude_path.to_string_hum desc.name)
           ~arg_tys:(Array.to_list desc.arg_tys)
           ~arg_place:(fun j -> Layout.place desc.payload_layout [ Field j ])
           ~base_s:p_s
           ~base_p:p_p
       | Some Ptr, args ->
         let addr = Memory.load_addr src_p in
         let word = addr_to_nativeint addr in
         if List.exists !pointers ~f:(Nativeint.equal word)
         then add "<cycle>"
         else (
           let elem_ty = extract_single_ty_arg args |> Option.value_exn in
           let elem_layout = layout_of_ty_exn runtime_types elem_ty in
           let previous = !pointers in
           pointers := word :: previous;
           add "Ptr.make ";
           argument
             elem_ty
             elem_layout
             addr
             (Layout_mem.block_ptrs elem_layout addr);
           pointers := previous)
       | Some Box, args ->
         let addr = Memory.load_addr src_p in
         let elem_ty = extract_single_ty_arg args |> Option.value_exn in
         let elem_layout = layout_of_ty_exn runtime_types elem_ty in
         add "Box.make ";
         argument
           elem_ty
           elem_layout
           addr
           (Layout_mem.block_ptrs elem_layout addr)
       | Some Array, args ->
         let hdr = Memory.load_addr src_p in
         let word = addr_to_nativeint hdr in
         if List.exists !pointers ~f:(Nativeint.equal word)
         then add "<cycle>"
         else (
           let len = Array_mem.length hdr in
           if len = 0
           then add "[| |]"
           else (
             let elem_ty = extract_single_ty_arg args |> Option.value_exn in
             let elem_layout = layout_of_ty_exn runtime_types elem_ty in
             let cap = Array_mem.capacity hdr in
             let data_ptr = Array_mem.data_ptr hdr in
             let previous = !pointers in
             pointers := word :: previous;
             add "[| ";
             for i = 0 to len - 1 do
               if i > 0 then add "; ";
               value_
                 elem_ty
                 elem_layout
                 (Array_mem.elem_scalars ~elem_layout ~data_ptr i)
                 (Array_mem.elem_ptrs ~elem_layout ~cap ~data_ptr i)
             done;
             add " |]";
             pointers := previous))
       | ( ( Some (Int | Bool | Char | Unit | String | Exn | Error | Raw_ptr)
           | None )
         , args ) ->
         (match Prelude_type.find name with
          | Some Stag_type -> add "<type>"
          | Some (Type_ref | Constructor_ref | Field_ref | Value_ref) ->
            let addr = Memory.load_addr src_p in
            let ref_ =
              Runtime_state.get_handle
                state
                Runtime_objects.Decl_ref_val.handle_kind
                addr
              |> Option.value_exn
            in
            add (Decl_ref.to_string_hum ref_)
          | Some (List | Option) | None ->
            (match Runtime_types.Resolver.find resolver name with
             | None ->
               raise_s
                 [%message "Value.to_string_hum: unknown type" (name : string)]
             | Some decl ->
               let subst = subst_decl_params decl args in
               (match decl.kind with
                | Variant constructors ->
                  let disc = Layout.discriminant layout |> Option.value_exn in
                  let case = Layout_mem.read_discriminant disc ~src_s ~src_p in
                  let ctor = List.nth_exn constructors case in
                  let canon_name = qualify_member ~type_name:name ctor.name in
                  print_ctor
                    ~hum_name:(Prelude_path.to_string_hum canon_name)
                    ~arg_tys:(List.map ctor.args ~f:subst)
                    ~arg_place:(fun j ->
                      Layout.place layout [ Case case; Field j ])
                    ~base_s:src_s
                    ~base_p:src_p
                | Record fields ->
                  add "{";
                  List.iteri fields ~f:(fun index (field : Signature.Field.t) ->
                    if index > 0 then add "; ";
                    let field_label =
                      if index = 0
                      then
                        Prelude_path.to_string_hum
                          (qualify_member ~type_name:name field.name)
                      else field.name
                    in
                    add (sprintf "%s = " field_label);
                    let place = Layout.place layout [ Field index ] in
                    value_
                      (subst field.ty)
                      place.layout
                      (Addr.add src_s place.scalar_offset)
                      (Addr.add src_p (place.ptr_index * 8)));
                  add "}"
                | Alias _ | Abstract ->
                  raise_s
                    [%message
                      "Value.to_string_hum: unexpected declaration kind"
                        (name : string)]))))
  and argument ty layout src_s src_p =
    if needs_parens ty layout src_s src_p
    then (
      add "(";
      value_ ty layout src_s src_p;
      add ")")
    else value_ ty layout src_s src_p
  in
  match value_ ty layout src_s src_p with
  | () -> Buffer.contents buffer
  | exception Print_limit ->
    (match add "<truncated>" with
     | () -> Buffer.contents buffer
     | exception Too_long ->
       Buffer.To_string.sub buffer ~pos:0 ~len:(Option.value_exn max_length)
       ^ "...")
  | exception Too_long ->
    Buffer.To_string.sub buffer ~pos:0 ~len:(Option.value_exn max_length)
    ^ "..."
;;

let to_string_hum ?max_length t =
  ensure_alive t;
  Runtime_state.with_snapshot t.state t.snapshot ~f:(fun ~scalars ~ptrs ->
    to_string_hum_mem
      ~max_length
      ~state:t.state
      ~runtime_types:t.runtime_types
      ~ty:t.snapshot.ty
      ~layout:t.snapshot.layout
      ~src_s:scalars
      ~src_p:ptrs)
;;

let to_string_for_message t = to_string_hum ~max_length:1000 t

let to_string_for_message_mem ~state ~runtime_types ~ty ~layout ~src_s ~src_p =
  to_string_hum_mem
    ~max_length:(Some 1000)
    ~state
    ~runtime_types
    ~ty
    ~layout
    ~src_s
    ~src_p
;;

let to_syntax kind t ~loc =
  ensure_alive t;
  Runtime_state.with_snapshot t.state t.snapshot ~f:(fun ~scalars ~ptrs ->
    Syntax_decode.decode
      ~state:t.state
      ~runtime_types:t.runtime_types
      ~format_value:(fun ~ty ~layout ~src_s ~src_p ->
        to_string_hum_mem
          ~max_length:(Some 1000)
          ~state:t.state
          ~runtime_types:t.runtime_types
          ~ty
          ~layout
          ~src_s
          ~src_p)
      ~loc
      kind
      ~ty:t.snapshot.ty
      ~layout:t.snapshot.layout
      ~src_s:scalars
      ~src_p:ptrs)
;;
