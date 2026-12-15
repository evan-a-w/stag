open! Import
open Type_layout_util
module Addr = Memory.Addr

let expect_prim_ty runtime_types ty (expected : Builtin_type.Kind.t) =
  match expand_ty runtime_types ty with
  | TCon (name, [])
    when Option.equal
           Builtin_type.Kind.equal
           (Builtin_type.find_kind name)
           (Some expected) -> ()
  | expanded ->
    raise_s
      [%message
        "Syntax_lift: target type mismatch"
          (expected : Builtin_type.Kind.t)
          ~got:(Type.to_string_hum expanded : string)]
;;

module Node = struct
  type t =
    | Con of Canonical_name.t * t list
    | Int of int64
    | Bool of bool
    | String of string
    | Char of char
    | Unit
    | Tuple of t list
    | Ptr of t
    | Box of t
    | Poly_record of (string * t) list
    | Nominal_record of t array
    | Ref of Decl_ref.t
    | Sealed_expr of Syntax.Sealed_expr.t
  [@@deriving sexp_of]
end

module Node_lift = Lift.Make (struct
    type t = Node.t

    let con name args = Node.Con (name, args)
    let int n = Node.Int n
    let bool b = Node.Bool b
    let string s = Node.String s
    let char c = Node.Char c
    let tuple vs = Node.Tuple vs
    let ptr v = Node.Ptr v
    let box v = Node.Box v
    let record fields = Node.Poly_record fields
    let ref_ ref_ = Node.Ref ref_
    let sealed_expr sealed = Node.Sealed_expr sealed

    let rec append (xs : Node.t) ys =
      match xs with
      | Node.Con (name, [ Box (Tuple [ x; rest ]) ])
        when [%equal: Prelude_type.Constructor.t option]
               (Prelude_type.Constructor.find name)
               (Some Cons) ->
        Node.Con (name, [ Box (Tuple [ x; append rest ys ]) ])
      | Con (name, [])
        when [%equal: Prelude_type.Constructor.t option]
               (Prelude_type.Constructor.find name)
               (Some Nil) -> ys
      | _ -> raise_s [%message "Syntax_lift.append: not a list" (xs : Node.t)]
    ;;
  end)

let rec emit_node ~state ~runtime_types ~ty ~layout ~dst (node : Node.t) =
  let resolver = Runtime_types.resolver runtime_types in
  match node with
  | Int n ->
    expect_prim_ty runtime_types ty Int;
    Memory.store_64 dst (Int64_u.of_int64 n)
  | Bool b ->
    expect_prim_ty runtime_types ty Bool;
    Memory.store_8 dst (Int8_u.of_int (if b then 1 else 0))
  | Char c ->
    expect_prim_ty runtime_types ty Char;
    Memory.store_8 dst (Int8_u.of_int (Char.to_int c))
  | Unit -> expect_prim_ty runtime_types ty Unit
  | String s ->
    expect_prim_ty runtime_types ty String;
    let addr = Runtime_state.alloc_string state s in
    Memory.store_addr dst addr
  | Ref ref_ ->
    (match expand_ty runtime_types ty with
     | TCon (name, _) when Prelude_type.is_ref_name name ->
       let addr =
         Runtime_state.alloc_handle
           state
           Runtime_objects.Decl_ref_val.handle_kind
           ref_
       in
       Memory.store_addr dst addr
     | expanded ->
       raise_s
         [%message
           "Syntax_lift: expected ref type"
             ~ty:(Type.to_string_hum expanded : string)
             (ref_ : Decl_ref.t)])
  | Sealed_expr sealed ->
    (match expand_ty runtime_types ty with
     | TCon (name, [])
       when Option.equal
              Prelude_type.equal
              (Prelude_type.find name)
              (Some Sealed_expr) ->
       let addr =
         Runtime_state.alloc_handle
           state
           Runtime_objects.Sealed_expr_val.handle_kind
           sealed
       in
       Memory.store_addr dst addr
     | expanded ->
       raise_s
         [%message
           "Syntax_lift: expected Stag.Sealed_expr.t"
             ~ty:(Type.to_string_hum expanded : string)])
  | Tuple elems ->
    (match expand_ty runtime_types ty with
     | TTuple elem_tys when List.length elem_tys = List.length elems ->
       List.iteri (List.zip_exn elems elem_tys) ~f:(fun i (elem, elem_ty) ->
         let place = Layout.place layout [ Field i ] in
         emit_node
           ~state
           ~runtime_types
           ~ty:elem_ty
           ~layout:place.layout
           ~dst:(Addr.add dst place.offset)
           elem)
     | expanded ->
       raise_s
         [%message
           "Syntax_lift: expected tuple type"
             ~ty:(Type.to_string_hum expanded : string)
             ~arity:(List.length elems : int)])
  | Poly_record fields ->
    (match expand_ty runtime_types ty with
     | TRecord { row; _ } ->
       let entries = Mono_type.Subst.sorted_concrete_row_entries row in
       let by_label = String.Map.of_alist_exn fields in
       List.iteri entries ~f:(fun i (label, field_ty) ->
         let field_node =
           match Map.find by_label label with
           | Some node -> node
           | None ->
             raise_s
               [%message
                 "Syntax_lift: missing poly record field" (label : string)]
         in
         let place = Layout.place layout [ Field i ] in
         emit_node
           ~state
           ~runtime_types
           ~ty:field_ty
           ~layout:place.layout
           ~dst:(Addr.add dst place.offset)
           field_node)
     | expanded ->
       raise_s
         [%message
           "Syntax_lift: expected poly record type"
             ~ty:(Type.to_string_hum expanded : string)])
  | Nominal_record values ->
    (match expand_ty runtime_types ty with
     | TCon (type_name, args) ->
       let decl =
         Runtime_types.Resolver.find resolver type_name |> Option.value_exn
       in
       let subst = subst_decl_params decl args in
       (match decl.kind with
        | Record fields when List.length fields = Array.length values ->
          List.iteri fields ~f:(fun i (field : Signature.Field.t) ->
            let place = Layout.place layout [ Field i ] in
            emit_node
              ~state
              ~runtime_types
              ~ty:(subst field.ty)
              ~layout:place.layout
              ~dst:(Addr.add dst place.offset)
              values.(i))
        | _ ->
          raise_s
            [%message
              "Syntax_lift: expected nominal record declaration"
                (type_name : Canonical_name.t)])
     | expanded ->
       raise_s
         [%message
           "Syntax_lift: expected nominal record type"
             ~ty:(Type.to_string_hum expanded : string)])
  | Ptr inner | Box inner ->
    let expected_kind : Builtin_type.Kind.t =
      match node with
      | Ptr _ -> Ptr
      | Box _ -> Box
      | _ -> assert false
    in
    (match expand_ty runtime_types ty with
     | TCon (name, args)
       when Option.equal
              Builtin_type.Kind.equal
              (Builtin_type.find_kind name)
              (Some expected_kind) ->
       let elem_ty = extract_single_ty_arg args |> Option.value_exn in
       let elem_layout = layout_of_ty_exn runtime_types elem_ty in
       let block = Runtime_state.alloc_heap_block state elem_layout in
       (* Store [block] in the already-rooted [dst] before recursing so any GC
          during child allocations keeps [block] and its written fields alive. *)
       Memory.store_addr dst block;
       emit_node
         ~state
         ~runtime_types
         ~ty:elem_ty
         ~layout:elem_layout
         ~dst:block
         inner
     | expanded ->
       raise_s
         [%message
           "Syntax_lift: expected ptr/box type"
             (expected_kind : Builtin_type.Kind.t)
             ~ty:(Type.to_string_hum expanded : string)])
  | Con (ctor_name, arg_nodes) ->
    (match expand_ty runtime_types ty with
     | TCon (type_name, args) ->
       let decl =
         match Runtime_types.Resolver.find resolver type_name with
         | Some decl -> decl
         | None ->
           raise_s
             [%message
               "Syntax_lift: unknown type"
                 (type_name : Canonical_name.t)
                 (ctor_name : Canonical_name.t)]
       in
       let subst = subst_decl_params decl args in
       (match decl.kind with
        | Variant constructors ->
          let canon_ctor = ctor_name in
          let case, ctor =
            match
              List.findi constructors ~f:(fun _ (c : Signature.Constructor.t) ->
                Canonical_name.equal
                  (qualify_member ~type_name c.name)
                  canon_ctor)
            with
            | Some found -> found
            | None ->
              raise_s
                [%message
                  "Syntax_lift: unknown constructor"
                    (type_name : Canonical_name.t)
                    (ctor_name : Canonical_name.t)]
          in
          let arg_tys = List.map ctor.args ~f:subst in
          if List.length arg_tys <> List.length arg_nodes
          then
            raise_s
              [%message
                "Syntax_lift: constructor arity mismatch"
                  (ctor_name : Canonical_name.t)
                  ~expected:(List.length arg_tys : int)
                  ~got:(List.length arg_nodes : int)];
          let plan = Layout.write_plan layout [] ~case in
          Layout_mem.zero_plan_ptrs plan ~dst;
          List.iteri
            (List.zip_exn arg_nodes arg_tys)
            ~f:(fun j (arg_node, arg_ty) ->
              let place = Layout.place layout [ Case case; Field j ] in
              emit_node
                ~state
                ~runtime_types
                ~ty:arg_ty
                ~layout:place.layout
                ~dst:(Addr.add dst place.offset)
                arg_node);
          Layout_mem.write_plan_tag plan ~dst
        | Record _ | Alias _ | Abstract | Abstract_unsized ->
          raise_s
            [%message
              "Syntax_lift: expected variant type"
                (type_name : Canonical_name.t)
                (ctor_name : Canonical_name.t)])
     | expanded ->
       raise_s
         [%message
           "Syntax_lift: expected variant TCon"
             (ctor_name : Canonical_name.t)
             ~ty:(Type.to_string_hum expanded : string)])
;;

let write_node ~state ~runtime_types ~ty ~dst node =
  let layout = layout_of_ty_exn runtime_types ty in
  Layout_mem.zero_ptrs (Layout.ptr_bitmap layout) ~dst;
  emit_node ~state ~runtime_types ~ty ~layout ~dst node
;;

let lift_node ~state ~runtime_types ~ty node =
  let layout = layout_of_ty_exn runtime_types ty in
  Runtime_state.with_temp_value state layout ~f:(fun ~addr ->
    emit_node ~state ~runtime_types ~ty ~layout ~dst:addr node;
    Value.of_memory ~state ~runtime_types ~ty ~layout ~src:addr)
;;

let type_expr_ty = Type.TCon (Prelude_name.Stag.Type_expr.t, [])
let type_decl_kind_ty = Type.TCon (Prelude_name.Stag.Type_decl.Kind.t, [])
let pattern_ty = Type.TCon (Prelude_name.Stag.Pattern.t, [])
let expr_ty = Type.TCon (Prelude_name.Stag.Expr.t, [])
let toplevel_ty = Type.TCon (Prelude_name.Stag.Toplevel.t, [])
let program_ty = Type.TCon (Prelude_name.list, [ Type.ATy toplevel_ty ])
let sig_item_ty = Type.TCon (Prelude_name.Stag.Module_type.Item.t, [])
let sig_items_ty = Type.TCon (Prelude_name.list, [ Type.ATy sig_item_ty ])
let type_ref_path_ty = Type.TCon (Prelude_name.Stag.Type_ref.Path.t, [])
let string_list_ty = Type.TCon (Prelude_name.list, [ Type.ATy Type.string ])
let string_option_ty = Type.TCon (Prelude_name.option, [ Type.ATy Type.string ])

let write_type_expr ~state ~runtime_types ~dst t =
  write_node ~state ~runtime_types ~ty:type_expr_ty ~dst (Node_lift.type_expr t)
;;

let type_expr ~state ~runtime_types t =
  lift_node ~state ~runtime_types ~ty:type_expr_ty (Node_lift.type_expr t)
;;

let write_type_decl_kind ~state ~runtime_types ~dst t =
  write_node
    ~state
    ~runtime_types
    ~ty:type_decl_kind_ty
    ~dst
    (Node_lift.type_decl_kind t)
;;

let type_decl_kind ~state ~runtime_types t =
  lift_node
    ~state
    ~runtime_types
    ~ty:type_decl_kind_ty
    (Node_lift.type_decl_kind t)
;;

let write_pattern ~state ~runtime_types ~dst t =
  write_node ~state ~runtime_types ~ty:pattern_ty ~dst (Node_lift.pattern t)
;;

let pattern ~state ~runtime_types t =
  lift_node ~state ~runtime_types ~ty:pattern_ty (Node_lift.pattern t)
;;

let write_expr ~state ~runtime_types ~dst t =
  write_node ~state ~runtime_types ~ty:expr_ty ~dst (Node_lift.expr t)
;;

let expr ~state ~runtime_types t =
  lift_node ~state ~runtime_types ~ty:expr_ty (Node_lift.expr t)
;;

let write_toplevel ~state ~runtime_types ~dst t =
  write_node ~state ~runtime_types ~ty:toplevel_ty ~dst (Node_lift.toplevel t)
;;

let toplevel ~state ~runtime_types t =
  lift_node ~state ~runtime_types ~ty:toplevel_ty (Node_lift.toplevel t)
;;

let write_program ~state ~runtime_types ~dst t =
  write_node ~state ~runtime_types ~ty:program_ty ~dst (Node_lift.program t)
;;

let program ~state ~runtime_types t =
  lift_node ~state ~runtime_types ~ty:program_ty (Node_lift.program t)
;;

let write_sig_item ~state ~runtime_types ~dst t =
  write_node ~state ~runtime_types ~ty:sig_item_ty ~dst (Node_lift.sig_item t)
;;

let sig_item ~state ~runtime_types t =
  lift_node ~state ~runtime_types ~ty:sig_item_ty (Node_lift.sig_item t)
;;

let write_sig_items ~state ~runtime_types ~dst ts =
  write_node
    ~state
    ~runtime_types
    ~ty:sig_items_ty
    ~dst
    (Node_lift.list Node_lift.sig_item ts)
;;

let sig_items ~state ~runtime_types ts =
  lift_node
    ~state
    ~runtime_types
    ~ty:sig_items_ty
    (Node_lift.list Node_lift.sig_item ts)
;;

let write_syntax
  (type a)
  ~state
  ~runtime_types
  ~dst
  (kind : a Generated_syntax.t)
  (value : a)
  =
  match kind with
  | Expr -> write_expr ~state ~runtime_types ~dst value
  | Type_expr -> write_type_expr ~state ~runtime_types ~dst value
  | Type_decl_kind -> write_type_decl_kind ~state ~runtime_types ~dst value
  | Toplevel -> write_toplevel ~state ~runtime_types ~dst value
  | Program -> write_program ~state ~runtime_types ~dst value
  | Sig_item -> write_sig_item ~state ~runtime_types ~dst value
  | Sig_items -> write_sig_items ~state ~runtime_types ~dst value
;;

let type_ref_path_node = function
  | `Prelude path ->
    Node.Con
      ( Prelude_name.Stag.Type_ref.Path.prelude
      , [ Node_lift.list (fun s -> Node.String s) path ] )
  | `Program path ->
    Node.Con
      ( Prelude_name.Stag.Type_ref.Path.program
      , [ Node_lift.list (fun s -> Node.String s) path ] )
;;

let write_type_ref_path ~state ~runtime_types ~dst path =
  write_node
    ~state
    ~runtime_types
    ~ty:type_ref_path_ty
    ~dst
    (type_ref_path_node path)
;;

let type_ref_path ~state ~runtime_types path =
  lift_node ~state ~runtime_types ~ty:type_ref_path_ty (type_ref_path_node path)
;;

let reflected_decl_node (decl : Reflected_decl.t option) =
  Node_lift.option
    (fun ({ params; kind } : Reflected_decl.t) ->
      let ref_ kind name = Node.Ref (Decl { kind; name }) in
      let pair f g (a, b) = Node.Tuple [ f a; g b ] in
      let kind =
        match kind with
        | Variant constructors ->
          Node.Con
            ( Prelude_name.Stag.Type.Kind.variant
            , [ Node_lift.list
                  (pair (ref_ Constructor) (Node_lift.list Node_lift.type_expr))
                  constructors
              ] )
        | Record fields ->
          Node.Con
            ( Prelude_name.Stag.Type.Kind.record
            , [ Node_lift.list (pair (ref_ Field) Node_lift.type_expr) fields ]
            )
        | Alias ty ->
          Node.Con
            (Prelude_name.Stag.Type.Kind.alias, [ Node_lift.type_expr ty ])
      in
      Node.Nominal_record [| Node_lift.list Node_lift.type_param params; kind |])
    decl
;;

let reflected_decl_ty (decl_type : Typed.Record_type.t) =
  Type.TCon (Prelude_name.option, [ Type.ATy (Type.TCon (decl_type.name, [])) ])
;;

let write_reflected_decl ~state ~runtime_types ~decl_type ~dst decl =
  write_node
    ~state
    ~runtime_types
    ~ty:(reflected_decl_ty decl_type)
    ~dst
    (reflected_decl_node decl)
;;

let reflected_decl ~state ~runtime_types ~decl_type decl =
  lift_node
    ~state
    ~runtime_types
    ~ty:(reflected_decl_ty decl_type)
    (reflected_decl_node decl)
;;

let prim_ty_and_node : Prim.Value.t -> Type.ty * Node.t = function
  | Int n -> Type.int, Node.Int n
  | Bool b -> Type.bool, Node.Bool b
  | String s -> Type.string, Node.String s
  | Char c -> Type.char, Node.Char c
  | Unit -> Type.unit, Node.Unit
  | String_list strings ->
    string_list_ty, Node_lift.list (fun s -> Node.String s) strings
  | String_option opt ->
    string_option_ty, Node_lift.option (fun s -> Node.String s) opt
;;

let write_prim ~state ~runtime_types ~dst v =
  let ty, node = prim_ty_and_node v in
  write_node ~state ~runtime_types ~ty ~dst node
;;

let of_prim ~state ~runtime_types v =
  let ty, node = prim_ty_and_node v in
  lift_node ~state ~runtime_types ~ty node
;;
