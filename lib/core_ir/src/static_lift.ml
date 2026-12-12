open! Import
open Or_error.Let_syntax
open Lower_ctx

module Node = struct
  module T = struct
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
      | Ref of Decl_ref.t
    [@@deriving sexp_of, compare, equal, hash]
  end

  include T
  include Hashable.Make_plain (T)
end

module Node_lift = Syntax_lift_maker.Make (struct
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

    let sealed_expr (_ : Syntax.Sealed_expr.t) =
      raise_s
        [%message
          "Static_lift.Node_lift: unexpected sealed expression in type or \
           annotation"]
    ;;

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
      | _ -> raise_s [%message "Static_lift.append: not a list" (xs : Node.t)]
    ;;
  end)

module Bin_writer = struct
  type t = { buf : Buffer.t }

  let create ?(cap = 256) () = { buf = Buffer.create cap }
  let contents t = Buffer.contents t.buf
  let write_u8 t n = Buffer.add_char t.buf (Char.of_int_exn (n land 0xff))

  let write_u32 t n =
    write_u8 t n;
    write_u8 t (n lsr 8);
    write_u8 t (n lsr 16);
    write_u8 t (n lsr 24)
  ;;

  let write_i32 t n = write_u32 t n

  let write_u64 t (n : int64) =
    for i = 0 to 7 do
      let byte =
        Int64.shift_right_logical n (i * 8)
        |> Int64.bit_and 0xffL
        |> Int64.to_int_exn
      in
      write_u8 t byte
    done
  ;;

  let write_i64 t n = write_u64 t n

  let write_string t s =
    write_u32 t (String.length s);
    Buffer.add_string t.buf s
  ;;
end

let type_expr_name = Prelude_name.Stag.Type_expr.t
let expr_name = Prelude_name.Stag.Expr.t
let type_ref_path_name = Prelude_name.Stag.Type_ref.Path.t
let type_expr_ty = Type.TCon (type_expr_name, [])
let expr_ty = Type.TCon (expr_name, [])
let type_ref_path_ty = Type.TCon (type_ref_path_name, [])
let write_bytes_u8 buf off n = Bytes.set buf off (Char.of_int_exn (n land 0xff))

let write_bytes_u16_le buf off n =
  write_bytes_u8 buf off n;
  write_bytes_u8 buf (off + 1) (n lsr 8)
;;

let write_bytes_u32_le buf off n =
  write_bytes_u8 buf off n;
  write_bytes_u8 buf (off + 1) (n lsr 8);
  write_bytes_u8 buf (off + 2) (n lsr 16);
  write_bytes_u8 buf (off + 3) (n lsr 24)
;;

let write_bytes_i64_le buf off (n : int64) =
  for i = 0 to 7 do
    let byte =
      Int64.shift_right_logical n (i * 8)
      |> Int64.bit_and 0xffL
      |> Int64.to_int_exn
    in
    write_bytes_u8 buf (off + i) byte
  done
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

type t =
  { prog : Prog_ctx.t
  ; decl_ref_memo : Static_id.t Decl_ref.Table.t
  ; decl_refs : Decl_ref.t Static_id.Table.t
  ; type_val_memo : Static_id.t Node.Table.t
  ; type_vals : Syntax.Type_expr.t Static_id.Table.t
  ; annot_memo : Static_id.t Node.Table.t
  ; annots : Syntax.Annot.t Static_id.Table.t
  ; mutable emitted_dummy_static : bool
  ; mutable erase_layout_desc : (Static_id.t * int * Static_id.t) option
  }

let create prog =
  { prog
  ; decl_ref_memo = Decl_ref.Table.create ()
  ; decl_refs = Static_id.Table.create ()
  ; type_val_memo = Node.Table.create ()
  ; type_vals = Static_id.Table.create ()
  ; annot_memo = Node.Table.create ()
  ; annots = Static_id.Table.create ()
  ; emitted_dummy_static = false
  ; erase_layout_desc = None
  }
;;

let runtime_types t = Eval_lower.runtime_types t.prog.eval_lower

let resolve_annot_ty_opt rt_types : Type.ty option =
  let resolver = Runtime_types.resolver rt_types in
  match Runtime_types.Resolver.find resolver expr_name with
  | Some { kind = Variant ctors; _ } ->
    (match
       List.find ctors ~f:(fun (c : Signature.Constructor.t) ->
         String.equal c.name "Var")
     with
     | Some { args = [ _; annot_ty ]; _ } ->
       Some (Type_layout_util.expand_ty rt_types annot_ty)
     | _ ->
       raise_s
         [%message
           "Static_lift: Stag.Expr.Var constructor does not have expected \
            arity 2"])
  | _ -> None
;;

let has_decl rt_types name =
  Option.is_some
    (Runtime_types.Resolver.find (Runtime_types.resolver rt_types) name)
;;

let type_expr_layout t =
  Type_layout_util.layout_of_ty_exn (runtime_types t) type_expr_ty
;;

let type_ref_path_layout t =
  Type_layout_util.layout_of_ty_exn (runtime_types t) type_ref_path_ty
;;

let expect_prim_ty runtime_types ty (expected : Builtin_type.Kind.t) =
  match Type_layout_util.expand_ty runtime_types ty with
  | TCon (name, [])
    when Option.equal
           Builtin_type.Kind.equal
           (Builtin_type.find_kind name)
           (Some expected) -> ()
  | expanded ->
    raise_s
      [%message
        "Static_lift: target type mismatch"
          (expected : Builtin_type.Kind.t)
          ~got:(Type.to_string_hum expanded : string)]
;;

let write_scalar_discriminant ~scalars ~off (scalar : Shape.Scalar.t) value =
  match scalar with
  | I8 -> write_bytes_u8 scalars off value
  | I16 -> write_bytes_u16_le scalars off value
  | I32 -> write_bytes_u32_le scalars off value
  | I64 | Code -> write_bytes_i64_le scalars off (Int64.of_int value)
  | F32 | F64 ->
    raise_s
      [%message
        "Static_lift: float discriminant not supported"
          (scalar : Shape.Scalar.t)]
;;

let rec emit_decl_ref t (ref_ : Decl_ref.t) : Static_id.t =
  match Hashtbl.find t.decl_ref_memo ref_ with
  | Some sid -> sid
  | None ->
    let short_name_sid =
      Prog_ctx.intern_bytes t.prog (Decl_ref.short_name ref_)
    in
    let ptr_words =
      match ref_ with
      | Decl { kind = Type; _ } ->
        let path_word =
          if has_decl (runtime_types t) type_ref_path_name
          then (
            let path_node =
              match Decl_ref.root_path ref_ with
              | `Prelude path ->
                Node.Con
                  ( Prelude_name.Stag.Type_ref.Path.prelude
                  , [ Node_lift.list (fun s -> Node.String s) path ] )
              | `Program path ->
                Node.Con
                  ( Prelude_name.Stag.Type_ref.Path.program
                  , [ Node_lift.list (fun s -> Node.String s) path ] )
            in
            let path_box_sid =
              emit_boxed_node t ~ty:type_ref_path_ty path_node
            in
            Static_data.Ptr_word.Static_addr path_box_sid)
          else Static_data.Ptr_word.Null
        in
        [| Static_data.Ptr_word.Static_addr short_name_sid; path_word |]
      | Decl { kind = Constructor | Field | Value; _ } | Module _ ->
        [| Static_data.Ptr_word.Static_addr short_name_sid |]
    in
    let sid =
      Prog_ctx.add_static_scanned t.prog ~scalar_words:[||] ~ptr_words
    in
    Hashtbl.set t.decl_ref_memo ~key:ref_ ~data:sid;
    Hashtbl.set t.decl_refs ~key:sid ~data:ref_;
    sid

and emit_sealed_expr t (_ : Syntax.Sealed_expr.t) : Static_id.t =
  Prog_ctx.intern_constant
    t.prog
    ~scalar_words:[| Static_data.Word.Int64 0L |]
    ~ptr_words:[||]

and emit_boxed_node ?(intern = true) t ~ty (node : Node.t) : Static_id.t =
  let rt_types = runtime_types t in
  let layout = Type_layout_util.layout_of_ty_exn rt_types ty in
  let scalars =
    Bytes.make (round_up_word (Layout.scalar_bytes layout)) '\000'
  in
  let ptrs =
    Array.create ~len:(Layout.ptr_words layout) Static_data.Ptr_word.Null
  in
  emit_node_into t ~ty ~layout ~scalars ~scalar_off:0 ~ptrs ~ptr_off:0 node;
  let scalar_words = scalar_words_of_bytes scalars in
  if intern
  then Prog_ctx.intern_constant t.prog ~scalar_words ~ptr_words:ptrs
  else Prog_ctx.add_static_scanned t.prog ~scalar_words ~ptr_words:ptrs

and emit_node_into
  t
  ~ty
  ~layout
  ~scalars
  ~scalar_off
  ~ptrs
  ~ptr_off
  (node : Node.t)
  =
  let rt_types = runtime_types t in
  let resolver = Runtime_types.resolver rt_types in
  match node with
  | Int n ->
    expect_prim_ty rt_types ty Int;
    write_bytes_i64_le scalars scalar_off n
  | Bool b ->
    expect_prim_ty rt_types ty Bool;
    write_bytes_u8 scalars scalar_off (if b then 1 else 0)
  | Char c ->
    expect_prim_ty rt_types ty Char;
    write_bytes_u8 scalars scalar_off (Char.to_int c)
  | Unit -> expect_prim_ty rt_types ty Unit
  | String s ->
    expect_prim_ty rt_types ty String;
    let sid = Prog_ctx.intern_bytes t.prog s in
    ptrs.(ptr_off) <- Static_data.Ptr_word.Static_addr sid
  | Ref ref_ ->
    (match Type_layout_util.expand_ty rt_types ty with
     | TCon (name, _) when Prelude_type.is_ref_name name ->
       let sid = emit_decl_ref t ref_ in
       ptrs.(ptr_off) <- Static_data.Ptr_word.Static_addr sid
     | expanded ->
       raise_s
         [%message
           "Static_lift: expected ref type"
             ~ty:(Type.to_string_hum expanded : string)
             (ref_ : Decl_ref.t)])
  | Tuple elems ->
    (match Type_layout_util.expand_ty rt_types ty with
     | TTuple elem_tys when List.length elem_tys = List.length elems ->
       List.iteri (List.zip_exn elems elem_tys) ~f:(fun i (elem, elem_ty) ->
         let place = Layout.place layout [ Field i ] in
         emit_node_into
           t
           ~ty:elem_ty
           ~layout:place.layout
           ~scalars
           ~scalar_off:(scalar_off + place.scalar_offset)
           ~ptrs
           ~ptr_off:(ptr_off + place.ptr_index)
           elem)
     | expanded ->
       raise_s
         [%message
           "Static_lift: expected tuple type"
             ~ty:(Type.to_string_hum expanded : string)
             ~arity:(List.length elems : int)])
  | Poly_record fields ->
    (match Type_layout_util.expand_ty rt_types ty with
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
                 "Static_lift: missing poly record field" (label : string)]
         in
         let place = Layout.place layout [ Field i ] in
         emit_node_into
           t
           ~ty:field_ty
           ~layout:place.layout
           ~scalars
           ~scalar_off:(scalar_off + place.scalar_offset)
           ~ptrs
           ~ptr_off:(ptr_off + place.ptr_index)
           field_node)
     | expanded ->
       raise_s
         [%message
           "Static_lift: expected poly record type"
             ~ty:(Type.to_string_hum expanded : string)])
  | Ptr inner | Box inner ->
    let expected_kind : Builtin_type.Kind.t =
      match node with
      | Ptr _ -> Ptr
      | Box _ -> Box
      | _ -> assert false
    in
    (match Type_layout_util.expand_ty rt_types ty with
     | TCon (name, args)
       when Option.equal
              Builtin_type.Kind.equal
              (Builtin_type.find_kind name)
              (Some expected_kind) ->
       let elem_ty =
         Type_layout_util.extract_single_ty_arg args |> Option.value_exn
       in
       let sid = emit_boxed_node t ~ty:elem_ty inner in
       ptrs.(ptr_off) <- Static_data.Ptr_word.Static_addr sid
     | expanded ->
       raise_s
         [%message
           "Static_lift: expected ptr/box type"
             (expected_kind : Builtin_type.Kind.t)
             ~ty:(Type.to_string_hum expanded : string)])
  | Con (ctor_name, arg_nodes) ->
    (match Type_layout_util.expand_ty rt_types ty with
     | TCon (type_name, args) ->
       let decl =
         match Runtime_types.Resolver.find resolver type_name with
         | Some decl -> decl
         | None ->
           raise_s
             [%message
               "Static_lift: unknown type"
                 (type_name : Canonical_name.t)
                 (ctor_name : Canonical_name.t)]
       in
       let subst = Type_layout_util.subst_decl_params decl args in
       (match decl.kind with
        | Variant constructors ->
          let canon_ctor = ctor_name in
          let case, ctor =
            match
              List.findi constructors ~f:(fun _ (c : Signature.Constructor.t) ->
                Canonical_name.equal
                  (Type_layout_util.qualify_member ~type_name c.name)
                  canon_ctor)
            with
            | Some found -> found
            | None ->
              raise_s
                [%message
                  "Static_lift: unknown constructor"
                    (type_name : Canonical_name.t)
                    (ctor_name : Canonical_name.t)]
          in
          let arg_tys = List.map ctor.args ~f:subst in
          if List.length arg_tys <> List.length arg_nodes
          then
            raise_s
              [%message
                "Static_lift: constructor arity mismatch"
                  (ctor_name : Canonical_name.t)
                  ~expected:(List.length arg_tys : int)
                  ~got:(List.length arg_nodes : int)];
          let plan = Layout.write_plan layout [] ~case in
          for i = 0 to plan.ptr_words - 1 do
            ptrs.(ptr_off + plan.ptr_index + i) <- Static_data.Ptr_word.Null
          done;
          List.iteri
            (List.zip_exn arg_nodes arg_tys)
            ~f:(fun j (arg_node, arg_ty) ->
              let place = Layout.place layout [ Case case; Field j ] in
              emit_node_into
                t
                ~ty:arg_ty
                ~layout:place.layout
                ~scalars
                ~scalar_off:(scalar_off + place.scalar_offset)
                ~ptrs
                ~ptr_off:(ptr_off + place.ptr_index)
                arg_node);
          (match plan.discriminant with
           | None -> ()
           | Some (Scalar { scalar_offset; scalar }, value) ->
             write_scalar_discriminant
               ~scalars
               ~off:(scalar_off + scalar_offset)
               scalar
               value
           | Some (Ptr { ptr_index }, value) ->
             ptrs.(ptr_off + ptr_index)
             <- (if value = 0
                 then Static_data.Ptr_word.Null
                 else Static_data.Ptr_word.Tag value))
        | Record _ | Alias _ | Abstract ->
          raise_s
            [%message
              "Static_lift: expected variant type"
                (type_name : Canonical_name.t)
                (ctor_name : Canonical_name.t)])
     | expanded ->
       raise_s
         [%message
           "Static_lift: expected variant TCon"
             (ctor_name : Canonical_name.t)
             ~ty:(Type.to_string_hum expanded : string)])
;;

let type_expr_has_package (ty_expr : Syntax.Type_expr.t) =
  let found = ref false in
  let v =
    let base =
      Stag_syntax.Traverse.Visitor.default
        ~enter:(fun () _ -> ())
        ~into_expansions:false
    in
    { base with
      type_expr =
        (fun v () te ->
          (match te.txt with
           | Package _ -> found := true
           | _ -> ());
          Stag_syntax.Traverse.type_expr v () te)
    }
  in
  ignore (Stag_syntax.Traverse.Root.type_expr v () ty_expr : Syntax.Type_expr.t);
  !found
;;

let emit_type_val t (ty_expr : Syntax.Type_expr.t) : Static_id.t Or_error.t =
  if type_expr_has_package ty_expr
  then
    Or_error.error_s
      [%message
        "Stag.Type.t / static lifting of package type expressions is not yet \
         supported"]
  else (
    let sid =
      if has_decl (runtime_types t) type_expr_name
      then (
        let node = Node_lift.type_expr ty_expr in
        Hashtbl.find_or_add t.type_val_memo node ~default:(fun () ->
          emit_boxed_node t ~ty:type_expr_ty node))
      else (
        t.emitted_dummy_static <- true;
        Prog_ctx.add_static_scanned t.prog ~scalar_words:[||] ~ptr_words:[||])
    in
    Hashtbl.set t.type_vals ~key:sid ~data:ty_expr;
    Ok sid)
;;

let emit_static_annot t (annot : Syntax.Annot.t) : Static_id.t =
  let has_package = Option.exists annot.ty ~f:type_expr_has_package in
  let sid =
    match resolve_annot_ty_opt (runtime_types t) with
    | Some annot_ty when not has_package ->
      let node = Node_lift.annot annot in
      Hashtbl.find_or_add t.annot_memo node ~default:(fun () ->
        emit_boxed_node t ~ty:annot_ty node)
    | Some annot_ty ->
      (* Package type expressions cannot yet be lifted to
         [Stag.Syntax.Type_expr.t] for [Stag.Code.erase]; emit a fresh
         (non-interned) valid [Annot.t] placeholder without the package type (so
         no malformed 0-word heap block is ever created AND distinct package
         annotations never share a [sid] in [t.annots]!) and mark
         [emitted_dummy_static] so [Stag.Code.erase] rejects it, while keeping
         the full [annot] in [t.annots] for [Stag.Code.run]. *)
      t.emitted_dummy_static <- true;
      emit_boxed_node
        ~intern:false
        t
        ~ty:annot_ty
        (Node_lift.annot { annot with ty = None })
    | None ->
      t.emitted_dummy_static <- true;
      Prog_ctx.add_static_scanned t.prog ~scalar_words:[||] ~ptr_words:[||]
  in
  Hashtbl.set t.annots ~key:sid ~data:annot;
  sid
;;

module Template = struct
  type t =
    { bytes : Static_id.t
    ; length : int
    ; static_ptrs : Static_id.t option
    }
end

let emit_quote_template
  t
  ~for_quote
  ?viewpoint
  ?splice_tys
  ~types
  ?(captures = [])
  (expr : Typed.Expr.t)
  : Template.t Or_error.t
  =
  let static_ptrs = Queue.create () in
  let static_ptr_memo = Static_id.Table.create () in
  let intern_static_ptr sid =
    Hashtbl.find_or_add static_ptr_memo sid ~default:(fun () ->
      let idx = Queue.length static_ptrs in
      Queue.enqueue static_ptrs sid;
      idx)
  in
  let static_err = ref None in
  let statics : Code_wire.Writer.Statics.t =
    { decl_ref = (fun ref -> intern_static_ptr (emit_decl_ref t ref))
    ; annot = (fun annot -> intern_static_ptr (emit_static_annot t annot))
    ; type_expr =
        (fun ty ->
          match emit_type_val t ty with
          | Ok sid -> intern_static_ptr sid
          | Error err ->
            if Option.is_none !static_err then static_err := Some err;
            0)
    ; viewpoint = Prog_ctx.intern_vp_path t.prog
    ; sealed_ty = (fun ty -> Prog_ctx.intern_sealed_ty t.prog (Some ty))
    }
  in
  let holes : Code_wire.Writer.Holes.t =
    if for_quote
    then
      Of_quote
        { sealed_ty =
            (fun ~index (e : Typed.Expr.t) ->
              match splice_tys with
              | Some tys when index < Array.length tys -> tys.(index)
              | _ -> e.ty)
        }
    else None_
  in
  let%bind { bytes; holes } =
    Code_wire.Writer.write ~statics ~holes ~types ~captures ~viewpoint expr
  in
  let%bind () =
    match !static_err with
    | Some err -> Error err
    | None -> Ok ()
  in
  let%map () =
    match splice_tys with
    | Some tys when holes <> Array.length tys ->
      Or_error.error_s
        [%message
          "Static_lift.emit_quote_template: splice count mismatch"
            ~expected:(Array.length tys : int)
            ~emitted:(holes : int)]
    | _ -> Ok ()
  in
  let tmpl_sid = Prog_ctx.intern_bytes t.prog bytes in
  let static_ptrs_sid_opt =
    if Queue.is_empty static_ptrs
    then None
    else (
      let ptr_words =
        Queue.to_array static_ptrs
        |> Array.map ~f:(fun sid -> Static_data.Ptr_word.Static_addr sid)
      in
      Some (Prog_ctx.intern_constant t.prog ~scalar_words:[||] ~ptr_words))
  in
  { Template.bytes = tmpl_sid
  ; length = String.length bytes
  ; static_ptrs = static_ptrs_sid_opt
  }
;;

let expected_prelude_constructors =
  Canonical_name.Map.of_alist_exn
    [ ( Prelude_type.canonical_name List
      , [ (Prelude_type.Constructor.canonical_name Nil).name
        ; (Prelude_type.Constructor.canonical_name Cons).name
        ] )
    ; ( Prelude_type.canonical_name Option
      , [ (Prelude_type.Constructor.canonical_name None_).name
        ; (Prelude_type.Constructor.canonical_name Some_).name
        ] )
    ; Prelude_name.Stag.Path.t, [ "Name"; "Ref" ]
    ; Prelude_name.Stag.Lit.t, [ "Int"; "Bool"; "String"; "Char"; "Unit" ]
    ; Prelude_name.Stag.Pattern.Rest.t, [ "Closed"; "Open"; "Bind" ]
    ; Prelude_name.Stag.Offset_step.t, [ "Field"; "Poly_field" ]
    ; ( Prelude_name.Stag.Pattern.t
      , [ "Any"
        ; "Var"
        ; "Lit"
        ; "Tuple"
        ; "Array"
        ; "Construct"
        ; "Record"
        ; "Deref"
        ; "Poly_variant"
        ; "Poly_record"
        ; "Exception"
        ; "Or"
        ] )
    ; ( Prelude_name.Stag.Expr.t
      , [ "Lit"
        ; "Var"
        ; "App"
        ; "Let"
        ; "Let_nonrec"
        ; "Seq"
        ; "Let_mut"
        ; "Assign"
        ; "Store"
        ; "Fun"
        ; "Splice"
        ; "Quote"
        ; "Tuple"
        ; "Array"
        ; "Index"
        ; "Index_set"
        ; "Deref"
        ; "Construct"
        ; "Record"
        ; "Field"
        ; "Record_update"
        ; "Type"
        ; "Match"
        ; "Poly_record"
        ; "Poly_field"
        ; "Poly_extend"
        ; "Poly_restrict"
        ; "Poly_update"
        ; "Poly_variant"
        ; "Expect"
        ; "Struct_quote"
        ; "Stack"
        ; "Exclave"
        ; "Region"
        ; "Nontail"
        ; "Annotated"
        ; "Forget"
        ; "Attributed"
        ; "Addr"
        ; "Offset"
        ; "At_offset"
        ; "Sealed"
        ] )
    ]
;;

let check_prelude_variant_order
  ~type_name
  (ctors : Signature.Constructor.t list)
  =
  match Map.find expected_prelude_constructors type_name with
  | None -> Ok ()
  | Some expected ->
    let actual = List.map ctors ~f:(fun c -> c.name) in
    if List.equal String.equal expected actual
    then Ok ()
    else
      Or_error.error_s
        [%message
          "Static_lift.emit_erase_layout_desc: prelude variant constructor \
           order drifted from c_runtime/stag_quote.h"
            (type_name : Canonical_name.t)
            (expected : string list)
            (actual : string list)]
;;

let expand_ty_for_erase rt_types ty =
  let rec go ~fuel ty =
    if fuel <= 0
    then Type.canonical_ty ty
    else (
      match Type.canonical_ty ty with
      | Type.TCon (name, args) as ty ->
        if Canonical_name.equal name type_expr_name
           || Prelude_type.is_ref_name name
           || Option.equal
                Prelude_type.equal
                (Prelude_type.find name)
                (Some Sealed_expr)
        then ty
        else (
          match
            Runtime_types.Resolver.find (Runtime_types.resolver rt_types) name
          with
          | Some ({ kind = Alias body; _ } as decl) ->
            let subst = Type_layout_util.subst_decl_params decl args in
            go ~fuel:(fuel - 1) (subst body)
          | Some _ | None -> ty)
      | other -> other)
  in
  go ~fuel:128 ty
;;

module Lift_field_desc = struct
  type t =
    { scalar_offset : int
    ; ptr_index : int
    ; ty_id : int
    }
end

module Lift_case_desc = struct
  type t =
    { zero_ptr_index : int
    ; zero_ptr_words : int
    ; disc_kind : int
    ; disc_pos : int
    ; disc_val : int64
    ; fields : Lift_field_desc.t list
    }
end

module Lift_ty_desc = struct
  type t =
    | Unit
    | Int
    | Bool
    | Char
    | String
    | Raw_ptr
    | Static_copy of
        { scalar_bytes : int
        ; ptr_words : int
        }
    | Box of
        { elem_ty_id : int
        ; elem_scalar_bytes : int
        ; elem_ptr_words : int
        }
    | Ptr of
        { elem_ty_id : int
        ; elem_scalar_bytes : int
        ; elem_ptr_words : int
        }
    | Product of Lift_field_desc.t list
    | Variant of Lift_case_desc.t list
    | Sealed_expr
end

let emit_erase_layout_desc t : (Static_id.t * int * Static_id.t) Or_error.t =
  if t.emitted_dummy_static
  then
    Or_error.error_string
      "Static_lift.emit_erase_layout_desc: dummy Type_val/Annot static blocks \
       were emitted before Stag.Expr.t / Stag.Type_expr.t were available"
  else (
    match t.erase_layout_desc with
    | Some cached -> Ok cached
    | None ->
      let rt_types = runtime_types t in
      let resolver = Runtime_types.resolver rt_types in
      let%bind annot_ty =
        match resolve_annot_ty_opt rt_types with
        | Some ty -> Ok ty
        | None ->
          Or_error.error_s
            [%message
              "Static_lift.emit_erase_layout_desc: missing Stag.Expr.t \
               declaration"
                (expr_name : Canonical_name.t)]
      in
      let annot_key = Mono_type.Subst.key_of_concrete_ty annot_ty in
      let key_to_id : int Mono_type.Key.Table.t =
        Mono_type.Key.Table.create ()
      in
      let descs = ref (Array.create ~len:32 None) in
      let next_id = ref 0 in
      let reserve_id () =
        let id = !next_id in
        incr next_id;
        if id >= Array.length !descs
        then (
          let next = Array.create ~len:(Array.length !descs * 2) None in
          Array.blit
            ~src:!descs
            ~src_pos:0
            ~dst:next
            ~dst_pos:0
            ~len:(Array.length !descs);
          descs := next);
        id
      in
      let rec intern_ty ty : int Or_error.t =
        let ty = expand_ty_for_erase rt_types ty in
        let key = Mono_type.Subst.key_of_concrete_ty ty in
        match Hashtbl.find key_to_id key with
        | Some id -> Ok id
        | None ->
          let id = reserve_id () in
          Hashtbl.set key_to_id ~key ~data:id;
          let%bind layout = Type_layout_util.layout_of_ty rt_types ty in
          let%map desc =
            if Mono_type.Key.equal key annot_key
            then
              Ok
                (Lift_ty_desc.Static_copy
                   { scalar_bytes = Layout.scalar_bytes layout
                   ; ptr_words = Layout.ptr_words layout
                   })
            else (
              match ty with
              | TTuple elem_tys ->
                let%map fields =
                  List.foldi elem_tys ~init:(Ok []) ~f:(fun i acc elem_ty ->
                    let%bind acc in
                    let place = Layout.place layout [ Field i ] in
                    let%map ty_id = intern_ty elem_ty in
                    { Lift_field_desc.scalar_offset = place.scalar_offset
                    ; ptr_index = place.ptr_index
                    ; ty_id
                    }
                    :: acc)
                  >>| List.rev
                in
                Lift_ty_desc.Product fields
              | TRecord { row; _ } ->
                let entries = Mono_type.Subst.sorted_concrete_row_entries row in
                let%map fields =
                  List.foldi
                    entries
                    ~init:(Ok [])
                    ~f:(fun i acc (_, field_ty) ->
                      let%bind acc in
                      let place = Layout.place layout [ Field i ] in
                      let%map ty_id = intern_ty field_ty in
                      { Lift_field_desc.scalar_offset = place.scalar_offset
                      ; ptr_index = place.ptr_index
                      ; ty_id
                      }
                      :: acc)
                  >>| List.rev
                in
                Lift_ty_desc.Product fields
              | TCon (type_name, args) ->
                let emit_box_or_ptr ~make args =
                  let%bind elem_ty =
                    match Type_layout_util.extract_single_ty_arg args with
                    | Some t -> Ok t
                    | None ->
                      Or_error.error_s
                        [%message
                          "Static_lift.emit_erase_layout_desc: malformed \
                           box/ptr"
                            (type_name : Canonical_name.t)]
                  in
                  let%bind elem_layout =
                    Type_layout_util.layout_of_ty rt_types elem_ty
                  in
                  let%map elem_ty_id = intern_ty elem_ty in
                  let elem_scalar_bytes = Layout.scalar_bytes elem_layout in
                  let elem_ptr_words = Layout.ptr_words elem_layout in
                  make ~elem_ty_id ~elem_scalar_bytes ~elem_ptr_words
                in
                (match Builtin_type.find_kind type_name, args with
                 | Some Unit, [] -> Ok Lift_ty_desc.Unit
                 | Some Int, [] -> Ok Lift_ty_desc.Int
                 | Some Bool, [] -> Ok Lift_ty_desc.Bool
                 | Some Char, [] -> Ok Lift_ty_desc.Char
                 | Some String, [] -> Ok Lift_ty_desc.String
                 | Some Box, args ->
                   emit_box_or_ptr
                     ~make:
                       (fun
                         ~elem_ty_id ~elem_scalar_bytes ~elem_ptr_words ->
                       Lift_ty_desc.Box
                         { elem_ty_id; elem_scalar_bytes; elem_ptr_words })
                     args
                 | Some Ptr, args ->
                   emit_box_or_ptr
                     ~make:
                       (fun
                         ~elem_ty_id ~elem_scalar_bytes ~elem_ptr_words ->
                       Lift_ty_desc.Ptr
                         { elem_ty_id; elem_scalar_bytes; elem_ptr_words })
                     args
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
                   , args ) ->
                   if Prelude_type.is_ref_name type_name
                   then Ok Lift_ty_desc.Raw_ptr
                   else if Option.equal
                             Prelude_type.equal
                             (Prelude_type.find type_name)
                             (Some Sealed_expr)
                   then Ok Lift_ty_desc.Sealed_expr
                   else if Canonical_name.equal type_name type_expr_name
                           && List.is_empty args
                   then
                     Ok
                       (Lift_ty_desc.Static_copy
                          { scalar_bytes = Layout.scalar_bytes layout
                          ; ptr_words = Layout.ptr_words layout
                          })
                   else (
                     let%bind decl =
                       match Runtime_types.Resolver.find resolver type_name with
                       | Some decl -> Ok decl
                       | None ->
                         Or_error.error_s
                           [%message
                             "Static_lift.emit_erase_layout_desc: unknown type"
                               (type_name : Canonical_name.t)]
                     in
                     let subst = Type_layout_util.subst_decl_params decl args in
                     match decl.kind with
                     | Record fields ->
                       let%map fields =
                         List.foldi
                           fields
                           ~init:(Ok [])
                           ~f:(fun i acc (field : Signature.Field.t) ->
                             let%bind acc in
                             let place = Layout.place layout [ Field i ] in
                             let%map ty_id = intern_ty (subst field.ty) in
                             { Lift_field_desc.scalar_offset =
                                 place.scalar_offset
                             ; ptr_index = place.ptr_index
                             ; ty_id
                             }
                             :: acc)
                         >>| List.rev
                       in
                       Lift_ty_desc.Product fields
                     | Variant ctors ->
                       let%bind () =
                         check_prelude_variant_order ~type_name ctors
                       in
                       let%map cases =
                         List.foldi
                           ctors
                           ~init:(Ok [])
                           ~f:(fun case acc (ctor : Signature.Constructor.t) ->
                             let%bind acc in
                             let plan = Layout.write_plan layout [] ~case in
                             let%bind disc_kind, disc_pos, disc_val =
                               match plan.discriminant with
                               | None -> Ok (0, 0, 0L)
                               | Some (Scalar { scalar_offset; scalar = I8 }, v)
                                 -> Ok (1, scalar_offset, Int64.of_int v)
                               | Some (Scalar { scalar_offset; scalar = I16 }, v)
                                 -> Ok (2, scalar_offset, Int64.of_int v)
                               | Some (Scalar { scalar_offset; scalar = I32 }, v)
                                 -> Ok (3, scalar_offset, Int64.of_int v)
                               | Some
                                   ( Scalar
                                       { scalar_offset; scalar = I64 | Code }
                                   , v ) -> Ok (4, scalar_offset, Int64.of_int v)
                               | Some (Ptr { ptr_index }, v) ->
                                 Ok (5, ptr_index, Int64.of_int v)
                               | Some (Scalar { scalar = F32 | F64; _ }, _) ->
                                 Or_error.error_string
                                   "Static_lift.emit_erase_layout_desc: \
                                    unexpected float discriminant"
                             in
                             let%map fields =
                               List.foldi
                                 ctor.args
                                 ~init:(Ok [])
                                 ~f:(fun j acc arg_ty ->
                                   let%bind acc in
                                   let place =
                                     Layout.place layout [ Case case; Field j ]
                                   in
                                   let%map ty_id = intern_ty (subst arg_ty) in
                                   { Lift_field_desc.scalar_offset =
                                       place.scalar_offset
                                   ; ptr_index = place.ptr_index
                                   ; ty_id
                                   }
                                   :: acc)
                               >>| List.rev
                             in
                             { Lift_case_desc.zero_ptr_index = plan.ptr_index
                             ; zero_ptr_words = plan.ptr_words
                             ; disc_kind
                             ; disc_pos
                             ; disc_val
                             ; fields
                             }
                             :: acc)
                         >>| List.rev
                       in
                       Lift_ty_desc.Variant cases
                     | Alias _ | Abstract ->
                       Or_error.error_s
                         [%message
                           "Static_lift.emit_erase_layout_desc: unexpected \
                            decl kind"
                             (type_name : Canonical_name.t)]))
              | other ->
                Or_error.error_s
                  [%message
                    "Static_lift.emit_erase_layout_desc: unsupported type in \
                     Stag.Expr.t graph"
                      ~ty:(Type.to_string_hum other : string)])
          in
          !descs.(id) <- Some desc;
          id
      in
      let%bind root_id = intern_ty expr_ty in
      let%map root_layout = Type_layout_util.layout_of_ty rt_types expr_ty in
      let num_types = !next_id in
      let w = Bin_writer.create ~cap:1024 () in
      Bin_writer.write_u32 w num_types;
      Bin_writer.write_u32 w root_id;
      Bin_writer.write_u32 w (Layout.scalar_bytes root_layout);
      Bin_writer.write_u32 w (Layout.ptr_words root_layout);
      let write_fields fields =
        Bin_writer.write_u32 w (List.length fields);
        List.iter fields ~f:(fun (f : Lift_field_desc.t) ->
          Bin_writer.write_u32 w f.scalar_offset;
          Bin_writer.write_u32 w f.ptr_index;
          Bin_writer.write_u32 w f.ty_id)
      in
      for i = 0 to num_types - 1 do
        match Option.value_exn !descs.(i) with
        | Unit -> Bin_writer.write_u8 w 0
        | Int -> Bin_writer.write_u8 w 1
        | Bool -> Bin_writer.write_u8 w 2
        | Char -> Bin_writer.write_u8 w 3
        | String -> Bin_writer.write_u8 w 4
        | Raw_ptr -> Bin_writer.write_u8 w 5
        | Static_copy { scalar_bytes; ptr_words } ->
          Bin_writer.write_u8 w 6;
          Bin_writer.write_u32 w scalar_bytes;
          Bin_writer.write_u32 w ptr_words
        | Box { elem_ty_id; elem_scalar_bytes; elem_ptr_words } ->
          Bin_writer.write_u8 w 7;
          Bin_writer.write_u32 w elem_ty_id;
          Bin_writer.write_u32 w elem_scalar_bytes;
          Bin_writer.write_u32 w elem_ptr_words
        | Ptr { elem_ty_id; elem_scalar_bytes; elem_ptr_words } ->
          Bin_writer.write_u8 w 8;
          Bin_writer.write_u32 w elem_ty_id;
          Bin_writer.write_u32 w elem_scalar_bytes;
          Bin_writer.write_u32 w elem_ptr_words
        | Product fields ->
          Bin_writer.write_u8 w 9;
          write_fields fields
        | Variant cases ->
          Bin_writer.write_u8 w 10;
          Bin_writer.write_u32 w (List.length cases);
          List.iter cases ~f:(fun (c : Lift_case_desc.t) ->
            Bin_writer.write_u32 w c.zero_ptr_index;
            Bin_writer.write_u32 w c.zero_ptr_words;
            Bin_writer.write_u8 w c.disc_kind;
            Bin_writer.write_u32 w c.disc_pos;
            Bin_writer.write_u64 w c.disc_val;
            write_fields c.fields)
        | Sealed_expr -> Bin_writer.write_u8 w 11
      done;
      let bytes = Bin_writer.contents w in
      let desc_sid = Prog_ctx.intern_bytes t.prog bytes in
      let annot_none_sid = emit_static_annot t Syntax.Annot.none in
      let lsp_sid =
        Prog_ctx.intern_constant
          t.prog
          ~scalar_words:[||]
          ~ptr_words:[| Static_data.Ptr_word.Static_addr annot_none_sid |]
      in
      let result = desc_sid, String.length bytes, lsp_sid in
      t.erase_layout_desc <- Some result;
      result)
;;

let expr_layout t = Type_layout_util.layout_of_ty_exn (runtime_types t) expr_ty
let decl_refs t = Hashtbl.to_alist t.decl_refs
let annots t = Hashtbl.to_alist t.annots
let type_vals t = Hashtbl.to_alist t.type_vals
