open! Import

let symbol
  text
  ?(children = [])
  ?detail
  ~kind
  ~(loc : Loc.t)
  ~(name_loc : Loc.t)
  name
  =
  let range = Text.range_of_loc text in
  Lsp_types.DocumentSymbol.create
    ~name
    ?detail
    ~kind
    ~range:(range (Loc.merge loc name_loc))
    ~selectionRange:(range name_loc)
    ~children
    ()
;;

let type_decl_symbol
  text
  ~loc
  ({ name; params = _; kind; nonrec_ = _ } : Syntax.Type_decl.t)
  =
  let member ~kind (name : Syntax.Name.t) =
    symbol text ~kind ~loc:name.loc ~name_loc:name.loc name.txt
  in
  let rec symbols : Syntax.Type_decl.Kind.t -> _ = function
    | Malformed kind -> symbols kind
    | Variant constructors ->
      ( Lsp_types.SymbolKind.Enum
      , List.map constructors ~f:(fun (name, _) -> member ~kind:EnumMember name)
      )
    | Record fields ->
      Struct, List.map fields ~f:(fun (name, _) -> member ~kind:Field name)
    | Alias _ | Abstract | Abstract_unsized | Splice _ -> Class, []
  in
  let symbol_kind, children = symbols kind in
  symbol text ~children ~kind:symbol_kind ~loc ~name_loc:name.loc name.txt
;;

let rec of_module_type text (mty : Syntax.Module_type.t) =
  match mty.txt with
  | Sig items -> List.concat_map items ~f:(of_sig_item text)
  | Functor (_, result) -> of_module_type text result
  | With (mty, _) -> of_module_type text mty
  | Path _ -> []

and of_sig_item text (item : Syntax.Module_type.Item.t) =
  let symbol = symbol text in
  let loc = item.loc in
  match item.txt with
  | Val { name; mut_ = _; ty } ->
    [ symbol
        ~kind:(if Syntax_names.is_function_type ty then Function else Variable)
        ~loc
        ~name_loc:name.loc
        name.txt
    ]
  | Type decl -> [ type_decl_symbol text ~loc decl ]
  | Exception (name, _) ->
    [ symbol
        ~detail:"exception"
        ~kind:Constructor
        ~loc
        ~name_loc:name.loc
        name.txt
    ]
  | Module (name, mty) ->
    [ symbol
        ~children:(of_module_type text mty)
        ~kind:Module
        ~loc
        ~name_loc:name.loc
        name.txt
    ]
  | Module_alias (name, _) ->
    [ symbol ~kind:Module ~loc ~name_loc:name.loc name.txt ]
  | Implicit_module { name; mty; _ } ->
    [ symbol
        ~children:(of_module_type text mty)
        ~detail:"implicit"
        ~kind:Module
        ~loc
        ~name_loc:name.loc
        name.txt
    ]
  | Module_type (name, mty) ->
    [ symbol
        ~children:(of_module_type text mty)
        ~kind:Interface
        ~loc
        ~name_loc:name.loc
        name.txt
    ]
  | Include mty -> of_module_type text mty
  | Apply (_, inner) -> of_sig_item text inner
  | Include_apply (_, items) -> List.concat_map items ~f:(of_sig_item text)
  | Default_modality _ | Include_splice _ | Default_apply _ | Apply_rest _ -> []
;;

let of_toplevels text toplevels =
  let symbol = symbol text in
  let rec of_toplevel (toplevel : Syntax.Toplevel.t) =
    let loc = toplevel.loc in
    match toplevel.txt with
    | Let (name, implicit_params, bindings, _, body)
    | Let_nonrec (name, implicit_params, bindings, _, body) ->
      let is_function =
        (not (List.is_empty implicit_params))
        || (not (List.is_empty bindings))
        ||
        match body.txt with
        | Fun _ -> true
        | _ -> false
      in
      [ symbol
          ~kind:(if is_function then Function else Variable)
          ~loc
          ~name_loc:name.loc
          name.txt
      ]
    | Let_mut (name, _, _) ->
      [ symbol ~kind:Variable ~loc ~name_loc:name.loc name.txt ]
    | External { name; _ } ->
      [ symbol
          ~detail:"external"
          ~kind:Function
          ~loc
          ~name_loc:name.loc
          name.txt
      ]
    | Type decl -> [ type_decl_symbol text ~loc decl ]
    | Exception (name, _) | Malformed_exception (name, _) ->
      [ symbol
          ~detail:"exception"
          ~kind:Constructor
          ~loc
          ~name_loc:name.loc
          name.txt
      ]
    | Module (name, toplevels) ->
      [ symbol
          ~children:(List.concat_map toplevels ~f:of_toplevel)
          ~kind:Module
          ~loc
          ~name_loc:name.loc
          name.txt
      ]
    | Sealed_module (name, _, body) ->
      [ symbol
          ~children:
            (List.concat_map (Syntax.Sealed_body.toplevels body) ~f:of_toplevel)
          ~kind:Module
          ~loc
          ~name_loc:name.loc
          name.txt
      ]
    | Module_alias (name, _, _) ->
      [ symbol ~kind:Module ~loc ~name_loc:name.loc name.txt ]
    | Module_type (name, mty) ->
      [ symbol
          ~children:(of_module_type text mty)
          ~kind:Interface
          ~loc
          ~name_loc:name.loc
          name.txt
      ]
    | Functor { name; params = _; result = _; body } ->
      [ symbol
          ~children:(List.concat_map body ~f:of_toplevel)
          ~kind:Module
          ~loc
          ~name_loc:name.loc
          name.txt
      ]
    | Module_apply { name; mty = _; functor_ = _; args = _ } ->
      [ symbol ~kind:Module ~loc ~name_loc:name.loc name.txt ]
    | Implicit_module
        { name; type_params = _; implicit_params = _; mty = _; rhs } ->
      let children =
        match rhs with
        | Implicit_struct toplevels -> List.concat_map toplevels ~f:of_toplevel
        | Implicit_alias _ | Implicit_apply _ -> []
      in
      [ symbol
          ~children
          ~detail:"implicit"
          ~kind:Module
          ~loc
          ~name_loc:name.loc
          name.txt
      ]
    | Module_splice (name, _, expansion) ->
      [ symbol
          ~children:(of_expansion expansion)
          ~detail:"splice"
          ~kind:Module
          ~loc
          ~name_loc:name.loc
          name.txt
      ]
    | Expect_test { name; body = _ } ->
      [ symbol
          ~detail:"expect test"
          ~kind:Event
          ~loc
          ~name_loc:name.loc
          name.txt
      ]
    | Bench { name; param = _; body = _ } ->
      [ symbol ~detail:"bench" ~kind:Event ~loc ~name_loc:name.loc name.txt ]
    | Include (_, expansion) -> of_expansion expansion
    | Attributed (toplevel, _) -> of_toplevel toplevel
    | Apply (_, inner) -> of_toplevel inner
    | Include_apply (_, items) -> List.concat_map items ~f:of_toplevel
    | Attribute _ | Default_apply _ | Apply_rest _ -> []
  and of_expansion expansion =
    Option.value_map expansion ~default:[] ~f:(fun expansion ->
      List.concat_map expansion.txt ~f:of_toplevel)
  in
  List.concat_map toplevels ~f:of_toplevel
;;

let of_interface text interface =
  List.concat_map (Interface.items interface) ~f:(of_sig_item text)
;;
