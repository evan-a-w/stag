open! Import

module Kind = struct
  type t =
    | Module
    | Module_type
    | Type
    | Constructor
    | Field
    | Poly_field
    | Poly_tag
    | Value
    | Forgotten
    | Let of { is_function : bool }
    | Parameter
    | Pattern_var
  [@@deriving sexp_of, equal]
end

module Occurrence = struct
  type t =
    { loc : Loc.t
    ; kind : Kind.t
    ; path : string list
    ; declaration : bool
    ; quoted : bool
    }
  [@@deriving sexp_of]
end

type add = ?declaration:bool -> kind:Kind.t -> loc:Loc.t -> string list -> unit

let decl_path ~(add : add) ~kind ~loc : Syntax.Decl_path.t -> unit = function
  | Path path | Root path ->
    add ~kind ~loc (List.map path ~f:Syntax.Path.Segment.name)
  | Resolved _ | Resolved_module _ -> ()
;;

let rec is_function_type (ty : Syntax.Type_expr.t) =
  match ty.txt with
  | Arrow _ | Curried_arrow _ | Implicit_arrow _ | Coroutine _ | Unboxed_arrow _
    -> true
  | Moded (inner, _)
  | Write_mode (inner, _)
  | Modality (inner, _)
  | Constrained (inner, _)
  | Bounded (inner, _)
  | Recursive (inner, _) -> is_function_type inner
  | Var _
  | Wildcard
  | Con _
  | Tuple _
  | Code _
  | Record _
  | Variant _
  | Mut _
  | Immut _
  | Maybe_mut _
  | Maybe_present _
  | Package _
  | Splice _ -> false
;;

let collect ?(walk_expansion = Fn.const true) f =
  let occurrences = Queue.create () in
  let add ?(declaration = false) ~quoted ~kind ~loc path =
    if not (Loc.is_none loc)
    then
      Queue.enqueue
        occurrences
        { Occurrence.loc; kind; path; declaration; quoted }
  in
  let rec walk_toplevels ?(quoted = false) toplevels =
    List.iter toplevels ~f:(walk_toplevel ~quoted)
  and walk_type_decl
    ~quoted
    ({ name = type_name; params = _; kind; nonrec_ = _ } : Syntax.Type_decl.t)
    =
    let add = add ~quoted in
    let name ?declaration kind (name : Syntax.Name.t) =
      add ?declaration ~kind ~loc:name.loc [ name.txt ]
    in
    let type_expr = walk_type_expr ~quoted in
    let expr = walk_expr ~quoted in
    name ~declaration:true Type type_name;
    let rec decl_kind : Syntax.Type_decl.Kind.t -> unit = function
      | Variant constructors ->
        List.iter constructors ~f:(fun (constructor, args) ->
          name ~declaration:true Constructor constructor;
          List.iter args ~f:type_expr)
      | Record fields ->
        List.iter fields ~f:(fun (field, ty) ->
          name ~declaration:true Field field;
          type_expr ty)
      | Alias ty -> type_expr ty
      | Splice e -> expr e.txt
      | Abstract | Abstract_unsized -> ()
      | Malformed kind -> decl_kind kind
    in
    decl_kind kind
  and walk_module_type ~quoted (mty : Syntax.Module_type.t) =
    let add = add ~quoted in
    match mty.txt with
    | Path path -> decl_path ~add ~kind:Kind.Module_type ~loc:mty.loc path
    | Sig items -> List.iter items ~f:(walk_sig_item ~quoted)
    | Functor ((param_name, param), result) ->
      add
        ~declaration:true
        ~kind:Kind.Module
        ~loc:param_name.loc
        [ param_name.txt ];
      walk_module_type ~quoted param;
      walk_module_type ~quoted result
    | With (mty, constraint_) ->
      walk_module_type ~quoted mty;
      (match constraint_ with
       | With_type (modules, decl) ->
         List.iter modules ~f:(fun (m : Syntax.Name.t) ->
           add ~kind:Kind.Module ~loc:m.loc [ m.txt ]);
         walk_type_decl ~quoted decl
       | With_module (lhs, path) ->
         add ~kind:Kind.Module ~loc:lhs.loc [ lhs.txt ];
         decl_path ~add ~kind:Module ~loc:path.loc path.txt)
  and walk_sig_item ~quoted (item : Syntax.Module_type.Item.t) =
    let add = add ~quoted in
    let name ?declaration kind (name : Syntax.Name.t) =
      add ?declaration ~kind ~loc:name.loc [ name.txt ]
    in
    let type_expr = walk_type_expr ~quoted in
    match item.txt with
    | Type decl -> walk_type_decl ~quoted decl
    | Val { name = val_name; mut_ = _; ty } ->
      add
        ~declaration:true
        ~kind:(Kind.Let { is_function = is_function_type ty })
        ~loc:val_name.loc
        [ val_name.txt ];
      type_expr ty
    | Exception (exn, args) ->
      name ~declaration:true Constructor exn;
      List.iter args ~f:type_expr
    | Module (module_name, mty) ->
      name ~declaration:true Module module_name;
      walk_module_type ~quoted mty
    | Module_alias (module_name, target) ->
      name ~declaration:true Module module_name;
      decl_path ~add ~kind:Module ~loc:target.loc target.txt
    | Implicit_module
        { name = module_name
        ; type_params = _
        ; implicit_params
        ; mty
        ; fallback = _
        } ->
      name ~declaration:true Module module_name;
      walk_implicit_params ~quoted implicit_params;
      walk_module_type ~quoted mty
    | Module_type (mty_name, mty) ->
      name ~declaration:true Kind.Module_type mty_name;
      walk_module_type ~quoted mty
    | Include mty -> walk_module_type ~quoted mty
    | Include_splice e -> walk_expr ~quoted e
    | Apply (m, inner) ->
      walk_macro ~quoted m;
      walk_sig_item ~quoted inner
    | Include_apply (m, items) ->
      walk_macro ~quoted m;
      List.iter items ~f:(walk_sig_item ~quoted)
    | Default_apply m | Apply_rest m -> walk_macro ~quoted m
  and walk_macro ~quoted (m : Syntax.Macro.t) =
    match m.txt with
    | Path p -> decl_path ~add:(add ~quoted) ~kind:Kind.Value ~loc:p.loc p.txt
    | Expr e -> walk_expr ~quoted e
  and walk_implicit_params ~quoted params =
    let add = add ~quoted in
    List.iter params ~f:(fun ((param : Syntax.Name.t), mty) ->
      add ~declaration:true ~kind:Kind.Module ~loc:param.loc [ param.txt ];
      walk_module_type ~quoted mty)
  and walk_toplevel ~quoted (toplevel : Syntax.Toplevel.t) =
    let add = add ~quoted in
    let name ?declaration kind (name : Syntax.Name.t) =
      add ?declaration ~kind ~loc:name.loc [ name.txt ]
    in
    let type_expr = walk_type_expr ~quoted in
    let expr = walk_expr ~quoted in
    let type_decl = walk_type_decl ~quoted in
    let module_type = walk_module_type ~quoted in
    match toplevel.txt with
    | Let (binder, implicit_params, bindings, annot, body)
    | Let_nonrec (binder, implicit_params, bindings, annot, body) ->
      let_
        ~quoted
        ~add
        ~type_expr
        (Syntax.Binder.Name binder)
        implicit_params
        bindings
        annot
        body;
      expr body
    | Let_mut (binder, annot, body) ->
      let_ ~quoted ~add ~type_expr (Syntax.Binder.Name binder) [] [] annot body;
      expr body
    | Type decl -> type_decl decl
    | Exception (exn, args) | Malformed_exception (exn, args) ->
      name ~declaration:true Constructor exn;
      List.iter args ~f:type_expr
    | External { name = ext; ty; symbol = _ } ->
      add
        ~declaration:true
        ~kind:(Kind.Let { is_function = true })
        ~loc:ext.loc
        [ ext.txt ];
      type_expr ty
    | Module (module_name, toplevels) ->
      name ~declaration:true Module module_name;
      walk_toplevels ~quoted toplevels
    | Module_splice (module_name, body, expansion) ->
      name ~declaration:true Module module_name;
      expr body;
      expansion_toplevels expansion
    | Include (body, expansion) ->
      expr body;
      expansion_toplevels expansion
    | Expect_test { name = _; body } -> expr body
    | Bench { name = _; param; body } ->
      Option.iter param ~f:(fun { name = param; args } ->
        name ~declaration:true Kind.Parameter param;
        List.iter args ~f:expr);
      expr body
    | Attributed (toplevel, _) -> walk_toplevel ~quoted toplevel
    | Sealed_module (module_name, mty, body) ->
      name ~declaration:true Module module_name;
      module_type mty;
      walk_toplevels ~quoted (Syntax.Sealed_body.toplevels body)
    | Module_alias (module_name, mty, target) ->
      name ~declaration:true Module module_name;
      Option.iter mty ~f:module_type;
      decl_path ~add ~kind:Module ~loc:target.loc target.txt
    | Module_type (mty_name, mty) ->
      name ~declaration:true Kind.Module_type mty_name;
      module_type mty
    | Functor { name = module_name; params; result; body } ->
      name ~declaration:true Module module_name;
      List.iter params ~f:(fun (param, mty) ->
        name ~declaration:true Module param;
        module_type mty);
      Option.iter result ~f:module_type;
      walk_toplevels ~quoted body
    | Module_apply { name = module_name; mty; functor_; args } ->
      name ~declaration:true Module module_name;
      Option.iter mty ~f:module_type;
      decl_path ~add ~kind:Module ~loc:functor_.loc functor_.txt;
      List.iter args ~f:(function
        | Arg_path path -> decl_path ~add ~kind:Module ~loc:path.loc path.txt
        | Arg_struct toplevels -> walk_toplevels ~quoted toplevels.txt)
    | Implicit_module
        { name = module_name; type_params = _; implicit_params; mty; rhs } ->
      name ~declaration:true Module module_name;
      walk_implicit_params ~quoted implicit_params;
      Option.iter mty ~f:module_type;
      (match rhs with
       | Implicit_struct body -> walk_toplevels ~quoted body
       | Implicit_alias target ->
         decl_path ~add ~kind:Module ~loc:target.loc target.txt
       | Implicit_apply { functor_; args } ->
         decl_path ~add ~kind:Module ~loc:functor_.loc functor_.txt;
         List.iter args ~f:(function
           | Arg_path path -> decl_path ~add ~kind:Module ~loc:path.loc path.txt
           | Arg_struct toplevels -> walk_toplevels ~quoted toplevels.txt))
    | Attribute _ -> ()
    | Apply (m, inner) ->
      walk_macro ~quoted m;
      walk_toplevel ~quoted inner
    | Include_apply (m, items) ->
      walk_macro ~quoted m;
      walk_toplevels ~quoted items
    | Default_apply m | Apply_rest m -> walk_macro ~quoted m
  and expansion_toplevels = function
    | Some (expansion : Syntax.Toplevel.t list Located.t)
      when walk_expansion expansion -> walk_toplevels expansion.txt
    | Some _ | None -> ()
  and let_
    ~quoted
    ~(add : add)
    ~type_expr
    (binder : Syntax.Binder.t)
    implicit_params
    bindings
    annot
    body
    =
    let is_function =
      (not (List.is_empty implicit_params))
      || (not (List.is_empty bindings))
      ||
      match (body : Syntax.Expr.t).txt with
      | Fun _ | Coroutine _ -> true
      | _ -> false
    in
    add
      ~declaration:true
      ~kind:(Kind.Let { is_function })
      ~loc:(Syntax.Binder.loc binder)
      [ Syntax.Binder.to_string binder ];
    walk_implicit_params ~quoted implicit_params;
    walk_bindings ~add ~type_expr bindings;
    Option.iter annot.Syntax.Annot.ty ~f:type_expr
  and walk_bindings ~(add : add) ~type_expr bindings =
    List.iter bindings ~f:(fun ((binder : Syntax.Binder.t), annot) ->
      add
        ~declaration:true
        ~kind:Kind.Parameter
        ~loc:(Syntax.Binder.loc binder)
        [ Syntax.Binder.to_string binder ];
      Option.iter annot.Syntax.Annot.ty ~f:type_expr)
  and walk_type_expr ~quoted (ty : Syntax.Type_expr.t) =
    let add = add ~quoted in
    let recurse = walk_type_expr ~quoted in
    match ty.txt with
    | Var _ | Wildcard -> ()
    | Con (path, args) ->
      decl_path ~add ~kind:Kind.Type ~loc:path.loc path.txt;
      List.iter args ~f:(function
        | Ty ty -> recurse ty
        | Row row -> walk_row ~quoted ~kind:Kind.Poly_field row
        | Mode _ -> ())
    | Arrow (a, b) | Curried_arrow (a, _, b) ->
      recurse a;
      recurse b
    | Implicit_arrow (param_name, mty, b) ->
      add
        ~declaration:true
        ~kind:Kind.Module
        ~loc:param_name.loc
        [ param_name.txt ];
      walk_module_type ~quoted mty;
      recurse b
    | Tuple tys -> List.iter tys ~f:recurse
    | Code { inner; context } ->
      recurse inner;
      walk_row ~quoted ~kind:Kind.Poly_field context
    | Record row -> walk_row ~quoted ~kind:Kind.Poly_field row
    | Variant row -> walk_row ~quoted ~kind:Kind.Poly_tag row
    | Mut ty
    | Immut ty
    | Maybe_mut (_, ty)
    | Maybe_present (_, ty)
    | Moded (ty, _)
    | Write_mode (ty, _)
    | Recursive (ty, _)
    | Modality (ty, _) -> recurse ty
    | Constrained (ty, cs) ->
      recurse ty;
      List.iter cs ~f:(function
        | Syntax.Mode_expr.Constraint.Row_implicit { sig_path; _ } ->
          decl_path ~add ~kind:Kind.Module_type ~loc:sig_path.loc sig_path.txt
        | Submode _ | Pointer_free _ | Unsized _ -> ())
    | Bounded (ty, bounds) ->
      recurse ty;
      List.iter bounds ~f:(fun (bound : Syntax.Type_expr.Bound.t) ->
        match bound.txt with
        | Row_bound { lower; upper; _ } ->
          walk_row ~quoted ~kind:Kind.Poly_field lower;
          walk_row ~quoted ~kind:Kind.Poly_field upper
        | Presence_bound _ -> ()
        | Equal { left; right; _ } ->
          recurse left;
          recurse right
        | Assign { ty; _ } -> recurse ty)
    | Splice e -> walk_expr ~quoted e
    | Package mty -> walk_module_type ~quoted mty
    | Coroutine { arg; yield; ret; frame } ->
      recurse arg;
      recurse yield;
      recurse ret;
      Option.iter frame ~f:(function
        | Wildcard _ -> ()
        | Type ty -> recurse ty)
    | Unboxed_arrow { arg; ret; frame } ->
      recurse arg;
      recurse ret;
      Option.iter frame ~f:(function
        | Wildcard _ -> ()
        | Type ty -> recurse ty)
  and walk_row ~quoted ~kind (row : Syntax.Type_expr.row) =
    let add = add ~quoted in
    match row.txt with
    | Empty | Var _ -> ()
    | Extend (label, ty, rest) ->
      add ~kind ~loc:label.loc [ label.txt ];
      walk_type_expr ~quoted ty;
      walk_row ~quoted ~kind rest
    | Absent (label, rest) ->
      add ~kind ~loc:label.loc [ label.txt ];
      walk_row ~quoted ~kind rest
  and walk_pattern
    ?(var_kind = Kind.Pattern_var)
    ~(add : add)
    (pattern : Syntax.Pattern.t)
    =
    let recurse = walk_pattern ~var_kind ~add in
    match pattern.txt with
    | Any | Lit _ -> ()
    | Var name -> add ~declaration:true ~kind:var_kind ~loc:pattern.loc [ name ]
    | Tuple patterns | Array { items = patterns; open_ = _ } ->
      List.iter patterns ~f:recurse
    | Deref pattern -> recurse pattern
    | Construct (path, args) ->
      decl_path ~add ~kind:Kind.Constructor ~loc:path.loc path.txt;
      List.iter args ~f:recurse
    | Record fields ->
      List.iter fields ~f:(fun (path, pattern) ->
        decl_path ~add ~kind:Kind.Field ~loc:path.loc path.txt;
        recurse pattern)
    | Poly_variant (tag, arg) ->
      add ~kind:Kind.Poly_tag ~loc:tag.loc [ tag.txt ];
      Option.iter arg ~f:recurse
    | Poly_record { fields; rest } ->
      List.iter fields ~f:(fun ((label : Syntax.Name.t), pattern) ->
        add ~kind:Kind.Poly_field ~loc:label.loc [ label.txt ];
        recurse pattern);
      (match rest with
       | Closed | Open -> ()
       | Bind name ->
         add ~declaration:true ~kind:var_kind ~loc:name.loc [ name.txt ])
    | Exception pattern -> recurse pattern
    | Or (left, right) ->
      recurse left;
      recurse right
  and walk_expr ~quoted (expr : Syntax.Expr.t) =
    let add = add ~quoted in
    let type_expr = walk_type_expr ~quoted in
    let recurse = walk_expr ~quoted in
    let labelled fields =
      List.iter fields ~f:(fun ((label : Syntax.Name.t), expr) ->
        add ~kind:Kind.Poly_field ~loc:label.loc [ label.txt ];
        recurse expr)
    in
    let fields fields =
      List.iter fields ~f:(fun ((path : Syntax.Decl_path.t Located.t), expr) ->
        decl_path ~add ~kind:Kind.Field ~loc:path.loc path.txt;
        recurse expr)
    in
    match expr.txt with
    | Lit _ | Expect _ | Antiquote _ | Error -> ()
    | Var (path, annot) ->
      decl_path ~add ~kind:Kind.Value ~loc:expr.loc path;
      Option.iter annot.ty ~f:type_expr
    | App (f, arg) | Seq (f, arg) ->
      recurse f;
      recurse arg
    | Implicit_app (f, mod_path) ->
      recurse f;
      decl_path ~add ~kind:Kind.Module ~loc:mod_path.loc mod_path.txt
    | Let (binder, implicit_params, bindings, annot, body, in_)
    | Let_nonrec (binder, implicit_params, bindings, annot, body, in_) ->
      let_ ~quoted ~add ~type_expr binder implicit_params bindings annot body;
      recurse body;
      recurse in_
    | Let_mut (binder, annot, body, in_) ->
      let_ ~quoted ~add ~type_expr binder [] [] annot body;
      recurse body;
      recurse in_
    | Assign (path, value) ->
      decl_path ~add ~kind:Kind.Value ~loc:path.loc path.txt;
      recurse value
    | Store (target, value) ->
      recurse target;
      recurse value
    | Fun (implicit_params, bindings, body) ->
      walk_implicit_params ~quoted implicit_params;
      walk_bindings ~add ~type_expr bindings;
      recurse body
    | Splice { expr; subs } ->
      recurse expr;
      Option.iter subs ~f:(fun subs ->
        List.iter subs ~f:(fun ((name : Syntax.Name.t), expr) ->
          match expr with
          | None -> add ~kind:Kind.Value ~loc:name.loc [ name.txt ]
          | Some expr ->
            add
              ~declaration:true
              ~kind:Kind.Parameter
              ~loc:name.loc
              [ name.txt ];
            recurse expr))
    | Quote expr -> recurse expr
    | Tuple exprs | Array exprs -> List.iter exprs ~f:recurse
    | Index (arr, idx) ->
      recurse arr;
      recurse idx
    | Index_set (arr, idx, value) ->
      recurse arr;
      recurse idx;
      recurse value
    | Deref expr | Addr expr -> recurse expr
    | Offset steps ->
      List.iter steps ~f:(fun (step : Syntax.Offset_step.t) ->
        match step with
        | Field path -> decl_path ~add ~kind:Kind.Field ~loc:path.loc path.txt
        | Poly_field label ->
          add ~kind:Kind.Poly_field ~loc:label.loc [ label.txt ])
    | At_offset (expr, offset) ->
      recurse expr;
      recurse offset
    | Construct (path, args) ->
      decl_path ~add ~kind:Kind.Constructor ~loc:path.loc path.txt;
      List.iter args ~f:recurse
    | Record record -> fields record
    | Field (expr, path) ->
      recurse expr;
      decl_path ~add ~kind:Kind.Field ~loc:path.loc path.txt
    | Record_update (expr, record) ->
      recurse expr;
      fields record
    | Type ty -> type_expr ty
    | Match (scrutinee, cases) ->
      recurse scrutinee;
      List.iter cases ~f:(fun (pattern, body) ->
        walk_pattern ~add pattern;
        recurse body)
    | Poly_record record -> labelled record
    | Poly_field (expr, label) | Poly_restrict (expr, label) ->
      recurse expr;
      add ~kind:Kind.Poly_field ~loc:label.loc [ label.txt ]
    | Poly_extend (record, expr) ->
      labelled record;
      recurse expr
    | Poly_update (expr, record) ->
      recurse expr;
      labelled record
    | Poly_variant (tag, arg) ->
      add ~kind:Kind.Poly_tag ~loc:tag.loc [ tag.txt ];
      Option.iter arg ~f:recurse
    (* Declarations in a struct quote are not of the module. *)
    | Struct_quote quoted -> walk_toplevels ~quoted:true quoted
    | Stack expr
    | Exclave expr
    | Region expr
    | Nontail expr
    | Attributed (expr, _) -> recurse expr
    | Annotated (expr, annot) ->
      recurse expr;
      Option.iter annot.ty ~f:type_expr
    | Forget (names, expr) ->
      List.iter names ~f:(fun (name : Syntax.Name.t) ->
        add ~kind:Kind.Forgotten ~loc:name.loc [ name.txt ]);
      recurse expr
    | In_viewpoint { viewpoint = _; sealed_ty = _; expr } -> recurse expr
    | Pack (mod_expr, mty) ->
      walk_module_expr ~quoted mod_expr;
      Option.iter mty ~f:(walk_module_type ~quoted)
    | Let_module { name; mty; mod_expr; body; implicit_ = _ } ->
      add ~declaration:true ~kind:Kind.Module ~loc:name.loc [ name.txt ];
      Option.iter mty ~f:(walk_module_type ~quoted);
      walk_module_expr ~quoted mod_expr;
      recurse body
    | Apply_macro (m, inner) ->
      walk_macro ~quoted m;
      recurse inner
    | Coroutine { arg; arg_annot; ret_annot; body; unboxed_closure = _ } ->
      walk_pattern ~var_kind:Kind.Parameter ~add arg;
      Option.iter arg_annot.ty ~f:type_expr;
      Option.iter ret_annot ~f:type_expr;
      recurse body
    | Yield inner -> recurse inner
    | Yield_from (co, arg) ->
      recurse co;
      recurse arg
  and walk_module_expr ~quoted (m : Syntax.Module_expr.t) =
    let add = add ~quoted in
    match m.txt with
    | Struct items -> walk_toplevels ~quoted items
    | Path path -> decl_path ~add ~kind:Kind.Module ~loc:path.loc path.txt
    | Apply (f, arg) ->
      walk_module_expr ~quoted f;
      walk_module_expr ~quoted arg
    | Unpack (e, mty) ->
      walk_expr ~quoted e;
      Option.iter mty ~f:(walk_module_type ~quoted)
    | Constrained (inner, mty) ->
      walk_module_expr ~quoted inner;
      walk_module_type ~quoted mty
  in
  f
    ~walk_toplevels
    ~walk_module_type:(walk_module_type ~quoted:false)
    ~walk_sig_items:(List.iter ~f:(walk_sig_item ~quoted:false));
  Queue.to_list occurrences
;;

let of_toplevels ?walk_expansion toplevels =
  collect
    ?walk_expansion
    (fun ~walk_toplevels ~walk_module_type:_ ~walk_sig_items:_ ->
       walk_toplevels toplevels)
;;

let of_module_type mty =
  collect (fun ~walk_toplevels:_ ~walk_module_type ~walk_sig_items:_ ->
    walk_module_type mty)
;;

let of_interface interface =
  collect (fun ~walk_toplevels:_ ~walk_module_type:_ ~walk_sig_items ->
    walk_sig_items (Interface.items interface))
;;
