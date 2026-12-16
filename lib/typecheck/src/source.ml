open! Import

module Binder = struct
  type t =
    | Name of Syntax.Name.t
    | Wildcard of Loc.t
    | Ident of Typed.Ident.t

  let of_syntax : Syntax.Binder.t -> t = function
    | Name name -> Name name
    | Wildcard loc -> Wildcard loc
  ;;

  let name = function
    | Name name -> name.txt
    | Wildcard _ -> "_"
    | Ident ident -> Typed.Ident.to_string ident
  ;;

  let binding_name = function
    | Name name -> Some name.txt
    | Wildcard _ -> None
    | Ident ident ->
      Option.some_if (not ident.wildcard) (Typed.Ident.to_string ident)
  ;;

  let loc t ~enclosing =
    match t with
    | Name name -> name.loc
    | Wildcard loc -> loc
    | Ident _ -> enclosing
  ;;
end

module Constructor = struct
  type t =
    | Path of Syntax.Decl_path.t Located.t
    | Ref of Typed.Constructor_ref.t
end

module Field = struct
  type t =
    | Path of Syntax.Decl_path.t Located.t
    | Ref of Typed.Field_ref.t
end

module Offset_step = struct
  type t =
    | Field of Field.t
    | Label of string
end

module Recorded = struct
  type t = Type_table.Materialiser.t array

  let create (code : Run_code.Decoded.Code.t) fresh =
    Array.map code.instances ~f:(fun table ->
      Type_table.Materialiser.create table fresh)
  ;;

  let ty t ({ instance; entry } : Run_code.Decoded.Recorded.t) ~rank =
    Type_table.Materialiser.ty t.(instance) entry ~rank
  ;;

  let package_slot t ({ path; kind } : Run_code.Decoded.Package_slot.t) ~rank
    : Type.Package_slot.t
    =
    let kind : Type.Package_slot.kind =
      match kind with
      | Val r -> Val (ty t r ~rank)
      | Unsized_val r -> Unsized_val (ty t r ~rank)
      | Mut r -> Mut (ty t r ~rank)
      | Unsized_mut r -> Unsized_mut (ty t r ~rank)
      | Exn -> Exn
    in
    { path; kind }
  ;;

  let package_slots t slots ~rank = List.map slots ~f:(package_slot t ~rank)
end

module Pattern = struct
  type t =
    | Syntax of Syntax.Pattern.t
    | Generated of Typed.Pattern.t
    | Decoded of Run_code.Decoded.Pattern.t * Recorded.t

  module Rest = struct
    type t =
      | Closed
      | Open
      | Bind of Binder.t
  end

  module View = struct
    type nonrec t =
      | Any
      | Var of Binder.t
      | Lit of Syntax.Lit.t
      | Tuple of t list
      | Array of
          { items : t list
          ; open_ : bool
          }
      | Deref of t
      | Construct of Constructor.t * t list
      | Record of (Field.t * t) list
      | Poly_variant of string * t option
      | Poly_record of
          { fields : (Syntax.Name.t * t) list
          ; rest : Rest.t
          }
      | Dynamic_exception of
          { tag : Typed.Exn_tag_ref.t
          ; arg_tys : Type.ty list
          ; modalities : Member_modality.t list
          ; args : t list
          }
      | Exception of t
      | Or of t * t
  end

  let syntax_view ({ txt; loc } : Syntax.Pattern.t) : View.t =
    let sub pattern = Syntax pattern in
    let fields = List.map ~f:(fun (key, pattern) -> key, sub pattern) in
    match txt with
    | Any -> Any
    | Var name -> Var (Name { txt = name; loc })
    | Lit lit -> Lit lit
    | Tuple patterns -> Tuple (List.map patterns ~f:sub)
    | Array { items; open_ } -> Array { items = List.map items ~f:sub; open_ }
    | Deref pattern -> Deref (sub pattern)
    | Construct (path, patterns) ->
      Construct (Path path, List.map patterns ~f:sub)
    | Record fields' ->
      Record
        (List.map fields' ~f:(fun (path, pattern) ->
           Field.Path path, sub pattern))
    | Poly_variant (tag, arg) -> Poly_variant (tag.txt, Option.map arg ~f:sub)
    | Poly_record { fields = fields'; rest } ->
      Poly_record
        { fields = fields fields'
        ; rest =
            (match rest with
             | Closed -> Closed
             | Open -> Open
             | Bind name -> Bind (Name name))
        }
    | Exception pattern -> Exception (sub pattern)
    | Or (left, right) -> Or (sub left, sub right)
  ;;

  let generated_view ({ desc; ty = _; loc } : Typed.Pattern.t) : View.t =
    let sub pattern = Generated pattern in
    match desc with
    | Any -> Any
    | Error (_ : Typed.Pattern.t list) ->
      raise_s [%message "Generated code has a pattern that failed to check"]
    | Var ident -> Var (Ident ident)
    | Lit lit -> Lit lit
    | Tuple patterns -> Tuple (List.map patterns ~f:sub)
    | Array { items; open_ } -> Array { items = List.map items ~f:sub; open_ }
    | Deref pattern -> Deref (sub pattern)
    | Construct (constructor, patterns) ->
      Construct (Ref constructor, List.map patterns ~f:sub)
    | Record fields ->
      Record
        (List.map fields ~f:(fun (field, pattern) ->
           Field.Ref field, sub pattern))
    | Poly_variant (tag, arg) -> Poly_variant (tag, Option.map arg ~f:sub)
    | Poly_record { fields; rest } ->
      Poly_record
        { fields =
            List.map fields ~f:(fun (label, p) ->
              Located.create ~loc label, sub p)
        ; rest =
            (match rest with
             | Closed -> Closed
             | Open -> Open
             | Bind ident -> Bind (Ident ident))
        }
    | Dynamic_exception { tag; arg_tys; modalities; args } ->
      Dynamic_exception
        { tag; arg_tys; modalities; args = List.map args ~f:sub }
    | Or (left, right) -> Or (sub left, sub right)
  ;;

  let decoded_var_ref : Run_code.Decoded.Var_ref.t -> Typed.Var_ref.t = function
    | Local ident -> Bound (Local ident)
    | Persistent_local ident -> Persistent (Local ident)
    | Free name -> Free name
    | Prim prim -> Prim prim
    | Intrinsic intrinsic -> Intrinsic intrinsic
    | Toplevel _ ->
      raise_s
        [%message
          "Source.Pattern.decoded_view: unexpected toplevel ref in \
           Dynamic_exception"]
  ;;

  let decoded_view (pattern : Run_code.Decoded.Pattern.t) recorded : View.t =
    let sub pattern = Decoded (pattern, recorded) in
    let resolved name =
      Located.create ~loc:Loc.none (Syntax.Decl_path.Resolved name)
    in
    match pattern.desc with
    | Any -> Any
    | Var ident -> Var (Ident ident)
    | Lit lit -> Lit lit
    | Tuple patterns -> Tuple (List.map patterns ~f:sub)
    | Array { items; open_ } -> Array { items = List.map items ~f:sub; open_ }
    | Deref pattern -> Deref (sub pattern)
    | Construct (ctor, patterns) ->
      Construct (Path (resolved ctor), List.map patterns ~f:sub)
    | Record fields ->
      Record
        (List.map fields ~f:(fun (field, pattern) ->
           Field.Path (resolved field), sub pattern))
    | Poly_variant (tag, arg) -> Poly_variant (tag, Option.map arg ~f:sub)
    | Poly_record { fields; rest } ->
      Poly_record
        { fields =
            List.map fields ~f:(fun (label, p) ->
              Located.create ~loc:Loc.none label, sub p)
        ; rest =
            (match rest with
             | Closed -> Closed
             | Open -> Open
             | Bind ident -> Bind (Ident ident))
        }
    | Dynamic_exception { tag; arg_tys; modalities; args } ->
      let tag : Typed.Exn_tag_ref.t =
        match tag with
        | Local vr -> Local (decoded_var_ref vr)
        | Package_slot { pkg; index; slot_kinds } ->
          Package_slot
            { pkg = decoded_var_ref pkg
            ; index
            ; slot_kinds = Recorded.package_slots recorded slot_kinds ~rank:0
            }
      in
      Dynamic_exception
        { tag
        ; arg_tys =
            List.map arg_tys ~f:(fun r -> Recorded.ty recorded r ~rank:0)
        ; modalities
        ; args = List.map args ~f:sub
        }
    | Or (left, right) -> Or (sub left, sub right)
  ;;

  let view = function
    | Syntax pattern -> syntax_view pattern
    | Generated pattern -> generated_view pattern
    | Decoded (pattern, recorded) -> decoded_view pattern recorded
  ;;

  let loc = function
    | Syntax pattern -> pattern.loc
    | Generated pattern -> pattern.loc
    | Decoded _ -> Loc.none
  ;;

  let recorded t ~rank =
    match t with
    | Syntax _ | Generated _ -> None
    | Decoded (pattern, recorded) ->
      Some (Recorded.ty recorded pattern.ty ~rank)
  ;;

  let tuple ts =
    let loc = Loc.merge (loc (List.hd_exn ts)) (loc (List.last_exn ts)) in
    let syntax =
      List.map ts ~f:(function
        | Syntax pattern -> pattern
        | Generated _ | Decoded _ ->
          raise_s [%message "Generated arguments are never wrapped in a tuple"])
    in
    Syntax { txt = Tuple syntax; loc }
  ;;
end

module Expr = struct
  type t =
    | Syntax of Syntax.Expr.t
    | Generated of Typed.Expr.t
    | Decoded of Run_code.Decoded.Expr.t * Recorded.t
    | Within_viewpoint of Module_path.t * t

  module Var = struct
    type t =
      | Path of Syntax.Decl_path.t * Syntax.Annot.t
      | Ref of Typed.Var_ref.t * Syntax.Decl_name.View.t list
  end

  module Subs = struct
    module Provider = struct
      type t = Run_code.Decoded.Provider.t =
        | Local of Typed.Ident.t
        | Toplevel of Canonical_name.t
        | Outside_quote
        | Sealed

      let of_typed : Typed.Provider.t -> t = function
        | Local (Local ident) -> Local ident
        | Local (Toplevel ident) -> Toplevel (Typed.Toplevel_ident.name ident)
        | Outside_quote -> Outside_quote
        | Sealed -> Sealed
      ;;

      let matches_binder t (binder : Typed.Binder.t) =
        match t, binder with
        | Local a, Local b -> Typed.Ident.equal a b
        | Toplevel a, Toplevel b ->
          Canonical_name.equal a (Typed.Toplevel_ident.name b)
        | (Local _ | Toplevel _ | Outside_quote | Sealed), _ -> false
      ;;
    end

    type nonrec t =
      | Explicit of (Syntax.Name.t * t option) list
      | Implicit
      | Providers of Provider.t String.Map.t
  end

  module Mut_target = struct
    type 'e t =
      | Local of Typed.Ident.t
      | Toplevel of Var.t
      | Package_slot of
          { pkg : 'e
          ; index : int
          ; slot_kinds : Type.Package_slot.t list
          ; content_ty : Type.ty
          }
  end

  module Exn_source = struct
    type 'e t =
      | Static of Canonical_name.t
      | Local of Typed.Var_ref.t
      | Package_slot of
          { pkg : 'e
          ; index : int
          ; slot_kinds : Type.Package_slot.t list
          }
  end

  module Pack_slot = struct
    type 'e t =
      | Val of 'e
      | Mut of 'e Mut_target.t
      | Exn of 'e Exn_source.t
  end

  module View = struct
    type nonrec t =
      | Lit of Syntax.Lit.t
      | Var of Var.t
      | Annotated of t * Syntax.Annot.t
      | Forget of Syntax.Name.t list * t
      | Attributed of t * Syntax.Attribute.t
      | Marked of Typed.Marker.t * t
      | App of t * t
      | Implicit_app of t * Syntax.Decl_path.t Located.t
      | Let of
          { binder : Binder.t
          ; nonrec_ : bool
          ; implicit_params : Syntax.Implicit_param.t list
          ; args : (Binder.t * Syntax.Annot.t) list
          ; annot : Syntax.Type_expr.t option
          ; mode : Syntax.Mode_expr.t option
          ; body : t
          ; in_ : t
          }
      | Seq of t * t
      | Let_mut of
          { binder : Binder.t
          ; annot : Syntax.Type_expr.t option
          ; mode : Syntax.Mode_expr.t option
          ; body : t
          ; in_ : t
          }
      | Assign of Var.t * t
      | Store of t * t
      | Fun of
          { implicit_params : Syntax.Implicit_param.t list
          ; args : (Binder.t * Syntax.Annot.t) list
          ; body : t
          }
      | Splice of
          { code : t
          ; subs : Subs.t
          }
      | Quote of t
      | Tuple of t list
      | Array of t list
      | Index of t * t
      | Index_set of t * t * t
      | Deref of t
      | Addr of t
      | Offset of (Offset_step.t * Loc.t) list
      | At_offset of t * t
      | Ptr_at of t * t
      | Construct of Constructor.t * t list
      | Record of (Field.t * t) list
      | Field of t * Field.t
      | Record_update of t * (Field.t * t) list
      | Match of
          { scrutinee : t
          ; cases : (Pattern.t * t) list
          ; exception_cases : (Pattern.t * t) list
          }
      | Poly_record of (Syntax.Name.t * t) list
      | Poly_field of t * string
      | Poly_extend of (Syntax.Name.t * t) list * t
      | Poly_restrict of t * string
      | Poly_update of t * (Syntax.Name.t * t) list
      | Poly_variant of string * t option
      | Pack_syntax of Syntax.Module_expr.t * Syntax.Module_type.t option
      | Let_module of
          { name : Syntax.Name.t
          ; mty : Syntax.Module_type.t option
          ; mod_expr : Syntax.Module_expr.t
          ; body : t
          ; implicit_ : bool
          }
      | Pack_ir of
          { slots : t Pack_slot.t list
          ; slot_kinds : Type.Package_slot.t list
          ; pkg_ty : Type.ty
          }
      | Package_get of
          { pkg : t
          ; index : int
          ; slot_kinds : Type.Package_slot.t list
          }
      | Package_get_mut of
          { pkg : t
          ; index : int
          ; slot_kinds : Type.Package_slot.t list
          ; content_ty : Type.ty
          }
      | Package_set_mut of
          { pkg : t
          ; index : int
          ; slot_kinds : Type.Package_slot.t list
          ; content_ty : Type.ty
          ; value : t
          }
      | Package_addr of
          { pkg : t
          ; index : int
          ; slot_kinds : Type.Package_slot.t list
          ; content_ty : Type.ty
          ; ptr_ty : Type.ty
          }
      | Package_addr_mut of
          { pkg : t
          ; index : int
          ; slot_kinds : Type.Package_slot.t list
          ; content_ty : Type.ty
          ; ptr_ty : Type.ty
          }
      | Fresh_exn of { name : Canonical_name.t }
      | Dynamic_exn_construct of
          { source : t Exn_source.t
          ; modalities : Member_modality.t list
          ; args : t list
          }
      | Expect of string Located.t
      | Type of Syntax.Type_expr.t
      | Struct_quote of Syntax.Toplevel.t list
      | In_viewpoint of
          { viewpoint : Module_path.t
          ; sealed_ty : Type.ty option
          ; expr : t
          }
      | Apply_macro of Syntax.Macro.t * Syntax.Expr.t
      | Coroutine of
          { literal : Coroutine_id.t option
          ; arg : Pattern.t
          ; arg_annot : Syntax.Annot.t
          ; ret_annot : Syntax.Type_expr.t option
          ; body : t
          ; unboxed_closure : bool
          }
      | Yield of t
      | Yield_from of t * t
      | Error
  end

  let binding (binder, (annot : Syntax.Annot.t)) =
    Binder.of_syntax binder, annot
  ;;

  (* What a case matches of an exception the scrutinee raises, if it is
     [exception p] or alternatives each of which is. *)
  let rec exception_pattern (pattern : Syntax.Pattern.t) =
    match pattern.txt with
    | Exception pattern -> Some pattern
    | Or (left, right) ->
      let%bind.Option left = exception_pattern left in
      let%map.Option right = exception_pattern right in
      { pattern with txt = Syntax.Pattern.Or (left, right) }
    | _ -> None
  ;;

  let rec syntax_view (expr : Syntax.Expr.t) : View.t =
    let sub expr = Syntax expr in
    let subs = List.map ~f:sub in
    let fields = List.map ~f:(fun (key, expr) -> key, sub expr) in
    match expr.txt with
    | Lit lit -> Lit lit
    | Var (path, annot) -> Var (Path (path, annot))
    | App (f, x) -> App (sub f, sub x)
    | Implicit_app (f, m) -> Implicit_app (sub f, m)
    | Let (binder, implicit_params, args, annot, equal, in_) ->
      Let
        { binder = Binder.of_syntax binder
        ; nonrec_ = false
        ; implicit_params
        ; args = List.map args ~f:binding
        ; annot = annot.ty
        ; mode = annot.mode
        ; body = sub equal
        ; in_ = sub in_
        }
    | Let_nonrec (binder, implicit_params, args, annot, equal, in_) ->
      Let
        { binder = Binder.of_syntax binder
        ; nonrec_ = true
        ; implicit_params
        ; args = List.map args ~f:binding
        ; annot = annot.ty
        ; mode = annot.mode
        ; body = sub equal
        ; in_ = sub in_
        }
    | Seq (first, second) -> Seq (sub first, sub second)
    | Let_mut (binder, annot, equal, in_) ->
      Let_mut
        { binder = Binder.of_syntax binder
        ; annot = annot.ty
        ; mode = annot.mode
        ; body = sub equal
        ; in_ = sub in_
        }
    | Assign (path, value) ->
      Assign (Path (path.txt, Syntax.Annot.none), sub value)
    | Store (target, value) -> Store (sub target, sub value)
    | Fun (implicit_params, args, body) ->
      Fun { implicit_params; args = List.map args ~f:binding; body = sub body }
    | Splice { expr; subs } ->
      Splice
        { code = sub expr
        ; subs =
            (match subs with
             | None -> Implicit
             | Some subs ->
               Explicit
                 (List.map subs ~f:(fun (name, expr) ->
                    name, Option.map expr ~f:sub)))
        }
    | Quote expr -> Quote (sub expr)
    | Tuple exprs -> Tuple (subs exprs)
    | Array exprs -> Array (subs exprs)
    | Index (arr, idx) -> Index (sub arr, sub idx)
    | Index_set (arr, idx, value) -> Index_set (sub arr, sub idx, sub value)
    | Deref expr -> Deref (sub expr)
    | Addr expr -> Addr (sub expr)
    | Offset steps ->
      Offset
        (List.map steps ~f:(fun (step : Syntax.Offset_step.t) ->
           match step with
           | Field path -> Offset_step.Field (Path path), path.loc
           | Poly_field label -> Label label.txt, label.loc))
    | At_offset (place, offset) -> At_offset (sub place, sub offset)
    | Construct (path, exprs) -> Construct (Path path, subs exprs)
    | Record fields' ->
      Record
        (List.map fields' ~f:(fun (path, expr) -> Field.Path path, sub expr))
    | Field (expr, path) -> Field (sub expr, Path path)
    | Record_update (expr, fields') ->
      Record_update
        ( sub expr
        , List.map fields' ~f:(fun (path, expr) -> Field.Path path, sub expr) )
    | Match (expr, arms) ->
      let cases, exception_cases =
        List.partition_map arms ~f:(fun ((pattern : Syntax.Pattern.t), body) ->
          match exception_pattern pattern with
          | Some pattern -> Second (Pattern.Syntax pattern, sub body)
          | None -> First (Pattern.Syntax pattern, sub body))
      in
      Match { scrutinee = sub expr; cases; exception_cases }
    | Poly_record fields' -> Poly_record (fields fields')
    | Poly_field (expr, label) -> Poly_field (sub expr, label.txt)
    | Poly_extend (fields', expr) -> Poly_extend (fields fields', sub expr)
    | Poly_restrict (expr, label) -> Poly_restrict (sub expr, label.txt)
    | Poly_update (expr, fields') -> Poly_update (sub expr, fields fields')
    | Poly_variant (tag, arg) -> Poly_variant (tag.txt, Option.map arg ~f:sub)
    | Expect expected -> Expect expected
    | Type ty -> Type ty
    | Struct_quote toplevels -> Struct_quote toplevels
    | Stack expr -> Marked (Stack, sub expr)
    | Exclave expr -> Marked (Exclave, sub expr)
    | Region expr -> Marked (Region, sub expr)
    | Nontail expr -> Marked (Nontail, sub expr)
    | Annotated (expr, annot) -> Annotated (sub expr, annot)
    | Forget (names, expr) -> Forget (names, sub expr)
    | Attributed (expr, attribute) -> Attributed (sub expr, attribute)
    | In_viewpoint { viewpoint; sealed_ty; expr } ->
      In_viewpoint { viewpoint; sealed_ty; expr = sub expr }
    | Pack (mod_expr, mty) -> Pack_syntax (mod_expr, mty)
    | Let_module { name; mty; mod_expr; body; implicit_ } ->
      Let_module { name; mty; mod_expr; body = sub body; implicit_ }
    | Apply_macro (macro, inner) -> Apply_macro (macro, inner)
    | Coroutine { arg; arg_annot; ret_annot; body; unboxed_closure } ->
      Coroutine
        { literal = None
        ; arg = Pattern.Syntax arg
        ; arg_annot
        ; ret_annot
        ; body = sub body
        ; unboxed_closure
        }
    | Yield inner -> Yield (sub inner)
    | Yield_from (co, arg) -> Yield_from (sub co, sub arg)
    | Antiquote _ | Error -> Error
  ;;

  let annotated_args args annots =
    List.map args ~f:(fun ident ->
      ( Binder.Ident ident
      , List.Assoc.find annots ident ~equal:Typed.Ident.equal
        |> Option.value ~default:Syntax.Annot.none ))
  ;;

  let rec generated_view ({ desc; ty; loc } : Typed.Expr.t) : View.t =
    let sub expr = Generated expr in
    let subs = List.map ~f:sub in
    let fields =
      List.map ~f:(fun (key, expr) -> Located.create ~loc key, sub expr)
    in
    match desc with
    | Lit lit -> Lit lit
    | Var (var_ref, views) -> Var (Ref (var_ref, views))
    | App (f, x) -> App (sub f, sub x)
    | Annotated (expr, annot) -> Annotated (sub expr, annot)
    | Settled_splice settled ->
      generated_view (Typed.Expr.Settled_splice.settled_exn settled)
    | Marked (marker, expr) -> Marked (marker, sub expr)
    | Let
        { ident; args; annots; result_annot; mode; generalized = _; body; in_ }
      ->
      Let
        { binder = Ident ident
        ; nonrec_ = false
        ; implicit_params = []
        ; args = annotated_args args annots
        ; annot = result_annot
        ; mode
        ; body = sub body
        ; in_ = sub in_
        }
    | Let_mut { ident; annot; mode; body; in_ } ->
      Let_mut
        { binder = Ident ident; annot; mode; body = sub body; in_ = sub in_ }
    | Seq (first, second) -> Seq (sub first, sub second)
    | Assign (var_ref, views, value) -> Assign (Ref (var_ref, views), sub value)
    | Store (target, value) -> Store (sub target, sub value)
    | Fun { args; annots; body } ->
      Fun
        { implicit_params = []
        ; args = annotated_args (Nonempty_list.to_list args) annots
        ; body = sub body
        }
    | Splice { code; subs = Explicit subs } ->
      Splice
        { code = sub code
        ; subs =
            Explicit
              (List.map subs ~f:(fun (name, expr) ->
                 Located.create ~loc name, Some (sub expr)))
        }
    | Splice { code; subs = Implicit providers } ->
      Splice
        { code = sub code
        ; subs = Providers (Map.map providers ~f:Subs.Provider.of_typed)
        }
    | Toplevel_splice _ ->
      raise_s [%message "Generated code has a toplevel splice"]
    | Error _ -> raise_s [%message "Generated code has an error"]
    | Quote { body; viewpoint = _ } -> Quote (sub body)
    | In_viewpoint { viewpoint; sealed_ty; expr } ->
      In_viewpoint { viewpoint; sealed_ty; expr = sub expr }
    | Tuple exprs -> Tuple (subs exprs)
    | Array exprs -> Array (subs exprs)
    | Index (arr, idx) -> Index (sub arr, sub idx)
    | Index_set (arr, idx, value) -> Index_set (sub arr, sub idx, sub value)
    | Deref expr -> Deref (sub expr)
    | Addr expr -> Addr (sub expr)
    | Offset path ->
      let rec steps (expr : Typed.Expr.t) acc =
        match expr.desc with
        | Field (inner, field) ->
          steps inner ((Offset_step.Field (Ref field), expr.loc) :: acc)
        | Poly_field (inner, label) ->
          steps inner ((Offset_step.Label label, expr.loc) :: acc)
        | _ -> acc
      in
      Offset (steps path [])
    | Offset_base -> raise_s [%message "Generated code has a bare offset base"]
    | At_offset (pointer, offset) -> Ptr_at (sub pointer, sub offset)
    | Construct (constructor, exprs) -> Construct (Ref constructor, subs exprs)
    | Record { fields = fields'; record = _ } ->
      Record
        (List.map fields' ~f:(fun (field, expr) -> Field.Ref field, sub expr))
    | Field (expr, field) -> Field (sub expr, Ref field)
    | Record_update { expr; fields = fields'; record = _ } ->
      Record_update
        ( sub expr
        , List.map fields' ~f:(fun (field, expr) -> Field.Ref field, sub expr)
        )
    | Match { scrutinee; cases; exception_cases } ->
      let generated =
        List.map ~f:(fun (pattern, body) -> Pattern.Generated pattern, sub body)
      in
      Match
        { scrutinee = sub scrutinee
        ; cases = generated cases
        ; exception_cases = generated exception_cases
        }
    | Poly_record fields' -> Poly_record (fields fields')
    | Poly_field (expr, label) -> Poly_field (sub expr, label)
    | Poly_extend (fields', expr) -> Poly_extend (fields fields', sub expr)
    | Poly_restrict (expr, label) -> Poly_restrict (sub expr, label)
    | Poly_update (expr, fields') -> Poly_update (sub expr, fields fields')
    | Poly_variant (tag, arg) -> Poly_variant (tag, Option.map arg ~f:sub)
    | Pack { slots; slot_kinds } ->
      let slots =
        List.map slots ~f:(function
          | Typed.Expr.Pack_slot.Val e -> Pack_slot.Val (sub e)
          | Mut (Local ident) -> Mut (Local ident)
          | Mut (Toplevel ident) ->
            Mut (Toplevel (Ref (Bound (Toplevel ident), [])))
          | Mut (Package_slot { pkg; index; slot_kinds; content_ty }) ->
            Mut (Package_slot { pkg = sub pkg; index; slot_kinds; content_ty })
          | Exn (Static cn) -> Exn (Static cn)
          | Exn (Local vr) -> Exn (Local vr)
          | Exn (Package_slot { pkg; index; slot_kinds }) ->
            Exn (Package_slot { pkg = sub pkg; index; slot_kinds }))
      in
      Pack_ir { slots; slot_kinds; pkg_ty = ty }
    | Package_get { pkg; index; slot_kinds } ->
      Package_get { pkg = sub pkg; index; slot_kinds }
    | Package_get_mut { pkg; index; slot_kinds; content_ty } ->
      Package_get_mut { pkg = sub pkg; index; slot_kinds; content_ty }
    | Package_set_mut { pkg; index; slot_kinds; content_ty; value } ->
      Package_set_mut
        { pkg = sub pkg; index; slot_kinds; content_ty; value = sub value }
    | Package_addr { pkg; index; slot_kinds; content_ty } ->
      Package_addr { pkg = sub pkg; index; slot_kinds; content_ty; ptr_ty = ty }
    | Package_addr_mut { pkg; index; slot_kinds; content_ty } ->
      Package_addr_mut
        { pkg = sub pkg; index; slot_kinds; content_ty; ptr_ty = ty }
    | Fresh_exn { name } -> Fresh_exn { name }
    | Dynamic_exn_construct { source; modalities; args } ->
      let source : t Exn_source.t =
        match source with
        | Static cn -> Static cn
        | Local vr -> Local vr
        | Package_slot { pkg; index; slot_kinds } ->
          Package_slot { pkg = sub pkg; index; slot_kinds }
      in
      Dynamic_exn_construct { source; modalities; args = subs args }
    | Coroutine
        { id; arg; arg_annot; ret_annot; unboxed_closure; body; reached = _ } ->
      Coroutine
        { literal = Some id
        ; arg = Pattern.Generated arg
        ; arg_annot
        ; ret_annot
        ; body = sub body
        ; unboxed_closure
        }
    | Yield inner -> Yield (sub inner)
    | Yield_from
        { child
        ; child_is_ptr = _
        ; arg
        ; local_instance = _
        ; resume = _
        ; yield_ty = _
        } -> Yield_from (sub child, sub arg)
    | Expect expected -> Expect expected
    | Type ty -> Type ty
    | Coroutine_frame { op; _ } ->
      raise_s
        [%message
          "Source.generated_view: a frame's synthesised operation is not code"
            (op : Typed.Frame_op.t)]
    | External { symbol; signature = _; at_compile_time = _ } ->
      raise_s
        [%message
          "Source.generated_view: an external is not code" (symbol : string)]
  ;;

  let decoded_var : Run_code.Decoded.Var_ref.t -> Var.t = function
    | Local ident -> Ref (Bound (Local ident), [])
    | Persistent_local ident -> Ref (Persistent (Local ident), [])
    | Toplevel decl_name -> Path (Resolved decl_name, Syntax.Annot.none)
    | Free name -> Ref (Free name, [])
    | Prim prim -> Ref (Prim prim, [])
    | Intrinsic intrinsic -> Ref (Intrinsic intrinsic, [])
  ;;

  let decoded_view (expr : Run_code.Decoded.Expr.t) recorded : View.t =
    let loc = Loc.none in
    let sub expr = Decoded (expr, recorded) in
    let subs = List.map ~f:sub in
    let resolved name = Located.create ~loc (Syntax.Decl_path.Resolved name) in
    let fields =
      List.map ~f:(fun (key, expr) -> Located.create ~loc key, sub expr)
    in
    match expr.desc with
    | Lit lit -> Lit lit
    | Var vr -> Var (decoded_var vr)
    | App (f, x) -> App (sub f, sub x)
    | Annotated (expr, annot) -> Annotated (sub expr, annot)
    | Marked (marker, expr) -> Marked (marker, sub expr)
    | Let { ident; args; annots; result_annot; mode; body; in_ } ->
      Let
        { binder = Ident ident
        ; nonrec_ = false
        ; implicit_params = []
        ; args = annotated_args args annots
        ; annot = result_annot
        ; mode
        ; body = sub body
        ; in_ = sub in_
        }
    | Let_mut { ident; annot; mode; body; in_ } ->
      Let_mut
        { binder = Ident ident; annot; mode; body = sub body; in_ = sub in_ }
    | Seq (first, second) -> Seq (sub first, sub second)
    | Assign (vr, value) -> Assign (decoded_var vr, sub value)
    | Store (target, value) -> Store (sub target, sub value)
    | Fun { args; annots; body } ->
      Fun
        { implicit_params = []
        ; args = annotated_args (Nonempty_list.to_list args) annots
        ; body = sub body
        }
    | Splice { code; subs = Explicit subs } ->
      Splice
        { code = sub code
        ; subs =
            Explicit
              (List.map subs ~f:(fun (name, expr) ->
                 Located.create ~loc name, Some (sub expr)))
        }
    | Splice { code; subs = Implicit providers } ->
      Splice { code = sub code; subs = Providers providers }
    | Quote { body; viewpoint = _ } -> Quote (sub body)
    | In_viewpoint { viewpoint; sealed_ty; expr } ->
      In_viewpoint { viewpoint; sealed_ty; expr = sub expr }
    | Tuple exprs -> Tuple (subs exprs)
    | Array exprs -> Array (subs exprs)
    | Index (arr, idx) -> Index (sub arr, sub idx)
    | Index_set (arr, idx, value) -> Index_set (sub arr, sub idx, sub value)
    | Deref expr -> Deref (sub expr)
    | Addr expr -> Addr (sub expr)
    | Offset steps ->
      Offset
        (List.map steps ~f:(function
          | Run_code.Decoded.Offset_step.Field name ->
            Offset_step.Field (Field.Path (resolved name)), loc
          | Poly_field label -> Offset_step.Label label, loc))
    | At_offset (pointer, offset) -> Ptr_at (sub pointer, sub offset)
    | Construct (ctor, exprs) -> Construct (Path (resolved ctor), subs exprs)
    | Record fields' ->
      Record
        (List.map fields' ~f:(fun (field, expr) ->
           Field.Path (resolved field), sub expr))
    | Field (expr, field) -> Field (sub expr, Path (resolved field))
    | Record_update { expr; fields = fields' } ->
      Record_update
        ( sub expr
        , List.map fields' ~f:(fun (field, expr) ->
            Field.Path (resolved field), sub expr) )
    | Match { scrutinee; cases; exception_cases } ->
      let decoded =
        List.map ~f:(fun (pattern, body) ->
          Pattern.Decoded (pattern, recorded), sub body)
      in
      Match
        { scrutinee = sub scrutinee
        ; cases = decoded cases
        ; exception_cases = decoded exception_cases
        }
    | Poly_record fields' -> Poly_record (fields fields')
    | Poly_field (expr, label) -> Poly_field (sub expr, label)
    | Poly_extend (fields', expr) -> Poly_extend (fields fields', sub expr)
    | Poly_restrict (expr, label) -> Poly_restrict (sub expr, label)
    | Poly_update (expr, fields') -> Poly_update (sub expr, fields fields')
    | Poly_variant (tag, arg) -> Poly_variant (tag, Option.map arg ~f:sub)
    | Pack { slots; slot_kinds } ->
      let slots =
        List.map slots ~f:(function
          | Run_code.Decoded.Pack_slot.Val e -> Pack_slot.Val (sub e)
          | Mut (Local ident) -> Mut (Local ident)
          | Mut (Toplevel decl_name) ->
            Mut (Toplevel (Path (Resolved decl_name, Syntax.Annot.none)))
          | Mut (Package_slot { pkg; index; slot_kinds; content_ty }) ->
            Mut
              (Package_slot
                 { pkg = sub pkg
                 ; index
                 ; slot_kinds =
                     Recorded.package_slots recorded slot_kinds ~rank:0
                 ; content_ty = Recorded.ty recorded content_ty ~rank:0
                 })
          | Exn (Static cn) -> Exn (Static cn)
          | Exn (Local vr) -> Exn (Local (Pattern.decoded_var_ref vr))
          | Exn (Package_slot { pkg; index; slot_kinds }) ->
            Exn
              (Package_slot
                 { pkg = sub pkg
                 ; index
                 ; slot_kinds =
                     Recorded.package_slots recorded slot_kinds ~rank:0
                 }))
      in
      Pack_ir
        { slots
        ; slot_kinds = Recorded.package_slots recorded slot_kinds ~rank:0
        ; pkg_ty = Recorded.ty recorded expr.ty ~rank:0
        }
    | Package_get { pkg; index; slot_kinds } ->
      Package_get
        { pkg = sub pkg
        ; index
        ; slot_kinds = Recorded.package_slots recorded slot_kinds ~rank:0
        }
    | Package_get_mut { pkg; index; slot_kinds; content_ty } ->
      Package_get_mut
        { pkg = sub pkg
        ; index
        ; slot_kinds = Recorded.package_slots recorded slot_kinds ~rank:0
        ; content_ty = Recorded.ty recorded content_ty ~rank:0
        }
    | Package_set_mut { pkg; index; slot_kinds; content_ty; value } ->
      Package_set_mut
        { pkg = sub pkg
        ; index
        ; slot_kinds = Recorded.package_slots recorded slot_kinds ~rank:0
        ; content_ty = Recorded.ty recorded content_ty ~rank:0
        ; value = sub value
        }
    | Package_addr { pkg; index; slot_kinds; content_ty } ->
      Package_addr
        { pkg = sub pkg
        ; index
        ; slot_kinds = Recorded.package_slots recorded slot_kinds ~rank:0
        ; content_ty = Recorded.ty recorded content_ty ~rank:0
        ; ptr_ty = Recorded.ty recorded expr.ty ~rank:0
        }
    | Package_addr_mut { pkg; index; slot_kinds; content_ty } ->
      Package_addr_mut
        { pkg = sub pkg
        ; index
        ; slot_kinds = Recorded.package_slots recorded slot_kinds ~rank:0
        ; content_ty = Recorded.ty recorded content_ty ~rank:0
        ; ptr_ty = Recorded.ty recorded expr.ty ~rank:0
        }
    | Fresh_exn { name } -> Fresh_exn { name }
    | Dynamic_exn_construct { source; modalities; args } ->
      let source : t Exn_source.t =
        match source with
        | Static cn -> Static cn
        | Local vr -> Local (Pattern.decoded_var_ref vr)
        | Package_slot { pkg; index; slot_kinds } ->
          Package_slot
            { pkg = sub pkg
            ; index
            ; slot_kinds = Recorded.package_slots recorded slot_kinds ~rank:0
            }
      in
      Dynamic_exn_construct { source; modalities; args = subs args }
    | Coroutine { literal; arg; arg_annot; ret_annot; unboxed_closure; body } ->
      Coroutine
        { literal = Some literal
        ; arg = Pattern.Decoded (arg, recorded)
        ; arg_annot
        ; ret_annot
        ; body = sub body
        ; unboxed_closure
        }
    | Yield inner -> Yield (sub inner)
    | Yield_from (co, arg) -> Yield_from (sub co, sub arg)
    | Expect expected -> Expect expected
    | Type ty -> Type ty
  ;;

  let view = function
    | Syntax expr -> syntax_view expr
    | Generated expr -> generated_view expr
    | Decoded (expr, recorded) -> decoded_view expr recorded
    | Within_viewpoint (viewpoint, expr) ->
      In_viewpoint { viewpoint; sealed_ty = None; expr }
  ;;

  let rec loc = function
    | Syntax expr -> expr.loc
    | Generated expr -> expr.loc
    | Decoded _ -> Loc.none
    | Within_viewpoint (_, expr) -> loc expr
  ;;

  let recorded t ~rank =
    match t with
    | Syntax _ | Generated _ | Within_viewpoint _ -> None
    | Decoded (expr, recorded) -> Some (Recorded.ty recorded expr.ty ~rank)
  ;;

  let tuple ts =
    let loc = Loc.merge (loc (List.hd_exn ts)) (loc (List.last_exn ts)) in
    let syntax =
      List.map ts ~f:(function
        | Syntax expr -> expr
        | Generated _ | Decoded _ | Within_viewpoint _ ->
          raise_s [%message "Generated arguments are never wrapped in a tuple"])
    in
    Syntax { txt = Tuple syntax; loc }
  ;;
end
