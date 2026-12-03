open! Import

let attribute_name = "interface stub"

let is_stub (attributes : Syntax.Attribute.t list) =
  List.exists attributes ~f:(fun attribute ->
    String.equal attribute.name.txt attribute_name)
;;

let mark (toplevel : Syntax.Toplevel.t) =
  Located.create
    ~loc:toplevel.loc
    (Syntax.Toplevel.Attributed
       ( toplevel
       , { name = Located.create ~loc:toplevel.loc attribute_name
         ; payload = None
         } ))
;;

let raising =
  lazy
    (match
       Stag_syntax.Parser.expr
         ~file:"<interface stub>"
         {|.raise (.Failure "interface stub")|}
     with
     | Ok expr -> expr
     | Error error ->
       raise_s
         [%message
           "Interface_stub: template" (error : Stag_syntax.Parser.Error.t)])
;;

let rec unmoded (ty : Syntax.Type_expr.t) =
  match ty.txt with
  | Modality (ty, _) | Constrained (ty, _) -> unmoded ty
  | _ -> ty
;;

let rec items
  ?(typed = false)
  ~module_types
  (sig_items : Syntax.Module_type.Item.t list)
  =
  let module_types = ref module_types in
  List.map sig_items ~f:(fun (item : Syntax.Module_type.Item.t) ->
    let toplevel (desc : Syntax.Toplevel.desc) =
      Some [ Located.create ~loc:item.loc desc ]
    in
    match item.txt with
    | Type decl -> toplevel (Syntax.Toplevel.Type decl)
    | Val { name; mut_ = false; ty } when typed ->
      let ty = unmoded ty in
      let body : Syntax.Expr.t =
        match ty.txt with
        | Arrow _ ->
          Located.create
            ~loc:item.loc
            (Syntax.Expr.Fun
               ( [ Located.create ~loc:item.loc "_", Syntax.Annot.none ]
               , force raising ))
        | _ -> force raising
      in
      toplevel (Let (name, [], { Syntax.Annot.none with ty = Some ty }, body))
    | Val { name; mut_ = false; ty = _ } ->
      toplevel (Let (name, [], Syntax.Annot.none, force raising))
    | Val { name; mut_ = true; ty } when typed ->
      toplevel
        (Let_mut
           ( name
           , { Syntax.Annot.none with ty = Some (unmoded ty) }
           , force raising ))
    | Val { name; mut_ = true; ty = _ } ->
      toplevel (Let_mut (name, Syntax.Annot.none, force raising))
    | Exception (name, args) -> toplevel (Exception (name, args))
    | Module_alias (name, target) ->
      toplevel (Module_alias (name, None, target))
    | Module_type (name, mty) ->
      module_types := (name.txt, mty) :: !module_types;
      toplevel (Module_type (name, mty))
    | Module (name, ({ txt = Functor _; _ } as mty)) ->
      let rec unfold (mty : Syntax.Module_type.t) params =
        match mty.txt with
        | Functor (param, result) -> unfold result (param :: params)
        | _ -> List.rev params, mty
      in
      let params, result = unfold mty [] in
      Option.map
        (* Untyped: its signature's resolved paths name the functor's
           parameters, not an instance's. *)
        (of_module_type ~module_types:!module_types result)
        ~f:(fun body ->
          [ mark
              (Located.create
                 ~loc:item.loc
                 (Syntax.Toplevel.Functor
                    { name; params; result = Some result; body }))
          ])
    | Module (name, mty) ->
      Option.map
        (of_module_type ~typed ~module_types:!module_types mty)
        ~f:(fun body ->
          [ Located.create ~loc:item.loc (Syntax.Toplevel.Module (name, body)) ])
    | Include mty -> of_module_type ~typed ~module_types:!module_types mty)
  |> Option.all
  |> Option.map ~f:List.concat

and of_module_type ?typed ~module_types (mty : Syntax.Module_type.t) =
  match mty.txt with
  | Sig sig_items -> items ?typed ~module_types sig_items
  | Path (Path path) ->
    (match (path :> string list) with
     | [ name ] ->
       (* A module type is defined in terms of the ones before it. *)
       (match
          List.drop_while module_types ~f:(fun (name', _) ->
            not (String.equal name name'))
        with
        | (_, mty) :: before -> of_module_type ?typed ~module_types:before mty
        | [] -> None)
     | _ -> None)
  | Path (Root _ | Resolved _) | With (_, With_module _) | Functor _ -> None
  | With (inner, With_type (modules, (decl : Syntax.Type_decl.t))) ->
    Option.bind
      (of_module_type ?typed ~module_types inner)
      ~f:(with_type modules decl)

(* The stub of [S with type M.t = ...]: [M.t]'s declaration replaced. *)
and with_type
  modules
  (decl : Syntax.Type_decl.t)
  (toplevels : Syntax.Toplevel.t list)
  =
  let replaced = ref false in
  let toplevels =
    List.map toplevels ~f:(fun (toplevel : Syntax.Toplevel.t) ->
      match modules, toplevel.txt with
      | [], Type existing when String.equal existing.name.txt decl.name.txt ->
        replaced := true;
        { toplevel with
          txt = Syntax.Toplevel.Type { decl with name = existing.name }
        }
      | module_ :: modules, Module (name, body)
        when String.equal name.txt module_.txt ->
        (match with_type modules decl body with
         | Some body ->
           replaced := true;
           { toplevel with txt = Module (name, body) }
         | None -> toplevel)
      | _ -> toplevel)
  in
  Option.some_if !replaced toplevels
;;

let sealed (name : Syntax.Name.t) (mty : Syntax.Module_type.t) =
  Option.map (of_module_type ~module_types:[] mty) ~f:(fun body ->
    mark
      (Located.create
         ~loc:name.loc
         (Syntax.Toplevel.Sealed_module (name, mty, body))))
;;

let of_items ?typed sig_items = items ?typed ~module_types:[] sig_items
