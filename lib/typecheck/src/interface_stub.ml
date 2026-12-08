open! Import

let attribute_name = "interface stub"
let file = Loc.File.of_string "<interface stub>"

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

let is_error (error : Typecheck_error.t) =
  match Typecheck_error.splice_evaluation_error error with
  | None -> false
  | Some runtime_error ->
    (match Runtime_error.of_error runtime_error with
     | Some { loc; kind } ->
       Loc.File.equal loc.file file
       ||
         (match kind with
         | Abstract_type _ -> true
         | Message _ | Raised _ | Reached_error | Exited _ -> false)
     | None -> false)
;;

let raising =
  lazy
    (match
       Stag_syntax.Parser.expr
         ~file:(Loc.File.to_string file)
         {|.raise (.Failure "interface stub")|}
     with
     | Ok expr -> expr
     | Error error ->
       raise_s
         [%message
           "Interface_stub: template" (error : Stag_syntax.Parser.Error.t)])
;;

(* The value's declaration, of the signature's type and mode: [Sig_val]'s, which
   is how a seal shows it. Its code raises, when called if a function. *)
let val_ ~loc ~mut_ (ty : Syntax.Type_expr.t) =
  let { Sig_val.ty; mode; mut_ = _ } = Sig_val.create ~mut_ ty in
  let rec curried_arity (ty : Syntax.Type_expr.t) =
    match ty.txt with
    | Constrained (ty, _) | Bounded (ty, _) -> curried_arity ty
    | Arrow (_, ty2) | Curried_arrow (_, _, ty2) ->
      (match ty2.txt with
       | Arrow _ | Curried_arrow _ -> 1 + curried_arity ty2
       | _ -> 1)
    | _ -> 0
  in
  let annot = { Syntax.Annot.ty = Some ty; mode = Some mode } in
  let expr : Syntax.Expr.t =
    let body = force raising in
    let arity = curried_arity ty in
    if arity > 0
    then
      Located.create
        ~loc
        (Syntax.Expr.Fun
           ( List.init arity ~f:(fun _ ->
               Syntax.Binder.Wildcard loc, Syntax.Annot.none)
           , body ))
    else body
  in
  annot, expr
;;

let rec items ~module_types (sig_items : Syntax.Module_type.Item.t list) =
  let module_types = ref module_types in
  List.map sig_items ~f:(fun (item : Syntax.Module_type.Item.t) ->
    let toplevel (desc : Syntax.Toplevel.desc) =
      Some [ Located.create ~loc:item.loc desc ]
    in
    let declared desc = Some [ mark (Located.create ~loc:item.loc desc) ] in
    match item.txt with
    | Type ({ kind = Splice _; _ } as decl) ->
      (* A signature is not evaluated: its splice is reported as an error. *)
      toplevel (Syntax.Toplevel.Type { decl with kind = Abstract })
    | Type decl -> toplevel (Syntax.Toplevel.Type decl)
    | Val { name; mut_ = false; ty } ->
      let annot, expr = val_ ~loc:item.loc ~mut_:false ty in
      declared (Let (name, [], annot, expr))
    | Val { name; mut_ = true; ty } ->
      let annot, expr = val_ ~loc:item.loc ~mut_:true ty in
      declared (Let_mut (name, annot, expr))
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
        (of_module_type ~module_types:!module_types mty)
        ~f:(fun body ->
          [ Located.create ~loc:item.loc (Syntax.Toplevel.Module (name, body)) ])
    | Include mty -> of_module_type ~module_types:!module_types mty)
  |> Option.all
  |> Option.map ~f:List.concat

and of_module_type ~module_types (mty : Syntax.Module_type.t) =
  match mty.txt with
  | Sig sig_items -> items ~module_types sig_items
  | Path (Path path) ->
    (match path with
     | [ Name name ] ->
       (* A module type is defined in terms of the ones before it. *)
       (match
          List.drop_while module_types ~f:(fun (name', _) ->
            not (String.equal name name'))
        with
        | (_, mty) :: before -> of_module_type ~module_types:before mty
        | [] -> None)
     | _ -> None)
  | Path (Root _ | Resolved _ | Resolved_module _)
  | With (_, With_module _)
  | Functor _ -> None
  | With (inner, With_type (modules, (decl : Syntax.Type_decl.t))) ->
    Option.bind (of_module_type ~module_types inner) ~f:(with_type modules decl)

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

let of_items sig_items = items ~module_types:[] sig_items
