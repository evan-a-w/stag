open! Import

let attribute_name = "interface stub"
let file = Loc.File.of_string "<interface stub>"

let is_stub (attributes : Syntax.Attribute.t list) =
  List.exists attributes ~f:(fun attribute ->
    String.equal attribute.name.txt attribute_name)
;;

let is_error (error : Typecheck_error.t) =
  let is_stub_runtime_error runtime_error =
    match Runtime_error.of_error runtime_error with
    | Some { loc; kind } ->
      Loc.File.equal loc.file file
      ||
        (match kind with
        | Abstract_type _ -> true
        | Message _ | Raised _ | Reached_error | Exited _ -> false)
    | None -> false
  in
  let rec kind : Typecheck_error.Kind.t -> bool = function
    | Splice_evaluation_failed { error; code = _ }
    | Declaration_splice_failed error -> is_stub_runtime_error error
    | Via_quote { error; _ }
    | Generated_after_include { error; _ }
    | Maybe_generated_by_running_include { error; _ } -> kind error
    | _ -> false
  in
  kind error.kind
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

let rec items ~module_types (sig_items : Syntax.Module_type.Item.t list) =
  let module_types = ref module_types in
  List.map sig_items ~f:(fun (item : Syntax.Module_type.Item.t) ->
    let toplevel (desc : Syntax.Toplevel.desc) =
      Some [ Located.create ~loc:item.loc desc ]
    in
    match item.txt with
    | Type decl -> toplevel (Syntax.Toplevel.Type decl)
    | Val { name; mut_ = false; ty = _ } ->
      toplevel (Let (name, [], Syntax.Annot.none, force raising))
    | Val { name; mut_ = true; ty = _ } ->
      toplevel (Let_mut (name, Syntax.Annot.none, force raising))
    | Exception (name, args) -> toplevel (Exception (name, args))
    | Module_alias (name, target) ->
      toplevel (Module_alias (name, None, target))
    | Module_type (name, mty) ->
      module_types := (name.txt, mty) :: !module_types;
      toplevel (Module_type (name, mty))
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
    (match (path :> string list) with
     | [ name ] ->
       (* A module type is defined in terms of the ones before it. *)
       (match
          List.drop_while module_types ~f:(fun (name', _) ->
            not (String.equal name name'))
        with
        | (_, mty) :: before -> of_module_type ~module_types:before mty
        | [] -> None)
     | _ -> None)
  | Path (Root _ | Resolved _) | With (_, With_module _) -> None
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
    Located.create
      ~loc:name.loc
      (Syntax.Toplevel.Attributed
         ( Located.create
             ~loc:name.loc
             (Syntax.Toplevel.Sealed_module (name, mty, body))
         , { name = Located.create ~loc:name.loc attribute_name
           ; payload = None
           } )))
;;
