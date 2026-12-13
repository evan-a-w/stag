open! Import

let path = "<prelude>"
let core_dir = "<core>"

module Sources = struct
  type t =
    { prelude : Source_file.t
    ; core : Source_file.t list
    ; interfaces : Source_file.t list
    }

  let embedded =
    let interfaces, core =
      List.map Stag_core_source.files ~f:(fun (name, contents) ->
        { Source_file.path = Filename.concat core_dir name; contents })
      |> List.partition_tf ~f:(fun (file : Source_file.t) ->
        Source_file.is_interface file.path)
    in
    { prelude =
        (match Stag_prelude_source.files with
         | [ (_, contents) ] -> { path; contents }
         | files ->
           raise_s
             [%message
               "Expected one prelude file"
                 ~files:(List.map files ~f:fst : string list)])
    ; core
    ; interfaces
    }
  ;;

  let files t = (t.prelude :: t.core) @ t.interfaces
end

(* Sibling module names of [Core] referenced in signatures of [toplevel], so
   that sealed modules of [Core] can be ordered after the siblings their
   signatures name. *)
let signature_module_deps (toplevel : Syntax.Toplevel.t) =
  let deps = String.Hash_set.create () in
  let add ~shadowed name =
    if not (Set.mem shadowed name) then Hash_set.add deps name
  in
  let rec add_path ~shadowed ~is_module (path : Syntax.Decl_path.t) =
    let add_segment_args (seg : Syntax.Path.Segment.t) =
      match seg with
      | Name _ | Struct_arg _ -> ()
      | Apply (_, args) ->
        List.iter args ~f:(fun arg -> add_path ~shadowed ~is_module:true arg)
    in
    let seg_name = Syntax.Path.Segment.name in
    match path with
    | Path segments ->
      List.iter segments ~f:add_segment_args;
      (match List.map segments ~f:seg_name with
       | "Core" :: name :: _ :: _ when not is_module ->
         if not (Set.mem shadowed "Core") then Hash_set.add deps name
       | "Core" :: name :: _ when is_module ->
         if not (Set.mem shadowed "Core") then Hash_set.add deps name
       | name :: _ :: _ when not is_module -> add ~shadowed name
       | name :: _ when is_module -> add ~shadowed name
       | _ -> ())
    | Root segments ->
      List.iter segments ~f:add_segment_args;
      (match List.map segments ~f:seg_name with
       | "Core" :: name :: _ :: _ when not is_module -> Hash_set.add deps name
       | "Core" :: name :: _ when is_module -> Hash_set.add deps name
       | _ -> ())
    | Resolved _ | Resolved_module _ -> ()
  in
  let rec type_expr ~shadowed (ty : Syntax.Type_expr.t) =
    match ty.txt with
    | Var _ | Splice _ -> ()
    | Con (path, args) ->
      add_path ~shadowed ~is_module:false path.txt;
      List.iter args ~f:(function
        | Ty ty -> type_expr ~shadowed ty
        | Row r -> row ~shadowed r
        | Mode _ -> ())
    | Arrow (a, b) | Curried_arrow (a, _, b) ->
      type_expr ~shadowed a;
      type_expr ~shadowed b
    | Implicit_arrow (name, mty, b) ->
      module_type ~shadowed mty;
      type_expr ~shadowed:(Set.add shadowed name.txt) b
    | Tuple tys -> List.iter tys ~f:(type_expr ~shadowed)
    | Code { inner; context } ->
      type_expr ~shadowed inner;
      row ~shadowed context
    | Record r | Variant r -> row ~shadowed r
    | Mut ty
    | Immut ty
    | Maybe_mut (_, ty)
    | Maybe_present (_, ty)
    | Moded (ty, _)
    | Write_mode (ty, _)
    | Recursive (ty, _)
    | Modality (ty, _) -> type_expr ~shadowed ty
    | Constrained (ty, cs) ->
      type_expr ~shadowed ty;
      List.iter cs ~f:(function
        | Syntax.Mode_expr.Constraint.Row_implicit { sig_path; _ } ->
          add_path ~shadowed ~is_module:false sig_path.txt
        | Submode _ | Pointer_free _ | Unsized _ -> ())
    | Bounded (ty, bounds) ->
      type_expr ~shadowed ty;
      List.iter bounds ~f:(fun (bound : Syntax.Type_expr.Bound.t) ->
        match bound.txt with
        | Row_bound { lower; upper; except = _; locks = _ } ->
          row ~shadowed lower;
          row ~shadowed upper
        | Presence_bound _ -> ()
        | Equal { guard = _; left; right } ->
          type_expr ~shadowed left;
          type_expr ~shadowed right
        | Assign { guard = _; name = _; ty; inner = _; outer = _; locks = _ } ->
          type_expr ~shadowed ty)
    | Package mty -> module_type ~shadowed mty
  and row ~shadowed (r : Syntax.Type_expr.row) =
    match r.txt with
    | Empty | Var _ -> ()
    | Extend (_, ty, rest) ->
      type_expr ~shadowed ty;
      row ~shadowed rest
    | Absent (_, rest) -> row ~shadowed rest
  and type_decl ~shadowed (decl : Syntax.Type_decl.t) =
    let rec kind : Syntax.Type_decl.Kind.t -> unit = function
      | Variant ctors ->
        List.iter ctors ~f:(fun (_, tys) ->
          List.iter tys ~f:(type_expr ~shadowed))
      | Record fields ->
        List.iter fields ~f:(fun (_, ty) -> type_expr ~shadowed ty)
      | Alias ty -> type_expr ~shadowed ty
      | Abstract | Abstract_unsized | Splice _ -> ()
      | Malformed k -> kind k
    in
    kind decl.kind
  and module_type ~shadowed (mty : Syntax.Module_type.t) =
    match mty.txt with
    | Path path -> add_path ~shadowed ~is_module:false path
    | Sig items ->
      ignore
        (List.fold
           items
           ~init:shadowed
           ~f:(fun shadowed (item : Syntax.Module_type.Item.t) ->
             match item.txt with
             | Type decl ->
               type_decl ~shadowed decl;
               shadowed
             | Val { name = _; mut_ = _; ty } ->
               type_expr ~shadowed ty;
               shadowed
             | Exception (_, tys) ->
               List.iter tys ~f:(type_expr ~shadowed);
               shadowed
             | Module (name, mty) ->
               module_type ~shadowed mty;
               Set.add shadowed name.txt
             | Module_alias (name, target) ->
               add_path ~shadowed ~is_module:true target.txt;
               Set.add shadowed name.txt
             | Implicit_module { name; type_params = _; implicit_params; mty }
               ->
               let inner_shadowed =
                 List.fold
                   implicit_params
                   ~init:shadowed
                   ~f:(fun s (p, p_mty) ->
                     module_type ~shadowed:s p_mty;
                     Set.add s p.txt)
               in
               module_type ~shadowed:inner_shadowed mty;
               Set.add shadowed name.txt
             | Module_type (_, mty) ->
               module_type ~shadowed mty;
               shadowed
             | Include mty ->
               module_type ~shadowed mty;
               shadowed
             | Default_modality _ -> shadowed)
         : String.Set.t)
    | With (inner, With_type (_, decl)) ->
      module_type ~shadowed inner;
      type_decl ~shadowed decl
    | With (inner, With_module (_, target)) ->
      module_type ~shadowed inner;
      add_path ~shadowed ~is_module:true target.txt
    | Functor ((param, param_mty), result) ->
      module_type ~shadowed param_mty;
      module_type ~shadowed:(Set.add shadowed param.txt) result
  and walk_toplevels ~shadowed toplevels =
    ignore
      (List.fold
         toplevels
         ~init:shadowed
         ~f:(fun shadowed (toplevel : Syntax.Toplevel.t) ->
           let toplevel, _ = Syntax.Toplevel.unattributed toplevel in
           match toplevel.txt with
           | Module (name, body) ->
             walk_toplevels ~shadowed body;
             Set.add shadowed name.txt
           | Sealed_module (name, mty, body) ->
             module_type ~shadowed mty;
             walk_toplevels ~shadowed (Syntax.Sealed_body.toplevels body);
             Set.add shadowed name.txt
           | Module_alias (name, mty, target) ->
             Option.iter mty ~f:(module_type ~shadowed);
             add_path ~shadowed ~is_module:true target.txt;
             Set.add shadowed name.txt
           | Module_apply { name; mty; functor_; args } ->
             Option.iter mty ~f:(module_type ~shadowed);
             add_path ~shadowed ~is_module:true functor_.txt;
             List.iter args ~f:(function
               | Syntax.Module_arg.Arg_path p ->
                 add_path ~shadowed ~is_module:true p.txt
               | Arg_struct body -> walk_toplevels ~shadowed body.txt);
             Set.add shadowed name.txt
           | Functor { name; params; result; body } ->
             let body_shadowed =
               List.fold params ~init:shadowed ~f:(fun s (p, p_mty) ->
                 module_type ~shadowed:s p_mty;
                 Set.add s p.txt)
             in
             Option.iter result ~f:(module_type ~shadowed:body_shadowed);
             walk_toplevels ~shadowed:body_shadowed body;
             Set.add shadowed name.txt
           | Implicit_module
               { name; type_params = _; implicit_params; mty; rhs } ->
             let body_shadowed =
               List.fold implicit_params ~init:shadowed ~f:(fun s (p, p_mty) ->
                 module_type ~shadowed:s p_mty;
                 Set.add s p.txt)
             in
             Option.iter mty ~f:(module_type ~shadowed:body_shadowed);
             (match rhs with
              | Implicit_struct body ->
                walk_toplevels ~shadowed:body_shadowed body
              | Implicit_alias target ->
                add_path ~shadowed:body_shadowed ~is_module:true target.txt
              | Implicit_apply { functor_; args } ->
                add_path ~shadowed:body_shadowed ~is_module:true functor_.txt;
                List.iter args ~f:(function
                  | Syntax.Module_arg.Arg_path p ->
                    add_path ~shadowed:body_shadowed ~is_module:true p.txt
                  | Arg_struct body ->
                    walk_toplevels ~shadowed:body_shadowed body.txt));
             Set.add shadowed name.txt
           | Module_type (_, mty) ->
             module_type ~shadowed mty;
             shadowed
           | Let _
           | Let_nonrec _
           | Let_mut _
           | Type _
           | Exception _
           | External _
           | Malformed_exception _
           | Module_splice _
           | Include _
           | Expect_test _
           | Bench _
           | Attributed _
           | Attribute _ -> shadowed)
       : String.Set.t)
  in
  let toplevel, _ = Syntax.Toplevel.unattributed toplevel in
  (match toplevel.txt with
   | Sealed_module (_, mty, body) ->
     module_type ~shadowed:String.Set.empty mty;
     walk_toplevels
       ~shadowed:String.Set.empty
       (Syntax.Sealed_body.toplevels body)
   | Module (_, body) -> walk_toplevels ~shadowed:String.Set.empty body
   | _ -> walk_toplevels ~shadowed:String.Set.empty [ toplevel ]);
  Hash_set.to_list deps
;;

let order_core (core : (string * Syntax.Toplevel.t) list) =
  let core = Array.of_list core in
  let index_of = String.Table.create () in
  Array.iteri core ~f:(fun i (name, _) ->
    Hashtbl.set index_of ~key:name ~data:i);
  let deps =
    Array.mapi core ~f:(fun i (_, toplevel) ->
      signature_module_deps toplevel
      |> List.filter_map ~f:(Hashtbl.find index_of)
      |> List.filter ~f:(fun j -> j <> i)
      |> Int.Set.of_list
      |> Set.to_list)
  in
  Scc.topological_components ~successors:deps
  |> List.concat
  |> List.map ~f:(fun i -> snd core.(i))
;;

let parse
  ({ prelude = prelude_file; core = core_files; interfaces } : Sources.t)
  =
  let%bind.Result prelude =
    Parser.program ~file:prelude_file.path prelude_file.contents
    |> Result.map_error ~f:(fun error -> Source_file.Error.Parse error)
  in
  let module_name (file : Source_file.t) =
    Source_file.module_name file.path |> Result.ok
  in
  let%bind.Result interfaces =
    List.map interfaces ~f:(fun file ->
      let%map.Result interface = Source_file.parse_interface file in
      file, interface)
    |> Result.all
  in
  let%bind.Result () =
    match
      List.find interfaces ~f:(fun (interface, _) ->
        not
          (List.exists core_files ~f:(fun file ->
             [%equal: string option] (module_name file) (module_name interface))))
    with
    | Some orphan -> Error (Source_file.no_implementation orphan)
    | None -> Ok ()
  in
  let%map.Result core =
    List.map core_files ~f:(fun file ->
      let%map.Result toplevel = Source_file.parse file in
      let name = Option.value (module_name file) ~default:"" in
      let toplevel =
        match
          List.find interfaces ~f:(fun (interface, _) ->
            [%equal: string option] (module_name file) (module_name interface))
        with
        | Some (interface_file, interface) ->
          Source_file.sealed toplevel interface ~path:interface_file.path
        | None -> toplevel
      in
      name, toplevel)
    |> Result.all
  in
  let core = order_core core in
  let loc =
    Loc.start_of_file
      (Loc.File.of_string
         (match core_files with
          | first :: _ -> first.path
          | [] -> prelude_file.path))
  in
  prelude
  @ [ Located.create
        ~loc
        (Syntax.Toplevel.Module (Located.create ~loc "Core", core))
    ]
;;

let source file =
  List.find_map (Sources.files Sources.embedded) ~f:(fun { path; contents } ->
    Option.some_if (String.equal file path) contents)
;;

let toplevels =
  lazy
    (match parse Sources.embedded with
     | Ok toplevels -> toplevels
     | Error error ->
       raise_s
         [%message "Prelude failed to parse" (error : Source_file.Error.t)])
;;
