open! Import

module Route = struct
  type t =
    { module_ : Module_scope.t
    ; owner : Module_scope.t option (** [None] for the module itself. *)
    ; described : bool
    ; exceptions : Syntax.Name.t list (** As its signature declares them. *)
    }

  let show t exn =
    Canonical_name.to_string
      (Canonical_name.create (Module_scope.path t.module_) exn)
  ;;

  let owns t ~viewpoint =
    match t.owner with
    | None -> true
    | Some owner ->
      Module_path.is_prefix
        (Module_scope.path viewpoint)
        ~prefix:(Module_scope.path owner)
  ;;
end

module Type_pair = struct
  module T = struct
    type t = string * string [@@deriving compare, hash, sexp_of]
  end

  include T
  include Hashable.Make_plain (T)
end

(* Each call assumes the pairs of declarations it is comparing equivalent,
   coinductively, for its own comparison only. *)
let equivalent
  ?(stands_for = fun _ -> false)
  (program : Program_env.t)
  ~viewpoint
  a
  b
  =
  let type_env = program.type_env in
  let assumed = Type_pair.Hash_set.create () in
  (* Each declaration's parameters by position, for a pair's members, which
     share them. *)
  let positions = Int.Table.create () in
  let add_positions name =
    Option.iter (Type_env.params type_env name) ~f:(fun params ->
      List.iteri params ~f:(fun index (param : Type.arg) ->
        match param with
        | ATy (TVar var) -> Hashtbl.set positions ~key:var.id ~data:index
        | ATy _ | ARow _ | AMode _ -> ()))
  in
  let constructors name =
    match Type_env.variant_constructors type_env name with
    | Ok (Some constructors) ->
      Some
        (List.map constructors ~f:(fun constructor ->
           Type_env.view_constructor
             type_env
             viewpoint
             constructor
             ~loc:Loc.none
           |> Result.ok
           |> Option.map ~f:(fun (constructor : Type_env.Constructor.t) ->
             constructor.index, constructor.args, constructor.modalities)))
    | Ok None | Error _ -> None
  in
  let fields name =
    match Type_env.record_fields type_env name with
    | Ok (Some fields) ->
      Some
        (List.map fields ~f:(fun field ->
           Type_env.view_field type_env viewpoint field ~loc:Loc.none
           |> Result.ok
           |> Option.map ~f:(fun (field : Type_env.Field.t) ->
             field.index, [ field.ty ], [ field.modality ])))
    | Ok None | Error _ -> None
  in
  let is_abstract name =
    Module_scope.Type_visibility.equal
      (Module_scope.type_visibility viewpoint (Canonical_name.of_string name))
      Abstract
  in
  let rec ty a b =
    Type.same_ty a b
    ||
    match Type.canonical_ty a, Type.canonical_ty b with
    | TCon (name_a, _), _ when stands_for name_a && is_abstract name_a -> true
    | TVar ({ state = Generic; _ } as a), TVar ({ state = Generic; _ } as b) ->
      (match Hashtbl.find positions a.id, Hashtbl.find positions b.id with
       | Some a, Some b -> a = b
       | _ -> false)
    | TCon (name_a, args_a), TCon (name_b, args_b) ->
      List.length args_a = List.length args_b
      && List.for_all2_exn args_a args_b ~f:arg
      && declarations name_a name_b
    | TArrow (param_a, result_a, modes_a), TArrow (param_b, result_b, modes_b)
      ->
      Arrow_modes.same modes_a modes_b
      && ty param_a param_b
      && ty result_a result_b
    | TTuple tys_a, TTuple tys_b -> List.equal ty tys_a tys_b
    | _ -> false
  and arg (a : Type.arg) (b : Type.arg) =
    match a, b with
    | ATy a, ATy b -> ty a b
    | ARow a, ARow b -> Type.same_row a b
    | AMode a, AMode b -> Mode_arg.same a b
    | (ATy _ | ARow _ | AMode _), _ -> false
  and declarations name_a name_b =
    Hash_set.mem assumed (name_a, name_b)
    || ((not (is_abstract name_a || is_abstract name_b))
        &&
        (Hash_set.add assumed (name_a, name_b);
         add_positions name_a;
         add_positions name_b;
         match constructors name_a, constructors name_b with
         | Some a, Some b -> members a b
         | None, None ->
           (match fields name_a, fields name_b with
            | Some a, Some b -> members a b
            | _ -> false)
         | _ -> false))
  and members a b =
    List.equal
      (fun a b ->
        match a, b with
        | ( Some (index_a, args_a, modalities_a)
          , Some (index_b, args_b, modalities_b) ) ->
          index_a = index_b
          && List.equal ty args_a args_b
          && List.equal Member_modality.equal modalities_a modalities_b
        | _ -> false)
      a
      b
  in
  ty a b
;;

let check_exception
  (program : Program_env.t)
  ~target
  (routes : Route.t list)
  exn
  =
  let loc (route : Route.t) =
    List.find route.exceptions ~f:(fun (name : Syntax.Name.t) ->
      String.equal name.txt exn.Located.txt)
    |> Option.value_map ~default:exn.loc ~f:(fun (name : Syntax.Name.t) ->
      name.loc)
  in
  let find viewpoint module_ =
    let%bind.Option path =
      Syntax.Decl_path.program_member (Module_scope.path module_) exn.txt
    in
    Type_env.find_constructor
      program.type_env
      viewpoint
      { txt = path; loc = exn.loc }
    |> Result.ok
  in
  let viewpoints =
    List.concat_map routes ~f:(fun (route : Route.t) ->
      Option.value_map route.owner ~default:[] ~f:Module_scope.scopes_out)
    |> List.stable_dedup ~compare:(fun a b ->
      Module_path.compare (Module_scope.path a) (Module_scope.path b))
  in
  let report ~viewpoint (route : Route.t) (other : Route.t) =
    Program_env.report
      program
      (Typecheck_error.create
         ~loc:(loc route)
         (Exception_views_differ
            { name = Route.show route exn.txt
            ; other = Route.show other exn.txt
            ; viewpoint =
                (match Module_scope.path viewpoint with
                 | { segments = []; _ } -> "the root"
                 | path -> Module_path.to_string path)
            ; described = route.described
            }))
  in
  With_return.with_return (fun { return } ->
    List.iter viewpoints ~f:(fun viewpoint ->
      let seen =
        List.filter_map routes ~f:(fun (route : Route.t) ->
          Option.map
            (find viewpoint route.module_)
            ~f:(fun (constructor : Type_env.Constructor.t) ->
              route, constructor))
      in
      match find viewpoint target.Route.module_ with
      | Some (target_constructor : Type_env.Constructor.t)
        when List.is_empty
               (Module_scope.crossed_seals viewpoint target_constructor.name) ->
        (* Who sees the module itself through no seal converts through it
           anyway: each view is compared with it, its own abstract types
           standing for the target's types they abstract. *)
        List.iter seen ~f:(fun ((route : Route.t), constructor) ->
          let view_path = Module_scope.path route.module_ in
          let stands_for name =
            Canonical_name.within
              (Canonical_name.of_string name)
              ~module_:view_path
          in
          if not
               (Route.owns route ~viewpoint
                || List.equal
                     (equivalent program ~viewpoint ~stands_for)
                     constructor.args
                     target_constructor.args)
          then (
            ignore (report ~viewpoint route target : Error_sink.Reported.t);
            return ()))
      | Some _ | None ->
        (* Seen through a seal, the module itself is as a view of the root's. *)
        List.iteri seen ~f:(fun index (route, constructor) ->
          List.iter (List.take seen index) ~f:(fun (other, other_constructor) ->
            if not
                 ((Route.owns route ~viewpoint && Route.owns other ~viewpoint)
                  || List.equal
                       (equivalent program ~viewpoint)
                       constructor.args
                       other_constructor.args)
            then (
              ignore (report ~viewpoint route other : Error_sink.Reported.t);
              return ())))))
;;

let check program aliases =
  let views =
    List.filter_map aliases ~f:(fun (owner, name) ->
      if Module_scope.is_view owner name
      then (
        match Module_scope.underlying owner name with
        | Ok target ->
          Some
            ( Module_scope.path target
            , target
            , { Route.module_ = Module_scope.enter owner name
              ; owner = Some owner
              ; described = Module_scope.is_described_view owner name
              ; exceptions = Module_scope.view_exceptions owner name
              } )
        | Error (_ : Typecheck_error.t) -> None)
      else None)
  in
  List.stable_dedup views ~compare:(fun (a, _, _) (b, _, _) ->
    Module_path.compare a b)
  |> List.iter ~f:(fun (path, target, _) ->
    let views =
      List.filter_map views ~f:(fun (path', _, view) ->
        Option.some_if (Module_path.equal path path') view)
    in
    let target =
      { Route.module_ = target
      ; owner = None
      ; described = false
      ; exceptions = []
      }
    in
    List.concat_map views ~f:(fun (view : Route.t) -> view.exceptions)
    |> List.stable_dedup ~compare:(fun (a : Syntax.Name.t) b ->
      String.compare a.txt b.txt)
    |> List.iter ~f:(check_exception program ~target (target :: views)))
;;
