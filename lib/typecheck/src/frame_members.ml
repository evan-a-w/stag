open! Import

type t = Held_members.t [@@deriving equal, sexp_of]

let every params =
  List.map params ~f:(fun (param : Instance_param.t) ->
    Instance_param.key param, param.members)
;;

let rec add_chosen chosen (resolved : Implicit_resolve.Resolved.t) =
  match resolved with
  | Static path -> Chosen_modules.add chosen path
  | Local { lm; _ } ->
    Chosen_modules.add chosen lm.path;
    (* A local alias can give the parameter a different path while preserving
       the identity of its values. *)
    let rec add_locals (lm : Local_module.t) =
      Map.iter lm.values ~f:(function
        | Local_module.Value_binding.Local
            { entry = { binder = Local ident; _ }; _ } ->
          Chosen_modules.add_local chosen ident
        | Local _ | Toplevel _ | Package_slot _ -> ());
      Map.iter lm.submodules ~f:add_locals
    in
    add_locals lm
  | Apply_implicit { functor_path; args } ->
    Chosen_modules.add chosen functor_path;
    List.iter args ~f:(add_chosen chosen)
  | Synthesized synthesized ->
    List.iter
      (Implicit_resolve.Resolved.synth_sub_resolved synthesized.plan)
      ~f:(add_chosen chosen)
;;

let rec is_prefix path ~prefix =
  match path, prefix with
  | _, [] -> true
  | name :: path, p :: prefix -> String.equal name p && is_prefix path ~prefix
  | [], _ :: _ -> false
;;

(* The binders [bodies] refer to, and the package slots they get. *)
let refers bodies =
  let refs = Queue.create () in
  let gets = Queue.create () in
  let rec walk (e : Typed.Expr.t) =
    (match e.desc with
     | Package_get { pkg; index; _ } | Package_get_mut { pkg; index; _ } ->
       (match (Typed.Expr.unwrap pkg).desc with
        | Var (Bound binder, _) -> Queue.enqueue gets (binder, index)
        | _ -> ())
     | _ -> ());
    Typed.Expr.iter_own_refs e ~f:(function
      | Binder binder -> Queue.enqueue refs binder
      | Free _ -> ());
    List.iter (Typed.Expr.sub_exprs e) ~f:walk
  in
  List.iter bodies ~f:walk;
  refs, gets
;;

let refers_to_member
  program
  (param : Instance_param.t)
  ~captures
  ~choices
  (refs, gets)
  member
  =
  let refers binder = Queue.mem refs binder ~equal:Typed.Binder.equal in
  match Local_module.find_value program param.argument member with
  | Some (Local { entry = { binder = Local ident; _ }; _ }) ->
    List.mem captures ident ~equal:Typed.Ident.equal
    || List.exists choices ~f:(fun choice ->
      Chosen_modules.refers_to choice ident)
  | Some (Local { entry; _ }) -> refers entry.binder
  | Some (Toplevel { toplevel; _ }) -> refers (Toplevel toplevel.ident)
  | Some (Package_slot { pkg_entry; index; _ }) ->
    Queue.mem
      gets
      (pkg_entry.binder, index)
      ~equal:[%equal: Typed.Binder.t * int]
  | None -> false
;;

let decide program params ~body ~captures ~chosen ~polymorphic =
  let refs =
    refers
      (body
       :: List.map polymorphic ~f:(fun (local : Polymorphic_local.t) ->
         local.definition))
  in
  let choices =
    chosen
    :: List.map polymorphic ~f:(fun (local : Polymorphic_local.t) ->
      local.chosen)
  in
  let chosen = List.concat_map choices ~f:Chosen_modules.to_list in
  List.map params ~f:(fun (param : Instance_param.t) ->
    let chosen =
      chosen
      |> List.filter_map ~f:(fun path ->
        Module_path.chop_prefix path ~prefix:param.argument.path)
      |> List.map ~f:(List.map ~f:Module_path.Segment.name)
    in
    ( Instance_param.key param
    , List.filter param.members ~f:(fun member ->
        List.exists chosen ~f:(fun prefix -> is_prefix member ~prefix)
        || refers_to_member program param ~captures ~choices refs member) ))
;;
