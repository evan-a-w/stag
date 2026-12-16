open! Import

(* Why a component can't be run at compile time, if it can't. *)
let runtime_only (program : Program_env.t) (members : Toplevel_binding.t list)
  : Toplevel_binding.Runtime_only.t option
  =
  let in_component (ident : Typed.Toplevel_ident.t) =
    List.exists members ~f:(fun member ->
      Typed.Toplevel_ident.equal member.ident ident)
  in
  List.find_map members ~f:(fun member ->
    match Module_scope.param_of member.module_ with
    | Some param -> Some (Toplevel_binding.Runtime_only.Param param)
    | None when Toplevel_binding.is_mut member ->
      Some (Mutable (Typed.Toplevel_ident.name member.ident))
    | None ->
      (match member.state with
       | In_progress { body = Some body; _ } ->
         With_return.with_return (fun { return } ->
           Init_check.run_toplevels body ~depth:0 ~f:(fun ident views ->
             if not (in_component ident)
             then (
               match (Program_env.toplevel_of_ident program ident).state with
               | Done { runtime_only = Some (Param param as why); _ } ->
                 (match Module_scope.instance_of_param member.module_ param with
                  | None -> return (Some why)
                  | Some instance
                    when Module_path.is_prefix
                           (Module_scope.path member.module_)
                           ~prefix:instance -> return (Some why)
                  | Some _ -> ())
               | Done { runtime_only = Some why; _ } -> return (Some why)
               | Done { runtime_only = None; _ } | Unchecked | In_progress _ ->
                 ());
             List.iter views ~f:(fun (view : Syntax.Decl_name.View.t) ->
               Option.iter
                 (Module_scope.instance_param_at member.module_ view.path)
                 ~f:(fun param ->
                   match
                     Module_scope.instance_of_param member.module_ param
                   with
                   | Some instance
                     when Module_path.is_prefix
                            (Module_scope.path member.module_)
                            ~prefix:instance ->
                     return (Some (Toplevel_binding.Runtime_only.Param param))
                   | Some _ | None -> ())));
           None)
       | In_progress { body = None; _ } | Unchecked | Done _ -> None))
;;

let kind (member : Toplevel_binding.t) ~args : Typed.Toplevel.Kind.t =
  match member.kind, args with
  | Mut, _ -> Mut
  | (Value | External _), _ | Function _, [] -> Value
  | Function _, arg :: args -> Function (arg :: args)
;;

let is_finished (toplevel : Toplevel_binding.t) =
  match toplevel.state with
  | Done _ -> true
  | Unchecked | In_progress _ -> false
;;

let has_failed (toplevel : Toplevel_binding.t) =
  match toplevel.state with
  | Done { component; _ } -> Component.failed component
  | Unchecked | In_progress _ -> None
;;

(* Relates [ty], the type of the toplevel [use] is of, to [use]'s type by
   variance, as a use of a finished toplevel is, reporting if they differ. In an
   instance of a scheme that failed, eg. as its own use of the toplevel differs,
   or of a local's whose use failed, the error was reported there. *)
let relate_use t (program : Program_env.t) (use : Quoted_use.t) ~ty =
  Type_env.with_viewpoint program.type_env use.reporter.module_ (fun () ->
    match Unify.sub_ty t ~lower:ty ~upper:use.ty with
    | Ok () -> None
    | Error error ->
      let reported =
        match
          Option.first_some
            (Quoted_use.template_failed use)
            (List.find_map use.via ~f:(fun via ->
               has_failed (Program_env.toplevel program via.toplevel)))
        with
        | Some reported ->
          Program_env.note_explained
            program
            ~component:use.reporter.component
            ~loc:use.loc
            reported;
          Component.fail use.reporter.component reported;
          reported
        | None -> Program_env.report_use program use error
      in
      Quoted_use.fail use reported;
      Some reported)
;;

(* [awaiting] has uses of [toplevel], which is not finished: it is refined once
   it is. *)
let await (awaiting : Awaiting.t) (toplevel : Toplevel_binding.t) =
  if is_finished toplevel
  then
    raise_s
      [%message "await: finished" (toplevel.ident : Typed.Toplevel_ident.t)];
  Toplevel_binding.await toplevel awaiting
;;

let scheme (toplevel : Toplevel_binding.t) =
  match toplevel.state with
  | Done { entry; _ } -> entry.scheme
  | Unchecked | In_progress _ ->
    raise_s [%message "scheme: not finished" (toplevel : Toplevel_binding.t)]
;;

(* An instance of the scheme of [awaited], finished, for [use] of it: the uses
   its scheme awaits are of the code of [use], through [awaited]'s quote. *)
let instance_for_use
  t
  (program : Program_env.t)
  (awaited : Toplevel_binding.t)
  (use : Quoted_use.t)
  ~rank
  ~on_use
  =
  Type_env.with_viewpoint program.type_env use.reporter.module_ (fun () ->
    Uses.instance
      awaited
      ~scheme:(scheme awaited)
      ~instantiate:(Scheme.instantiate t ~rank)
      ~on_use:(fun added ~ty ->
        on_use
          (Quoted_use.instance
             added
             ~toplevel:(Typed.Toplevel_ident.name awaited.ident)
             ~ty
             ~loc:use.loc
             ~via:use.via
             ~reporter:use.reporter)))
;;

(* Fixes the mode arguments of [ty], of toplevel [name] not generalized, each by
   where it occurs: [None] if in several ways. *)
let default_mode_args t ty ~name =
  let positions = Int.Table.create () in
  Mode_arg_position.iter
    ~con:(Fresh.cons t).variances
    ty
    ~f:(fun var position ->
      Hashtbl.update positions (Mode.Var.id var) ~f:(function
        | None -> var, Some position
        | Some (var, Some before) when Mode_arg_position.equal before position
          -> var, Some position
        | Some (var, _) -> var, None));
  Hashtbl.iter positions ~f:(fun (var, position) ->
    Mode_rules.default_mode_arg var position ~name)
;;

(* Refines [awaiting]'s schemes by the finished toplevels it uses. *)
let refine t (program : Program_env.t) (awaiting : Awaiting.t) =
  let awaited (use : Quoted_use.t) =
    Program_env.toplevel_of_ident program use.awaited
  in
  let finished, remaining =
    List.partition_tf awaiting.uses ~f:(fun use -> is_finished (awaited use))
  in
  List.iter remaining ~f:(fun use ->
    if not (List.mem (awaited use).awaited_by awaiting ~equal:phys_equal)
    then raise_s [%message "refine: a use not awaited" (use : Quoted_use.t)]);
  match finished with
  | [] -> ()
  | first :: _ ->
    let schemes =
      List.map awaiting.schemes ~f:snd @ List.map awaiting.locals ~f:snd
    in
    (match
       Scheme.reopen
         t
         ~rank:Scc_frame.toplevel_rank
         (schemes
          @ List.map awaiting.uses ~f:(fun (use : Quoted_use.t) -> use.ty))
     with
     | Ok () -> ()
     | Error error ->
       ignore
         (Program_env.report_use program first error : Error_sink.Reported.t));
    let added = ref [] in
    List.iter finished ~f:(fun use ->
      let ty =
        instance_for_use
          t
          program
          (awaited use)
          use
          ~rank:Scc_frame.toplevel_rank
          ~on_use:(fun added_use -> added := added_use :: !added)
      in
      ignore (relate_use t program use ~ty : Error_sink.Reported.t option));
    let uses = remaining @ List.rev !added in
    let report_errors errors =
      List.iter errors ~f:(fun error ->
        ignore
          (Program_env.report_use program first error : Error_sink.Reported.t))
    in
    List.iter awaiting.schemes ~f:(fun (name, ty) ->
      let member = Program_env.toplevel program name in
      Type_env.with_viewpoint program.type_env member.module_ (fun () ->
        report_errors (Scheme.generalize_watchers t ~rank:0 [ ty ])));
    List.iter awaiting.locals ~f:(fun (module_, ty) ->
      Type_env.with_viewpoint program.type_env module_ (fun () ->
        report_errors (Scheme.generalize_watchers t ~rank:0 [ ty ])));
    List.iter uses ~f:(fun (use : Quoted_use.t) ->
      Type_env.with_viewpoint program.type_env use.reporter.module_ (fun () ->
        List.iter
          (Scheme.generalize_watchers t ~rank:0 [ use.ty ])
          ~f:(fun error ->
            ignore
              (Program_env.report_use program use error : Error_sink.Reported.t))));
    Scheme.generalize
      t
      ~rank:0
      (schemes @ List.map uses ~f:(fun (use : Quoted_use.t) -> use.ty));
    List.iter awaiting.schemes ~f:(fun (name, ty) ->
      let member = Program_env.toplevel program name in
      Type_env.with_viewpoint program.type_env member.module_ (fun () ->
        default_mode_args t ty ~name));
    List.iter schemes ~f:(Type_env.ensure_types program.type_env);
    awaiting.uses <- uses;
    List.iter uses ~f:(fun use -> await awaiting (awaited use))
;;

let settle t (program : Program_env.t) (members : Toplevel_binding.t list) =
  List.iter members ~f:(fun member ->
    List.iter (Toplevel_binding.take_awaited_by member) ~f:(refine t program));
  List.iter members ~f:(fun member ->
    List.iter
      (List.rev (Toplevel_binding.take_pending_uses member))
      ~f:(fun (use : Quoted_use.t) ->
        if not (Component.is_abandoned use.reporter.component)
        then (
          let ty =
            instance_for_use t program member use ~rank:0 ~on_use:(fun added ->
              let awaited =
                Program_env.toplevel_of_ident program added.awaited
              in
              Toplevel_binding.add_pending_use awaited added)
          in
          ignore (relate_use t program use ~ty : Error_sink.Reported.t option);
          Type_env.ensure_types program.type_env use.ty)))
;;

let has_poly_var ty =
  let visited = Int.Hash_set.create () in
  let visited_ty_links = Int.Hash_set.create () in
  let visited_row_links = Int.Hash_set.create () in
  let rec walk_ty (ty : Type.ty) =
    match ty with
    | TVar { id; state = Link target; _ } ->
      if Hash_set.strict_add visited_ty_links id
         |> Hash_set.Ok_or_duplicate.is_ok
      then walk_ty target
      else false
    | TVar _ -> true
    | TCon (_, args) -> List.exists args ~f:walk_arg
    | TArrow (a, r, _) -> walk_ty a || walk_ty r
    | TTuple tys -> List.exists tys ~f:walk_ty
    | TCoroutine { arg; yield; ret; frame; modes = _ } ->
      List.exists [ arg; yield; ret; frame ] ~f:walk_ty
    | TFrame { id = _; args } -> List.exists args ~f:walk_ty
    | TCode { inner; context } -> walk_ty inner || walk_row context
    | TRecord { id; row } | TVariant { id; row } ->
      if Hash_set.strict_add visited id |> Hash_set.Ok_or_duplicate.is_ok
      then walk_row row
      else false
    | TPackage psig -> walk_package_sig psig
    | TImplicit { param; body } ->
      List.exists param.with_types ~f:(fun w -> walk_ty w.rhs)
      || List.exists param.sig_types ~f:(fun (_, st) ->
        Option.exists st ~f:walk_ty)
      || Option.exists param.inline_sig ~f:walk_package_sig
      || walk_ty body
  and walk_package_sig (psig : Type.package_sig) =
    List.exists psig.items ~f:(function
      | Type.PVal { ty; _ } -> walk_ty ty
      | PException { args; _ } -> List.exists args ~f:walk_ty
      | PModule { sig_; _ } | PModule_type { sig_; _ } -> walk_package_sig sig_
      | PType { params; kind; _ } ->
        let bound_ids =
          List.fold params ~init:Int.Set.empty ~f:(fun acc -> function
            | Type.ATy ty ->
              (match Type.canonical_ty ty with
               | TVar { id; _ } -> Set.add acc id
               | _ -> acc)
            | ARow r ->
              (match Type.canonical_row r with
               | RVar { id; _ } -> Set.add acc id
               | _ -> acc)
            | AMode _ -> acc)
        in
        let check_free_ty ty =
          if Set.is_empty bound_ids
          then walk_ty ty
          else (
            let found = ref false in
            let iter : unit Type.Iter.t =
              { ty =
                  (fun ~guarded:_ var ->
                    if not (Set.mem bound_ids var.id)
                    then (
                      found := true;
                      Error ())
                    else Ok ())
              ; row =
                  (fun ~guarded:_ var ->
                    if not (Set.mem bound_ids var.id)
                    then (
                      found := true;
                      Error ())
                    else Ok ())
              ; presence =
                  (fun ~guarded:_ _ ->
                    found := true;
                    Error ())
              ; mode = (fun _ -> Ok ())
              }
            in
            ignore (Type.iter_ty iter ty : (unit, unit) Result.t);
            !found)
        in
        (match kind with
         | PAbstract -> false
         | PAlias ty -> check_free_ty ty
         | PVariant ctors ->
           List.exists ctors ~f:(fun (_, args, _) ->
             List.exists args ~f:check_free_ty)
         | PRecord fields ->
           List.exists fields ~f:(fun (_, ty, _) -> check_free_ty ty))
      | PModule_alias _ -> false)
  and walk_row (row : Type.row) =
    match row with
    | REmpty -> false
    | RVar { id; state = Link target; _ } ->
      if Hash_set.strict_add visited_row_links id
         |> Hash_set.Ok_or_duplicate.is_ok
      then walk_row target
      else false
    | RVar _ -> true
    | RExtend (_, presence, _, _, entry, rest) ->
      (match Type.canonical_presence presence with
       | Absent -> false
       | Present -> walk_ty entry
       | PVar _ -> true)
      || walk_row rest
  and walk_arg = function
    | ATy ty -> walk_ty ty
    | ARow row -> walk_row row
    | AMode _ -> false
  in
  walk_ty ty
;;

let check_export_signature
  (program : Program_env.t)
  (member : Toplevel_binding.t)
  ~args
  ~export_c_ints
  ~ty
  ~failed
  =
  match member.export with
  | None -> None
  | Some sym ->
    if failed || Type.contains_error ty
    then None
    else (
      let report reason =
        let error =
          Typecheck_error.create
            ~loc:sym.loc
            (Invalid_export { symbol = sym.txt; reason })
        in
        let error =
          match member.generated with
          | None -> error
          | Some generated -> Generated.wrap_error generated error
        in
        ignore
          (Program_env.report program (Module_scope.within member.module_ error)
           : Error_sink.Reported.t);
        None
      in
      if has_poly_var ty
      then report "exported functions cannot be polymorphic"
      else (
        let rec peel n cur acc =
          if n = 0
          then List.rev acc, cur
          else (
            match Type.canonical_ty cur with
            | TArrow (a, r, _) -> peel (n - 1) r (a :: acc)
            | _ -> List.rev acc, cur)
        in
        let arg_tys, ret_ty = peel (List.length args) ty [] in
        match Type.canonical_ty ret_ty with
        | TArrow _ -> report "exported functions cannot return a function"
        | _ ->
          let c_int_ty ci = Type.TCon (C_int.type_name ci, []) in
          let c_arg_tys, c_ret_ty =
            match export_c_ints with
            | Some (arg_c_ints, res_c_int)
              when List.length arg_c_ints = List.length arg_tys ->
              let c_args =
                List.map2_exn arg_tys arg_c_ints ~f:(fun arg_ty c_int_opt ->
                  match c_int_opt with
                  | Some ci -> c_int_ty ci
                  | None -> arg_ty)
              in
              let c_ret =
                match res_c_int with
                | Some ci -> c_int_ty ci
                | None -> ret_ty
              in
              c_args, c_ret
            | _ -> arg_tys, ret_ty
          in
          let c_ty = List.fold_right c_arg_tys ~init:c_ret_ty ~f:Type.arrow in
          (match C_signature.of_type c_ty with
           | Error problem ->
             let reason =
               match problem with
               | Not_a_function -> "it must be a function"
               | Argument bad ->
                 sprintf
                   "parameter type %s is not C-ABI compatible"
                   (Type.to_string_hum bad)
               | Result bad ->
                 sprintf
                   "return type %s is not C-ABI compatible"
                   (Type.to_string_hum bad)
               | Unit_argument ->
                 "unit can only be the sole parameter of a zero-argument C \
                  function"
               | Pointer bad ->
                 sprintf
                   "parameter type %s is a managed Stag pointer; use C.ptr"
                   (Type.to_string_hum bad)
               | Pointer_result bad ->
                 sprintf
                   "return type %s is a managed Stag pointer; use C.ptr"
                   (Type.to_string_hum bad)
             in
             report reason
           | Ok sig_ ->
             if List.exists sig_.args ~f:(function
                  | C_signature.Arg.String -> true
                  | _ -> false)
             then
               report
                 "exported functions cannot take Stag string parameters; use \
                  C.ptr"
             else Some (sym.txt, sig_))))
;;

(* Unifies [ty], the type of the member [use] is of, with [use]'s, as if [use]
   had been of [ty]: the member's type is the expected one. *)
let unify_sibling t (program : Program_env.t) (use : Quoted_use.t) ~ty =
  Type_env.with_viewpoint program.type_env use.reporter.module_ (fun () ->
    match Unify.unify_ty t ~ty1:ty ~ty2:use.ty with
    | Ok () -> None
    | Error error -> Some (Program_env.report_use program use error))
;;

let finish_frames t (program : Program_env.t) frame_checks ~report =
  Frame_recursion.finish
    program.type_env
    t
    ~frames:program.frames
    (List.rev frame_checks)
    ~report
;;

let finish_code_frames t (program : Program_env.t) (scc : Scc_frame.t) =
  match scc.kind with
  | Code { within = None } ->
    let frame_checks = Scc_frame.take_frame_checks scc in
    finish_frames t program frame_checks ~report:(fun error ->
      ignore (Program_env.report program error : Error_sink.Reported.t));
    Frame_recursion.generalized ~frames:program.frames frame_checks;
    List.iter (Scc_frame.take_deferred_instances scc) ~f:(fun fill -> fill ())
  | Code { within = Some _ } | Toplevel _ -> ()
;;

let finish_scc
  t
  (program : Program_env.t)
  (members : Toplevel_binding.t list)
  ~layouts
  ~(component : Component.t)
  ~quoting
  ~siblings
  ~reopened
  ~implicit_mode_vars
  ~frame_checks
  ~deferred_instances
  =
  finish_frames t program frame_checks ~report:(fun error ->
    ignore (Program_env.report ~component program error : Error_sink.Reported.t));
  let siblings_failed =
    List.fold
      (List.rev siblings)
      ~init:None
      ~f:(fun failed (use : Quoted_use.t) ->
        let sibling = Program_env.toplevel_of_ident program use.awaited in
        match sibling.state with
        | In_progress { ty; _ } ->
          Option.first_some failed (unify_sibling t program use ~ty)
        | Unchecked | Done _ ->
          raise_s
            [%message
              "finish_scc: sibling not checked" (sibling : Toplevel_binding.t)])
  in
  let is_member (use : Quoted_use.t) =
    List.exists members ~f:(fun (member : Toplevel_binding.t) ->
      Typed.Toplevel_ident.equal member.ident use.awaited)
  in
  let pend (use : Quoted_use.t) =
    Unify.lower_ty ~rank:0 use.ty;
    let awaited = Program_env.toplevel_of_ident program use.awaited in
    Toplevel_binding.add_pending_use awaited use
  in
  let own, others = List.partition_tf (List.rev quoting) ~f:is_member in
  let own_instances, own = List.partition_tf own ~f:Quoted_use.in_instance in
  List.iter own_instances ~f:pend;
  let recursive_uses_failed =
    List.fold own ~init:siblings_failed ~f:(fun failed (use : Quoted_use.t) ->
      let quoted = Program_env.toplevel_of_ident program use.awaited in
      match quoted.state with
      | In_progress { ty; _ } ->
        let use_failed = relate_use t program use ~ty in
        Option.first_some failed use_failed
      | Unchecked | Done _ ->
        raise_s
          [%message
            "finish_scc: quoted member not checked"
              (quoted : Toplevel_binding.t)])
  in
  let failed =
    match
      Option.first_some (Component.failed component) recursive_uses_failed
    with
    | Some _ as failed -> failed
    | None ->
      Init_check.check_initialization_cycles
        ~in_instance:
          (List.exists members ~f:(fun (member : Toplevel_binding.t) ->
             Module_scope.in_instance member.module_))
        program
        (List.filter_map members ~f:(fun member ->
           match member.state with
           | In_progress { ty; args; body = Some body; partials; _ } ->
             Some
               { Typed.Toplevel.ident = member.ident
               ; kind = kind member ~args
               ; scheme = ty
               ; body
               ; partials
               ; export = None
               ; viewpoint = Module_scope.path member.module_
               ; name_loc = member.name_loc
               }
           | In_progress { body = None; _ } | Unchecked | Done _ -> None))
  in
  let runtime_only = runtime_only program members in
  let init_mode (member : Toplevel_binding.t) =
    match member.state with
    | In_progress { init_mode; _ } -> init_mode
    | Unchecked | Done _ ->
      raise_s
        [%message
          "finish_scc: member not checked" (member : Toplevel_binding.t)]
  in
  let const (member : Toplevel_binding.t) ~why =
    Mode_rules.const
      (Mode_rules.Ctx.create
         ~modes:program.modes
         ~rank:0
         ~holds:(fun ~loc -> function
           | Ok () -> true
           | Error error ->
             ignore
               (Program_env.report
                  program
                  (Module_scope.within
                     member.module_
                     (Typecheck_error.create ~loc (Mode_error error)))
                : Error_sink.Reported.t);
             false)
         ~crossing:(fun _ -> Mode.Crossing.none)
         ~report:(fun error ->
           ignore
             (Program_env.report
                program
                (Module_scope.within member.module_ error)
              : Error_sink.Reported.t))
         ~allocated:(fun _ -> None)
         ~locks:[])
      (init_mode member)
      ~loc:(Toplevel_binding.error_loc member)
      ~why:(why (Typed.Toplevel_ident.to_string member.ident))
  in
  if program.const_toplevels
  then
    List.iter members ~f:(fun member ->
      ignore (const member ~why:(sprintf "%s is a toplevel") : bool));
  let all_functions = List.for_all members ~f:Toplevel_binding.is_function in
  let recursive =
    List.exists members ~f:(fun member ->
      match member.state with
      | In_progress { recursive; _ } -> recursive
      | Unchecked | Done _ -> false)
  in
  (* Like OCaml's [let rec], a recursive non-function is not generalized. *)
  let generalize =
    (all_functions || not recursive)
    && List.for_all members ~f:(fun member ->
      Toplevel_binding.is_function member
      || ((not (Toplevel_binding.is_mut member))
          && Mode.Stage.le (Mode.Var.lower (init_mode member)).stage Const))
    && List.for_all members ~f:(fun member ->
      Toplevel_binding.is_function member
      || const member ~why:(sprintf "%s is generalized"))
  in
  let tys =
    List.map members ~f:(fun member ->
      match member.state with
      | In_progress { ty; _ } -> ty
      | Unchecked | Done _ ->
        raise_s
          [%message
            "finish_scc: member not checked" (member : Toplevel_binding.t)])
  in
  let others_tys = List.map others ~f:(fun (use : Quoted_use.t) -> use.ty) in
  let reopened_tys =
    List.map reopened ~f:(fun (local : Local_uses.Generalized.t) ->
      local.scheme)
  in
  (* What generalizing does to the join variables and layouts, or, if [tys] are
     not generalized, so fixed, its equivalent. Before placing allocations, as
     they may add constraints. *)
  let settle_joins ty =
    if generalize
    then Scheme.generalize_watchers t ~rank:0 [ ty ]
    else Scheme.fix_joins t [ ty ]
  in
  List.iter2_exn members tys ~f:(fun member ty ->
    Type_env.with_viewpoint program.type_env member.module_ (fun () ->
      List.iter (settle_joins ty) ~f:(fun error ->
        ignore
          (Program_env.report
             program
             (Module_scope.within
                member.module_
                (Typecheck_error.unification_error
                   ~loc:(Toplevel_binding.error_loc member)
                   error))
           : Error_sink.Reported.t))));
  List.iter others ~f:(fun (use : Quoted_use.t) ->
    Type_env.with_viewpoint program.type_env use.reporter.module_ (fun () ->
      List.iter (settle_joins use.ty) ~f:(fun error ->
        ignore
          (Program_env.report_use program use error : Error_sink.Reported.t))));
  List.iter reopened ~f:(fun (local : Local_uses.Generalized.t) ->
    let template = Nonempty_list.hd local.templates in
    Type_env.with_viewpoint
      program.type_env
      template.reporter.module_
      (fun () ->
         List.iter (settle_joins local.scheme) ~f:(fun error ->
           ignore
             (Program_env.report_use program template error
              : Error_sink.Reported.t))));
  (* The layouts of what its types reach but it doesn't generalize are decided
     where they are bound. *)
  let except =
    if generalize
    then None
    else
      Some
        (Hash_set.mem
           (Scheme.reachable_ids ~rank:0 (tys @ others_tys @ reopened_tys)))
  in
  (match members with
   | [] -> ()
   | first :: _ ->
     List.iter
       (Var_layout.decide ?except layouts ~rank:0 ~finality:Final)
       ~f:(fun error ->
         ignore
           (Program_env.report
              program
              (Module_scope.within
                 first.module_
                 (Typecheck_error.create
                    ~loc:(Toplevel_binding.error_loc first)
                    (Mode_error error)))
            : Error_sink.Reported.t)));
  (* Ensure reachable non-splice declarations before mutating SCC state. *)
  List.map2_exn members tys ~f:(fun member ty ->
    match member.state with
    | In_progress { index; body = Some body; _ } -> index, (ty, body)
    | In_progress { body = None; _ } | Unchecked | Done _ ->
      raise_s
        [%message
          "finish_scc: member not checked" (member : Toplevel_binding.t)])
  |> List.sort ~compare:(Comparable.lift Int.compare ~f:fst)
  |> List.iter ~f:(fun (_, (ty, body)) ->
    Type_env.ensure_types program.type_env ty;
    Type_env.ensure_expr_types program.type_env body);
  (* Once the join variables are settled, and before generalizing, while the
     result may still be constrained. *)
  let allocations =
    Allocation_sites.place
      ~rank:0
      (List.map2_exn members tys ~f:(fun member ty ->
         match member.state with
         | In_progress { sites; _ } -> sites, ty
         | Unchecked | Done _ ->
           raise_s
             [%message
               "finish_scc: member not checked" (member : Toplevel_binding.t)]))
      ~awaiting:(List.map others ~f:(fun (use : Quoted_use.t) -> use.ty))
  in
  List.iter allocations ~f:(Queue.enqueue program.allocations);
  (* Rewrite any rigid type parameters [['a, ...]] from an enclosing
     [implicit module M ['a, ...]] to fresh [Unbound] variables at
     [Scc_frame.toplevel_rank] so they generalize into ordinary HM polymorphic
     variables across the member's scheme and typed AST. Mode parameters
     [['m : mode]] were already instantiated per-SCC at
     [Scc_frame.toplevel_rank] before checking, so their accumulated mode
     constraints stay intact for [Scheme.generalize] and signature matching. *)
  let rigid_ty_entries =
    List.concat_map members ~f:(fun member ->
      if member.declared
      then []
      else
        List.filter_map
          (Type_env.enclosing_implicit_type_params
             program.type_env
             member.module_)
          ~f:(function
          | Type_env.Implicit_param.Ty (pname, cn, _ty) -> Some (pname, cn)
          | Mode _ -> None))
  in
  let tys, member_bodies =
    if List.is_empty rigid_ty_entries
    then
      ( tys
      , List.map members ~f:(fun member ->
          match member.state with
          | In_progress { body = Some body; _ } -> body
          | In_progress { body = None; _ } | Unchecked | Done _ ->
            raise_s
              [%message
                "finish_scc: member not checked" (member : Toplevel_binding.t)])
      )
    else (
      let cn_to_var = Canonical_name.Table.create () in
      let used_rigid = Canonical_name.Hash_set.create () in
      List.iter rigid_ty_entries ~f:(fun (pname, cn) ->
        if not (Hashtbl.mem cn_to_var cn)
        then (
          let v = Type.TVar (Fresh.var t ~rank:Scc_frame.toplevel_rank) in
          Hashtbl.set cn_to_var ~key:cn ~data:(pname, v)));
      let replace_ty ty =
        Compiled_sig.rewrite_ty_cons
          ~drop_changed_abbrev:true
          t
          ~needs_rewrite:(Hashtbl.mem cn_to_var)
          ~rewrite_con:(fun cn args ->
            match Hashtbl.find cn_to_var cn, args with
            | Some (_, v), [] ->
              Hash_set.add used_rigid cn;
              `Replace v
            | _ -> `Unchanged)
          ty
      in
      let owner = Program_env.owner program in
      let tys = List.map tys ~f:replace_ty in
      let bodies =
        List.map members ~f:(fun member ->
          match member.state with
          | In_progress { args; body = Some body; _ } ->
            List.iter args ~f:(fun arg ->
              Typed.Ident.map_info arg ~owner ~f:(fun info ->
                { info with ty = replace_ty info.ty }));
            Typed.Expr.map_types body ~owner ~f:replace_ty
          | In_progress { body = None; _ } | Unchecked | Done _ ->
            raise_s
              [%message
                "finish_scc: member not checked" (member : Toplevel_binding.t)])
      in
      if not generalize
      then
        Hashtbl.iteri cn_to_var ~f:(fun ~key:cn ~data:(pname, _) ->
          if Hash_set.mem used_rigid cn
          then
            List.iter members ~f:(fun member ->
              ignore
                (Program_env.report
                   program
                   (Module_scope.within
                      member.module_
                      (Typecheck_error.create
                         ~loc:(Toplevel_binding.error_loc member)
                         (Implicit_type_param_not_generalized
                            { name = Toplevel_binding.shown_name member
                            ; param = pname
                            })))
                 : Error_sink.Reported.t)));
      tys, bodies)
  in
  if (not generalize) && not (List.is_empty implicit_mode_vars)
  then (
    let mode_var_names = Int.Table.create () in
    List.iter implicit_mode_vars ~f:(fun (pname, v) ->
      Hashtbl.set mode_var_names ~key:(Mode.Var.id v) ~data:pname);
    let reported_params = String.Hash_set.create () in
    let iter : Nothing.t Type.Iter.t =
      { ty = (fun ~guarded:_ _ -> Ok ())
      ; row = (fun ~guarded:_ _ -> Ok ())
      ; presence = (fun ~guarded:_ _ -> Ok ())
      ; mode =
          (fun mv ->
            Option.iter
              (Hashtbl.find mode_var_names (Mode.Var.id mv))
              ~f:(fun pname ->
                if Hash_set.strict_add reported_params pname
                   |> Hash_set.Ok_or_duplicate.is_ok
                then
                  List.iter members ~f:(fun member ->
                    ignore
                      (Program_env.report
                         program
                         (Module_scope.within
                            member.module_
                            (Typecheck_error.create
                               ~loc:(Toplevel_binding.error_loc member)
                               (Implicit_type_param_not_generalized
                                  { name = Toplevel_binding.shown_name member
                                  ; param = pname
                                  })))
                       : Error_sink.Reported.t)));
            Ok ())
      }
    in
    List.iter tys ~f:(fun ty ->
      match Type.iter_ty iter ty with
      | Ok () -> ()
      | Error _ -> .));
  let awaiting =
    if generalize
    then (
      Scheme.generalize t ~rank:0 (tys @ others_tys @ reopened_tys);
      Frame_recursion.generalized ~frames:program.frames frame_checks;
      match others with
      | [] -> None
      | _ :: _ ->
        let awaiting =
          { Awaiting.schemes =
              List.map2_exn
                members
                tys
                ~f:(fun (member : Toplevel_binding.t) ty ->
                  Typed.Toplevel_ident.name member.ident, ty)
          ; locals =
              List.map reopened ~f:(fun (local : Local_uses.Generalized.t) ->
                ( (Nonempty_list.hd local.templates).reporter.module_
                , local.scheme ))
          ; uses = others
          }
        in
        List.iter others ~f:(fun use ->
          await awaiting (Program_env.toplevel_of_ident program use.awaited));
        Some awaiting)
    else (
      List.iter others ~f:pend;
      List.iter reopened_tys ~f:(Unify.lower_ty ~rank:0);
      None)
  in
  Option.iter failed ~f:(Component.fail component);
  Component.finish component;
  List.iter2_exn members tys ~f:(fun member ty ->
    Type_env.with_viewpoint program.type_env member.module_ (fun () ->
      default_mode_args t ty ~name:(Typed.Toplevel_ident.name member.ident)));
  let finished_members =
    List.map3_exn members tys member_bodies ~f:(fun member ty body ->
      match member.state with
      | In_progress
          { index; args; mode; held; body = Some _; partials; export_c_ints; _ }
        ->
        Program_env.add_info
          program
          (Typed.Toplevel_ident.to_ident member.ident)
          ~ty
          ~level:0;
        let export =
          check_export_signature
            program
            member
            ~args
            ~export_c_ints
            ~ty
            ~failed:(Option.is_some failed)
        in
        let typed =
          { Typed.Toplevel.ident = member.ident
          ; kind = kind member ~args
          ; scheme = ty
          ; body
          ; partials
          ; export
          ; viewpoint = Module_scope.path member.module_
          ; name_loc = member.name_loc
          }
        in
        let rimps =
          if Toplevel_binding.is_specialization member
          then []
          else Scheme.row_implicit_vars ty
        in
        Toplevel_binding.set_row_implicits member rimps;
        Toplevel_binding.set_state
          member
          (Done
             { entry =
                 Env.Entry.toplevel
                   ~defining:false
                   ~ident:member.ident
                   ~scheme:ty
                   ~mode
                   ~held
             ; typed
             ; component
             ; runtime_only
             ; awaiting
             });
        index, (member, typed)
      | In_progress { body = None; _ } | Unchecked | Done _ ->
        raise_s
          [%message
            "finish_scc: member not checked" (member : Toplevel_binding.t)])
    |> List.sort ~compare:(Comparable.lift Int.compare ~f:fst)
    |> List.filter_map ~f:(fun (_, (member, typed)) ->
      if Toplevel_binding.has_implicit_params member
         || Toplevel_binding.has_row_implicits member
      then (
        Queue.enqueue program.implicit_templates typed;
        None)
      else Some typed)
  in
  (* Once its members are [Done], before it is emitted. *)
  List.iter deferred_instances ~f:(fun fill -> fill ());
  if not (List.is_empty finished_members)
  then (
    let scc = { Typed.Scc.members = finished_members } in
    Queue.enqueue program.sccs (scc, allocations);
    Interpreter.add_scc program.interpreter scc ~allocations)
;;
