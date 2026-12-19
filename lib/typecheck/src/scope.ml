open! Import

module Param = struct
  type t =
    { ty : Type.ty
    ; mode : Mode.Var.t
    }
end

module Local_implicit_fun = struct
  type t =
    { stamp : int
    ; name : string
    ; level : Env.Level.t
    ; nonrec_ : bool
    ; implicit_params : Syntax.Implicit_param.t list
    ; args : (Source.Binder.t * Syntax.Annot.t) list
    ; annot : Syntax.Type_expr.t option
    ; mode_annot : Syntax.Mode_expr.t option
    ; whole_annot : bool
    ; body : Source.Expr.t
    ; loc : Loc.t
    ; scheme : Type.ty
    ; def_locals : Env.t
    ; def_local_modules : Local_module.t String.Map.t
    ; def_local_modules_by_path : Local_module.t Module_path.Map.t
    ; def_local_implicits : Implicit_resolve.Local_implicit.t list list
    ; def_row_args : (Canonical_name.t * Implicit_resolve.Resolved.t) Int.Map.t
    ; def_local_implicit_funs : t String.Map.t
    ; def_module : Module_scope.t
    ; def_functor_body_binding : string
    ; def_functor_body_sites : (Syntax.Expr.t -> int list option) option
    ; def_instance_params : Instance_param.t list
    }
end

module Implicit_choices = struct
  type t =
    { template : Canonical_name.t
    ; replay : bool
    }
end

module Coroutine_ctx = struct
  type t =
    { id : Coroutine_id.t
    ; arg_ty : Type.ty
    ; arg_mode : Mode.Var.t
    ; yield_ty : Type.ty
    ; yield_mode : Mode.Var.t
    ; ret_ty : Type.ty
    ; ret_mode : Mode.Var.t
    ; unboxed_closure : bool
    }
end

module Yield_target = struct
  type t =
    | Outside
    | Coroutine of Coroutine_ctx.t
    | Behind_function of Loc.t
    | Behind_region of Typecheck_error.Region_kind.t * Loc.t

  let enter_function t ~loc =
    match t with
    | Outside -> Outside
    | Coroutine _ | Behind_region _ -> Behind_function loc
    | Behind_function _ -> t
  ;;

  let enter_region t region ~loc =
    match t with
    | Coroutine _ -> Behind_region (region, loc)
    | Outside | Behind_function _ | Behind_region _ -> t
  ;;
end

module Local_spec_key = struct
  module T = struct
    type t =
      { id : int
      ; args :
          [ `Exact of Implicit_resolve.Resolved.Key.t
          | `Evidence of Local_module.Evidence_site.t
          ]
            list
      ; row_keys : Type_key.row list
      ; row_args :
          (int * string * Canonical_name.t * Implicit_resolve.Resolved.Key.t)
            list
      }
    [@@deriving compare, equal, hash, sexp_of]
  end

  include T
  include Hashable.Make_plain (T)
end

module Inline_call = struct
  module Slot = struct
    type t =
      { index : int
      ; demand : int option
      }
  end

  module Component = struct
    type t =
      { work : (unit -> unit) Queue.t
      ; finish : (unit -> unit) Queue.t
      ; mutable pending : int
      }

    let create () =
      { work = Queue.create (); finish = Queue.create (); pending = 1 }
    ;;

    let propagate t f = Queue.enqueue t.work f
    let on_finish t f = Queue.enqueue t.finish f

    let release t =
      t.pending <- t.pending - 1;
      if t.pending = 0
      then (
        (* Propagate each demand once per member before freezing any argument
           list, including those of callers already checked. *)
        while not (Queue.is_empty t.work) do
          (Queue.dequeue_exn t.work) ()
        done;
        Queue.iter t.finish ~f:(fun finish -> finish ()))
    ;;

    let defer t f =
      t.pending <- t.pending + 1;
      fun x ->
        f x;
        release t
    ;;
  end

  type t =
    { modules : Local_module.t list
    ; forward : (Slot.t -> unit) -> unit
    ; call : (Slot.t list -> Env.Entry.t -> Typed.Expr.t) -> Typed.Expr.t
    }
end

type t =
  { program : Program_env.t
  ; level : Env.Level.t
  ; rank : Type.Rank.t
  ; locals : Env.t
  ; local_modules : Local_module.t String.Map.t
  ; local_modules_by_path : Local_module.t Module_path.Map.t
  ; local_implicits : Implicit_resolve.Local_implicit.t list list
  ; row_args : (Canonical_name.t * Implicit_resolve.Resolved.t) Int.Map.t
  ; local_implicit_funs : Local_implicit_fun.t String.Map.t
  ; local_spec_memo : Inline_call.t Local_spec_key.Table.t
  ; evidence_component : Inline_call.Component.t option
  ; local_struct : Local_module.t option
  ; expanding_functors : Module_path.Set.t
  ; implicit_instance : Type_env.Implicit_instance.t option
  ; quote : quote option
  ; module_ : Module_scope.t
  ; scc : Scc_frame.t
  ; annotation_vars : Type_env.Annotation_vars.t
  ; in_expect_test : bool
  ; in_generic_implicit_body : bool
  ; in_functor_specialization : bool
  ; instance_params : Instance_param.t list
  ; generated : Generated.t option
  ; syntax_splice : Syntax_splice.t option
  ; macro_depth : int
  ; locks : Env.Lock.t list
  ; params : Param.t list
  ; allocations : Allocation_sites.t option
  ; owner : Allocation_sites.Frame.t option
  ; uses : Local_uses.t
  ; pending_splices : Pending_splices.t
  ; pending_implicits : Pending_implicits.t
  ; functor_body_binding : string
  ; functor_body_sites : (Syntax.Expr.t -> int list option) option
  ; functor_body_site : int list option
  ; implicit_choices : Implicit_choices.t option
  ; expansion : bool
  ; warnings : Warning.Settings.t
  ; yield_target : Yield_target.t
  ; chosen_into : Chosen_modules.t list
  ; check_modes : bool
  }

and quote =
  { id : int
  ; context : Type.row
  ; outside : t
  ; mode : Mode.Var.t
  }

let quote_id t = Option.map t.quote ~f:(fun quote -> quote.id)

let rec register_local_module_by_path map (lm : Local_module.t) =
  let map = Map.set map ~key:lm.path ~data:lm in
  Map.fold lm.submodules ~init:map ~f:(fun ~key:_ ~data:sub acc ->
    register_local_module_by_path acc sub)
;;

let add_local_module t name (lm : Local_module.t) =
  { t with
    local_modules = Map.set t.local_modules ~key:name ~data:lm
  ; local_modules_by_path =
      register_local_module_by_path t.local_modules_by_path lm
  }
;;

let find_local_module t name = Map.find t.local_modules name

let push_local_implicits t entries =
  if List.is_empty entries
  then t
  else { t with local_implicits = entries :: t.local_implicits }
;;

let find_local_implicit_by_name t name =
  List.find_map t.local_implicits ~f:(fun level ->
    List.find level ~f:(fun (l : Implicit_resolve.Local_implicit.t) ->
      String.equal l.name name))
;;

let add_local_implicit_fun t (lif : Local_implicit_fun.t) =
  { t with
    local_implicit_funs = Map.set t.local_implicit_funs ~key:lif.name ~data:lif
  }
;;

let find_local_implicit_fun t name =
  match Map.find t.local_implicit_funs name with
  | None -> None
  | Some lif ->
    (match Env.lookup t.locals name ~level:t.level with
     | Forgotten -> None
     | Bound entry ->
       let ident = Typed.Binder.ident entry.binder in
       if entry.level >= lif.level && ident.stamp > lif.stamp
       then None
       else Some lif
     | Unbound -> Some lif)
;;

let add_pending_implicit t p = Pending_implicits.add t.pending_implicits p

let add_pending_check t check =
  Pending_implicits.add_check t.pending_implicits check
;;

let settle_pending ?bubble_to ?escaping_tys t =
  let rec loop () =
    Pending_splices.settle t.pending_splices;
    match Pending_implicits.dequeue t.pending_implicits with
    | None ->
      (match bubble_to with
       | Some outer ->
         Pending_implicits.forward
           t.pending_implicits
           ~outer:outer.pending_implicits
       | None -> Pending_implicits.run_checks t.pending_implicits)
    | Some p ->
      (match bubble_to, p.defer_to_rank () with
       | Some outer, Some r when r <= outer.rank ->
         (* Settled outside the [let], it may still determine its targets' inner
            variables (as [Fn_mut]'s [ret] from its [t]): they are not
            generalized at the [let], which has no constraint to quantify. *)
         List.iter (p.targets ()) ~f:(Unify.lower_ty ~rank:outer.rank);
         Pending_implicits.add outer.pending_implicits p
       | _ -> p.settle ~escaping_tys);
      loop ()
  in
  loop ()
;;

let find_local_module_by_path t (path : Module_path.t) : Local_module.t option =
  match Map.find t.local_modules_by_path path with
  | Some _ as found -> found
  | None ->
    let rec match_lm (lm : Local_module.t) =
      match Module_path.chop_prefix path ~prefix:lm.path with
      | Some segs ->
        let seg_names =
          List.fold_right segs ~init:(Some []) ~f:(fun seg acc ->
            match seg, acc with
            | Module_path.Segment.Name s, Some rest -> Some (s :: rest)
            | _ -> None)
        in
        Option.bind seg_names ~f:(Local_module.find_submodule lm)
      | None -> List.find_map (Map.data lm.submodules) ~f:match_lm
    in
    (match Option.bind t.local_struct ~f:match_lm with
     | Some _ as found -> found
     | None -> List.find_map (Map.data t.local_modules_by_path) ~f:match_lm)
;;

let rec local_module_handle (lm : Local_module.t)
  : Type_env.Local_lookup.Module.t
  =
  { path = lm.path
  ; real_scope = lm.real_scope
  ; find_submodule =
      (fun name ->
        Local_module.find_submodule lm [ name ]
        |> Option.map ~f:local_module_handle)
  ; find_type = (fun name -> Local_module.find_type lm [ name ])
  }
;;

let path_names (path : Syntax.Decl_path.t) : string list option =
  match path with
  | Path segments -> Syntax.Path.names segments
  | Root _ | Resolved _ | Resolved_module _ -> None
;;

let local_lookup t : Type_env.Local_lookup.t =
  if Map.is_empty t.local_modules
     && Map.is_empty t.local_modules_by_path
     && Option.is_none t.local_struct
     && Option.is_none t.implicit_instance
  then Type_env.Local_lookup.empty
  else
    { find_type =
        (fun path ->
          match path_names path with
          | Some [ name ] ->
            (match
               Option.bind t.local_struct ~f:(fun lm -> Map.find lm.types name)
             with
             | Some cn -> Found cn
             | None -> Not_found)
          | Some (first :: (_ :: _ as rest)) ->
            (match Map.find t.local_modules first with
             | Some lm ->
               (match Local_module.find_type lm rest with
                | Some cn -> Found cn
                | None -> Shadowed)
             | None -> Not_found)
          | _ -> Not_found)
    ; find_module =
        (fun path ->
          match path with
          | Resolved_module mp ->
            (match find_local_module_by_path t mp with
             | Some m -> Found (local_module_handle m)
             | None -> Not_found)
          | _ ->
            (match path_names path with
             | Some (first :: rest) ->
               (match
                  Option.bind t.local_struct ~f:(fun lm ->
                    Local_module.find_submodule lm [ first ])
                with
                | Some sub ->
                  (match Local_module.find_submodule sub rest with
                   | Some m -> Found (local_module_handle m)
                   | None -> Shadowed)
                | None ->
                  (match Map.find t.local_modules first with
                   | Some lm ->
                     (match Local_module.find_submodule lm rest with
                      | Some m -> Found (local_module_handle m)
                      | None -> Shadowed)
                   | None -> Not_found))
             | _ -> Not_found))
    ; find_module_type =
        (fun path ->
          match path_names path with
          | Some [ name ] ->
            (match
               Option.bind t.local_struct ~f:(fun lm ->
                 Map.find lm.module_types name)
             with
             | Some mt -> Found mt
             | None -> Not_found)
          | Some (first :: (_ :: _ as rest)) ->
            (match Map.find t.local_modules first with
             | Some lm ->
               let found =
                 match List.rev rest with
                 | [] -> None
                 | mt_name :: rev_mods ->
                   Option.bind
                     (Local_module.find_submodule lm (List.rev rev_mods))
                     ~f:(fun sub ->
                       match Map.find sub.module_types mt_name with
                       | Some _ as mt -> mt
                       | None ->
                         Option.bind sub.real_scope ~f:(fun static_mod ->
                           let cn =
                             Module_scope.canonical_name static_mod mt_name
                           in
                           Program_env.find_compiled_module_type t.program cn))
               in
               (match found with
                | Some mt -> Found mt
                | None -> Shadowed)
             | None -> Not_found)
          | _ -> Not_found)
    ; implicit_instance = t.implicit_instance
    }
;;

let entry
  ?(defining = false)
  ?(held : Binding.t option)
  ?shape
  t
  ~ident
  ~scheme
  ~(mode : Binding.t)
  =
  (* A definition's own entry, seen by its body, is not its binding: the
     binder's mode is that of the entry after it. *)
  if not defining then Program_env.set_mode t.program ident (mode :> Mode.Var.t);
  { Env.Entry.scheme
  ; level = t.level
  ; quote_id = quote_id t
  ; mode
  ; held
  ; shape
  ; locks = t.locks
  ; binder = Local ident
  ; defining
  ; evidence = None
  ; sealed = false
  }
;;

module Bounds = struct
  type t =
    | Snapshot
    | Live
end

let known_stage t ~(bounds : Bounds.t) =
  let raised = Int.Table.create () in
  let iter : Nothing.t Type.Iter.t =
    { ty = (fun ~guarded:_ _ -> Ok ())
    ; row = (fun ~guarded:_ _ -> Ok ())
    ; presence = (fun ~guarded:_ _ -> Ok ())
    ; mode =
        (fun var ->
          Hashtbl.set raised ~key:(Mode.Var.id var) ~data:var;
          Ok ())
    }
  in
  List.iter
    (List.map t.params ~f:(fun param -> param.ty)
     @ Stack.to_list t.program.unfinished)
    ~f:(fun ty ->
      match Type.iter_ty iter ty with
      | Ok () -> ()
      | Error _ -> .);
  List.iter t.params ~f:(fun { ty = _; mode } ->
    Hashtbl.set raised ~key:(Mode.Var.id mode) ~data:mode);
  let rec walk_quotes quote =
    match quote with
    | None -> ()
    | Some { context; outside; _ } ->
      (match Type.iter_row iter context with
       | Ok () -> ()
       | Error _ -> .);
      walk_quotes outside.quote
  in
  walk_quotes t.quote;
  let upper var = (Mode.Var.upper var).stage in
  let find id =
    match Hashtbl.find raised id with
    | Some _ as var -> var
    | None -> Hashtbl.find t.program.parameter_modes id
  in
  let raised =
    match bounds with
    | Snapshot ->
      let uppers = Hashtbl.map t.program.parameter_modes ~f:upper in
      Hashtbl.iteri raised ~f:(fun ~key ~data ->
        Hashtbl.set uppers ~key ~data:(upper data));
      Hashtbl.find uppers
    | Live -> fun id -> Option.map (find id) ~f:upper
  in
  fun mode -> Mode.Var.lower_assuming mode Stage ~raised
;;

let enter_closure ids t mode =
  { t with
    locks = { Env.Lock.id = Fresh.id ids; kind = Closure mode } :: t.locks
  }
;;

let mode_crossing t ty =
  Type_env.mode_crossing ~viewpoint:t.module_ t.program.type_env ty
;;

let embeddable t ty mode ~known_stage ~(finality : Var_layout.Finality.t) =
  let layout : [ `Pointer_free | `Has_pointers | `Unknown ] =
    match Type_env.layout_of ~viewpoint:t.module_ t.program.type_env ty with
    | Pointer_free -> `Pointer_free
    | Has_pointers -> `Has_pointers
    | Depends layouts ->
      if List.exists layouts ~f:Mode.Layout.has_pointers
      then `Has_pointers
      else if List.exists layouts ~f:Mode.Layout.is_unknown
      then (
        match finality with
        | Final -> `Has_pointers
        | Provisional -> `Unknown)
      else `Pointer_free
  in
  match layout with
  | `Pointer_free -> `Yes
  | `Unknown -> `Wait
  | `Has_pointers ->
    if not (Mode.Stage.le (known_stage mode) Portable)
    then `No
    else if List.is_empty (Mode.Var.waits_on mode Stage)
    then `Yes
    else (
      match finality with
      | Final -> `No
      | Provisional -> `Wait)
;;

let fresh_ty ids t = Type.TVar (Fresh.var ids ~rank:t.rank)

let compile_time_outside t =
  { t with
    level = t.level - 1
  ; yield_target = Outside
  ; in_generic_implicit_body = false
  ; annotation_vars =
      Type_env.Annotation_vars.create
        t.program.type_env
        ~module_:t.module_
        ~rank:t.rank
  ; pending_splices = Pending_splices.create ()
  ; pending_implicits = Pending_implicits.create ()
  }
;;

let join_ty ids t = Type.TVar (Unify.join_var ids ~rank:t.rank)
let fresh_row ids t = Type.RVar (Fresh.var ids ~rank:t.rank)
let fresh_presence ids t = Type.PVar (Fresh.var ids ~rank:t.rank)
let instantiate ?at ids t = Scheme.instantiate ?at ids ~rank:t.rank
let splices t = Option.is_none t.quote && t.level >= 0

let reporter t =
  { Reporter.component = t.scc.component
  ; module_ = t.module_
  ; syntax_splice = t.syntax_splice
  ; generated = t.generated
  ; expansion = t.expansion
  }
;;

let report ?once t (error : Typecheck_error.t) =
  Program_env.report_by t.program (reporter t) ?once error
;;

let warning t name (warning : Typecheck_error.t) =
  let once = Once_key.Warning (Once_key.Error_key.of_error warning) in
  match Warning.Settings.level t.warnings name with
  | Off -> ()
  | (Warn | Error) when t.program.muted ->
    (* An instance's code: its functor's body warns, and an instance can warn
       where the body doesn't (two parameters given one exception). *)
    ()
  | Warn -> Program_env.warn t.program (reporter t) ~once warning
  | Error -> ignore (report t ~once warning : Error_sink.Reported.t)
;;

let mode_holds t ~loc = function
  | Ok () -> true
  | Error _ when not t.check_modes -> true
  | Error error ->
    let once : Once_key.t =
      match error with
      | Mode.Error.Mismatch { upper_because; _ } -> Mode_mismatch upper_because
      | Has_pointers { bound; _ } -> Mode_has_pointers bound.reason
      | Unequal _ | Exceeds _ -> Mode_error error
    in
    ignore
      (report t ~once (Typecheck_error.create ~loc (Mode_error error))
       : Error_sink.Reported.t);
    false
;;

let modes t =
  Mode_rules.Ctx.create
    ~modes:t.program.modes
    ~rank:t.rank
    ~holds:(mode_holds t)
    ~crossing:(mode_crossing t)
    ~report:(fun error ->
      if t.check_modes then ignore (report t error : Error_sink.Reported.t))
    ~allocated:
      (match t.allocations, t.quote with
       | Some sites, None when t.level = 0 ->
         fun site -> Some (Allocation_sites.add sites site ~frame:t.owner)
       | _ -> fun _ -> None)
    ~locks:t.locks
;;

let arrow_mode t = Mode_rules.arrow_mode (modes t)

let mode_var t name ~loc =
  match Type_env.Annotation_vars.mode t.annotation_vars name ~loc with
  | Ok var -> var
  | Error error ->
    ignore (report t error : Error_sink.Reported.t);
    Mode_rules.arrow_mode (modes t)
;;

let unifies ids t ~ty1 ~ty2 ~loc =
  Type_env.with_viewpoint t.program.type_env t.module_ (fun () ->
    match Unify.unify_ty ids ~ty1 ~ty2 with
    | Ok () -> true
    | Error error ->
      ignore
        (report t (Typecheck_error.unification_error ~loc error)
         : Error_sink.Reported.t);
      false)
;;

let subtypes ?viewpoint ids t ~lower ~upper ~loc =
  Type_env.with_viewpoint
    t.program.type_env
    (Option.value viewpoint ~default:t.module_)
    (fun () ->
       match Unify.sub_ty ids ~lower ~upper with
       | Ok () -> true
       | Error error ->
         ignore
           (report t (Typecheck_error.unification_error ~loc error)
            : Error_sink.Reported.t);
         false)
;;

let elaborate_resolved ?(allow_implicit = false) t annot =
  Type_env.with_viewpoint t.program.type_env t.module_ (fun () ->
    Type_env.elaborate
      ~local_lookup:(local_lookup t)
      ~allow_implicit
      t.program.type_env
      t.module_
      t.annotation_vars
      annot
      ~splices:(splices t))
;;
