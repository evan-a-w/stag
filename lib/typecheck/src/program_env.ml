open! Import

module Report = struct
  type t =
    { error : Typecheck_error.t
    ; component : Component.t option
    (** Of the code it is in, if its checking may be abandoned. *)
    ; once : string option
    (** Only the first error reported with this key is shown. *)
    ; fallback : bool (** Shown only if no other error of [component] is. *)
    ; seq : int (** [reported] once it was. *)
    ; toplevel : Typed.Ident.t option
    (** The innermost toplevel being checked when it was. *)
    }
end

type t =
  { type_env : Type_env.t
  ; toplevels : Toplevel_binding.t Lazy.t String.Table.t
  ; stamps : Stamp_counter.t
  ; interpreter : Interpreter.t
  ; mutable ident_info : Typed.Ident_info.t Typed.Ident.Map.t
  ; sccs : (Typed.Scc.t * Typed.Allocation.t list) Queue.t
  ; declaration_splices : Typed.Expr.t Queue.t
  ; unfinished : Type.ty Stack.t
  ; mutable reports : Report.t list
  ; mutable warnings : Report.t list
  ; mutable reported : int
  ; mutable syntax_errors : bool
  ; splice_starts : int Stack.t
  ; mutable_idents : Typed.Ident.Hash_set.t
  ; modes : Mode.Id_source.t
  ; const_toplevels : bool
  ; compile_time_c_calls : Compile_time_c_calls.t
  ; parameter_modes : Mode.Var.t Int.Table.t
  ; checking : Scc_frame.t Stack.t
  ; allocations : Typed.Allocation.t Queue.t
  ; mutable allocation_ids : int
  ; exports : Loc.t String.Table.t
  ; externals : Loc.t String.Table.t
  ; units : String.Hash_set.t
  ; imported : Typed.Ident.Hash_set.t
  ; imported_entries : Env.Entry.t Typed.Ident.Table.t
  ; added :
      (Typed.Ident_info.t Typed.Ident.Map.t * Typecheck_error.t list) Queue.t
  ; mutable import : string -> bool
  ; mutable within : Typed.Ident.t list
  ; uses_of : Typed.Ident.Hash_set.t Typed.Ident.Table.t
  ; imported_errors : Typecheck_error.t list Typed.Ident.Table.t
  ; imported_uses : Typed.Ident.t list Typed.Ident.Table.t
  ; mutable reported_imports : Typed.Ident.Set.t
  }

let allocation_id t =
  t.allocation_ids <- t.allocation_ids + 1;
  Typed.Allocation.Id.of_int t.allocation_ids
;;

let report ?component ?once ?(fallback = false) t error =
  t.reported <- t.reported + 1;
  t.reports
  <- { Report.error
     ; component
     ; once
     ; fallback
     ; seq = t.reported
     ; toplevel = List.hd t.within
     }
     :: t.reports
;;

let retract t ~since ~f =
  let recent, older =
    List.split_while t.reports ~f:(fun { Report.seq; _ } -> seq > since)
  in
  t.reports
  <- List.filter recent ~f:(fun { Report.error; _ } -> not (f error)) @ older
;;

let report_by ?fallback t (reporter : Reporter.t) ?once error =
  let component = reporter.component in
  if Typecheck_error.is_already_reported error
  then report ?fallback t error ~component
  else report ?fallback t ?once ~component (Reporter.wrap_error reporter error)
;;

let report_use t (use : Quoted_use.t) error =
  let error = Quoted_use.error use error in
  report_by
    ~fallback:use.reporter.expansion
    t
    use.reporter
    ~once:
      (Sexp.to_string
         [%sexp
           (use.loc : Loc.t)
           , (Typecheck_error.message (Reporter.wrap_error use.reporter error)
              : string)])
    error;
  Component.fail use.reporter.component
;;

let warn t (reporter : Reporter.t) ?once warning =
  t.warnings
  <- { Report.error = Reporter.wrap_error reporter warning
     ; component = Some reporter.component
     ; once
     ; fallback = false
     ; seq = 0
     ; toplevel = None
     }
     :: t.warnings
;;

let shown reports =
  let reports =
    List.rev reports
    |> List.filter ~f:(fun { Report.component; _ } ->
      not (Option.exists component ~f:Component.is_abandoned))
  in
  let explained =
    List.filter_map reports ~f:(fun { Report.error; component; fallback; _ } ->
      if fallback || Typecheck_error.is_already_reported error
      then None
      else component)
  in
  let shown = String.Hash_set.create () in
  reports
  |> List.filter ~f:(fun { Report.error; component; once; fallback; _ } ->
    (not (Typecheck_error.is_already_reported error))
    && ((not fallback)
        || Option.for_all component ~f:(fun component ->
          not (List.exists explained ~f:(Component.same component))))
    && Option.for_all once ~f:(fun key ->
      Hash_set.strict_add shown key |> Hash_set.Ok_or_duplicate.is_ok))
  |> List.rev
;;

let errors_of reports =
  List.map (shown reports) ~f:(fun { Report.error; _ } -> error)
;;

let errors t = errors_of t.reports

let attributed_errors t =
  List.map (shown t.reports) ~f:(fun { Report.error; toplevel; _ } ->
    error, toplevel)
;;

let within t ident ~f =
  t.within <- ident :: t.within;
  Exn.protect ~f ~finally:(fun () -> t.within <- List.tl_exn t.within)
;;

let record_use t (used : Typed.Ident.t) =
  match t.within with
  | [] -> ()
  | user :: _ ->
    Hash_set.add
      (Hashtbl.find_or_add t.uses_of user ~default:Typed.Ident.Hash_set.create)
      used
;;

let uses t =
  Hashtbl.to_alist t.uses_of
  |> List.map ~f:(fun (user, used) -> user, Hash_set.to_list used)
;;

let merge_infos infos added =
  Map.merge_skewed infos added ~combine:(fun ~key:_ _ info -> info)
;;

let isolated t ~f =
  let reports = t.reports
  and warnings = t.warnings
  and ident_info = t.ident_info
  and since = t.reported
  and added = Queue.length t.added
  and reported_imports = t.reported_imports in
  Exn.protect
    ~f:(fun () ->
      let result = f () in
      ( result
      , errors_of
          (List.take_while t.reports ~f:(fun { Report.seq; _ } -> seq > since))
      ))
    ~finally:(fun () ->
      t.reports <- reports;
      t.warnings <- warnings;
      t.ident_info <- ident_info;
      t.reported_imports <- reported_imports;
      Queue.iteri t.added ~f:(fun index (ident_info, errors) ->
        if index >= added
        then (
          t.ident_info <- merge_infos t.ident_info ident_info;
          List.iter errors ~f:(report t))))
;;

let warnings t = errors_of t.warnings
let fresh_ident t name = Typed.Ident.fresh t.stamps name

let find_toplevel t name =
  (match Hashtbl.find t.toplevels name with
   | Some _ as found -> found
   | None -> if t.import name then Hashtbl.find t.toplevels name else None)
  |> Option.map ~f:force
;;

let toplevel t name =
  match find_toplevel t name with
  | Some toplevel -> toplevel
  | None -> raise_s [%message "Program_env.toplevel: not found" (name : string)]
;;

let add_info t ident ~ty ~level =
  let info = { Typed.Ident_info.ty; level } in
  t.ident_info <- Map.add_exn t.ident_info ~key:ident ~data:info;
  Interpreter.add_ident_info t.interpreter ~ident ~info
;;

let bind t (binder : Source.Binder.t) ty ~level =
  let ident =
    match binder with
    | Name name -> fresh_ident t name.txt
    | Ident ident -> ident
  in
  add_info t ident ~ty ~level;
  Stack.push t.unfinished ty;
  ident
;;

let embedded t ident =
  Interpreter.global_info t.interpreter ~ident
  |> Option.map ~f:(fun info ->
    t.ident_info <- Map.set t.ident_info ~key:ident ~data:info;
    info)
;;

let is_mutable t ident = Hash_set.mem t.mutable_idents ident

exception Uses_unfinished

let at_compile_time (program : t) f ~loc ~error =
  let reflection_failed = ref None in
  let reflect name =
    let reflected =
      let%bind.Result decl = Type_env.reflect program.type_env name in
      let decl_type_name = Prelude_path.canonical "Stag.Type.Decl.t" in
      let%map.Result decl_type =
        Type_env.record_type program.type_env decl_type_name
      in
      Type_env.ensure_decl program.type_env decl_type_name;
      { Reflected_decl.Reflection.decl; decl_type }
    in
    Result.map_error reflected ~f:(fun reflection_error ->
      reflection_failed := Some reflection_error;
      Error.of_string "Reflection failed")
  in
  match Timings.record Compile_time (fun () -> f ~reflect) with
  | Ok _ as ok -> ok
  | Error runtime_error ->
    (match !reflection_failed, Runtime_error.of_error runtime_error with
     | Some reflection_error, _ -> Error reflection_error
     | None, Some { kind = Reached_error; loc = _ } ->
       Error Typecheck_error.already_reported
     | None, (Some { kind = Message _ | Raised _ | Exited _; loc = _ } | None)
       -> Error (error runtime_error))
  | exception Uses_unfinished -> raise Uses_unfinished
  | exception exn ->
    Error
      (Typecheck_error.create
         ~loc
         (Internal_error
            (Error.tag_s
               (Error.of_exn exn)
               ~tag:[%message "Evaluating at compile time raised"])))
;;

let create
  ?(first_allocation_id = 0)
  ~type_env
  ~stamps
  ~modes
  ~const_toplevels
  ~compile_time_c_calls
  interpreter
  =
  let rec t =
    lazy
      { type_env = type_env t
      ; toplevels = String.Table.create ()
      ; stamps
      ; interpreter
      ; ident_info = Typed.Ident.Map.empty
      ; sccs = Queue.create ()
      ; declaration_splices = Queue.create ()
      ; allocations = Queue.create ()
      ; allocation_ids = first_allocation_id
      ; exports = String.Table.create ()
      ; externals = String.Table.create ()
      ; unfinished = Stack.create ()
      ; reports = []
      ; warnings = []
      ; reported = 0
      ; syntax_errors = false
      ; splice_starts = Stack.create ()
      ; mutable_idents = Typed.Ident.Hash_set.create ()
      ; modes
      ; const_toplevels
      ; compile_time_c_calls
      ; parameter_modes = Int.Table.create ()
      ; checking = Stack.create ()
      ; units = String.Hash_set.create ()
      ; imported = Typed.Ident.Hash_set.create ()
      ; imported_entries = Typed.Ident.Table.create ()
      ; added = Queue.create ()
      ; import = (fun _ -> false)
      ; within = []
      ; uses_of = Typed.Ident.Table.create ()
      ; imported_errors = Typed.Ident.Table.create ()
      ; imported_uses = Typed.Ident.Table.create ()
      ; reported_imports = Typed.Ident.Set.empty
      }
  in
  Lazy.force t
;;

let mark_syntax_errors t = t.syntax_errors <- true

let set_import t import =
  t.import <- import;
  Type_env.set_import t.type_env import
;;

let add_unit
  t
  ~name
  ~toplevels
  ~types
  ~type_decls
  ~ident_info
  ~sccs
  ~mutable_idents
  ~errors
  ~uses
  =
  Hash_set.add t.units name;
  Type_env.add_slice t.type_env types;
  List.iter type_decls ~f:(fun (name, decl) ->
    Interpreter.add_type_decl t.interpreter ~name ~decl);
  List.iter toplevels ~f:(fun (name, (toplevel : Toplevel_binding.t)) ->
    Hash_set.add t.imported toplevel.ident;
    Hashtbl.set t.toplevels ~key:name ~data:(Lazy.from_val toplevel));
  List.iter mutable_idents ~f:(Hash_set.add t.mutable_idents);
  Map.iteri ident_info ~f:(fun ~key:ident ~data:info ->
    Interpreter.add_ident_info t.interpreter ~ident ~info);
  t.ident_info <- merge_infos t.ident_info ident_info;
  let unattributed =
    List.filter_map errors ~f:(fun (error, toplevel) ->
      match toplevel with
      | None -> Some error
      | Some toplevel ->
        Hashtbl.add_multi t.imported_errors ~key:toplevel ~data:error;
        None)
  in
  List.iter uses ~f:(fun (user, used) ->
    Hashtbl.set t.imported_uses ~key:user ~data:used);
  Queue.enqueue t.added (ident_info, unattributed);
  List.iter sccs ~f:(fun ((scc, allocations) as entry) ->
    Queue.enqueue t.sccs entry;
    List.iter allocations ~f:(Queue.enqueue t.allocations);
    Interpreter.add_scc t.interpreter scc ~allocations);
  List.iter unattributed ~f:(report t)
;;

(* The errors of checking [ident], and what it used, reported at its first use. *)
let rec report_imported t ident =
  if not (Set.mem t.reported_imports ident)
  then (
    t.reported_imports <- Set.add t.reported_imports ident;
    List.iter
      (List.rev (Hashtbl.find_multi t.imported_errors ident))
      ~f:(report t);
    List.iter
      (Hashtbl.find t.imported_uses ident |> Option.value ~default:[])
      ~f:(report_imported t))
;;

let imported_entry t (toplevel : Toplevel_binding.t) (entry : Env.Entry.t) =
  if not (Hash_set.mem t.imported toplevel.ident)
  then entry
  else (
    report_imported t toplevel.ident;
    Hashtbl.find_or_add t.imported_entries toplevel.ident ~default:(fun () ->
      { entry with
        mode = Mode_rules.Binding.snapshot t.modes entry.mode
      ; held = Option.map entry.held ~f:(Mode_rules.Binding.snapshot t.modes)
      }))
;;
