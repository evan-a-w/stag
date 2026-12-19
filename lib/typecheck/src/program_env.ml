open! Import

module Embedded = struct
  type t =
    { ty : Type.ty
    ; mode : Mode.Const.t
    }
end

module Report = struct
  type t =
    { error : Typecheck_error.t
    ; explanation : Error_sink.Reported.t option
    (** Not shown, as reported by what this witnesses. *)
    ; component : Component.t option
    (** Of the code it is in, if its checking may be abandoned. *)
    ; once : Once_key.t option
    (** Only the first error reported with this key is shown. *)
    ; fallback : bool (** Shown only if no other error of [component] is. *)
    ; declaration : bool (** Kept by [isolated]. *)
    }
end

module Run_check = struct
  type t =
    { parameter_modes : Int.Hash_set.t
    ; snapshots : Mode.Var.t Int.Table.t
    (** Of the outer mode variables used, by their ids, see [outer_mode]. *)
    ; first_id : int (** Of the mode variables the check makes. *)
    ; snapshotting : bool
    (** The program was checked when the check began: see [outer_mode]. *)
    ; id : unit -> Type.Id.t
    ; added : Typed.Ident.Hash_set.t
    (** The binders it adds, forgotten after it (as [mutable_idents]). *)
    ; owner : Typed.Ident.Owner.t
    }
end

module Muted = struct
  type t =
    { error : Typecheck_error.t
    ; explained : bool
    }
end

module Compiled_seal = struct
  type t =
    { uninstantiated : Compiled_sig.t
    ; instantiated : Compiled_sig.t
    ; errors : Typecheck_error.t Queue.t
    ; module_types : Canonical_name.t list
    }

  let report_errors t ~report =
    while not (Queue.is_empty t.errors) do
      ignore (report (Queue.dequeue_exn t.errors) : Error_sink.Reported.t)
    done
  ;;
end

module Sinks = struct
  type t =
    { reports : Report.t Error_sink.t
    ; muted : Muted.t Error_sink.t (* Of instances' code. *)
    ; mutable noted : (Loc.t * Component.t option * Error_sink.Reported.t) list
    (* Witnesses that stood in for errors other than by a report. *)
    }
end

module Implicit_spec_key = struct
  module T = struct
    type t =
      { template : Canonical_name.t
      ; args : Module_path.t list
      ; row_keys : Type_key.row list
      ; row_args : (int * string * Canonical_name.t * Module_path.t) list
      }
    [@@deriving compare, equal, hash, sexp_of]
  end

  include T
  include Hashable.Make_plain (T)
end

module Synth_key = struct
  module Slot = struct
    type t =
      | Static of Module_path.t
      | Apply_implicit of Module_path.t * t list
      | Synth of bool * Type_key.t * plan
      | Self of int

    and plan =
      | Trivial
      | Box_free of t
      | Box_copy of t
      | Tuple of t option list
      | Record of (string * t option) list
      | Variant of (string * t option) list
      | Coroutine_frame of t option list
      | Sealed_frame of Frame_id.t * t option list
    [@@deriving compare, equal, hash, sexp_of]
  end

  module T = struct
    type t =
      { is_copy : bool
      ; target : Type_key.t
      ; plan : Slot.plan
      }
    [@@deriving compare, equal, hash, sexp_of]
  end

  include T
  include Hashable.Make_plain (T)
end

module Emission_dep = struct
  type t =
    | Specialization of Canonical_name.t
    | Instance of Module_scope.t
end

module Synth_entry = struct
  type t =
    { path : Module_path.t
    ; scope : Module_scope.t
    ; emission_deps : Emission_dep.t list
    }
end

module Synth_builder = struct
  type t =
    { ty : Type.ty
    ; arg : Typed.Ident.t
    ; build :
        resolve_toplevel:(Toplevel_binding.t -> Typed.Toplevel_ident.t)
        -> defer:(fn_ty:Type.ty -> (unit -> Typed.Expr.t) -> Typed.Expr.t)
        -> Typed.Expr.t
    }
end

module Functor_body_implicit_key = struct
  module T = struct
    type t =
      { body_module : Module_path.t
      ; binding_name : string
      ; loc : Loc.t
      ; site : int list
      ; slot : Implicit_evidence.Slot.t
      }
    [@@deriving compare, equal, hash, sexp_of]
  end

  include T
  include Hashable.Make_plain (T)
end

module Implicit_body_key = struct
  module T = struct
    type t =
      { template : Canonical_name.t
      ; loc : Loc.t
      ; site : int list
      ; slot : Implicit_evidence.Slot.t
      }
    [@@deriving compare, equal, hash, sexp_of]
  end

  include T
  include Hashable.Make_plain (T)
end

module Implicit_body_choice = struct
  type t = (Implicit_evidence.Decision.t, Error_sink.Reported.t) Result.t
end

module Body_site = struct
  module T = struct
    type t =
      | Template of Implicit_body_key.t
      | Functor_body of Functor_body_implicit_key.t
    [@@deriving compare, equal, hash, sexp_of]
  end

  include T
  include Hashable.Make_plain (T)
end

module Functor_body_implicit_val = struct
  type resolved = Implicit_evidence.Decision.t [@@deriving equal, sexp_of]

  type t =
    | Same of resolved
    | Varies
  [@@deriving sexp_of]
end

module Sig_macro_kind = struct
  type t =
    | Item
    | Block
  [@@deriving equal]
end

module Sig_macro = struct
  type state =
    | Evaluating
    | Evaluated of (Interpreter.Value.t, Typecheck_error.t) Result.t

  type t =
    { macro : Syntax.Macro.t
    ; kind : Sig_macro_kind.t
    ; module_ : Module_path.t
    ; mutable state : state
    }
end

module Sig_splice = struct
  type state =
    | Evaluating
    | Evaluated of (Syntax.Module_type.Item.t list, Typecheck_error.t) Result.t

  type t =
    { expr : Syntax.Expr.t
    ; module_ : Module_path.t
    ; mutable state : state
    }
end

type t =
  { type_env : Type_env.t
  ; toplevels : Toplevel_binding.t Lazy.t Canonical_name.Table.t
  ; stamps : Stamp_counter.t
  ; interpreter : Interpreter.t
  ; sccs : (Typed.Scc.t * Typed.Allocation.t list) Queue.t
  ; implicit_templates : Typed.Toplevel.t Queue.t
  ; declaration_splices : Typed.Expr.t Queue.t
  ; unfinished : Type.ty Stack.t
  ; sinks : Sinks.t
  ; mutable warnings : Report.t list
  ; mutable syntax_errors : bool
  ; mutable muted : bool
  ; splice_starts : int Stack.t
  ; compile_time_viewpoints : Module_scope.t Stack.t
  ; mutable_idents : Typed.Ident.Hash_set.t
  ; embedded : Embedded.t Typed.Ident.Table.t
  ; modes : Mode.Id_source.t
  ; const_toplevels : bool
  ; compile_time_c_calls : Compile_time_c_calls.t
  ; parameter_modes : Mode.Var.t Int.Table.t
  ; mutable run_checks : Run_check.t list
  ; owner : Typed.Ident.Owner.t
  ; checking : Scc_frame.t Stack.t
  ; allocations : Typed.Allocation.t Queue.t
  ; mutable allocation_ids : int
  ; exports : Loc.t String.Table.t
  ; externals : Loc.t String.Table.t
  ; imports : Imports.t
  ; deferred_seals : Deferred_seals.t
  ; added : (unit -> unit) Queue.t
  ; splice_agreement : Splice_agreement.t
  ; syntax_splices : Syntax_splice.t Loc.Table.t
  ; late_splice_entries : Splice_seal.Late.t
  ; mutable next_self_id : int
  ; compiled_module_types : Compiled_sig.t Canonical_name.Table.t
  ; frames : Frames.t
  ; polymorphic_locals : Polymorphic_local.t Typed.Ident.Table.t
  ; compiling_module_types : Canonical_name.Hash_set.t
  ; compiled_seals : Compiled_seal.t Module_path.Table.t
  ; compiling_seals : Typecheck_error.t Queue.t Module_path.Table.t
      (* Of the seals being elaborated, the errors of their elaboration. *)
  ; seal_module_types : Canonical_name.t list Module_path.Table.t
  ; module_types_used : Canonical_name.t Queue.t Stack.t
      (* Of the signatures being elaborated, the named module types they use. *)
  ; implicit_store : Implicit_entry.Store.t
  ; implicit_specializations : Toplevel_binding.t Implicit_spec_key.Table.t
  ; pending_specializations : Toplevel_binding.t Queue.t
  ; synth_modules : Synth_entry.t Synth_key.Table.t
  ; synth_builders : Synth_builder.t Typed.Toplevel_ident.Table.t
  ; synth_instances : ([ `Free | `Copy ] * Type.ty) Module_path.Table.t
  ; mutable next_synth_id : int
  ; mutable specialize_depth : int
  ; registered_implicit_modules : Module_path.Hash_set.t
  ; registering_implicit_modules : Module_path.Hash_set.t
  ; mutable ensure_module_implicits : Module_scope.t -> unit
  ; matched_seals : Module_path.Hash_set.t
  ; failed_seals : Error_sink.Reported.t Module_path.Table.t
  ; module_values : Toplevel_binding.t Lazy.t Queue.t Module_path.Table.t
  ; mutable match_frame_seal :
      viewpoint:Module_scope.t -> Frame_id.t -> [ `Ready | `Not_ready ]
  ; frame_instances : Frames.Sealed.Instances.t Frame_id.Table.t
  ; mutable evaluate_sig_splice :
      Module_scope.t
      -> Syntax.Expr.t
      -> loc:Loc.t
      -> (Syntax.Module_type.Item.t list, Typecheck_error.t) Result.t
  ; sig_splices : Sig_splice.t list Loc.Table.t
  ; mutable evaluate_sig_macro_fn :
      Module_scope.t
      -> Sig_macro_kind.t
      -> Syntax.Macro.t
      -> loc:Loc.t
      -> (Interpreter.Value.t, Typecheck_error.t) Result.t
  ; sig_macros : Sig_macro.t list Loc.Table.t
  ; functor_body_implicits :
      Functor_body_implicit_val.t Functor_body_implicit_key.Table.t
  ; implicit_body_choices : Implicit_body_choice.t Implicit_body_key.Table.t
  ; frame_members : Held_members.t Body_site.Table.t
  ; emission_deps : Emission_dep.t Queue.t Canonical_name.Table.t
  ; emission_owners : Canonical_name.t option Stack.t
  ; collecting_emission_deps : Emission_dep.t Queue.t Stack.t
  }

let allocation_id t =
  t.allocation_ids <- t.allocation_ids + 1;
  Typed.Allocation.Id.of_int t.allocation_ids
;;

(* The component of toplevels of a unit, once used. *)
let add_scc t ((_, allocations) as entry) =
  Queue.enqueue t.sccs entry;
  List.iter allocations ~f:(Queue.enqueue t.allocations)
;;

(* A witness of another program's check: a unit of the prelude's. *)
let local t (reported : Error_sink.Reported.t) =
  if Error_sink.foreign t.sinks.reports reported
  then Error_sink.Reported.assume Imported_unit
  else reported
;;

(* What reports [error], if not this: [Already_reported]'s witness, the alias's
   check for [Alias_unresolvable], or the seal's for an error its signature
   declares erroneously. *)
let rec explanation t error =
  match
    error.Typecheck_error.kind, Typecheck_error.hidden_by_signature error
  with
  | Alias_unresolvable module_, _ ->
    use_seals t (Seal_check.Module module_);
    Typecheck_error.reported error
  | _, None -> Typecheck_error.reported error
  | _, Some (module_, erroneous) ->
    use_seals t (Seal_check.Module module_);
    if erroneous
    then Some (Error_sink.Reported.assume Seal_check)
    else Typecheck_error.reported error

and report_as ~declaration ?component ?once ?(fallback = false) t error =
  let explanation = Option.map (explanation t error) ~f:(local t) in
  if t.muted
  then (
    ignore
      (Error_sink.report
         t.sinks.muted
         { Muted.error; explained = Option.is_some explanation }
       : Error_sink.Reported.t);
    Option.value explanation ~default:(Error_sink.Reported.assume Instance_code))
  else (
    let reported =
      Error_sink.report
        t.sinks.reports
        { Report.error; explanation; component; once; fallback; declaration }
    in
    Imports.record_error
      t.imports
      ~seq:(Option.value_exn (Error_sink.id t.sinks.reports reported));
    Option.value explanation ~default:reported)

and use_seals t check =
  Deferred_seals.use t.deferred_seals (Seal_check.with_enclosing check);
  (* Adds the unit of a seal reached only by its module's path. *)
  ignore (Imports.import t.imports (Seal_check.path check) : bool);
  Imports.use_seals
    t.imports
    check
    ~report:(fun { error; component; once; fallback } ->
      ignore
        (report_as ~declaration:false ?component ?once ~fallback t error
         : Error_sink.Reported.t))
    ~add_scc:(add_scc t)
;;

let report ?component ?once ?fallback t error =
  report_as ~declaration:false ?component ?once ?fallback t error
;;

module Mark = struct
  type t =
    { reported : Error_sink.Mark.t
    ; muted : Error_sink.Mark.t
    }
end

let mark t =
  { Mark.reported = Error_sink.mark t.sinks.reports
  ; muted = Error_sink.mark t.sinks.muted
  }
;;

let reported_or_muted_since t ~(since : Mark.t) =
  match
    ( Error_sink.since t.sinks.reports ~since:since.reported
    , Error_sink.since t.sinks.muted ~since:since.muted )
  with
  | (reported, { Report.explanation; _ }) :: _, _ ->
    Some (Option.value explanation ~default:reported)
  | [], (reported, _) :: _ -> Some reported
  | [], [] -> None
;;

let reported_since t ~(since : Mark.t) =
  match Error_sink.since t.sinks.reports ~since:since.reported with
  | (reported, { Report.explanation; _ }) :: _ ->
    Some (Option.value explanation ~default:reported)
  | [] -> None
;;

let note_explained ?component t ~loc reported =
  let reported = local t reported in
  t.sinks.noted <- (loc, component, reported) :: t.sinks.noted
;;

let retract t ~(since : Mark.t) ~f =
  Error_sink.retain t.sinks.reports ~since:since.reported ~f:(fun report ->
    not (f report.Report.error));
  Error_sink.retain t.sinks.muted ~since:since.muted ~f:(fun muted ->
    not (f muted.Muted.error))
;;

let report_imported t ({ error; component; once; fallback } : Imports.Report.t) =
  ignore (report ?component ?once ~fallback t error : Error_sink.Reported.t)
;;

let report_by ?fallback t (reporter : Reporter.t) ?once error =
  let component = reporter.component in
  if Typecheck_error.is_already_reported error
  then report ?fallback t error ~component
  else report ?fallback t ?once ~component (Reporter.wrap_error reporter error)
;;

let report_use t (use : Quoted_use.t) error =
  let error = Quoted_use.error use error in
  let reported =
    report_by
      ~fallback:use.reporter.expansion
      t
      use.reporter
      ~once:
        (Quoted_use
           { loc = use.loc
           ; error =
               Once_key.Error_key.of_error
                 (Reporter.wrap_error use.reporter error)
           })
      error
  in
  Component.fail use.reporter.component reported;
  reported
;;

let warn t (reporter : Reporter.t) ?once warning =
  t.warnings
  <- { Report.error = Reporter.wrap_error reporter warning
     ; explanation = None
     ; component = Some reporter.component
     ; once
     ; fallback = false
     ; declaration = false
     }
     :: t.warnings
;;

let shown reports =
  let reports =
    List.rev reports
    |> List.filter ~f:(fun { Report.component; _ } ->
      not (Option.exists component ~f:Component.is_abandoned))
  in
  let shown_components =
    List.filter_map
      reports
      ~f:(fun { Report.explanation; component; fallback; _ } ->
        if fallback || Option.is_some explanation then None else component)
  in
  let shown = Once_key.Hash_set.create () in
  reports
  |> List.filter ~f:(fun { Report.explanation; component; once; fallback; _ } ->
    Option.is_none explanation
    && ((not fallback)
        || Option.for_all component ~f:(fun component ->
          not (List.exists shown_components ~f:(Component.same component))))
    && Option.for_all once ~f:(fun key ->
      Hash_set.strict_add shown key |> Hash_set.Ok_or_duplicate.is_ok))
  |> List.map ~f:(fun (report : Report.t) ->
    let error = report.error in
    match error.kind with
    | In_generated_declaration ({ declaration; generated = Some _; _ } as kind)
      when not
             (Hash_set.strict_add
                shown
                (Generated_declaration { loc = error.loc; declaration })
              |> Hash_set.Ok_or_duplicate.is_ok) ->
      (* An earlier error shows the declaration. *)
      { report with
        error =
          { error with
            kind = In_generated_declaration { kind with generated = None }
          }
      }
    | _ -> report)
  |> List.rev
;;

let errors_of reports =
  List.map (shown reports) ~f:(fun { Report.error; _ } -> error)
;;

let errors t = errors_of (List.map (Error_sink.to_list t.sinks.reports) ~f:snd)

let muted_errors t =
  List.rev_filter_map
    (Error_sink.to_list t.sinks.muted)
    ~f:(fun (_, { Muted.error; explained }) ->
      Option.some_if (not explained) error)
;;

let imported_uses t ~drop =
  let reports = Int.Table.create () in
  List.iter
    (Error_sink.to_list t.sinks.reports)
    ~f:
      (fun
        ( reported
        , { Report.error
          ; explanation
          ; component
          ; once
          ; fallback
          ; declaration = _
          } )
      ->
      if not
           (Option.is_some explanation
            || Option.exists component ~f:Component.is_abandoned
            || drop error)
      then
        Hashtbl.set
          reports
          ~key:(Option.value_exn (Error_sink.id t.sinks.reports reported))
          ~data:{ Imports.Report.error; component; once; fallback });
  Imports.uses t.imports ~report:(Hashtbl.find reports)
;;

(* Where a witness stood in for an error (a report explained by it, or one
   [note_explained]) in code not abandoned, but what it witnesses, followed
   through what explains it and what replaced it, was dropped by [retract] or
   [isolated], or abandoned. *)
let dangling_explanations t =
  let sink = t.sinks.reports in
  let entries = Error_sink.to_list sink in
  let explanations = Int.Table.create () in
  let abandoned = Int.Hash_set.create () in
  List.iter entries ~f:(fun (reported, { Report.component; explanation; _ }) ->
    let id = Option.value_exn (Error_sink.id sink reported) in
    if Option.exists component ~f:Component.is_abandoned
    then Hash_set.add abandoned id;
    Option.iter explanation ~f:(fun explanation ->
      Hashtbl.set explanations ~key:id ~data:explanation));
  let rec final reported ~fuel =
    let reported = Error_sink.resolve sink reported in
    match
      Option.bind (Error_sink.id sink reported) ~f:(Hashtbl.find explanations)
    with
    | Some explanation when fuel > 0 -> final explanation ~fuel:(fuel - 1)
    | Some _ | None -> reported
  in
  let dangling reported =
    let reported = final reported ~fuel:(List.length entries) in
    Error_sink.dropped sink reported
    || Option.exists (Error_sink.id sink reported) ~f:(Hash_set.mem abandoned)
  in
  let uses =
    List.filter_map
      entries
      ~f:(fun (_, { Report.error; explanation; component; _ }) ->
        Option.map explanation ~f:(fun explanation ->
          error.loc, component, explanation))
    @ t.sinks.noted
  in
  List.filter_map uses ~f:(fun (loc, component, reported) ->
    Option.some_if
      ((not (Option.exists component ~f:Component.is_abandoned))
       && dangling reported)
      (loc, reported))
  |> List.rev
;;

let add_parameter_mode t mode =
  let id = Mode.Var.id mode in
  Hashtbl.set t.parameter_modes ~key:id ~data:mode;
  match t.run_checks with
  | [] -> ()
  | check :: _ -> Hash_set.add check.parameter_modes id
;;

let checking_run_code t ~owner ~id ~f =
  let check =
    { Run_check.parameter_modes = Int.Hash_set.create ()
    ; snapshots = Int.Table.create ()
    ; first_id = Mode.Id_source.peek t.modes
    ; snapshotting = Stack.is_empty t.checking && Stack.is_empty t.unfinished
    ; id
    ; added = Typed.Ident.Hash_set.create ()
    ; owner
    }
  in
  t.run_checks <- check :: t.run_checks;
  Exn.protect
    ~f:(fun () -> Type_env.forgetting_new_variables t.type_env ~f)
    ~finally:(fun () ->
      t.run_checks <- List.tl_exn t.run_checks;
      Hash_set.iter check.parameter_modes ~f:(Hashtbl.remove t.parameter_modes);
      Hash_set.iter check.added ~f:(Hash_set.remove t.mutable_idents))
;;

let outer_var t var =
  match t.run_checks with
  | check :: _
    when check.snapshotting
         && Mode.Var.id var < check.first_id
         && Mode.Var.can_snapshot var ->
    Hashtbl.find_or_add check.snapshots (Mode.Var.id var) ~default:(fun () ->
      Mode.Var.snapshot t.modes var)
  | _ -> var
;;

let outer_mode t (mode : Binding.t) =
  let var = (mode :> Mode.Var.t) in
  let var' = outer_var t var in
  if phys_equal var var' then mode else Binding.of_mode var'
;;

let outer_type t ty =
  match t.run_checks with
  | check :: _ when check.snapshotting ->
    Type.map_ty
      { keeps = (fun _ -> true)
      ; ty = (fun var -> TVar var)
      ; row = (fun var -> RVar var)
      ; presence = (fun var -> PVar var)
      ; id = check.id
      ; mode = outer_var t
      }
      ty
  | _ -> ty
;;

let outer_shape t shape =
  match t.run_checks with
  | check :: _ when check.snapshotting ->
    let ({ whole; _ } : Mode_shape.t) = shape in
    Mode_shape.map shape ~whole:(outer_var t whole) ~component:(outer_var t)
  | _ -> shape
;;

let isolated t ~f =
  let warnings = t.warnings
  and since = Error_sink.mark t.sinks.reports
  and added = Queue.length t.added
  and reported = Imports.reported t.imports in
  Exn.protect
    ~f:(fun () ->
      let result = f () in
      ( result
      , errors_of (List.map (Error_sink.since t.sinks.reports ~since) ~f:snd) ))
    ~finally:(fun () ->
      (* A declaration's error is reported once, by whatever first checks it
         ([Type_env.check]), which caches its failure: so it is kept. *)
      Error_sink.retain t.sinks.reports ~since ~f:(fun report ->
        report.Report.declaration);
      t.warnings <- warnings;
      Imports.restore_reported t.imports reported;
      Queue.iteri t.added ~f:(fun index report_unit ->
        if index >= added then report_unit ()))
;;

let warnings t = errors_of t.warnings

let owner t =
  match t.run_checks with
  | check :: _ -> check.owner
  | [] -> t.owner
;;

let fresh_ident t name = Typed.Ident.fresh ~owner:(owner t) t.stamps name

let fresh_toplevel_ident t name =
  Typed.Toplevel_ident.fresh ~owner:(owner t) t.stamps name
;;

let find_toplevel t name =
  (match Hashtbl.find t.toplevels name with
   | Some _ as found -> found
   | None ->
     if Imports.import t.imports name.Canonical_name.module_
     then Hashtbl.find t.toplevels name
     else None)
  |> Option.map ~f:force
;;

let toplevel t name =
  match find_toplevel t name with
  | Some toplevel -> toplevel
  | None ->
    raise_s
      [%message "Program_env.toplevel: not found" (name : Canonical_name.t)]
;;

let toplevel_of_ident t (ident : Typed.Toplevel_ident.t) =
  toplevel t (Typed.Toplevel_ident.name ident)
;;

let add_info t ident ~ty ~level =
  Typed.Ident.set_info
    ident
    ~owner:(owner t)
    { ty; level; mode = None; polymorphic = false };
  match t.run_checks with
  | check :: _ -> Hash_set.add check.added ident
  | [] -> ()
;;

let bind t (binder : Source.Binder.t) ty ~level =
  let ident =
    match binder with
    | Name name -> fresh_ident t name.txt
    | Wildcard _ -> Typed.Ident.fresh_wildcard ~owner:(owner t) t.stamps
    | Ident ident -> ident
  in
  add_info t ident ~ty ~level;
  Stack.push t.unfinished ty;
  ident
;;

let set_mode t ident mode = Typed.Ident.set_mode ident ~owner:(owner t) mode

let record_embedded t ident ~ty ~mode =
  Hashtbl.set t.embedded ~key:ident ~data:{ Embedded.ty; mode }
;;

let embedded t ident = Hashtbl.find t.embedded ident

let is_mutable t binder =
  Hash_set.mem t.mutable_idents (Typed.Binder.ident binder)
;;

exception Uses_unfinished

let at_compile_time (program : t) ~viewpoint f ~loc ~error =
  let reflection_failed = ref None in
  let decl name =
    let reflected =
      let%bind.Result decl =
        Type_env.reflect program.type_env name ~viewpoint
      in
      let decl =
        Option.map decl ~f:(fun decl ->
          Reflected_decl.seen_through decl name.views)
      in
      let decl_type_name = Prelude_name.Stag.Type.Decl.t in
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
  let reflect : Reflector.t =
    { decl
    ; type_path =
        (fun ref_ ->
          Decl_ref.root_path_opt
            (match ref_ with
             | Decl decl ->
               Decl
                 { decl with
                   name =
                     Syntax.Decl_name.of_canonical
                       (Module_scope.body_relative viewpoint decl.name.name)
                 }
             | Module path ->
               Module (Module_scope.body_relative_path viewpoint path)))
    }
  in
  Stack.push program.compile_time_viewpoints viewpoint;
  Exn.protect
    ~finally:(fun () ->
      ignore (Stack.pop_exn program.compile_time_viewpoints : Module_scope.t))
    ~f:(fun () ->
      match Timings.record Compile_time (fun () -> f ~reflect) with
      | Ok _ as ok -> ok
      | Error runtime_error ->
        (match !reflection_failed, Runtime_error.of_error runtime_error with
         | Some reflection_error, _ -> Error reflection_error
         | None, Some { kind = Reached_error; loc = _ } ->
           Error
             (Typecheck_error.already_reported
                (Error_sink.Reported.assume Reached_error))
         | ( None
           , ( Some
                 { kind =
                     ( Message _
                     | Raised _
                     | Exited _
                     | Abstract_type _
                     | Exceeded _ )
                 ; loc = _
                 }
             | None ) ) -> Error (error runtime_error))
      | exception Uses_unfinished -> raise Uses_unfinished
      | exception exn ->
        Error
          (Typecheck_error.create
             ~loc
             (Internal_error
                (Error.tag_s
                   (Error.of_exn exn)
                   ~tag:[%message "Evaluating at compile time raised"]))))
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
  let frames = Frames.create () in
  Interpreter.set_frames interpreter frames;
  let rec t =
    lazy
      { type_env = type_env t
      ; toplevels = Canonical_name.Table.create ()
      ; stamps
      ; interpreter
      ; sccs = Queue.create ()
      ; implicit_templates = Queue.create ()
      ; declaration_splices = Queue.create ()
      ; allocations = Queue.create ()
      ; allocation_ids = first_allocation_id
      ; exports = String.Table.create ()
      ; externals = String.Table.create ()
      ; unfinished = Stack.create ()
      ; sinks =
          { reports = Error_sink.create ()
          ; muted = Error_sink.create ()
          ; noted = []
          }
      ; warnings = []
      ; syntax_errors = false
      ; muted = false
      ; splice_starts = Stack.create ()
      ; compile_time_viewpoints = Stack.create ()
      ; mutable_idents = Typed.Ident.Hash_set.create ()
      ; embedded = Typed.Ident.Table.create ()
      ; modes
      ; const_toplevels
      ; compile_time_c_calls
      ; parameter_modes = Int.Table.create ()
      ; run_checks = []
      ; owner = Typed.Ident.Owner.create ()
      ; checking = Stack.create ()
      ; imports = Imports.create ()
      ; deferred_seals = Deferred_seals.create ()
      ; added = Queue.create ()
      ; splice_agreement = Splice_agreement.create ()
      ; syntax_splices = Loc.Table.create ()
      ; late_splice_entries = Splice_seal.Late.create ()
      ; next_self_id = 0
      ; compiled_module_types = Canonical_name.Table.create ()
      ; frames
      ; polymorphic_locals = Typed.Ident.Table.create ()
      ; compiling_module_types = Canonical_name.Hash_set.create ()
      ; compiled_seals = Module_path.Table.create ()
      ; compiling_seals = Module_path.Table.create ()
      ; seal_module_types = Module_path.Table.create ()
      ; module_types_used = Stack.create ()
      ; implicit_store = Implicit_entry.Store.create ()
      ; implicit_specializations = Implicit_spec_key.Table.create ()
      ; pending_specializations = Queue.create ()
      ; synth_modules = Synth_key.Table.create ()
      ; synth_builders = Typed.Toplevel_ident.Table.create ()
      ; synth_instances = Module_path.Table.create ()
      ; next_synth_id = 0
      ; specialize_depth = 0
      ; registered_implicit_modules = Module_path.Hash_set.create ()
      ; registering_implicit_modules = Module_path.Hash_set.create ()
      ; ensure_module_implicits = (fun _ -> ())
      ; matched_seals = Module_path.Hash_set.create ()
      ; failed_seals = Module_path.Table.create ()
      ; module_values = Module_path.Table.create ()
      ; match_frame_seal = (fun ~viewpoint:_ _ -> `Ready)
      ; frame_instances = Frame_id.Table.create ()
      ; evaluate_sig_splice =
          (fun _ _ ~loc:_ ->
            raise_s [%message "Program_env.evaluate_sig_splice: unset"])
      ; sig_splices = Loc.Table.create ()
      ; evaluate_sig_macro_fn =
          (fun _ _ _ ~loc:_ ->
            raise_s [%message "Program_env.evaluate_sig_macro_fn: unset"])
      ; sig_macros = Loc.Table.create ()
      ; functor_body_implicits = Functor_body_implicit_key.Table.create ()
      ; implicit_body_choices = Implicit_body_key.Table.create ()
      ; frame_members = Body_site.Table.create ()
      ; emission_deps = Canonical_name.Table.create ()
      ; emission_owners = Stack.create ()
      ; collecting_emission_deps = Stack.create ()
      }
  in
  Lazy.force t
;;

let mark_syntax_errors t = t.syntax_errors <- true
let report_declaration t error = report_as ~declaration:true t error

let report_used t attribution =
  Imports.report_used
    t.imports
    attribution
    ~report:(report_imported t)
    ~add_scc:(add_scc t)
;;

let set_import t import =
  Imports.set_import t.imports import;
  Type_env.set_import t.type_env import;
  Type_env.set_found t.type_env (fun name ->
    let decl = Imports.Attribution.Decl (Type_env.owner_decl t.type_env name) in
    Imports.record_use t.imports decl;
    if Imports.has_attributed_errors t.imports then report_used t decl)
;;

let import_module t path = ignore (Imports.import t.imports path : bool)

module Replay_slice = struct
  type t =
    { templates : (Implicit_body_key.t * Implicit_body_choice.t) list
    ; functors :
        (Functor_body_implicit_key.t * Functor_body_implicit_val.t) list
    ; frames : (Body_site.t * Held_members.t) list
    }
end

let replay_slice t ~own =
  let template (key : Implicit_body_key.t) = own key.template.module_ in
  let functor_body (key : Functor_body_implicit_key.t) = own key.body_module in
  let frame = function
    | Body_site.Template key -> template key
    | Functor_body key -> functor_body key
  in
  let slice table belongs =
    Hashtbl.fold table ~init:[] ~f:(fun ~key ~data acc ->
      if belongs key then (key, data) :: acc else acc)
  in
  { Replay_slice.templates = slice t.implicit_body_choices template
  ; functors = slice t.functor_body_implicits functor_body
  ; frames = slice t.frame_members frame
  }
;;

let add_replay_slice t (slice : Replay_slice.t) =
  let add table entries =
    List.iter entries ~f:(fun (key, data) -> Hashtbl.add_exn table ~key ~data)
  in
  add t.implicit_body_choices slice.templates;
  add t.functor_body_implicits slice.functors;
  add t.frame_members slice.frames
;;

let add_unit
  t
  ~name
  ~members
  ~shared
  ~toplevels
  ~types
  ~implicits
  ~replay
  ~type_decls
  ~sccs
  ~mutable_idents
  ~uses
  =
  Type_env.add_slice t.type_env types;
  Implicit_entry.Store.add_slice t.implicit_store implicits;
  add_replay_slice t replay;
  List.iter type_decls ~f:(fun (name, decl) ->
    Interpreter.add_type_decl t.interpreter ~name ~decl);
  List.iter toplevels ~f:(fun (name, (toplevel : Toplevel_binding.t)) ->
    Hashtbl.set t.toplevels ~key:name ~data:(Lazy.from_val toplevel));
  List.iter mutable_idents ~f:(Hash_set.add t.mutable_idents);
  let unattributed =
    Imports.add
      t.imports
      ~name
      ~members
      ~shared
      ~toplevels:
        (List.map toplevels ~f:(fun (_, (toplevel : Toplevel_binding.t)) ->
           toplevel.ident))
      ~sccs
      ~uses
  in
  let report_unit () =
    Imports.report_items
      t.imports
      unattributed
      ~report:(report_imported t)
      ~add_scc:(add_scc t)
  in
  Queue.enqueue t.added report_unit;
  List.iter sccs ~f:(fun (scc, allocations) ->
    Interpreter.add_scc t.interpreter scc ~allocations);
  report_unit ()
;;

let imported_entry t toplevel entry =
  Imports.entry
    t.imports
    toplevel
    entry
    ~modes:t.modes
    ~report:(report_imported t)
    ~add_scc:(add_scc t)
;;

let with_muted t muted ~f =
  let before = t.muted in
  t.muted <- muted;
  Exn.protect ~f ~finally:(fun () -> t.muted <- before)
;;

let report_unmuted ?once t error =
  with_muted t false ~f:(fun () -> report ?once t error)
;;

let record_splice ?step t ~viewpoint ~loc ~code expansion =
  Option.iter
    (Splice_agreement.record
       ?step
       t.splice_agreement
       ~viewpoint
       ~loc
       ~code
       expansion)
    ~f:(fun error -> ignore (report_unmuted t error : Error_sink.Reported.t))
;;

let record_splice_failure ?step t ~viewpoint ~loc ~code reported =
  (* Read by instances, as [Already_reported], which they report. *)
  Option.iter
    (Splice_agreement.record_failure
       ?step
       t.splice_agreement
       ~viewpoint
       ~loc
       ~code
       reported)
    ~f:(fun old -> Error_sink.replace t.sinks.reports ~old ~by:reported)
;;

let splice_body_status ?step t ~viewpoint ~loc ~code =
  Splice_agreement.body_status ?step t.splice_agreement ~viewpoint ~loc ~code
;;

let fresh_self_id t =
  let id = t.next_self_id in
  t.next_self_id <- id + 1;
  id
;;

let find_compiled_module_type t name = Hashtbl.find t.compiled_module_types name

let set_compiled_module_type t name sig_ =
  Hashtbl.set t.compiled_module_types ~key:name ~data:sig_
;;

let is_compiling_module_type t name = Hash_set.mem t.compiling_module_types name

(* A declaration cache miss can occur inside an implicit probe. Its result,
   diagnostics and generalisation survive that probe together. Only declaration
   builders may run here: they must depend on declaration scopes, never on a
   goal or its speculative substitution. In particular, matching an entry,
   including instantiating it for a use, belongs outside this boundary. *)
let build_declaration = Mode.Private.Undo.permanent

let with_compiling_module_type t name ~f =
  Hash_set.add t.compiling_module_types name;
  Exn.protect
    ~f:(fun () -> build_declaration f)
    ~finally:(fun () -> Hash_set.remove t.compiling_module_types name)
;;

let find_compiled_seal t path = Hashtbl.find t.compiled_seals path

let set_compiled_seal t path seal =
  Hashtbl.set t.compiled_seals ~key:path ~data:seal
;;

let is_compiling_seal t path = Hashtbl.mem t.compiling_seals path
let compiling_seal_errors t path = Hashtbl.find t.compiling_seals path

let with_compiling_seal t path ~errors ~f =
  Hashtbl.add_exn t.compiling_seals ~key:path ~data:errors;
  Exn.protect
    ~f:(fun () -> build_declaration f)
    ~finally:(fun () -> Hashtbl.remove t.compiling_seals path)
;;

let declare_compiled_val t module_ ~in_prelude (v : Compiled_sig.Val.t) =
  let name = Module_scope.canonical_name module_ v.name in
  if not (Hashtbl.mem t.toplevels name)
  then (
    let ident = fresh_toplevel_ident t name in
    if in_prelude then Typed.Toplevel_ident.mark_prelude_toplevel ident;
    if v.mut_
    then Hash_set.add t.mutable_idents (Typed.Toplevel_ident.to_ident ident);
    add_info t (Typed.Toplevel_ident.to_ident ident) ~ty:v.scheme ~level:0;
    let shown =
      (* A scope's path is the program's: only a signature's paths have a [Self]
         root. *)
      if Module_path.mentions_self (Canonical_name.path name)
      then
        raise_s
          [%message
            "declare_compiled_val: a [Self] path" (name : Canonical_name.t)];
      Canonical_name.to_string_hum name
    in
    (* Each variable is fresh: bounding it once per axis can't conflict. *)
    let fresh_ok result =
      Result.iter_error result ~f:(fun error ->
        raise_s
          [%message
            "declare_compiled_val" (shown : string) (error : Mode.Error.t)])
    in
    let declared_mode = Mode.Var.create t.modes ~rank:0 in
    let fix (type a) (axis : a Mode.Axis.t) (point : a) =
      let reason =
        Mode.Reason.create
          ~loc:v.mode_loc
          (sprintf
             "the signature gives %s mode %s"
             shown
             (Mode.Axis.point_to_string axis point))
      in
      fresh_ok
        (let%bind.Result () =
           Mode.Var.at_most declared_mode axis point reason
         in
         Mode.Var.at_least declared_mode axis point reason)
    in
    fix Stage v.stage;
    fix Provenance v.provenance;
    fix Locality Global;
    fix Access v.access;
    let mode, held =
      if v.mut_
      then (
        let cell = Mode.Var.create t.modes ~rank:0 in
        fresh_ok
          (Mode.Var.at_least
             cell
             Stage
             Nonportable
             (Mode.Reason.create ~loc:v.loc (sprintf "%s is mutable" shown)));
        fresh_ok
          (Mode.Var.at_most
             cell
             Locality
             Global
             (Mode.Reason.create ~loc:v.loc (sprintf "%s is a toplevel" shown)));
        Binding.of_mode cell, Some (Binding.of_mode declared_mode))
      else Binding.of_mode declared_mode, None
    in
    let runtime_only : Toplevel_binding.Runtime_only.t option =
      match Module_scope.param_of module_ with
      | Some param -> Some (Param param)
      | None when v.mut_ -> Some (Mutable name)
      | None ->
        Option.map (Module_scope.interface_stub_of module_) ~f:(fun stub ->
          Toplevel_binding.Runtime_only.Interface_stub stub)
    in
    let component = Component.create () in
    Component.finish component;
    let kind : Toplevel_binding.Kind.t = if v.mut_ then Mut else Value in
    let typed_kind : Typed.Toplevel.Kind.t = if v.mut_ then Mut else Value in
    let placeholder_expr : Syntax.Expr.t =
      Located.create ~loc:v.loc (Syntax.Expr.Lit Unit)
    in
    let typed : Typed.Toplevel.t =
      { ident
      ; kind = typed_kind
      ; scheme = v.scheme
      ; body =
          { Typed.Expr.desc = Lit Unit
          ; ty = v.scheme
          ; loc = v.loc
          ; made = Typed.Expr.Made.none
          }
      ; partials = []
      ; export = None
      ; viewpoint = Module_scope.path module_
      ; name_loc = v.name_loc
      }
    in
    let toplevel =
      Toplevel_binding.create
        ~ident
        ~module_
        ~kind
        ~annot:None
        ~mode:None
        ~declared:true
        ~loc:v.loc
        ~name_loc:v.name_loc
        ~expr:placeholder_expr
        ~export:None
        ~generated:None
        ()
    in
    Toplevel_binding.set_state
      toplevel
      (Done
         { entry =
             Env.Entry.toplevel
               ~defining:false
               ~ident
               ~scheme:v.scheme
               ~mode
               ~held
         ; typed
         ; component
         ; runtime_only
         ; awaiting = None
         });
    Type_env.ensure_types t.type_env v.scheme;
    Hashtbl.set t.toplevels ~key:name ~data:(Lazy.from_val toplevel))
;;

let use_module_type t name =
  use_seals t (Module_type name);
  Stack.iter t.module_types_used ~f:(fun used -> Queue.enqueue used name)
;;

let collecting_module_types t ~f =
  let used = Queue.create () in
  Stack.push t.module_types_used used;
  let result =
    Exn.protect ~f ~finally:(fun () ->
      ignore (Stack.pop_exn t.module_types_used : Canonical_name.t Queue.t))
  in
  ( result
  , Queue.to_list used |> List.stable_dedup ~compare:Canonical_name.compare )
;;

let record_seal_module_types t path names =
  if not (List.is_empty names)
  then Hashtbl.set t.seal_module_types ~key:path ~data:names
;;

let failed_seal_witness t path =
  let%bind.Option names = Hashtbl.find t.seal_module_types path in
  List.find_map names ~f:(fun name ->
    Option.bind
      (Hashtbl.find t.compiled_module_types name)
      ~f:Compiled_sig.witness)
;;

let matching_seal t path ~f =
  let since = mark t in
  let result = f () in
  Option.iter (reported_or_muted_since t ~since) ~f:(fun reported ->
    Hashtbl.set t.failed_seals ~key:path ~data:reported);
  result
;;

let add_module_value t path toplevel =
  let rec go path =
    Queue.enqueue
      (Hashtbl.find_or_add t.module_values path ~default:Queue.create)
      toplevel;
    Option.iter (Module_path.split_last path) ~f:(fun (parent, _) -> go parent)
  in
  go path
;;

let module_values t path =
  Option.value_map
    (Hashtbl.find t.module_values path)
    ~default:[]
    ~f:Queue.to_list
;;

let innermost_open_check t =
  Stack.find t.checking ~f:(fun (scc : Scc_frame.t) ->
    Component.is_open scc.component)
;;

let rec failed_seal t path =
  match Hashtbl.find t.failed_seals path, failed_seal_witness t path with
  | Some reported, _ | None, Some reported -> Some reported
  | None, None ->
    Option.bind (Module_path.split_last path) ~f:(fun (parent, _) ->
      failed_seal t parent)
;;

let set_ensure_module_implicits t f = t.ensure_module_implicits <- f

let ensure_module_implicits t scope =
  build_declaration (fun () -> t.ensure_module_implicits scope)
;;

let set_match_frame_seal t f = t.match_frame_seal <- f
let match_frame_seal t ~viewpoint frame = t.match_frame_seal ~viewpoint frame
let set_evaluate_sig_splice t f = t.evaluate_sig_splice <- f

let evaluate_sig_splice t module_ (expr : Syntax.Expr.t) ~loc =
  let splices = Hashtbl.find_multi t.sig_splices expr.loc in
  let path = Module_scope.path module_ in
  match
    List.find splices ~f:(fun (entry : Sig_splice.t) ->
      phys_equal entry.expr expr && Module_path.equal entry.module_ path)
  with
  | Some { state = Evaluated result; _ } -> result
  | Some { state = Evaluating; _ } ->
    Error
      (Typecheck_error.create
         ~loc
         (Declaration_splice_failed
            (Error.of_string "Signature splice depends on itself")))
  | None ->
    let entry : Sig_splice.t = { expr; module_ = path; state = Evaluating } in
    Hashtbl.add_multi t.sig_splices ~key:expr.loc ~data:entry;
    (match
       build_declaration (fun () -> t.evaluate_sig_splice module_ expr ~loc)
     with
     | exception exn ->
       Hashtbl.change t.sig_splices expr.loc ~f:(fun splices ->
         match
           List.filter (Option.value splices ~default:[]) ~f:(fun entry' ->
             not (phys_equal entry entry'))
         with
         | [] -> None
         | splices -> Some splices);
       raise exn
     | result ->
       entry.state <- Evaluated result;
       result)
;;

let set_evaluate_sig_macro_fn t f = t.evaluate_sig_macro_fn <- f

let evaluate_sig_macro_fn t module_ kind (macro : Syntax.Macro.t) ~loc =
  let entries = Hashtbl.find_multi t.sig_macros macro.loc in
  let path = Module_scope.path module_ in
  match
    List.find entries ~f:(fun (entry : Sig_macro.t) ->
      phys_equal entry.macro macro
      && Sig_macro_kind.equal entry.kind kind
      && Module_path.equal entry.module_ path)
  with
  | Some { state = Evaluated result; _ } -> result
  | Some { state = Evaluating; _ } ->
    Error
      (Typecheck_error.create
         ~loc
         (Declaration_splice_failed
            (Error.of_string "Signature macro depends on itself")))
  | None ->
    let entry : Sig_macro.t =
      { macro; kind; module_ = path; state = Evaluating }
    in
    Hashtbl.add_multi t.sig_macros ~key:macro.loc ~data:entry;
    (match
       build_declaration (fun () ->
         t.evaluate_sig_macro_fn module_ kind macro ~loc)
     with
     | exception exn ->
       Hashtbl.change t.sig_macros macro.loc ~f:(fun entries ->
         match
           List.filter (Option.value entries ~default:[]) ~f:(fun entry' ->
             not (phys_equal entry entry'))
         with
         | [] -> None
         | entries -> Some entries);
       raise exn
     | result ->
       entry.state <- Evaluated result;
       result)
;;

let apply_sig_macro
  (type a)
  ?step
  t
  module_
  (fn : Interpreter.Value.t)
  ~(input_kind : a Generated_syntax.t)
  ~(input : a)
  ~loc
  ~agreement_loc
  ~code
  ~relocate_origin
  =
  Result.map_error ~f:(Module_scope.within module_)
  @@
  match
    build_declaration (fun () ->
      at_compile_time
        ~viewpoint:module_
        ~loc
        t
        (fun ~reflect ->
          Interpreter.apply_syntax
            t.interpreter
            ~viewpoint:(Module_scope.path module_)
            fn
            ~input_kind
            ~input
            ~output_kind:Generated_syntax.Sig_items
            ~loc
            ~reflect)
        ~error:(fun error ->
          Typecheck_error.create ~loc (Declaration_splice_failed error)))
  with
  | Error err ->
    Option.iter agreement_loc ~f:(fun agreement_loc ->
      record_splice_failure
        t
        ~viewpoint:module_
        ~loc:agreement_loc
        ~code:(Some code)
        ?step
        (Error_sink.Reported.assume Splice_error));
    Error err
  | Ok items ->
    let items = Relocate.preserve_sig_items ~origin:relocate_origin items in
    Option.iter agreement_loc ~f:(fun agreement_loc ->
      record_splice
        t
        ~viewpoint:module_
        ~loc:agreement_loc
        ~code:(Some code)
        ?step
        (Sig_items items));
    Ok items
;;

let add_implicit_specialization t key (tl : Toplevel_binding.t) =
  Hashtbl.set t.implicit_specializations ~key ~data:tl;
  Hashtbl.set
    t.toplevels
    ~key:(Typed.Toplevel_ident.name tl.ident)
    ~data:(Lazy.from_val tl);
  Queue.enqueue t.pending_specializations tl
;;

let fresh_synth_id t =
  let id = t.next_synth_id in
  t.next_synth_id <- id + 1;
  id
;;

let add_toplevel t (tl : Toplevel_binding.t) =
  Hashtbl.set
    t.toplevels
    ~key:(Typed.Toplevel_ident.name tl.ident)
    ~data:(Lazy.from_val tl)
;;

let add_synth_toplevel t (tl : Toplevel_binding.t) (builder : Synth_builder.t) =
  Hashtbl.set
    t.toplevels
    ~key:(Typed.Toplevel_ident.name tl.ident)
    ~data:(Lazy.from_val tl);
  Hashtbl.set t.synth_builders ~key:tl.ident ~data:builder
;;

let with_specialize_depth t ~f =
  let next = t.specialize_depth + 1 in
  t.specialize_depth <- next;
  Exn.protect
    ~f:(fun () -> f next)
    ~finally:(fun () -> t.specialize_depth <- next - 1)
;;

let record_choice table key resolved =
  Hashtbl.update
    table
    key
    ~f:(fun (prev : Functor_body_implicit_val.t option) ->
      match prev with
      | None -> Same resolved
      | Some (Same prev) ->
        if Implicit_evidence.Decision.equal prev resolved
        then Same prev
        else Varies
      | Some Varies -> Varies)
;;

let find_choice table key =
  match Hashtbl.find table key with
  | Some (Functor_body_implicit_val.Same r) -> Some r
  | Some Varies | None -> None
;;

let record_functor_body_implicit t key resolved =
  record_choice t.functor_body_implicits key resolved
;;

let find_functor_body_implicit t key = find_choice t.functor_body_implicits key

(* A template's generic check is what its specialisations replay: a later check
   of it (a recheck) supersedes an earlier one. *)
let record_implicit_body_choice t key resolved =
  Hashtbl.set t.implicit_body_choices ~key ~data:resolved
;;

let find_implicit_body_choice t key = Hashtbl.find t.implicit_body_choices key

(* As [record_implicit_body_choice]: a recheck supersedes an earlier check. *)
let record_frame_members t key members =
  Hashtbl.set t.frame_members ~key ~data:members
;;

let find_frame_members t key = Hashtbl.find t.frame_members key

let with_emission_owner t owner ~f =
  Stack.push t.emission_owners owner;
  Exn.protect ~f ~finally:(fun () ->
    ignore (Stack.pop_exn t.emission_owners : Canonical_name.t option))
;;

let add_emission_dep t ~owner (dep : Emission_dep.t) =
  match dep with
  | Specialization cn when Canonical_name.equal cn owner -> ()
  | Specialization _ | Instance _ ->
    Queue.enqueue
      (Hashtbl.find_or_add t.emission_deps owner ~default:Queue.create)
      dep
;;

let demand_emission_dep t ~viewpoint (dep : Emission_dep.t) =
  Stack.iter t.collecting_emission_deps ~f:(fun q -> Queue.enqueue q dep);
  match Stack.top t.emission_owners with
  | Some (Some owner) -> add_emission_dep t ~owner dep
  | None | Some None ->
    (match dep with
     | Specialization cn -> Module_scope.use_specialization viewpoint cn
     | Instance inst ->
       if not (Module_scope.is_within viewpoint ~outer:inst)
       then Module_scope.use_instance viewpoint inst)
;;

let collect_emission_deps t ~f =
  let q = Queue.create () in
  Stack.push t.collecting_emission_deps q;
  let result =
    Exn.protect ~f ~finally:(fun () ->
      ignore (Stack.pop_exn t.collecting_emission_deps : Emission_dep.t Queue.t))
  in
  result, Queue.to_list q
;;

let find_emission_deps t name = Hashtbl.find t.emission_deps name
