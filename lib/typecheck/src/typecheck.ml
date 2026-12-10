open! Import

module Prelude_checking = struct
  type t =
    | Units of Prelude_units.Settings.t
    | With_program
  [@@deriving sexp_of]

  let default = Units Prelude_units.Settings.default
end

type t =
  { fresh : Fresh.t
  ; modes : Mode.Id_source.t
  ; stamps : Stamp_counter.t
  ; interpreter : Interpreter.t
  ; const_toplevels : bool
  ; compile_time_c_calls : Compile_time_c_calls.t
  ; prelude : Syntax.Toplevel.t list Lazy.t
  ; record_references : bool
  ; warnings : Warning.Settings.t
  ; prelude_checking : Prelude_checking.t
  }

let create
  ~stamps
  ~interpreter
  ?(const_toplevels = false)
  ?(compile_time_c_calls = Compile_time_c_calls.none)
  ?(record_references = false)
  ?(warnings = Warning.Settings.default)
  ?prelude
  ?(prelude_checking = Prelude_checking.default)
  ()
  =
  let fresh = Fresh.create () in
  Interpreter.set_fresh_type_id interpreter (fun () -> Fresh.id fresh);
  { fresh
  ; modes = Fresh.modes fresh
  ; stamps
  ; interpreter
  ; const_toplevels
  ; compile_time_c_calls
  ; prelude =
      (match prelude with
       | Some prelude -> Lazy.from_val prelude
       | None -> Prelude.toplevels)
  ; record_references
  ; warnings
  ; prelude_checking
  }
;;

let lift = Typecheck_error.lift
let error = Typecheck_error.error

let captured_at_unknown_type captures ~loc =
  Captures.at_unknown_type captures
  |> Option.map ~f:(fun ({ ident; ty; kind = _ } : Captures.Capture.t) ->
    Typecheck_error.create
      ~loc
      (Embedded_at_unknown_type
         { name = ident.name; ty = Type.to_string_hum ty }))
;;

let is_syntax ty =
  match Type.canonical_ty ty with
  | TCon (name, []) -> Canonical_name.equal name Prelude_name.Stag.Expr.t
  | _ -> false
;;

let expr_node ~loc ?(made = Typed.Expr.Made.none) desc ty =
  { Typed.Expr.desc; ty; loc; made }
;;

let expr_fail (scope : Scope.t) ~loc ?(children = []) error =
  ignore (Scope.report scope error : Error_sink.Reported.t);
  expr_node ~loc (Error children) Type.error
;;

(* Whether [error] follows from typing a use, at one of [uses], of a value at
   its own type: an error at the use, or a cyclic type around it (as
   [let m = (1, m)]'s). *)
let caused_by_self_use (error : Typecheck_error.t) ~uses =
  let contains (outer : Loc.t) (inner : Loc.t) =
    Loc.File.equal outer.file inner.file
    && outer.start.#offset <= inner.start.#offset
    && inner.stop.#offset <= outer.stop.#offset
  in
  let cyclic =
    match error.kind with
    | Unification_error (Occurs_check_failed _ | Row_mismatch (_, _, Cyclic_row))
      -> true
    | _ -> false
  in
  List.exists uses ~f:(fun use ->
    Loc.equal error.loc use || (cyclic && contains error.loc use))
;;

(* Whether a local of [name] defined by [scope] would refer to a binding outside
   it, of its stage, were lets not recursive. *)
let shadows (scope : Scope.t) ~name =
  match Env.lookup scope.locals name ~level:scope.level with
  | Bound entry -> Env.Level.equal entry.level scope.level
  | Forgotten -> false
  | Unbound ->
    (match
       Module_scope.find_value
         scope.module_
         (Syntax.Decl_path.Path (Syntax.Path.name name))
         ~loc:Loc.none
     with
     | Ok (Toplevel _ | Prim _ | Intrinsic _) -> true
     | Ok Unbound | Error _ -> false)
;;

(* A local value's [body] may not use the value, which isn't there yet. The
   errors reported since [since] that typing such a use gives follow from it. *)
let check_self_uses (scope : Scope.t) ~since ~body ~(ident : Typed.Ident.t) =
  match Init_check.self_uses ~body ident with
  | [] -> ()
  | first :: _ as uses ->
    Program_env.retract scope.program ~since ~f:(caused_by_self_use ~uses);
    let shadows = shadows scope ~name:(Typed.Ident.to_string ident) in
    ignore
      (Scope.report
         scope
         (Typecheck_error.create
            ~loc:first
            (Used_before_defined { name = Typed.Ident.to_string ident; shadows }))
       : Error_sink.Reported.t)
;;

(* How a typed-code splice's [code] is compared with the body's. *)
let splice_expansion (program : Program_env.t) code =
  match Erase.expr code with
  | Ok expr -> Some (Splice_agreement.Expansion.Expr expr)
  | Error Reached_error -> None
  | Error (Inexpressible _) ->
    let values = Queue.create () in
    let embedded (ident : Typed.Ident.t) =
      Queue.enqueue
        values
        (Result.ok (Interpreter.find program.interpreter ~ident));
      Typed.Ident.to_string ident
    in
    (match Erase.expr code ~embedded with
     | Ok expr -> Some (Embedding { expr; values = Queue.to_list values })
     | Error (Reached_error | Inexpressible _) -> None)
;;

(* The outermost of [seals] that gives the value a type, and that type. *)
let outermost_sig_val seals =
  List.find_map seals ~f:(fun seal ->
    Option.map (Module_scope.sig_val seal) ~f:(fun sig_val -> seal, sig_val))
;;

(* [sig_val]'s type, elaborated where [seal]'s signature is, seen from
   [viewpoint]. *)
let sig_val_type
  (program : Program_env.t)
  ((seal : Module_scope.Seal.t), (sig_val : Sig_val.t))
  ~viewpoint
  ~rank
  =
  Type_env.elaborate_viewed
    program.type_env
    seal.module_
    (Type_env.Annotation_vars.create ~signature:true program.type_env ~rank)
    sig_val.ty
    ~viewpoint
  |> Result.map ~f:fst
;;

let use_seals (program : Program_env.t) seals =
  List.iter seals ~f:(fun (seal : Module_scope.Seal.t) ->
    Program_env.use_seals program (Module (Module_scope.path seal.module_)))
;;

let rec var_type t scope ~at ~path ~loc =
  let%map.Result ty, var_ref, (_ : Syntax.Decl_name.View.t list) =
    named_var_type t scope ~at ~path ~loc
  in
  ty, var_ref

(* As [var_type], with the views [path] crosses to the toplevel it names. *)
and named_var_type t (scope : Scope.t) ~at ~(path : Syntax.Decl_path.t) ~loc =
  let unnamed result =
    let%map.Result ty, var_ref = result in
    ty, var_ref, []
  in
  let resolve name entry =
    unnamed
    @@ Uses.resolution_type
         t
         scope
         ~at
         ~name
         ~loc
         (Resolution.of_entry scope ~name:(Local name) entry)
  in
  let local : (string * Env.Lookup.t) option =
    match path with
    | Path path ->
      (match path with
       | [ Name name ] ->
         Some (name, Env.lookup scope.locals name ~level:scope.level)
       | _ -> None)
    | Root _ | Resolved _ | Resolved_module _ -> None
  in
  match local with
  | Some (name, Bound entry) -> resolve name (Some entry)
  | Some (name, Forgotten) ->
    (match scope.quote with
     | Some _ -> resolve name None
     | None -> error ~loc (Forgotten name))
  | Some (_, Unbound) | None ->
    (match%bind.Result Module_scope.find_value scope.module_ path ~loc with
     | Toplevel { name; seals; views = _ }
       when Module_scope.in_cut_instance scope.module_ name ->
       let error =
         Typecheck_error.create ~loc (Functor_instantiated_infinitely name)
       in
       (match Module_scope.instance_origin scope.module_ name with
        | Some (generic, rename) when not (Module_scope.runs scope.module_) ->
          (* Code that doesn't run needs no instance: it sees the value as the
             functor's body has it. *)
          let%bind.Result (generic_entry : Env.Entry.t) =
            toplevel_entry
              t
              scope
              (Program_env.toplevel scope.program generic)
              ~loc
          in
          unnamed
          @@ Uses.resolution_type
               t
               scope
               ~at
               ~name:(Canonical_name.to_string generic)
               ~loc
               (Resolution.of_entry
                  scope
                  ~name:(Toplevel generic)
                  (Some
                     { generic_entry with
                       scheme =
                         Type.rename_cons
                           generic_entry.scheme
                           ~rename
                           ~con:
                             (Type_env.con
                                scope.program.type_env
                                ~viewpoint:scope.module_)
                           ~id:(fun () -> Fresh.id t)
                     }))
        | Some _ | None ->
          (* Shown even from an instance, whose errors are muted: no check of
             the functor's body finds it. *)
          let reported =
            if Module_scope.has_cut_argument scope.module_
               || List.exists seals ~f:(fun (seal : Module_scope.Seal.t) ->
                 (* A sealed alias of the instance, whose binding reports it. *)
                 not (Module_scope.encloses seal.module_ name))
            then Error_sink.Reported.assume Cut_instance
            else
              Program_env.report_unmuted
                ~once:(Functor_cut loc)
                scope.program
                error
          in
          Error (Typecheck_error.already_reported reported))
     | Toplevel { name; seals; views } ->
       let%map.Result ty, var_ref =
         seen_toplevel_type
           t
           scope
           ~at
           (Program_env.toplevel scope.program name)
           ~seals
           ~loc
       in
       ty, var_ref, views
     | Prim prim ->
       Ok (Prim_types.prim_type scope prim, Typed.Var_ref.Prim prim, [])
     | Intrinsic intrinsic ->
       Ok
         ( Prim_types.intrinsic_type t scope intrinsic ~loc
         , Typed.Var_ref.Intrinsic intrinsic
         , [] )
     | Unbound ->
       (* Only a name as written can be bound where the code is spliced: a path
          into a module is resolved here. *)
       (match scope.quote, path with
        | Some _, Path [ Name name ] -> resolve name None
        | Some _, (Path _ | Root _ | Resolved _ | Resolved_module _) | None, _
          -> Error (Module_scope.unbound_value scope.module_ path ~loc)))

(* The type of [toplevel] seen through [seals], outermost first: the outermost
   signature's, as seen from [scope]. *)
and seen_toplevel_type
  ?static
  t
  (scope : Scope.t)
  ~at
  (toplevel : Toplevel_binding.t)
  ~(seals : Module_scope.Seal.t list)
  ~loc
  =
  let%bind.Result (entry : Env.Entry.t) =
    seen_toplevel_entry t scope toplevel ~seals ~loc
  in
  let%map.Result ty, var_ref =
    Uses.resolution_type
      t
      scope
      ~at
      ~name:(Toplevel_binding.shown_name toplevel)
      ~loc
      (toplevel_resolution
         ?static
         scope
         ~name:(Typed.Toplevel_ident.name toplevel.ident)
         entry)
  in
  ( Type_env.open_type_for_viewpoint
      t
      scope.program.type_env
      ~viewpoint:scope.module_
      ty
  , var_ref )

(* The module whose compile-time splice is currently being checked or evaluated. *)
and compile_time_viewpoint (scope : Scope.t) =
  Option.value
    (Stack.top scope.program.compile_time_viewpoints)
    ~default:scope.module_

(* Whether [param] can't be used at compile time from [scope]: a functor
   parameter never can, and an instance parameter can't from a splice within its
   enclosing instance (outside the instance, its argument is concrete). *)
and param_forbidden_at_compile_time (scope : Scope.t) (param : Module_path.t) =
  let viewpoint = compile_time_viewpoint scope in
  match Module_scope.instance_of_param viewpoint param with
  | None -> true
  | Some instance ->
    Module_path.is_prefix (Module_scope.path viewpoint) ~prefix:instance

(* [toplevel]'s entry seen through [seals], outermost first: of the outermost
   signature's type and mode, elaborated as seen from [scope]. *)
and seen_toplevel_entry
  t
  (scope : Scope.t)
  (toplevel : Toplevel_binding.t)
  ~(seals : Module_scope.Seal.t list)
  ~loc
  =
  use_seals scope.program seals;
  let at_compile_time = scope.level < 0 && Option.is_none scope.quote in
  let param_seal =
    if at_compile_time
    then
      List.find_map seals ~f:(fun (seal : Module_scope.Seal.t) ->
        if Module_scope.is_instance_param seal.module_
        then (
          let param = Module_scope.path seal.module_ in
          Option.some_if (param_forbidden_at_compile_time scope param) param)
        else None)
    else None
  in
  match param_seal with
  | Some param ->
    error
      ~loc
      (Compile_time_use_of_param
         { toplevel = Typed.Toplevel_ident.name toplevel.ident
         ; param
         ; direct = true
         })
  | None ->
    let%bind.Result (entry : Env.Entry.t) =
      toplevel_entry t scope toplevel ~loc
    in
    (match outermost_sig_val seals with
     | None -> Ok entry
     | Some ((_, sig_val) as seen) ->
       let%map.Result sig_ty =
         sig_val_type
           scope.program
           seen
           ~viewpoint:scope.module_
           ~rank:scope.rank
       in
       let mode =
         Mode_rules.Binding.closure
           (Mode_rules.annotated
              ~why:
                (sprintf
                   "the signature gives %s mode %s"
                   (Toplevel_binding.shown_name toplevel))
              (Scope.modes scope)
              (Some sig_val.mode)
              ~var:(Scope.mode_var scope))
       in
       let entry = { entry with scheme = sig_ty; sealed = true } in
       (match entry.held with
        | None -> { entry with mode }
        | Some _ -> { entry with held = Some mode }))

(* [static]: how the code being checked again resolved it when first checked,
   which holds as its modes are not checked again. *)
and toplevel_resolution ?static (scope : Scope.t) ~name entry =
  match static with
  | Some static when not scope.check_modes ->
    Resolution.of_static scope static ~name:(Toplevel name) entry
  | Some _ | None ->
    Resolution.of_entry scope ~name:(Toplevel name) (Some entry)

(* A [Stag.Value_ref.t]'s declaration, resolved where the code it was erased
   from was checked, so not looked up in [scope], but seen from it through its
   views and the seals between them, as a path written there would be. *)
and resolved_value_type
  ?static
  t
  (scope : Scope.t)
  ~at
  (decl : Syntax.Decl_name.t)
  ~loc
  =
  let name = decl.name in
  match
    Prim.of_canonical_name name, Program_env.find_toplevel scope.program name
  with
  | Some prim, _ -> Ok (Prim_types.prim_type scope prim, Typed.Var_ref.Prim prim)
  | None, Some toplevel ->
    let%bind.Result found, seals =
      Module_scope.resolved_seen
        scope.module_
        decl
        Value
        ~loc
        ~unbound:(fun path -> Not_in_scope path)
    in
    let toplevel =
      Option.value
        (Program_env.find_toplevel scope.program found)
        ~default:toplevel
    in
    seen_toplevel_type ?static t scope ~at toplevel ~seals ~loc
  | None, None -> error ~loc (Not_in_scope (Syntax.Decl_path.of_canonical name))

(* Generated code's variables are already resolved, so are found by binder
   rather than by name, which may be shadowed, and seen from [scope.module_]
   through [views]. *)
and var_ref_type t (scope : Scope.t) ~at ~views (var_ref : Typed.Var_ref.t) ~loc
  =
  let resolve ~name entry =
    let resolution =
      if not scope.check_modes
      then
        Resolution.of_static
          scope
          (Option.value_exn (Typed.Var_ref.static_resolution var_ref))
          ~name
          entry
      else Resolution.of_entry scope ~name (Some entry)
    in
    Uses.resolution_type
      t
      scope
      ~at
      ~name:(Value_name.to_string name)
      ~loc
      resolution
  in
  let open_ty ty =
    Type_env.open_type_for_viewpoint
      t
      scope.program.type_env
      ~viewpoint:scope.module_
      ty
  in
  let not_in_scope name =
    error ~loc (Not_in_scope (Syntax.Decl_path.of_value_name name))
  in
  match var_ref with
  | Prim prim -> Ok (Prim_types.prim_type scope prim, var_ref)
  | Intrinsic intrinsic ->
    Ok (Prim_types.intrinsic_type t scope intrinsic ~loc, var_ref)
  | Free name ->
    (match scope.quote with
     | Some quote ->
       Uses.resolution_type
         t
         scope
         ~at
         ~name
         ~loc
         (Free { quote; name; unusable = None })
     | None -> not_in_scope (Local name))
  | Bound (Toplevel ident) | Persistent (Toplevel ident) | By_symbol ident ->
    resolved_value_type
      ?static:(Typed.Var_ref.static_resolution var_ref)
      t
      scope
      ~at
      { name = Typed.Toplevel_ident.name ident; views }
      ~loc
  | Bound (Local ident as binder) | Persistent (Local ident as binder) ->
    (match
       Env.find_binder scope.locals binder ~name:(Typed.Ident.to_string ident)
     with
     | Some entry ->
       let%map.Result ty, var_ref = resolve ~name:ident.name entry in
       open_ty ty, var_ref
     | None ->
       (match Program_env.embedded scope.program ident with
        (* Made at the types it had when the splice ran, which its weak
           variables still have at its first reference (see syntax.md). *)
        | Some info when Type.has_weak_variable info.ty ->
          error
            ~loc
            (Embedded_at_unknown_type
               { name = ident.name; ty = Type.to_string_hum info.ty })
        | Some info ->
          Uses.use_entry
            scope
            ~at
            { scheme = info.ty
            ; level = 0
            ; quote_id = None
            ; mode =
                Mode_rules.Binding.lifted
                  (Scope.modes scope)
                  info.mode
                  ~name:(Typed.Ident.to_string ident)
                  ~loc
            ; held = None
            ; shape = None
            ; locks = []
            ; binder
            ; defining = false
            ; sealed = false
            }
            ~name:(Typed.Ident.to_string ident)
            ~loc;
          Ok
            ( open_ty (Scope.instantiate ~at:loc t scope info.ty)
            , Typed.Var_ref.Persistent binder )
        | None -> not_in_scope ident.name))

(* Toplevels may be used from code run at compile time, as if bound at its
   level, once they can be evaluated. *)
and toplevel_entry t (scope : Scope.t) (toplevel : Toplevel_binding.t) ~loc =
  Imports.record_use scope.program.imports (Toplevel toplevel.ident);
  Deferred_seals.use
    scope.program.deferred_seals
    (Seal_check.enclosing (Typed.Toplevel_ident.name toplevel.ident));
  let at_scope_level (entry : Env.Entry.t) =
    { entry with level = Int.min entry.level scope.level }
  in
  match toplevel.state with
  | Done { entry; component; runtime_only; typed = _; awaiting = _ } ->
    let entry = Program_env.imported_entry scope.program toplevel entry in
    let at_compile_time = scope.level < 0 && Option.is_none scope.quote in
    Option.iter
      (Component.failed component)
      ~f:(Component.fail scope.scc.component);
    (match runtime_only, Component.failed component with
     | _, Some reported when at_compile_time ->
       (* Code that did not check is not run. *)
       Error (Typecheck_error.already_reported reported)
     | Some (Param param), _
       when at_compile_time && param_forbidden_at_compile_time scope param ->
       error
         ~loc
         (Compile_time_use_of_param
            { toplevel = Typed.Toplevel_ident.name toplevel.ident
            ; param
            ; direct = Option.is_some (Module_scope.param_of toplevel.module_)
            })
     | Some (Mutable global), _ when at_compile_time ->
       error
         ~loc
         (Compile_time_use_of_mutable
            { toplevel = Typed.Toplevel_ident.name toplevel.ident
            ; mutable_ = global
            })
     | (Some _ | None), _ -> Ok (at_scope_level entry))
  | In_progress in_progress ->
    let entry ?(defining = false) ?(scheme = in_progress.ty) mode =
      Env.Entry.toplevel
        ~defining
        ~ident:toplevel.ident
        ~scheme
        ~mode
        ~held:in_progress.held
    in
    (match scope.quote with
     | Some _
       when (not (Toplevel_binding.is_mut toplevel))
            && in_progress.index = scope.scc.id ->
       (* By symbol, in its own code: a recursive use, of its type. *)
       in_progress.recursive <- true;
       Ok
         (at_scope_level
            (entry
               (Mode_rules.Binding.being_checked
                  (Scope.modes scope)
                  ~name:(Toplevel_binding.shown_name toplevel)
                  ~loc)))
     | Some _ when not (Toplevel_binding.is_mut toplevel) ->
       (* Its mode isn't known yet, so the code refers to it by symbol: the
          quote's value doesn't depend on [toplevel], so neither does its
          component, which may be finished first. So the use is of a type of its
          own, generalized only with [toplevel]'s component. *)
       let ty = Uses.quoted_use t scope toplevel ~loc in
       Ok
         (at_scope_level
            (entry
               ~scheme:ty
               (Mode_rules.Binding.being_checked
                  (Scope.modes scope)
                  ~name:(Toplevel_binding.shown_name toplevel)
                  ~loc)))
     | None when scope.level < 0 ->
       (match Stack.top scope.program.splice_starts with
        | Some start when in_progress.index < start || scope.scc.lowlink < start
          -> raise Program_env.Uses_unfinished
        | Some _ | None ->
          error
            ~loc
            (Compile_time_use_of_toplevel_being_checked
               (Typed.Toplevel_ident.name toplevel.ident)))
     | Some _ | None ->
       (* [toplevel] is in the component being checked, so this is a recursive
          reference. A function captures nothing (toplevels are referred to by
          symbol), so its mode is already known. *)
       in_progress.recursive <- true;
       Scc_frame.depends_on scope.scc ~lowlink:in_progress.index;
       (* Where either may splice code into a quote, another member's uses are
          of a type of their own, unified with [toplevel]'s once the component
          is inferred: so what a member's definition infers, as what its splices
          bind, is of it alone. Elsewhere that is unobservable, and the type is
          shared at once, so that a mismatch is reported where it is made. *)
       let scheme =
         match scope.scc.kind with
         | Toplevel user
           when in_progress.index <> scope.scc.id
                && (Toplevel_binding.has_quoted_splice user
                    || Toplevel_binding.has_quoted_splice toplevel) ->
           Scc_frame.sibling_use scope.scc toplevel ~create:(fun () ->
             Quoted_use.create
               ~awaited:toplevel.ident
               ~ty:(Type.TVar (Fresh.var t ~rank:Scc_frame.toplevel_rank))
               ~loc
               ~reporter:(Scope.reporter scope))
         | Toplevel _ | Code _ -> in_progress.ty
       in
       Ok
         (entry
            ~scheme
            ~defining:(not (Toplevel_binding.is_function toplevel))
            in_progress.mode))
  | Unchecked ->
    Scc_frame.absorb scope.scc ~child:(check_toplevel t scope.program toplevel);
    toplevel_entry t scope toplevel ~loc

and check_toplevel t program (toplevel : Toplevel_binding.t) : Scc_frame.t =
  let index = Fresh.id t in
  Var_layout.within (Type_env.layouts program.type_env) ~first_id:index
  @@ fun layouts ->
  let scc = Scc_frame.create index (Toplevel toplevel) in
  Scc_frame.add_pending scc toplevel;
  Program_env.with_muted
    program
    (Module_scope.in_instance toplevel.module_)
    ~f:(fun () ->
      Stack.push program.checking scc;
      Exn.protect
        ~finally:(fun () ->
          ignore (Stack.pop_exn program.checking : Scc_frame.t))
        ~f:(fun () ->
          Imports.within program.imports (Toplevel toplevel.ident) ~f:(fun () ->
            check_toplevel_in t program toplevel scc ~index ~layouts)))

and check_toplevel_in
  t
  program
  (toplevel : Toplevel_binding.t)
  scc
  ~index
  ~layouts
  =
  Type_env.with_viewpoint program.type_env toplevel.module_
  @@ fun () ->
  let unfinished = Stack.length program.unfinished in
  let mark = Program_env.mark program in
  let rank = Scc_frame.toplevel_rank in
  let sites =
    Allocation_sites.create toplevel.ident ~fresh:(fun () ->
      Program_env.allocation_id program)
  in
  let scope =
    { Scope.program
    ; level = 0
    ; rank
    ; locals = Env.create ()
    ; quote = None
    ; module_ = toplevel.module_
    ; scc
    ; annotation_vars =
        Type_env.Annotation_vars.create
          ~signature:toplevel.declared
          program.type_env
          ~rank
    ; in_expect_test = false
    ; generated = toplevel.generated
    ; syntax_splice = None
    ; locks = []
    ; params = []
    ; allocations = Some sites
    ; owner = None
    ; uses = Uses.of_code program scc
    ; pending_splices = Pending_splices.create ()
    ; expansion = false
    ; warnings = Module_scope.warnings toplevel.module_
    ; check_modes = true
    }
  in
  let modes = Scope.modes scope in
  let fn =
    Function_type.create
      ~result:(if Toplevel_binding.is_mut toplevel then `Join else `Fresh)
      ~c_export:(Option.is_some toplevel.export)
      t
      scope
      ~args:(List.map (Toplevel_binding.args toplevel) ~f:Source.Expr.binding)
      ~annot:toplevel.annot
      ~res_mode:
        (if Toplevel_binding.is_function toplevel then toplevel.mode else None)
      ~body:(Source.Expr.Syntax toplevel.expr)
      ~loc:(Toplevel_binding.error_loc toplevel)
  in
  let { Function_type.args; res_ty; ty; export_c_ints; _ } = fn in
  match toplevel.state with
  | In_progress _ | Done _ ->
    (* Checked while elaborating its annotations, through a type splice that
       uses it: the cycle is reported. *)
    Scc_frame.create index (Toplevel toplevel)
  | Unchecked ->
    Stack.push program.unfinished ty;
    let loc = Toplevel_binding.error_loc toplevel in
    let name = Toplevel_binding.shown_name toplevel in
    let rules =
      if toplevel.declared
      then
        Mode_rules.Toplevel.declared
          modes
          ~mut:(Toplevel_binding.is_mut toplevel)
          (Option.value_exn toplevel.mode)
          ~var:(Scope.mode_var scope)
          ~name
          ~loc
      else
        Mode_rules.Toplevel.create
          modes
          ~is_function:(Toplevel_binding.is_function toplevel)
          ~mut:(Toplevel_binding.is_mut toplevel)
          toplevel.mode
          ~var:(Scope.mode_var scope)
          ~name
          ~loc
    in
    Toplevel_binding.set_state
      toplevel
      (In_progress
         { index
         ; ty
         ; args = List.map args ~f:fst
         ; mode = rules.binding
         ; init_mode = rules.value
         ; held = rules.held
         ; body = None
         ; partials = []
         ; recursive = false
         ; sites
         ; export_c_ints
         });
    let body =
      match
        match toplevel.kind with
        | External external_ -> check_external t scope external_ ~ty:res_ty
        | Function _ ->
          let body, partials =
            check_body t scope ~closure:rules.value ~fn ~loc:toplevel.expr.loc
          in
          (match toplevel.state with
           | In_progress in_progress -> in_progress.partials <- partials
           | Unchecked | Done _ -> ());
          body
        | Value ->
          check_expr
            ~alias:true
            t
            scope
            ~at:rules.expected
            ~expr:(Source.Expr.Syntax toplevel.expr)
            ~ty:res_ty
        | Mut ->
          check_expr
            t
            scope
            ~at:rules.expected
            ~expr:(Source.Expr.Syntax toplevel.expr)
            ~ty:res_ty
      with
      | body -> body
      | exception Program_env.Uses_unfinished ->
        abandon program scc ~unfinished;
        raise Program_env.Uses_unfinished
    in
    Pending_splices.settle scope.pending_splices;
    Uses.code_checked t scope;
    Mode_rules.Toplevel.outlives modes rules ~ty ~name ~loc;
    Option.iter
      (Program_env.reported_since program ~since:mark)
      ~f:(Component.fail scc.component);
    (match toplevel.state with
     | In_progress in_progress -> in_progress.body <- Some body
     | Unchecked | Done _ ->
       raise_s
         [%message
           "check_toplevel: not in progress" (toplevel : Toplevel_binding.t)]);
    if scc.lowlink = index
    then (
      let members = scc.pending in
      Scc_finish.finish_scc
        t
        program
        members
        ~layouts
        ~component:scc.component
        ~quoting:scc.quoting
        ~siblings:(Scc_frame.siblings scc)
        ~reopened:scc.reopened;
      Scc_frame.clear scc;
      while Stack.length program.unfinished > unfinished do
        Unify.lower_ty ~rank:0 (Stack.pop_exn program.unfinished)
      done;
      Scc_finish.settle t program members);
    scc

(* Its modes are as declared: C code is trusted to keep to them. *)
and check_external
  t
  (scope : Scope.t)
  ({ ty = declared; symbol; at_compile_time } : Toplevel_binding.External.t)
  ~ty
  : Typed.Expr.t
  =
  let loc = Loc.merge declared.loc symbol.loc in
  let error error =
    ignore (Scope.report scope error : Error_sink.Reported.t);
    ignore (Scope.unifies t scope ~ty1:ty ~ty2:Type.error ~loc : bool);
    { Typed.Expr.desc = Error []; ty; loc; made = Typed.Expr.Made.none }
  in
  match
    Type_env.elaborate_declared scope.program.type_env scope.module_ declared
  with
  | Error e -> error e
  | Ok _ when String.is_empty symbol.txt || String.mem symbol.txt '\000' ->
    error
      (Typecheck_error.create
         ~loc:symbol.loc
         (Invalid_external_symbol symbol.txt))
  | Ok declared_ty ->
    (match C_signature.of_type declared_ty with
     | Error problem ->
       error
         (Typecheck_error.create
            ~loc:declared.loc
            (Invalid_external { symbol = symbol.txt; problem }))
     | Ok signature ->
       ignore
         (Scope.unifies
            t
            scope
            ~ty1:ty
            ~ty2:(C_signature.value_type declared_ty)
            ~loc
          : bool);
       { desc = External { symbol = symbol.txt; signature; at_compile_time }
       ; ty
       ; loc
       ; made = Typed.Expr.Made.none
       })

(* Abandons the toplevels of [scc] with the splice whose code reached them, to
   be checked anew. *)
and abandon (program : Program_env.t) (scc : Scc_frame.t) ~unfinished =
  Component.abandon scc.component;
  List.iter scc.pending ~f:(fun (toplevel : Toplevel_binding.t) ->
    Toplevel_binding.set_state toplevel Unchecked);
  Scc_frame.clear scc;
  while Stack.length program.unfinished > unfinished do
    ignore (Stack.pop_exn program.unfinished : Type.ty)
  done

(* A function's body, in a closure of mode [closure]. Its parameters are of the
   modes of its arrows' arguments, and its value of the last one's result. The
   closure of a partial application holds what the function captures and the
   arguments given so far. With the sites of those, as
   [Typed.Expr.Made.partials]. *)
and check_body t (scope : Scope.t) ~closure ~(fn : Function_type.t) ~loc =
  let partials =
    Mode_rules.Function.partial_applications
      (Scope.modes scope)
      ~closure
      ~arg_modes:fn.arg_modes
      ~partial_modes:fn.partial_modes
      ~loc
  in
  let fn_params = Function_type.params fn in
  let scope =
    { (Scope.enter_closure t scope closure) with
      params =
        List.map2_exn
          fn_params
          fn.arg_modes
          ~f:(fun (param : Function_type.Param.t) mode ->
            { Scope.Param.ty = param.ty; mode })
        @ scope.params
    }
  in
  let modes = Scope.modes scope in
  let body =
    Mode_rules.Function.body
      modes
      ~res_mode:fn.res_mode
      ~ty:fn.res_ty
      (fun at ->
         let params =
           List.filter_map
             (List.zip_exn fn_params fn.arg_modes)
             ~f:(fun ((param : Function_type.Param.t), arg_mode) ->
               Option.map param.binding_name ~f:(fun name ->
                 let mode =
                   Mode_rules.Function.param modes ~arg_mode ~name ~loc
                 in
                 ( name
                 , Scope.entry scope ~ident:param.ident ~scheme:param.ty ~mode )))
         in
         Env.with_bindings scope.locals params ~f:(fun () ->
           check_expr t scope ~at ~expr:fn.body ~ty:fn.res_ty))
  in
  ( List.fold_right
      fn.inner
      ~init:body
      ~f:(fun { Function_type.Level.args; annots; ty; loc } body ->
        { Typed.Expr.desc =
            Fun
              { args = Nonempty_list.of_list_exn (List.map args ~f:fst)
              ; annots
              ; body
              }
        ; ty
        ; loc
        ; made = Typed.Expr.Made.none
        })
  , partials )

and with_bindings (scope : Scope.t) bindings ~f =
  Env.with_bindings
    scope.locals
    (List.map bindings ~f:(fun ((ident : Typed.Ident.t), ty, mode) ->
       Typed.Ident.to_string ident, Scope.entry scope ~ident ~scheme:ty ~mode))
    ~f

(* Decoded code is checked at the types it recorded of its nodes: the types its
   instance had them at, which this check, of the same code, must find too (see
   [docs/plans.md], "Code wire format"). *)
and expr_type ?expected ?hint ?applied ?alias t (scope : Scope.t) ~at ~expr =
  let typed =
    expr_type_of_view ?expected ?hint ?applied ?alias t scope ~at ~expr
  in
  match Source.Expr.recorded expr ~rank:scope.rank with
  | None -> typed
  | Some recorded -> at_recorded t scope typed ~recorded

and at_recorded t scope (typed : Typed.Expr.t) ~recorded =
  match
    Type_env.with_viewpoint scope.program.type_env scope.module_ (fun () ->
      Unify.unify_ty t ~ty1:typed.ty ~ty2:recorded)
  with
  | Ok () -> typed
  | Error error ->
    ignore
      (Scope.report
         scope
         (Typecheck_error.unification_error ~loc:typed.loc error)
       : Error_sink.Reported.t);
    { typed with desc = Error [ typed ]; ty = Type.error }

(* What fails to check is reported, and becomes [Error] of its parts that did,
   of type [Type.error]. Unless [hint] is [Required], [expected] is only what
   [expr] is likely to be, so it isn't unified with what may turn out to be
   something else. *)
and expr_type_of_view
  ?expected
  ?(hint = Expectation.Required)
  ?(applied = false)
  ?(alias = false)
  t
  (scope : Scope.t)
  ~(at : Mode_rules.Expected.t)
  ~(expr : Source.Expr.t)
  : Typed.Expr.t
  =
  let modes = Scope.modes scope in
  let loc = Source.Expr.loc expr in
  let node = expr_node ~loc in
  let fail = expr_fail scope ~loc in
  let discarded = discarded t scope in
  let infer exprs = List.map exprs ~f:discarded in
  let part ?ty modality check = Mode_rules.part ?ty modes at modality check in
  let tys = List.map ~f:(fun (expr : Typed.Expr.t) -> expr.ty) in
  let labelled_tys =
    List.map ~f:(fun (label, (expr : Typed.Expr.t)) -> label, expr.ty)
  in
  match Source.Expr.view expr with
  | Lit l -> node (Lit l) (Syntax.Lit.ty l)
  | Error ->
    Program_env.mark_syntax_errors scope.program;
    node (Error []) Type.error
  | Expect expected ->
    (* Only where it runs as part of the test: not at compile time nor in code. *)
    if Option.is_some scope.syntax_splice
    then fail (Typecheck_error.create ~loc Expect_in_syntax_splice)
    else if scope.in_expect_test
            && scope.level = 0
            && Option.is_none scope.quote
    then node (Expect expected) Type.unit
    else fail (Typecheck_error.create ~loc Expect_outside_expect_test)
  | Struct_quote toplevels ->
    (match Struct_quote.expand toplevels ~loc with
     | Ok expanded ->
       expr_type ?expected ~hint t scope ~at ~expr:(Source.Expr.Syntax expanded)
     | Error (loc, message) ->
       fail (Typecheck_error.create ~loc (Malformed_struct_quote message)))
  | Type ty ->
    (match
       Type_env.elaborate
         scope.program.type_env
         scope.module_
         (Type_env.Annotation_vars.create
            scope.program.type_env
            ~rank:scope.rank)
         ty
         ~splices:(Scope.splices scope)
     with
     | Error error -> fail error
     | Ok (elaborated, resolved) ->
       node
         (Type resolved)
         (TCon (Prelude_name.Stag.Type.t, [ ATy elaborated ])))
  | Var (Path (path, annot)) ->
    (match
       Mode_rules.annotated_use
         modes
         at
         ~annot:annot.mode
         ~var:(Scope.mode_var scope)
         ~loc
         (fun at ->
            let%map.Result ty, var_ref, views =
              match path with
              | Path _ | Root _ | Resolved_module _ ->
                named_var_type t scope ~at ~path ~loc
              | Resolved decl ->
                let%map.Result ty, var_ref =
                  resolved_value_type t scope ~at decl ~loc
                in
                ty, var_ref, decl.views
            in
            node (Var (var_ref, views)) ty)
     with
     | Error error -> fail error
     | Ok var ->
       let annotated = Option.is_some annot.ty || Option.is_some annot.mode in
       let var =
         if applied && not annotated
         then var
         else Prim_types.value_sites ~alias:(alias && not annotated) scope var
       in
       annotate
         t
         scope
         var
         annot
         ~elaborated:(Option.map annot.ty ~f:(Scope.elaborate_resolved scope))
         ~loc)
  | Marked (Nontail, inner) ->
    let inner =
      expr_type
        ?expected
        ~hint
        t
        scope
        ~at:(Mode_rules.Expected.nontail at)
        ~expr:inner
    in
    node (Marked (Nontail, inner)) inner.ty
  | Marked (Stack, inner) ->
    (match
       Mode_rules.Alloc.stack modes at ~loc (fun at ->
         expr_type ?expected ~hint t scope ~at ~expr:inner)
     with
     | Ok inner -> node (Marked (Stack, inner)) inner.ty
     | Error inner ->
       fail
         ~children:[ inner ]
         (Typecheck_error.create ~loc Stack_not_on_allocation))
  | Marked (Region, inner) ->
    let inner =
      Mode_rules.region modes at ~loc (fun at ->
        expr_type
          ?expected
          ~hint
          t
          { scope with
            locks = { Env.Lock.id = Fresh.id t; kind = Region } :: scope.locks
          }
          ~at
          ~expr:inner)
    in
    node (Marked (Region, inner)) inner.ty
  | Marked (Exclave, inner) ->
    (match
       Mode_rules.exclave modes at ~loc (fun at ->
         expr_type
           ?expected
           ~hint
           t
           { scope with
             locks = { Env.Lock.id = Fresh.id t; kind = Exclave } :: scope.locks
           }
           ~at
           ~expr:inner)
     with
     | Some inner -> node (Marked (Exclave, inner)) inner.ty
     | None ->
       fail
         ~children:[ discarded inner ]
         (Typecheck_error.create ~loc Exclave_not_in_tail_position))
  | Annotated (var, annot) ->
    let elaborated = Option.map annot.ty ~f:(Scope.elaborate_resolved scope) in
    let expected =
      match elaborated with
      | Some (Ok (annot_ty, _)) -> Some annot_ty
      | Some (Error _) | None -> None
    in
    let var =
      Mode_rules.annotated_use
        modes
        at
        ~annot:annot.mode
        ~var:(Scope.mode_var scope)
        ~loc
        (fun at -> Ok (expr_type ?expected t scope ~at ~expr:var))
      |> Result.ok_exn
    in
    annotate t scope var annot ~elaborated ~loc
  | Forget (names, body) ->
    Duplicates.report scope names ~error:(fun name -> Duplicate_forget name);
    Env.forgetting
      scope.locals
      (List.map names ~f:(fun (name : Syntax.Name.t) -> name.txt))
      ~level:scope.level
      ~f:(fun () -> expr_type t scope ~at ~expr:body)
  | Attributed (inner, attribute) ->
    let rec peel expr acc =
      match Source.Expr.view expr with
      | Attributed (inner, attr) -> peel inner (attr :: acc)
      | _ -> expr, acc
    in
    let inner, attributes = peel inner [ attribute ] in
    expr_type
      ?expected
      ~hint
      ~applied
      ~alias
      t
      { scope with
        warnings = Syntax.Attribute.apply_warnings attributes scope.warnings
      }
      ~at
      ~expr:inner
  | Var (Ref (var_ref, views)) ->
    (match var_ref_type t scope ~at ~views var_ref ~loc with
     | Error error -> fail error
     | Ok (ty, var_ref) ->
       let var = node (Var (var_ref, views)) ty in
       if applied then var else Prim_types.value_sites ~alias scope var)
  | App (f, x) -> application_type ?expected ~hint ~applied t scope ~at ~loc f x
  | Let { binder; nonrec_; args; annot; mode = mode_annot; body; in_ } ->
    let_type
      ?expected
      ~hint
      t
      scope
      ~at
      ~loc
      ~nonrec_
      ~binder
      ~args
      ~annot
      ~mode_annot
      ~body
      ~in_
  | Seq (first, second) ->
    let first, (_ : Mode.Var.t) =
      Mode_rules.evaluate modes at ~loc ~why:"it is sequenced" (fun first_at ->
        check_expr t scope ~at:first_at ~expr:first ~ty:(Scope.fresh_ty t scope))
    in
    let second =
      expr_type
        t
        scope
        ~at:(Mode_rules.Expected.whole at)
        ~expr:second
        ?expected
        ~hint
    in
    node (Seq (first, second)) second.ty
  | Let_mut { binder; annot; mode = held_annot; body; in_ } ->
    let_mut_type
      ?expected
      ~hint
      t
      scope
      ~at
      ~loc
      ~binder
      ~annot
      ~held_annot
      ~body
      ~in_
  | Assign (var, value) -> assign_type t scope ~at ~loc var value
  | Fun { args; body } ->
    let fn =
      Function_type.create t scope ~args ~annot:None ~res_mode:None ~body ~loc
    in
    let { Function_type.args; annots; ty; _ } = fn in
    (* The parameters' types are known before the body is checked where they are
       expected, so that what crosses modes by its type does: [f (fun x -> ...)]
       with [f]'s type known. Used at it by variance, as the caller will: made
       equal, a later arm would be bound to an earlier one's modes. A mismatch
       is left to the caller to report. *)
    (match
       Option.bind expected ~f:(fun expected ->
         Pattern_check.either_known expected None)
     with
     | Some expected
       when Expectation.is_required hint && not (Unify.clash expected ty) ->
       ignore (Unify.sub_ty t ~lower:ty ~upper:expected : (unit, _) Result.t)
     | Some _ | None -> ());
    let (body, partials), made =
      Mode_rules.Alloc.closure modes at ~loc (fun closure ->
        check_body t scope ~closure ~fn ~loc)
    in
    node
      ~made:{ Typed.Expr.Made.none with made; partials }
      (Fun
         { args = Nonempty_list.of_list_exn (List.map args ~f:fst)
         ; annots
         ; body
         })
      ty
  | Quote expr -> quote_type ?expected ~hint t scope ~at ~loc expr
  | In_viewpoint { viewpoint; sealed_ty; expr } ->
    in_viewpoint_type
      ?expected
      ~hint
      t
      scope
      ~at
      ~loc
      ~viewpoint
      ~sealed_ty
      expr
  | Splice { code; subs } ->
    splice_type ?expected ~hint t scope ~at ~loc ~expr ~code ~subs
  | Deref pointer ->
    deref_type ?expected ~hint t scope ~at ~loc (`Pointer pointer)
  | At_offset (place, offset) ->
    deref_type ?expected ~hint t scope ~at ~loc (`Place_offset (place, offset))
  | Addr place -> address_type t scope ~at ~loc place
  | Offset steps -> offset_type ?expected t scope ~loc steps
  | Ptr_at (pointer, offset) ->
    let pointer = expr_type t scope ~at ~expr:pointer in
    offset_pointer t scope ~at ~loc pointer offset
  | Store (target, value) ->
    let rec under_deref (expr : Source.Expr.t) =
      match Source.Expr.view expr with
      | Deref _ | At_offset _ -> true
      | Field (inner, _) | Poly_field (inner, _) -> under_deref inner
      | _ -> false
    in
    if not (under_deref target)
    then
      fail
        ~children:[ discarded target ]
        (Typecheck_error.create ~loc Store_not_through_pointer)
    else (
      (* The cell stored into is that of the pointer dereferenced last, then the
         fields of its value stored into. *)
      let rec stored (expr : Typed.Expr.t) =
        match expr.desc with
        | Deref pointer ->
          Modality.of_cell
            (Option.value_map
               (Type.of_ptr pointer.ty)
               ~default:Mode_arg.gc
               ~f:snd)
        | Field (inner, field) ->
          Modality.compose
            (stored inner)
            (Uses.field_modality scope field ~record:inner.ty)
        | Poly_field (inner, _) -> stored inner
        | _ -> Modality.of_cell Mode_arg.gc
      in
      let target, value =
        Mode_rules.store
          modes
          at
          ~loc
          ~target:(fun at ->
            let target = expr_type t scope ~at ~expr:target in
            let rec through_box (expr : Typed.Expr.t) =
              match expr.desc with
              | Deref pointer -> Option.is_some (Type.of_box pointer.ty)
              | Field (inner, _) | Poly_field (inner, _) -> through_box inner
              | _ -> false
            in
            if through_box target
            then
              ignore
                (Scope.report scope (Typecheck_error.create ~loc Store_into_box)
                 : Error_sink.Reported.t);
            target, stored target)
          ~value:(fun at ~ty -> check_expr t scope ~at ~expr:value ~ty)
      in
      node (Store (target, value)) Type.unit)
  | Array items ->
    let elem_ty =
      match Option.bind expected ~f:Type.of_array with
      | Some elem -> elem
      | None -> Scope.fresh_ty t scope
    in
    let items, made =
      Mode_rules.array_literal
        modes
        at
        ~loc
        ~elem_ty
        ~items:
          (List.map items ~f:(fun item sub ->
             check_expr t scope ~at:sub ~expr:item ~ty:elem_ty))
    in
    node
      ~made:{ Typed.Expr.Made.none with made }
      (Array items)
      (Type.array elem_ty)
  | Index (arr, idx) ->
    let elem_ty = Scope.fresh_ty t scope in
    let arr, idx =
      Mode_rules.array_index
        modes
        at
        ~loc
        ~elem_ty
        ~arr:(fun sub ->
          check_expr
            t
            scope
            ~at:sub
            ~expr:arr
            ~ty:(Type.array elem_ty)
            ?expected:(Option.map expected ~f:Type.array)
            ~hint:Expectation.Hint)
        ~idx:(fun sub -> check_expr t scope ~at:sub ~expr:idx ~ty:Type.int)
    in
    node (Index (arr, idx)) elem_ty
  | Index_set (arr, idx, value) ->
    let elem_ty = Scope.fresh_ty t scope in
    let arr, idx, value =
      Mode_rules.array_index_set
        modes
        at
        ~loc
        ~arr:(fun sub ->
          check_expr t scope ~at:sub ~expr:arr ~ty:(Type.array elem_ty))
        ~idx:(fun sub -> check_expr t scope ~at:sub ~expr:idx ~ty:Type.int)
        ~elem_ty
        ~value:(fun sub -> check_expr t scope ~at:sub ~expr:value ~ty:elem_ty)
    in
    node (Index_set (arr, idx, value)) Type.unit
  | Tuple exprs ->
    let parts = Mode_rules.Parts.create modes at in
    let exprs =
      List.zip_exn
        exprs
        (Pattern_check.tuple_components expected (List.length exprs))
      |> List.mapi ~f:(fun index (expr, expected) ->
        Mode_rules.Parts.part parts (Index index) Modality.id (fun at ->
          expr_type t scope ~at ~expr ?expected ~hint))
    in
    Mode_rules.Parts.finish parts;
    node (Tuple exprs) (Type.TTuple (tys exprs))
  | Construct (constructor, args) ->
    (match
       Members.constructor_types
         t
         scope
         constructor
         ~args
         ~tuple:Source.Expr.tuple
         ~expected
         ~loc
     with
     | Error { kind = Unbound_constructor path; loc = error_loc; _ }
       when Module_scope.names_functor scope.module_ path ->
       (* [F(A).v]: its arguments are modules, not constructors. *)
       fail
         (Typecheck_error.create
            ~loc:error_loc
            (Functor_application_in_value_path (Syntax.Decl_path.to_string path)))
         ~children:[]
     | Error error -> fail error ~children:(infer args)
     | Ok (constructor, args, result) ->
       let parts = Mode_rules.Parts.create modes at in
       let args =
         List.mapi args ~f:(fun index (expr, ty, modality) ->
           Mode_rules.Parts.part
             parts
             (Arg (constructor.name, index))
             modality
             ~ty
             (fun at -> check_expr t scope ~at ~expr ~ty))
       in
       Mode_rules.Parts.finish parts;
       node (Construct (constructor, args)) result)
  | Record fields ->
    (match
       Members.record_fields t scope fields ~all_required:true ~expected ~loc
     with
     | Error error -> fail error ~children:(infer (List.map fields ~f:snd))
     | Ok (record, record_type, fields, complete) ->
       let parts = Mode_rules.Parts.create modes at in
       let exprs =
         List.map fields ~f:(fun ((field : Typed.Field_ref.t), (expr, ty)) ->
           Mode_rules.Parts.part
             parts
             (Field (Typed.Field_ref.name field))
             (Uses.field_modality scope field ~record)
             ~ty
             (fun at -> check_expr t scope ~at ~expr ~ty))
       in
       if complete then Mode_rules.Parts.finish parts;
       if complete
       then
         node
           (Record
              { record = record_type
              ; fields = List.zip_exn (List.map fields ~f:fst) exprs
              })
           record
       else node (Error exprs) record)
  | Field (expr, field)
    when Option.is_some (Members.Known.unqualified_field field) ->
    let expr, field =
      Mode_rules.project modes at ~loc ~why:"its field is read" (fun at ->
        let expr = expr_type t scope ~at ~expr in
        match Members.field_type t scope field ~record:(Some expr.ty) ~loc with
        | Error error -> (expr, Error error), Modality.id, None
        | Ok ((field, record, _) as typed) ->
          ( (expr, Ok typed)
          , Uses.field_modality scope field ~record
          , Some (Mode_shape.Step.Field (Typed.Field_ref.name field)) ))
    in
    (match field with
     | Error error -> fail error ~children:[ expr ]
     | Ok (field, record, field_ty) ->
       let field = node (Field (expr, field)) field_ty in
       if Scope.unifies t scope ~ty1:record ~ty2:expr.ty ~loc:expr.loc
       then field
       else node (Error [ field ]) Type.error)
  | Field (expr, field) ->
    (match Members.field_type t scope field ~record:None ~loc with
     | Error error -> fail error ~children:(infer [ expr ])
     | Ok (field, record, field_ty) ->
       let expr =
         Mode_rules.project modes at ~loc ~why:"its field is read" (fun at ->
           ( check_expr t scope ~at ~expr ~ty:record
           , Uses.field_modality scope field ~record
           , Some (Mode_shape.Step.Field (Typed.Field_ref.name field)) ))
       in
       node (Field (expr, field)) field_ty)
  | Record_update (expr, fields) ->
    record_update_type ?expected t scope ~at ~loc expr fields
  | Match { scrutinee = expr; cases; exception_cases } ->
    match_type
      ?expected
      ~hint
      t
      scope
      ~at
      ~loc
      ~scrutinee:expr
      ~cases
      ~exception_cases
  | Poly_record fields ->
    let parts = Mode_rules.Parts.create modes at in
    let fields = labelled_types t scope ~parts fields ~expected ~hint in
    Mode_rules.Parts.finish parts;
    node
      (Poly_record fields)
      (Fresh.record t (Poly_row.present (labelled_tys fields) ~tail:REmpty))
  | Poly_field (expr, label) ->
    let ty = Scope.fresh_ty t scope in
    let row, (_ : Type.row) = Poly_row.open_ t scope [ label, ty ] in
    let expr =
      Mode_rules.project modes at ~loc ~why:"its field is read" (fun at ->
        ( check_expr t scope ~at ~expr ~ty:(Fresh.record t row)
        , Modality.id
        , Some (Mode_shape.Step.Label label) ))
    in
    node (Poly_field (expr, label)) ty
  | Poly_extend (fields, expr) ->
    let fields =
      labelled_types
        t
        scope
        ~parts:(Mode_rules.Parts.create modes at)
        fields
        ~expected
        ~hint
    in
    let rest = Scope.fresh_row t scope in
    let expr =
      part Modality.id (fun at ->
        check_expr t scope ~at ~expr ~ty:(Fresh.record t rest))
    in
    node
      (Poly_extend (fields, expr))
      (Fresh.record t (Poly_row.present (labelled_tys fields) ~tail:rest))
  | Poly_restrict (expr, label) ->
    let row, rest = Poly_row.open_ t scope [ label, Scope.fresh_ty t scope ] in
    let expr =
      part Modality.id (fun at ->
        check_expr t scope ~at ~expr ~ty:(Fresh.record t row))
    in
    node (Poly_restrict (expr, label)) (Fresh.record t rest)
  | Poly_update (expr, fields) ->
    let fields =
      labelled_types
        t
        scope
        ~parts:(Mode_rules.Parts.create modes at)
        fields
        ~expected
        ~hint
    in
    let row, rest =
      Poly_row.open_
        t
        scope
        (List.map fields ~f:(fun (label, _) -> label, Scope.fresh_ty t scope))
    in
    let expr =
      part Modality.id (fun at ->
        check_expr t scope ~at ~expr ~ty:(Fresh.record t row))
    in
    node
      (Poly_update (expr, fields))
      (Fresh.record t (Poly_row.present (labelled_tys fields) ~tail:rest))
  | Poly_variant (tag, arg) ->
    let parts = Mode_rules.Parts.create modes at in
    let arg =
      Option.map arg ~f:(fun expr ->
        Mode_rules.Parts.part parts (Tag tag) Modality.id (fun at ->
          expr_type
            t
            scope
            ~at
            ~expr
            ?expected:(Pattern_check.row_entry expected `Variant ~label:tag)
            ~hint))
    in
    Mode_rules.Parts.finish parts;
    let arg_ty =
      Option.value_map arg ~default:Type.unit ~f:(fun (expr : Typed.Expr.t) ->
        expr.ty)
    in
    node (Poly_variant (tag, arg)) (Poly_row.variant t scope ~tag ~arg:arg_ty)

(* Only checked for its errors, as what it is part of did not check. *)
and discarded t scope expr =
  expr_type t scope ~at:(Mode_rules.Expected.fresh (Scope.modes scope)) ~expr

and application_type
  ?expected
  ~hint
  ~applied
  t
  (scope : Scope.t)
  ~(at : Mode_rules.Expected.t)
  ~loc
  f
  x
  =
  let modes = Scope.modes scope in
  let node = expr_node ~loc in
  Mode_rules.runs modes at Portable ~loc ~why:"it applies a function";
  let a = Scope.fresh_ty t scope in
  let b = Scope.fresh_ty t scope in
  let arg_mode = Scope.arrow_mode scope in
  let res_mode = Scope.arrow_mode scope in
  let curry = Scope.arrow_mode scope in
  let curried =
    match Source.Expr.view f with
    | App _ -> true
    | _ -> false
  in
  (* The expected result is known before the argument, which may need it:
     [Ptr.make (C x)] resolves [C] in the expected pointee type. A clash is left
     to whoever expects the result to report. A hint is only taken once the
     result is known to be of its form, as a variable may become another type: a
     toplevel splice's code may be syntax. *)
  let result_matches_expected () =
    match expected with
    | Some expected
      when (not (Unify.clash expected b))
           && not
                ((not (Expectation.is_required hint))
                 &&
                 match Type.canonical_ty b with
                 | TVar _ -> true
                 | _ -> false) ->
      Scope.subtypes t scope ~lower:b ~upper:expected ~loc
    | Some _ | None -> true
  in
  let result_matches = ref true in
  let f, x, allocation =
    Mode_rules.apply
      modes
      at
      ~loc
      ~curried
      ~arg_mode
      ~res_mode
      ~curry
      ~arg_ty:a
      ~res_ty:b
      ~callee:(fun at ->
        let (f : Typed.Expr.t) =
          check_expr
            ~applied:true
            t
            scope
            ~at
            ~expr:f
            ~ty:
              (TArrow
                 ( a
                 , b
                 , { arg = Var arg_mode; res = Var res_mode; curry = Var curry }
                 ))
        in
        let allocation : Typed.Allocation.Kind.t option =
          match
            f.desc, Prim_types.prim_head f, Prim_types.intrinsic_head scope f
          with
          | _, Some (prim, _, args), _
            when (not applied) && args + 1 < Prim.arity prim ->
            Some Partial_application
          | _, _, Some (intrinsic, _, args) ->
            let given = args + 1 in
            let arity = Intrinsic.arity intrinsic in
            if given < arity
            then
              Option.some_if
                (not applied)
                Typed.Allocation.Kind.Partial_application
            else if given = arity
            then Prim_types.intrinsic_result_allocation intrinsic
            else None
          | Var (Prim _, _), _, _ -> None
          | Var (var, _), _, _ -> Prim_types.value_allocation scope var
          | _ -> None
        in
        f, allocation)
      ~arg:(fun x_at ->
        result_matches := result_matches_expected ();
        check_expr t scope ~at:x_at ~expr:x ~ty:a)
  in
  let made =
    let record_partial (head : Typed.Expr.t) ~arity ~args ~include_final =
      let given = args + 1 in
      let last = if include_final then arity else arity - 1 in
      let remaining =
        List.init
          (Int.max 0 (last - given))
          ~f:(fun i -> Prim_types.prim_partial head.ty ~args:(given + 1 + i))
        |> List.filter_opt
      in
      Option.bind
        (Prim_types.prim_partial head.ty ~args:given)
        ~f:(fun partial ->
          let made =
            Mode_rules.Alloc.pointer
              modes
              at
              ~loc
              ~kind:Partial_application
              partial
          in
          if not (List.is_empty remaining)
          then
            ignore
              (Mode_rules.Alloc.on_heap
                 ~held:
                   (List.map remaining ~f:(fun mode ->
                      Arrow_modes.Side.Var mode, None))
                 modes
                 ~loc
                 ~kind:Partial_application
               : Typed.Allocation.Id.t option);
          made)
    in
    match
      allocation, Prim_types.prim_head f, Prim_types.intrinsic_head scope f
    with
    | Some Partial_application, Some (prim, head, args), _ ->
      record_partial head ~arity:(Prim.arity prim) ~args ~include_final:false
    | Some Partial_application, _, Some (intrinsic, head, args) ->
      record_partial
        head
        ~arity:(Intrinsic.arity intrinsic)
        ~args
        ~include_final:
          (Option.is_some (Prim_types.intrinsic_result_allocation intrinsic))
    | Some ((Box | Pointer | Array) as kind), _, _ ->
      Mode_rules.Alloc.pointer modes at ~loc ~kind res_mode
    | (Some _ | None), _, _ -> None
  in
  let static_buf =
    match Prim_types.intrinsic_head scope f with
    | Some (Raw_ptr_static_buf, _, 0) ->
      Some (Program_env.allocation_id scope.program)
    | Some _ | None -> None
  in
  if !result_matches
  then node ~made:{ Typed.Expr.Made.none with made; static_buf } (App (f, x)) b
  else node (Error [ f; x ]) Type.error

and let_type
  ?expected
  ~hint
  t
  (scope : Scope.t)
  ~(at : Mode_rules.Expected.t)
  ~loc
  ~nonrec_
  ~binder
  ~args
  ~annot
  ~mode_annot
  ~body
  ~in_
  =
  let modes = Scope.modes scope in
  let node = expr_node ~loc in
  let inner =
    { scope with
      rank = scope.rank + 1
    ; uses = Local_uses.enter scope.uses
    ; pending_splices = Pending_splices.create ()
    }
  in
  let is_function = not (List.is_empty args) in
  let name = Source.Binder.name binder in
  let frame = ref None in
  Var_layout.within
    (Type_env.layouts scope.program.type_env)
    ~first_id:(Fresh.next_id t)
  @@ fun layouts ->
  let (fn, ident, body, made), shape =
    Mode_rules.evaluate_shaped
      modes
      at
      ~inner:(Scope.modes inner)
      ~loc
      ~why:(sprintf "%s is bound" name)
      (fun inner_at ->
         let fn =
           Function_type.create
             t
             inner
             ~args
             ~annot
             ~res_mode:(if is_function then mode_annot else None)
             ~body
             ~loc
         in
         let ident =
           Program_env.bind scope.program binder fn.ty ~level:scope.level
         in
         (* Its function's sites, or its value's, are its own if it is
            generalized. *)
         frame
         := Option.map scope.allocations ~f:(fun sites ->
              Allocation_sites.frame
                sites
                ~parent:scope.owner
                ~name
                ~loc
                ~ty:fn.ty);
         let own =
           { inner with owner = Option.first_some !frame inner.owner }
         in
         let defining mode ~f =
           match Source.Binder.binding_name binder with
           | None -> f ()
           | Some name ->
             if nonrec_
             then f ()
             else
               Env.with_bindings
                 scope.locals
                 [ ( name
                   , Scope.entry scope ~defining:true ~ident ~scheme:fn.ty ~mode
                   )
                 ]
                 ~f
         in
         (* A closure may refer to itself, but a value referring to itself is
            not known yet, as a [let rec]'s isn't. *)
         match fn.args with
         | [] ->
           let since = Program_env.mark scope.program in
           let body =
             defining
               (Mode_rules.Binding.defining modes inner_at ~name ~loc)
               ~f:(fun () ->
                 check_expr t own ~at:inner_at ~expr:body ~ty:fn.res_ty)
           in
           check_self_uses scope ~since ~body ~ident;
           fn, ident, body, Typed.Expr.Made.none
         | _ :: _ ->
           let (body, partials), made =
             Mode_rules.Alloc.closure
               (Scope.modes inner)
               inner_at
               ~loc
               (fun closure ->
                  defining (Mode_rules.Binding.closure closure) ~f:(fun () ->
                    check_body t own ~closure ~fn ~loc))
           in
           fn, ident, body, { Typed.Expr.Made.none with made; partials })
  in
  let mode = shape.whole in
  let { Function_type.args = arg_types; annots; result_annot; ty; _ } = fn in
  let args = List.map arg_types ~f:fst in
  (* Its splices' entries may make its mode one not generalized. *)
  Pending_splices.settle inner.pending_splices;
  let generalized = Uses.generalizes scope mode ~is_function ~loc in
  let decided errors =
    List.iter errors ~f:(fun error ->
      ignore (Scope.mode_holds scope ~loc (Error error) : bool))
  in
  (* The binding has the modes of [shape], which are of this rank, so a closure
     capturing it and generalized keeps their constraints with it. *)
  Mode_shape.lower_rank shape ~rank:scope.rank;
  (* The uses its definition made of toplevels being checked are generalized
     with it, each instance having its own (see [Local_uses]). *)
  Local_uses.leave
    inner.uses
    ~rank:scope.rank
    ~ident
    ~ty
    ~generalize:
      (Option.some_if generalized (fun tys ->
         Option.iter !frame ~f:Allocation_sites.Frame.set_generalized;
         List.iter
           (Scheme.generalize_watchers t ~rank:scope.rank tys)
           ~f:(fun error ->
             ignore
               (Scope.report
                  scope
                  (Typecheck_error.unification_error ~loc error)
                : Error_sink.Reported.t));
         decided
           (Var_layout.decide layouts ~rank:scope.rank ~finality:Provisional);
         Scheme.generalize t ~rank:scope.rank tys));
  if not generalized
  then (
    Unify.lower_ty ~rank:scope.rank ty;
    decided (Var_layout.decide layouts ~rank:scope.rank ~finality:Provisional));
  let in_ =
    Env.with_bindings
      scope.locals
      (Option.to_list
         (Option.map (Source.Binder.binding_name binder) ~f:(fun name ->
            ( name
            , Scope.entry
                scope
                ~ident
                ~scheme:ty
                ?shape:
                  (if (not is_function) && Option.is_none mode_annot
                   then Some shape
                   else None)
                ~mode:
                  (if is_function
                   then Mode_rules.Binding.closure mode
                   else
                     Mode_rules.Binding.value
                       modes
                       mode
                       mode_annot
                       ~var:(Scope.mode_var scope)) ))))
      ~f:(fun () ->
        expr_type
          t
          scope
          ~at:(Mode_rules.Expected.whole at)
          ~expr:in_
          ?expected
          ~hint)
  in
  node
    ~made:
      { made with
        owns =
          (if generalized
           then Option.map !frame ~f:Allocation_sites.Frame.id
           else None)
      }
    (Let
       { ident
       ; args
       ; annots
       ; result_annot
       ; mode = mode_annot
       ; body
       ; in_
       ; generalized
       })
    in_.ty

and let_mut_type
  ?expected
  ~hint
  t
  (scope : Scope.t)
  ~(at : Mode_rules.Expected.t)
  ~loc
  ~binder
  ~annot
  ~held_annot
  ~body
  ~in_
  =
  let modes = Scope.modes scope in
  let node = expr_node ~loc in
  (* Unannotated, the cell's type is the join of what is stored in it, so a
     later value may be used at a more general type than the first. *)
  let ty, annot =
    match annot with
    | None -> Scope.join_ty t scope, None
    | Some annot ->
      (match Scope.elaborate_resolved scope annot with
       | Ok (ty, resolved) -> ty, Some resolved
       | Error error ->
         ignore (Scope.report scope error : Error_sink.Reported.t);
         Scope.join_ty t scope, None)
  in
  let name = Source.Binder.name binder in
  let (body, ident), value =
    Mode_rules.evaluate
      modes
      at
      ~loc
      ~why:(sprintf "%s is bound" name)
      (fun body_at ->
         let body = check_expr t scope ~at:body_at ~expr:body ~ty in
         let ident =
           Program_env.bind scope.program binder ty ~level:scope.level
         in
         body, ident)
  in
  Hash_set.add scope.program.mutable_idents ident;
  let mode, held =
    Mode_rules.Binding.mutable_
      ~ty
      modes
      ~value
      held_annot
      ~var:(Scope.mode_var scope)
      ~name
      ~loc
  in
  let made = Mode_rules.Alloc.cell modes ~loc (mode :> Mode.Var.t) in
  let in_ =
    Env.with_bindings
      scope.locals
      (Option.to_list
         (Option.map (Source.Binder.binding_name binder) ~f:(fun name ->
            name, Scope.entry scope ~ident ~scheme:ty ~mode ~held)))
      ~f:(fun () ->
        expr_type
          t
          scope
          ~at:(Mode_rules.Expected.whole at)
          ~expr:in_
          ?expected
          ~hint)
  in
  node
    ~made:{ Typed.Expr.Made.none with made }
    (Let_mut { ident; annot; mode = held_annot; body; in_ })
    in_.ty

(* [&place]: a pointer to a [let mut] variable's cell, a pointee, an array
   element, or a field of one of these. *)
(* What a pointer points to is global, as it is stored global. A box's contents
   are a part of it, read at most at its mode. *)
and deref_type ?expected ~hint t (scope : Scope.t) ~at ~loc pointer =
  let modes = Scope.modes scope in
  let node = expr_node ~loc in
  let pointee, pointer, held =
    Mode_rules.project modes at ~loc ~why:"it is dereferenced" (fun at ->
      let fresh_held = Mode_rules.fresh_held modes in
      let pointer =
        match pointer with
        | `Place_offset (place, offset) ->
          place_offset_pointer t scope ~at ~loc place offset
        | `Pointer pointer ->
          expr_type
            t
            scope
            ~at
            ~expr:pointer
            ?expected:(Option.map expected ~f:(Type.ptr ~held:fresh_held))
            ~hint:Hint
      in
      match Type.of_box pointer.ty with
      | Some contents -> (contents, pointer, None), Modality.id, None
      | None ->
        let held =
          Option.value_map (Type.of_ptr pointer.ty) ~default:fresh_held ~f:snd
        in
        ( (Scope.fresh_ty t scope, pointer, Some held)
        , Modality.of_cell held
        , None ))
  in
  match held with
  | None -> node (Deref pointer) pointee
  | Some held ->
    if Scope.unifies t scope ~ty1:pointer.ty ~ty2:(Type.ptr ~held pointee) ~loc
    then node (Deref pointer) pointee
    else node (Error [ pointer ]) Type.error

and place_field_step t (scope : Scope.t) ((inner : Typed.Expr.t), modality) step
  =
  match inner.desc, step with
  | Error _, _ -> inner, modality
  | _, (Source.Offset_step.Field field, loc) ->
    let record =
      Option.map (Members.Known.unqualified_field field) ~f:(fun _ -> inner.ty)
    in
    (match Members.field_type t scope field ~record ~loc with
     | Error error -> expr_fail scope ~loc ~children:[ inner ] error, modality
     | Ok (field, record, field_ty) ->
       if Scope.unifies t scope ~ty1:record ~ty2:inner.ty ~loc:inner.loc
       then
         ( expr_node ~loc (Field (inner, field)) field_ty
         , Modality.compose modality (Uses.field_modality scope field ~record) )
       else expr_node ~loc (Error [ inner ]) Type.error, modality)
  | _, (Label label, loc) ->
    let ty = Scope.fresh_ty t scope in
    let row, (_ : Type.row) = Poly_row.open_ t scope [ label, ty ] in
    if Scope.unifies
         t
         scope
         ~ty1:(Fresh.record t row)
         ~ty2:inner.ty
         ~loc:inner.loc
    then expr_node ~loc (Poly_field (inner, label)) ty, modality
    else expr_node ~loc (Error [ inner ]) Type.error, modality

and offset_type ?expected t (scope : Scope.t) ~loc steps =
  let whole =
    match Option.bind expected ~f:Type.of_offset with
    | Some (whole, _, _) -> whole
    | None -> Scope.fresh_ty t scope
  in
  let base = expr_node ~loc Offset_base whole in
  let path, modality =
    List.fold steps ~init:(base, Modality.id) ~f:(place_field_step t scope)
  in
  match path.desc with
  | Error _ -> expr_node ~loc (Error [ path ]) Type.error
  | _ ->
    let modality = Mode_rules.path_modality (Scope.modes scope) modality ~loc in
    expr_node ~loc (Offset path) (Type.offset ~modality whole path.ty)

(* [pointer], a [ptr] or [box], moved by [offset] to a part of what it points
   to. A pointer's cell holds what both its and the offset's modality allow. *)
and offset_pointer t (scope : Scope.t) ~at ~loc (pointer : Typed.Expr.t) offset =
  let modes = Scope.modes scope in
  let whole, make =
    match Type.of_box pointer.ty, Type.of_ptr pointer.ty with
    | Some contents, _ -> Some contents, `Box
    | None, Some (pointee, held) -> Some pointee, `Ptr held
    | None, None ->
      let held = Mode_rules.fresh_held modes in
      let pointee = Scope.fresh_ty t scope in
      if Scope.unifies
           t
           scope
           ~ty1:pointer.ty
           ~ty2:(Type.ptr ~held pointee)
           ~loc:pointer.loc
      then Some pointee, `Ptr held
      else None, `Ptr held
  in
  match pointer.desc, whole with
  | Error _, _ | _, None ->
    expr_node ~loc (Error [ pointer; discarded t scope offset ]) Type.error
  | _, Some whole ->
    let part = Scope.fresh_ty t scope in
    let modality = Mode_rules.fresh_held modes in
    let offset =
      check_expr t scope ~at ~expr:offset ~ty:(Type.offset ~modality whole part)
    in
    let ty =
      match make with
      | `Box -> Type.box part
      | `Ptr held ->
        Type.ptr ~held:(Mode_rules.meet_cells modes held modality ~loc) part
    in
    expr_node ~loc (At_offset (pointer, offset)) ty

(* The pointer [&place.@offset]. *)
and place_offset_pointer t scope ~at ~loc place offset =
  let pointer = address_type t scope ~at ~loc:(Source.Expr.loc place) place in
  offset_pointer t scope ~at ~loc pointer offset

and address_type t (scope : Scope.t) ~at ~loc place =
  let modes = Scope.modes scope in
  let node = expr_node ~loc in
  let not_addressable ?(children = []) why =
    expr_fail
      scope
      ~loc
      ~children
      (Typecheck_error.create ~loc (Not_addressable why))
  in
  let rec split expr fields =
    match Source.Expr.view expr with
    | Field (inner, field) ->
      split
        inner
        ((Source.Offset_step.Field field, Source.Expr.loc expr) :: fields)
    | Poly_field (inner, label) ->
      split
        inner
        ((Source.Offset_step.Label label, Source.Expr.loc expr) :: fields)
    | _ -> expr, fields
  in
  let root, fields = split place [] in
  (* The pointer to the part at [fields] of [root], a [box] if [held] is [None]. *)
  let address (root : Typed.Expr.t) ~held =
    let place, modality =
      List.fold fields ~init:(root, Modality.id) ~f:(place_field_step t scope)
    in
    match place.desc with
    | Error _ -> node (Error [ place ]) Type.error
    | _ ->
      let ty =
        match held with
        | None -> Type.box place.ty
        | Some held ->
          Type.ptr
            ~held:(Mode_rules.part_cell modes ~held modality ~loc)
            place.ty
      in
      node (Addr place) ty
  in
  let base_at = Mode_rules.Expected.nontail at in
  let through (pointer : Typed.Expr.t) =
    let root_node = expr_node ~loc:(Source.Expr.loc root) in
    match pointer.desc, Type.of_box pointer.ty, Type.of_ptr pointer.ty with
    | Error _, _, _ -> node (Error [ pointer ]) Type.error
    | _, Some contents, _ ->
      address (root_node (Deref pointer) contents) ~held:None
    | _, None, Some (pointee, held) ->
      address (root_node (Deref pointer) pointee) ~held:(Some held)
    | _, None, None ->
      let held = Mode_rules.fresh_held modes in
      let pointee = Scope.fresh_ty t scope in
      if Scope.unifies
           t
           scope
           ~ty1:pointer.ty
           ~ty2:(Type.ptr ~held pointee)
           ~loc:pointer.loc
      then address (root_node (Deref pointer) pointee) ~held:(Some held)
      else node (Error [ pointer ]) Type.error
  in
  match Source.Expr.view root with
  | Deref pointer -> through (expr_type t scope ~at:base_at ~expr:pointer)
  | At_offset (inner, offset) ->
    through
      (place_offset_pointer
         t
         scope
         ~at:base_at
         ~loc:(Source.Expr.loc root)
         inner
         offset)
  | Index (arr, idx) ->
    let elem_ty = Scope.fresh_ty t scope in
    let arr =
      check_expr t scope ~at:base_at ~expr:arr ~ty:(Type.array elem_ty)
    in
    let idx = check_expr t scope ~at:base_at ~expr:idx ~ty:Type.int in
    (match
       Type_env.layout_of
         ~viewpoint:scope.module_
         scope.program.type_env
         elem_ty
     with
     | Pointer_free -> ()
     | Has_pointers ->
       ignore
         (Scope.report
            scope
            (Typecheck_error.create
               ~loc
               (Not_addressable
                  (sprintf
                     "the array's elements, of type %s, have pointers, which a \
                      pop or clear zeroes"
                     (Type.to_string_hum elem_ty))))
          : Error_sink.Reported.t)
     | Depends layouts ->
       let reason =
         Mode.Reason.create
           ~loc
           "its address is taken, which a pop or clear could leave pointing at \
            a zeroed pointer"
       in
       List.iter layouts ~f:(fun layout ->
         ignore
           (Scope.mode_holds scope ~loc (Mode.Layout.bound_by layout reason)
            : bool)));
    address
      (expr_node ~loc:(Source.Expr.loc root) (Index (arr, idx)) elem_ty)
      ~held:(Some Mode_arg.gc)
  | Var _ -> address_var t scope ~at ~loc ~root ~address ~not_addressable
  | _ ->
    not_addressable
      ~children:[ discarded t scope place ]
      "only a place's address can be taken: a [let mut] variable, a pointee \
       ([p.*]), an array element ([a.[i]]), or a field of one"

and address_var t (scope : Scope.t) ~at ~loc ~root ~address ~not_addressable =
  let entry : (string * Env.Entry.t) option =
    match Source.Expr.view root with
    | Var (Path (Path path, _)) ->
      (match path with
       | [ Name name ] ->
         (match Env.lookup scope.locals name ~level:scope.level with
          | Bound entry -> Some (name, entry)
          | Forgotten | Unbound -> None)
       | _ -> None)
    | Var (Ref (Bound (Local ident as binder), _)) ->
      Option.map
        (Env.find_binder
           scope.locals
           binder
           ~name:(Typed.Ident.to_string ident))
        ~f:(fun entry -> Typed.Ident.to_string ident, entry)
    | _ -> None
  in
  match entry with
  | None ->
    not_addressable
      ~children:[ discarded t scope root ]
      "only a local [let mut] variable's address can be taken, not a toplevel's"
  | Some (_, { held = None; _ }) ->
    not_addressable "the variable is not mutable: bind it with [let mut]"
  | Some (_, { binder = Toplevel _; _ }) ->
    not_addressable "a toplevel's address can't be taken"
  | Some (name, ({ binder = Local _ as binder; held = Some held; _ } as entry))
    ->
    if List.exists (Env.Entry.crossed entry ~locks:scope.locks) ~f:(fun lock ->
         match lock.kind with
         | Quote _ | Splice -> true
         | Closure _ | Exclave | Region -> false)
    then not_addressable "the variable is bound at another stage"
    else (
      let ty = Uses.instantiate_entry t scope entry ~loc in
      let var =
        expr_node ~loc:(Source.Expr.loc root) (Var (Bound binder, [])) ty
      in
      let (addr : Typed.Expr.t) =
        address var ~held:(Some (Var (held :> Mode.Var.t)))
      in
      Mode_rules.address
        (Scope.modes scope)
        at
        entry
        ~locks:scope.locks
        ~ty:addr.ty
        ~held_ty:ty
        ~name
        ~loc;
      addr)

and assign_type t (scope : Scope.t) ~(at : Mode_rules.Expected.t) ~loc var value
  =
  let modes = Scope.modes scope in
  let node = expr_node ~loc in
  let fail = expr_fail scope ~loc in
  let discarded = discarded t scope in
  Mode_rules.runs modes at Nonportable ~loc ~why:"it assigns a variable";
  let target, (_ : Mode.Var.t) =
    Mode_rules.evaluate modes at ~loc ~why:"it is assigned to" (fun at ->
      let with_views views result =
        let%map.Result ty, var_ref = result in
        ty, var_ref, views
      in
      match var with
      | Path (path, _) ->
        (match path with
         | Path _ | Root _ | Resolved_module _ ->
           named_var_type t scope ~at ~path ~loc
         | Resolved decl ->
           with_views decl.views (resolved_value_type t scope ~at decl ~loc))
      | Ref (var_ref, views) ->
        with_views views (var_ref_type t scope ~at ~views var_ref ~loc))
  in
  let name =
    match var with
    | Path (path, _) -> Syntax.Decl_path.to_string path
    | Ref ((Bound (Local ident) | Persistent (Local ident)), _) ->
      Typed.Ident.to_string ident
    | Ref
        ( ( Bound (Toplevel ident)
          | Persistent (Toplevel ident)
          | By_symbol ident )
        , _ ) -> Typed.Toplevel_ident.to_string ident
    | Ref (Free name, _) -> name
    | Ref (Prim prim, _) -> Canonical_name.to_string (Prim.canonical_name prim)
    | Ref (Intrinsic intrinsic, _) -> Intrinsic.public_name intrinsic
  in
  let assignable : Typed.Var_ref.t -> _ = function
    | (Bound _ | Persistent _ | By_symbol _) as var_ref ->
      let binder : Typed.Binder.t =
        match var_ref with
        | Bound binder | Persistent binder -> binder
        | By_symbol ident -> Toplevel ident
        | Free _ | Prim _ | Intrinsic _ -> assert false
      in
      let sealed_immutable =
        match binder, var with
        | Local _, _ -> false
        | Toplevel _, Path (path, _) -> sealed_immutable scope ~path ~loc
        | Toplevel ident, Ref (_, views) ->
          sealed_immutable
            scope
            ~path:(Resolved { name = Typed.Toplevel_ident.name ident; views })
            ~loc
      in
      if sealed_immutable
      then error ~loc (Signature_immutable name)
      else if Program_env.is_mutable scope.program binder
      then Ok (var_ref, None)
      else error ~loc (Assign_to_immutable name)
    | Free free_name as var_ref ->
      (match scope.quote with
       | None -> error ~loc (Assign_to_immutable name)
       | Some quote ->
         let%map.Result (_ : Type.ty), (entry_modes : Entry_modes.t) =
           Unify.present_entry
             ~assigned:true
             t
             ~row:quote.context
             ~name:free_name
             ~rank:quote.outside.rank
           |> lift ~loc
         in
         let entry_mode =
           Arrow_modes.Side.to_var
             (Fresh.modes t)
             ~rank:quote.outside.rank
             entry_modes.write
         in
         var_ref, Some entry_mode)
    | Prim _ | Intrinsic _ -> error ~loc (Assign_to_immutable name)
  in
  match
    Result.bind target ~f:(fun (ty, var_ref, views) ->
      Result.map (assignable var_ref) ~f:(fun (var_ref, free_mode) ->
        ty, var_ref, views, free_mode))
  with
  | Error error -> fail ~children:[ discarded value ] error
  | Ok (ty, var_ref, views, free_mode) ->
    let assigned, (held, crossed) =
      match var_ref with
      | Bound (Local ident) | Persistent (Local ident) ->
        (match
           Env.find_binder
             scope.locals
             (Local ident)
             ~name:(Typed.Ident.to_string ident)
         with
         | Some entry ->
           ( Typed.Ident.to_string ident
           , (entry.held, Env.Entry.crossed entry ~locks:scope.locks) )
         | None ->
           raise_s
             [%message "Assigned local not in scope" (ident : Typed.Ident.t)])
      | Bound (Toplevel ident) | Persistent (Toplevel ident) | By_symbol ident
        ->
        ( Typed.Toplevel_ident.to_string ident
        , ( (let toplevel = Program_env.toplevel_of_ident scope.program ident in
             match toplevel.state with
             | In_progress { held; _ } -> held
             | Done { entry; _ } ->
               (Program_env.imported_entry scope.program toplevel entry).held
             | Unchecked ->
               raise_s
                 [%message
                   "Assigned toplevel not checked"
                     (ident : Typed.Toplevel_ident.t)])
          , [] ) )
      | Free _ ->
        ( name
        , ( Option.map free_mode ~f:Binding.of_mode
          , Mode_rules.inner_quote_locks scope.locks ) )
      | Prim _ | Intrinsic _ ->
        raise_s [%message "Assigned to an immutable" name]
    in
    let value =
      Mode_rules.assign
        modes
        at
        ~held
        ~crossed
        ~ty
        ~name:assigned
        ~loc
        (fun at -> check_expr t scope ~at ~expr:value ~ty)
    in
    node (Assign (var_ref, views, value)) Type.unit

and quote_type
  ?expected
  ~hint
  t
  (scope : Scope.t)
  ~(at : Mode_rules.Expected.t)
  ~loc
  expr
  =
  let modes = Scope.modes scope in
  let node = expr_node ~loc in
  let mode, made = Mode_rules.Alloc.code modes at ~loc in
  let quote =
    { Scope.id = Fresh.id t
    ; context = Scope.fresh_row t scope
    ; outside = scope
    ; mode
    }
  in
  let expected =
    match Option.map expected ~f:Type.canonical_ty with
    | Some (TCode { inner; context = _; mode = _ }) -> Some inner
    | Some _ | None -> None
  in
  let quoted, quoted_mode = Mode_rules.Expected.quoted modes in
  let inner =
    expr_type
      t
      { scope with
        level = scope.level + 1
      ; quote = Some quote
      ; locks = { id = Fresh.id t; kind = Quote quote.mode } :: scope.locks
      }
      ~at:quoted
      ~expr
      ?expected
      ~hint:(Expectation.quoted hint)
  in
  node
    ~made:{ Typed.Expr.Made.none with made }
    (Quote { body = inner; viewpoint = Module_scope.path scope.module_ })
    (TCode { inner = inner.ty; context = quote.context; mode = Var quoted_mode })

and in_viewpoint_type
  ?expected
  ~hint
  t
  (scope : Scope.t)
  ~(at : Mode_rules.Expected.t)
  ~loc
  ~viewpoint
  ~sealed_ty
  expr
  =
  let inner_module =
    match Module_scope.at_path scope.module_ viewpoint with
    | Some m -> m
    | None ->
      raise_s
        [%message
          "In_viewpoint: unknown module viewpoint" (viewpoint : Module_path.t)]
  in
  let inner_scope = { scope with module_ = inner_module } in
  let open_outer ty =
    Type_env.open_type_for_viewpoint
      t
      scope.program.type_env
      ~viewpoint:scope.module_
      ty
  in
  match sealed_ty with
  | Some sty ->
    let outer_ty = Scope.instantiate ~at:loc t scope sty in
    let opened_ty =
      Type_env.open_type_for_viewpoint
        t
        scope.program.type_env
        ~viewpoint:inner_module
        outer_ty
    in
    let checked =
      Type_env.with_viewpoint scope.program.type_env inner_module (fun () ->
        let checked =
          expr_type t inner_scope ~at ~expr ~expected:opened_ty ~hint
        in
        if Scope.subtypes t inner_scope ~lower:checked.ty ~upper:opened_ty ~loc
        then Ok checked
        else Error checked)
    in
    (match checked with
     | Ok checked -> { checked with ty = open_outer outer_ty }
     | Error checked ->
       { Typed.Expr.desc = Error [ checked ]
       ; ty = Type.error
       ; loc
       ; made = Typed.Expr.Made.none
       })
  | None ->
    let opened =
      Option.bind expected ~f:(fun outer_ty ->
        let opened_ty =
          Type_env.open_type_for_viewpoint
            t
            scope.program.type_env
            ~viewpoint:inner_module
            outer_ty
        in
        Option.some_if
          (not (phys_equal opened_ty outer_ty))
          (outer_ty, opened_ty))
    in
    Type_env.with_viewpoint scope.program.type_env inner_module (fun () ->
      match opened with
      | Some (outer_ty, opened_ty) ->
        let checked =
          expr_type t inner_scope ~at ~expr ~expected:opened_ty ~hint
        in
        if Scope.subtypes t inner_scope ~lower:checked.ty ~upper:opened_ty ~loc
        then { checked with ty = outer_ty }
        else
          { Typed.Expr.desc = Error [ checked ]
          ; ty = Type.error
          ; loc
          ; made = Typed.Expr.Made.none
          }
      | None ->
        let checked = expr_type ?expected ~hint t inner_scope ~at ~expr in
        let opened_result = open_outer checked.ty in
        if phys_equal opened_result checked.ty
        then checked
        else { checked with ty = opened_result })

and splice_type
  ?expected
  ~hint
  t
  (scope : Scope.t)
  ~(at : Mode_rules.Expected.t)
  ~loc
  ~(expr : Source.Expr.t)
  ~code
  ~subs
  =
  let modes = Scope.modes scope in
  let node = expr_node ~loc in
  let fail = expr_fail scope ~loc in
  let source_subs = subs in
  let code_syntax =
    match (code : Source.Expr.t) with
    | Syntax code -> Some code
    | Generated code -> Result.ok (Erase.expr code)
    | Decoded _ | Within_viewpoint _ -> None
  in
  (match scope.quote, expr with
   | None, (Generated _ | Decoded _ | Within_viewpoint _) ->
     raise_s [%message "Generated code has a splice outside any quote"]
   | None, Syntax _ | Some _, _ -> ());
  let (outside : Scope.t), check_code =
    match scope.quote with
    | Some quote ->
      ( { quote.outside with
          rank = scope.rank
        ; locks = { id = Fresh.id t; kind = Splice } :: scope.locks
        ; pending_splices = scope.pending_splices
        }
      , fun check -> Mode_rules.Splice.code ~code:quote.mode check )
    | None ->
      (* Run once checked, so of a binding group of its own. *)
      ( { scope with
          level = scope.level - 1
        ; pending_splices = Pending_splices.create ()
        }
      , fun check -> check (Mode_rules.Expected.fresh modes) )
  in
  let mark = Program_env.mark scope.program in
  let inner = Scope.fresh_ty t scope in
  let context = Scope.fresh_row t scope in
  let code_mode = Mode_rules.arrow_mode (Scope.modes outside) in
  let code_ty : Type.ty = TCode { inner; context; mode = Var code_mode } in
  let code_expected =
    Option.map expected ~f:(fun inner ->
      Type.TCode
        { inner
        ; context = Scope.fresh_row t outside
        ; mode = Var (Mode_rules.arrow_mode (Scope.modes outside))
        })
  in
  let spliced () =
    Mode_rules.Splice.value modes at ~code:code_mode ~ty:inner ~loc
  in
  let implicit_subs captures =
    Typed.Expr.Subs.Implicit
      (String.Map.of_alist_exn
         (List.map captures ~f:(fun (name, (provided : Provided.t)) ->
            name, provided.provider)))
  in
  let implicit_providers =
    match subs with
    | Implicit -> Ok None
    | Providers providers -> Ok (Some providers)
    | Explicit subs -> Error subs
  in
  let failed code =
    Var_layout.check_waiting (Type_env.layouts scope.program.type_env);
    match Program_env.reported_since scope.program ~since:mark with
    | Some _ as reported -> reported
    | None ->
      Option.some_if
        (Typed.Expr.has_error code)
        (Error_sink.Reported.assume Error_type)
  in
  match scope.quote with
  | Some quote ->
    let code =
      check_code (fun at ->
        check_expr
          t
          outside
          ~at
          ~expr:code
          ~ty:code_ty
          ?expected:code_expected
          ~hint)
    in
    spliced ();
    let implicit_splice captures =
      Provided.bind_around
        (List.map captures ~f:snd)
        (node (Splice { code; subs = implicit_subs captures }) inner)
    in
    (match implicit_providers with
     | Error subs ->
       (match substitute_explicitly t scope ~at ~context ~subs ~loc with
        | Error error -> fail error ~children:[ code ]
        | Ok (subs, (_ : Binding.t String.Map.t)) ->
          node (Splice { code; subs = Explicit subs }) inner)
     | Ok providers ->
       (match
          substitute_in_quote
            t
            scope
            quote
            ~at:(Mode_rules.Splice.captured at)
            ~context
            ~loc
            ~providers
        with
        | Error error -> fail error ~children:[ code ]
        | Ok (captures, None) -> implicit_splice captures
        | Ok (captures, Some settle) ->
          let settled = Typed.Expr.Settled_splice.create ~code in
          Pending_splices.add scope.pending_splices ~settle:(fun () ->
            Typed.Expr.Settled_splice.settle
              settled
              (match settle () with
               | Ok settled_captures ->
                 implicit_splice (captures @ settled_captures)
               | Error (_ : Error_sink.Reported.t) ->
                 node (Error [ code ]) Type.error));
          node (Settled_splice settled) inner))
  | None ->
    let code =
      check_code (fun at ->
        expr_type
          t
          outside
          ~at
          ~expr:code
          ?expected:code_expected
          ~hint:(Code_hint hint))
    in
    Pending_splices.settle outside.pending_splices;
    if is_syntax code.ty
    then (
      match subs with
      | Explicit _ ->
        fail
          (Typecheck_error.create ~loc Syntax_splice_with_substitutions)
          ~children:[ code ]
      | Implicit | Providers _ ->
        (match failed code with
         | Some reported ->
           Program_env.record_splice_failure
             scope.program
             ~viewpoint:scope.module_
             ~loc
             ~code:code_syntax
             reported;
           node (Error [ code ]) Type.error
         | None ->
           (match
              splice_syntax t scope ~at ~code ~code_syntax ~loc ?expected ~hint
            with
            | Error error -> fail error ~children:[ code ]
            | Ok expansion ->
              node (Toplevel_splice { code; expansion }) expansion.ty)))
    else (
      match Unify.unify_ty t ~ty1:code_ty ~ty2:code.ty with
      | Error _ ->
        fail
          (Typecheck_error.create
             ~loc:code.loc
             (Toplevel_splice_of_neither
                (Type.Snapshot.ty
                   (Type.Snapshot.create ())
                   (Type.canonical_ty code.ty))))
          ~children:[ code ]
      | Ok () ->
        (match expected with
         | Some expected
           when Expectation.is_required hint && Option.is_none (failed code) ->
           (match Type.canonical_ty expected with
            | TVar _ -> ()
            | _ ->
              ignore
                (Scope.subtypes t scope ~lower:inner ~upper:expected ~loc
                 : bool))
         | Some _ | None -> ());
        spliced ();
        let listed = listed_entries context in
        let substitutions =
          match implicit_providers with
          | Error subs ->
            let%map.Result subs, bindings =
              substitute_explicitly t scope ~at ~context ~subs ~loc
            in
            Typed.Expr.Subs.Explicit subs, bindings
          | Ok providers ->
            let%map.Result captures =
              substitute_outside_quotes
                t
                scope
                ~at:(Mode_rules.Splice.captured at)
                ~context
                ~loc
                ~providers
            in
            implicit_subs captures, String.Map.empty
        in
        (match substitutions with
         | Error error -> fail error ~children:[ code ]
         | Ok (subs, bindings) ->
           (match failed code with
            | Some reported ->
              Program_env.record_splice_failure
                scope.program
                ~viewpoint:scope.module_
                ~loc
                ~code:code_syntax
                reported;
              (* Code that did not check is not run. *)
              node
                (Error
                   (code
                    ::
                    (match subs with
                     | Explicit subs -> List.map subs ~f:snd
                     | Implicit _ -> [])))
                Type.error
            | None ->
              let name_locs =
                match source_subs with
                | Explicit source_subs ->
                  String.Map.of_alist_reduce
                    (List.map source_subs ~f:(fun ({ Located.txt; loc }, _) ->
                       txt, loc))
                    ~f:(fun first _ -> first)
                | Implicit | Providers _ -> String.Map.empty
              in
              (match
                 expand
                   t
                   scope
                   ~at
                   ~code
                   ~subs
                   ~bindings
                   ~listed
                   ~name_locs
                   ~ty:inner
                   ~loc
                   ~code_syntax
               with
               | Error error -> fail error ~children:[ code ]
               | Ok expansion ->
                 node (Toplevel_splice { code; expansion }) inner))))

and record_update_type
  ?expected
  t
  (scope : Scope.t)
  ~(at : Mode_rules.Expected.t)
  ~loc
  expr
  fields
  =
  let modes = Scope.modes scope in
  let node = expr_node ~loc in
  let fail = expr_fail scope ~loc in
  let discarded = discarded t scope in
  let infer exprs = List.map exprs ~f:discarded in
  let part ?ty modality check = Mode_rules.part ?ty modes at modality check in
  (* As in OCaml, the result's type parameters are those of [expr]'s type but
     for the ones only in the updated fields' types. *)
  match Members.Known.record scope expected with
  | Error error -> fail error ~children:(infer (expr :: List.map fields ~f:snd))
  | Ok known_expected ->
    (* What it does not update is copied. *)
    let expr =
      part Modality.id (fun at ->
        expr_type
          t
          scope
          ~at
          ~expr
          ?expected:
            (Option.bind known_expected ~f:(fun (known : _ Members.Known.t) ->
               List.hd known.members
               |> Option.map ~f:(fun (member : Type_env.Field.t) ->
                 Scope.instantiate t scope member.record))))
    in
    (match
       Members.resolve_record_fields
         scope
         fields
         ~all_required:false
         ~expected:(Pattern_check.either_known expr.ty expected)
         ~loc
     with
     | Error error ->
       fail error ~children:(expr :: infer (List.map fields ~f:snd))
     | Ok { known; declared; record_type; fields; complete = _ } ->
       let inst_in = Scope.instantiate t scope in
       let inst_out = Scope.instantiate t scope in
       let unified =
         Scope.unifies
           t
           scope
           ~ty1:(inst_in declared)
           ~ty2:expr.ty
           ~loc:expr.loc
       in
       let record = inst_out declared in
       let unified =
         match Members.unify_known t ~expected record ~loc with
         | Ok () -> unified
         | Error error ->
           ignore (Scope.report scope error : Error_sink.Reported.t);
           false
       in
       let unified =
         List.filter known.members ~f:(Fn.non (Members.is_given fields))
         |> List.fold ~init:unified ~f:(fun unified member ->
           Scope.unifies
             t
             scope
             ~ty1:(inst_in member.ty)
             ~ty2:(inst_out member.ty)
             ~loc
           && unified)
       in
       (* So are the mode parameters of their modalities. *)
       let unified =
         let kept =
           List.filter_map known.members ~f:(fun member ->
             match member.modality with
             | Param index when not (Members.is_given fields member) ->
               Some index
             | Param _ | Id | Meet _ -> None)
         in
         match
           Type.canonical_ty (inst_in declared), Type.canonical_ty record
         with
         | TCon (name, args_in), TCon (_, args_out)
           when not (List.is_empty kept) ->
           Scope.unifies
             t
             scope
             ~ty1:
               (TCon
                  ( name
                  , List.mapi args_out ~f:(fun index arg ->
                      if List.mem kept index ~equal:Int.equal
                      then List.nth_exn args_in index
                      else arg) ))
             ~ty2:record
             ~loc
           && unified
         | _ -> unified
       in
       let exprs =
         List.map fields ~f:(fun (field, _, expr) ->
           let ty = inst_out field.ty in
           part
             (Uses.field_modality scope (Members.field_ref field) ~record)
             ~ty
             (fun at -> check_expr t scope ~at ~expr ~ty))
       in
       let update =
         node
           (Record_update
              { record = record_type
              ; expr
              ; fields =
                  List.zip_exn
                    (List.map fields ~f:(fun (field, _, _) ->
                       Members.field_ref field))
                    exprs
              })
           record
       in
       if unified then update else node (Error [ update ]) Type.error)

(* Matches in generated code were checked where they were written, in quotes. *)
and report_coverage (scope : Scope.t) ~loc ~scrutinee ~cases ~exception_cases =
  let variant_constructors type_name =
    match Type_env.variant_constructors scope.program.type_env type_name with
    | Ok constructors ->
      Option.map
        constructors
        ~f:
          (List.map ~f:(fun (constructor : Type_env.Constructor.t) ->
             ( { Typed.Constructor_ref.type_name
               ; name = constructor.name
               ; index = constructor.index
               ; views = []
               }
             , List.length constructor.args )))
    | Error (_ : Typecheck_error.t) -> None
  in
  (* Relative to the innermost enclosing module that has it. *)
  let name (decl : Canonical_name.t) =
    match decl.module_.root with
    | Prelude -> Canonical_name.to_string_hum decl
    | Program ->
      let path = Module_scope.path scope.module_ in
      let length = List.length path.segments in
      List.init (length + 1) ~f:(fun n ->
        { path with segments = List.take path.segments (length - n) })
      |> List.find_map ~f:(fun prefix ->
        Module_path.chop_prefix decl.module_ ~prefix)
      |> Option.value_exn
      |> fun rest ->
      Canonical_name.to_string_hum
        { decl with module_ = Module_path.program rest }
  in
  let { Exhaustiveness.Result.missing; unused } =
    Exhaustiveness.check_match ~variant_constructors ~name ~scrutinee cases
  in
  Option.iter missing ~f:(fun missing ->
    Scope.warning
      scope
      Non_exhaustive
      (Typecheck_error.create
         ~loc
         (Non_exhaustive_match (Exhaustiveness.Counterexample.to_string missing))));
  let unused_cases kind cases unused =
    List.iter unused ~f:(fun index ->
      let (pattern : Typed.Pattern.t) = List.nth_exn cases index in
      Scope.warning
        scope
        Unused_arm
        (Typecheck_error.create ~loc:pattern.loc kind))
  in
  unused_cases Unused_arm cases unused;
  unused_cases
    Unused_exception_arm
    exception_cases
    (Exhaustiveness.check_exception_arms ~variant_constructors exception_cases)

and match_type
  ?expected
  ~hint
  t
  (scope : Scope.t)
  ~(at : Mode_rules.Expected.t)
  ~loc
  ~scrutinee:expr
  ~cases
  ~exception_cases
  =
  let modes = Scope.modes scope in
  let node = expr_node ~loc in
  let scrutinee, scrutinee_shape =
    Mode_rules.evaluate_shaped modes at ~loc ~why:"it is matched on" (fun at ->
      expr_type t scope ~at ~expr)
  in
  let result = Scope.join_ty t scope in
  (* Closing the scrutinee to patterns in error would only add errors. *)
  let patterns_failed = ref false in
  let counting_errors f =
    let mark = Program_env.mark scope.program in
    let result = f () in
    if Option.is_some (Program_env.reported_since scope.program ~since:mark)
    then patterns_failed := true;
    result
  in
  (* A case of [pattern], typed with its [bindings], of type [ty], and whether
     the pattern is of [ty]. *)
  let arms = Mode_rules.Arms.create modes at in
  let case ~ty ~shape ((pattern : Typed.Pattern.t), bindings) body =
    let pattern, unified =
      counting_errors (fun () ->
        let mark = Program_env.mark scope.program in
        Duplicates.report
          scope
          (List.map bindings ~f:(fun (var : Pattern_var.t) ->
             { Located.txt = Typed.Ident.to_string var.ident; loc = var.loc }))
          ~error:(fun name -> Duplicate_pattern_variable name);
        let unified =
          Scope.unifies t scope ~ty1:ty ~ty2:pattern.ty ~loc:pattern.loc
        in
        ( (if unified
              && Option.is_none
                   (Program_env.reported_since scope.program ~since:mark)
           then pattern
           else Typed.Pattern.error [ pattern ] ~loc:pattern.loc)
        , unified ))
    in
    let body =
      Env.with_bindings
        scope.locals
        (List.map bindings ~f:(fun (var : Pattern_var.t) ->
           let mode, shape =
             Mode_rules.Binding.component modes shape var.paths ~loc:var.loc
           in
           ( Typed.Ident.to_string var.ident
           , Scope.entry scope ~ident:var.ident ~scheme:var.ty ?shape ~mode )))
        ~f:(fun () ->
          (* Typed on its own, as the expected type would make it the result's,
             then used at the result: the join of the cases. *)
          let body =
            check_expr
              t
              scope
              ~at:(Mode_rules.Arms.arm arms)
              ~expr:body
              ~ty:(Scope.fresh_ty t scope)
              ?expected:(Pattern_check.either_known result expected)
              ~hint:
                (match Type.canonical_ty result with
                 | TVar _ -> hint
                 | _ ->
                   (* An earlier case's type, which this one must have. *)
                   Required)
          in
          if Type.is_error body.ty
             || Scope.subtypes
                  t
                  scope
                  ~lower:body.ty
                  ~upper:result
                  ~loc:body.loc
          then body
          else
            { desc = Error [ body ]
            ; ty = Type.error
            ; loc = body.loc
            ; made = Typed.Expr.Made.none
            })
    in
    (pattern, body), unified
  in
  (match cases, exception_cases with
   | [], _ :: _ ->
     patterns_failed := true;
     ignore
       (Scope.report
          scope
          (Typecheck_error.create ~loc Match_without_value_cases)
        : Error_sink.Reported.t)
   | _ -> ());
  let (_ : Variant_match.t), (_ : Type.ty), cases =
    List.fold
      cases
      ~init:(Variant_match.empty, scrutinee.ty, [])
      ~f:(fun (handled, ty, typed_cases) (pattern, body) ->
        let typed_pattern =
          counting_errors (fun () ->
            Variant_match.pattern_type t scope handled ~pattern ~scrutinee:ty)
        in
        let ((pattern, _) as typed_case), unified =
          case ~ty ~shape:scrutinee_shape typed_pattern body
        in
        (* So that later cases don't report the same mismatch. *)
        let ty = if unified then ty else Scope.fresh_ty t scope in
        Variant_match.add_case handled pattern, ty, typed_case :: typed_cases)
  in
  let cases = List.rev cases in
  let exception_cases =
    List.map exception_cases ~f:(fun (pattern, body) ->
      fst
        (case
           ~ty:Type.exn
           ~shape:(Mode_shape.opaque (Mode_rules.raised modes ~loc))
           (Pattern_check.pattern_type t scope ~pattern ~expected:Type.exn)
           body))
  in
  Mode_rules.Arms.finish arms ~loc;
  (match expr, cases with
   | _ when !patterns_failed -> ()
   | (Generated _ | Decoded _ | Within_viewpoint _), [] ->
     (* Its scrutinee was closed, unless of an empty nominal type, which may
        have been known only from an annotation. *)
     ()
   | _ ->
     counting_errors (fun () ->
       Variant_match.close
         t
         scope
         ~scrutinee:scrutinee.ty
         ~loc
         (List.map cases ~f:fst)
       |> Result.iter_error ~f:(fun error ->
         patterns_failed := true;
         ignore (Scope.report scope error : Error_sink.Reported.t))));
  (match expr with
   | Syntax _
     when not
            (!patterns_failed
             || Type.contains_error scrutinee.ty
             || List.exists cases ~f:(fun ((pattern : Typed.Pattern.t), _) ->
               Type.contains_error pattern.ty)
             || List.exists
                  exception_cases
                  ~f:(fun ((pattern : Typed.Pattern.t), _) ->
                    Type.contains_error pattern.ty)) ->
     report_coverage
       scope
       ~loc
       ~scrutinee:scrutinee.ty
       ~cases:(List.map cases ~f:fst)
       ~exception_cases:(List.map exception_cases ~f:fst)
   | Syntax _ | Generated _ | Decoded _ | Within_viewpoint _ -> ());
  let match_ = node (Match { scrutinee; cases; exception_cases }) result in
  if !patterns_failed then node (Error [ match_ ]) result else match_

(* [var] was checked at its mode, by [Mode_rules.annotated_use], and
   [elaborated] is [annot]'s type elaborated. *)
and annotate
  t
  (scope : Scope.t)
  (var : Typed.Expr.t)
  (annot : Syntax.Annot.t)
  ~elaborated
  ~loc
  : Typed.Expr.t
  =
  match elaborated with
  | None when Option.is_none annot.mode -> var
  | None ->
    { var with desc = Annotated (var, annot); loc; made = Typed.Expr.Made.none }
  | Some elaborated ->
    (match elaborated with
     | Ok (annot_ty, resolved) ->
       let annotated =
         { Typed.Expr.desc = Annotated (var, { annot with ty = Some resolved })
         ; ty = (if Type.is_error var.ty then var.ty else annot_ty)
         ; loc
         ; made = Typed.Expr.Made.none
         }
       in
       if Scope.subtypes t scope ~lower:var.ty ~upper:annot_ty ~loc
       then annotated
       else
         { desc = Error [ annotated ]
         ; ty = Type.error
         ; loc
         ; made = Typed.Expr.Made.none
         }
     | Error error ->
       ignore (Scope.report scope error : Error_sink.Reported.t);
       var)

(* Runs the toplevel splice [code] of a [Stag.Expr.t], then infers the
   expression it gives here, checking it against [expected] so that a mismatch
   is reported as the expression's. *)
and ensure_body_toplevels t (scope : Scope.t) =
  Stack.iter scope.program.checking ~f:(fun (scc : Scc_frame.t) ->
    List.iter scc.pending ~f:(fun toplevel ->
      if Module_scope.in_instance toplevel.module_
      then (
        let body_name =
          Module_scope.body_relative
            toplevel.module_
            (Typed.Toplevel_ident.name toplevel.ident)
        in
        match Program_env.find_toplevel scope.program body_name with
        | Some ({ state = Unchecked; _ } as body_toplevel) ->
          ignore (check_toplevel t scope.program body_toplevel : Scc_frame.t)
        | Some _ | None -> ())))

and ensure_body_splice_ok (scope : Scope.t) ~loc ~code_syntax ~ensure_body =
  match Module_scope.innermost_instance scope.module_ with
  | None -> Ok ()
  | Some _ ->
    let status () =
      Program_env.splice_body_status
        scope.program
        ~viewpoint:scope.module_
        ~loc
        ~code:code_syntax
    in
    (match status () with
     | `Expanded -> Ok ()
     | `Failed reported -> Error (Typecheck_error.already_reported reported)
     | `Unchecked ->
       Program_env.with_muted scope.program false ~f:ensure_body;
       (match status () with
        | `Failed reported -> Error (Typecheck_error.already_reported reported)
        | `Expanded | `Unchecked -> Ok ()))

and splice_syntax
  ?expected
  ~hint
  t
  (scope : Scope.t)
  ~at
  ~code
  ~code_syntax
  ~loc
  =
  let program = scope.program in
  let%bind.Result () =
    ensure_body_splice_ok scope ~loc ~code_syntax ~ensure_body:(fun () ->
      ensure_body_toplevels t scope)
  in
  let record_failure =
    Result.map_error ~f:(fun error ->
      let reported = Scope.report scope error in
      Program_env.record_splice_failure
        program
        ~viewpoint:scope.module_
        ~loc
        ~code:code_syntax
        reported;
      Typecheck_error.already_reported reported)
  in
  Type_env.ensure_expr_types program.type_env code;
  let%bind.Result value =
    Program_env.at_compile_time
      ~viewpoint:scope.module_
      ~loc
      program
      (fun ~reflect ->
        Interpreter.run
          program.interpreter
          ~viewpoint:(Module_scope.path scope.module_)
          code
          ~level:(scope.level - 1)
          ~reflect)
      ~error:(fun error ->
        Typecheck_error.create ~loc (Splice_evaluation_failed { code; error }))
    |> record_failure
  in
  let%map.Result generated =
    Interpreter.Value.to_syntax value Generated_syntax.Expr ~loc
    |> Result.map_error ~f:(fun error ->
      Typecheck_error.create ~loc (Malformed_syntax_splice error))
    |> record_failure
  in
  Program_env.record_splice
    program
    ~viewpoint:scope.module_
    ~loc
    ~code:code_syntax
    (Expr generated);
  Hashtbl.set program.syntax_splices ~key:loc ~data:{ splice = loc; generated };
  let scope = { scope with syntax_splice = Some { splice = loc; generated } } in
  let expr = Source.Expr.Syntax generated in
  match expected with
  | Some ty when Expectation.is_required hint ->
    check_expr t scope ~at ~expr ~ty
  | Some _ | None -> expr_type t scope ~at ~expr ?expected ~hint

(* The names [row] has an entry for that may be present. *)
and listed_entries (row : Type.row) =
  match Type.canonical_row row with
  | REmpty | RVar _ -> String.Set.empty
  | RExtend (name, presence, _, _, _, rest) ->
    (match Type.canonical_presence presence with
     | Present | PVar _ -> Set.add (listed_entries rest) name
     | Absent -> listed_entries rest)

(* Runs the toplevel splice [code], then infers the code it generates here, with
   its explicit substitutions bound by lets around it. An explicit substitution
   of a name not [listed] in the code's context must be of a free variable of
   the code generated. *)
and expand
  t
  (scope : Scope.t)
  ~at
  ~code
  ~subs
  ~bindings:modes
  ~listed
  ~name_locs
  ~ty
  ~loc
  ~code_syntax
  =
  let program = scope.program in
  let bindings, entry =
    match (subs : Typed.Expr.t Typed.Expr.Subs.t) with
    | Implicit providers ->
      ( []
      , fun name ->
          Map.find providers name
          |> Option.bind ~f:Typed.Provider.binder
          |> Option.map ~f:(fun binder -> Typed.Var_ref.Bound binder, []) )
    | Explicit subs ->
      (* As [Interpreter_intf.S.splice] does: a variable is substituted as
         itself, so that the code may assign it. *)
      let subs =
        List.map subs ~f:(fun (name, (sub : Typed.Expr.t)) ->
          match sub.desc with
          | Var (((Bound _ | Persistent _ | By_symbol _) as var_ref), views) ->
            name, First (var_ref, views)
          | _ ->
            ( name
            , Second
                ( Program_env.bind
                    program
                    (Name (Located.create ~loc name))
                    sub.ty
                    ~level:scope.level
                , sub ) ))
      in
      let entries =
        String.Map.of_alist_reduce
          (List.map subs ~f:(fun (name, sub) ->
             ( name
             , match sub with
               | First entry -> entry
               | Second ((ident : Typed.Ident.t), _) ->
                 Typed.Var_ref.Bound (Local ident), [] )))
          ~f:(fun first _ -> first)
      in
      ( List.filter_map subs ~f:(fun (_, sub) -> Either.Second.to_option sub)
      , Map.find entries )
  in
  let used = String.Hash_set.create () in
  let entry name =
    Hash_set.add used name;
    entry name
  in
  let%bind.Result () =
    ensure_body_splice_ok scope ~loc ~code_syntax ~ensure_body:(fun () ->
      ensure_body_toplevels t scope)
  in
  Type_env.ensure_expr_types program.type_env code;
  let%bind.Result generated, embedded_captures =
    let res =
      Program_env.at_compile_time
        ~viewpoint:scope.module_
        ~loc
        program
        (fun ~reflect ->
          Interpreter.splice
            program.interpreter
            ~code
            ~owner:(Program_env.owner program)
            ~level:(scope.level - 1)
            ~viewpoint:(Module_scope.path scope.module_)
            ~entry
            ~reflect)
        ~error:(fun error ->
          Typecheck_error.create ~loc (Splice_evaluation_failed { code; error }))
    in
    Result.map_error res ~f:(fun error ->
      let reported = Scope.report scope error in
      Program_env.record_splice_failure
        program
        ~viewpoint:scope.module_
        ~loc
        ~code:code_syntax
        reported;
      Typecheck_error.already_reported reported)
  in
  let%bind.Result () =
    match captured_at_unknown_type embedded_captures ~loc with
    | None -> Ok ()
    | Some error -> Error error
  in
  List.iter
    (Captures.bindings
       embedded_captures
       ~id:(fun () -> Fresh.id t)
       ~modes:scope.program.modes)
    ~f:(fun (ident, ty, mode) ->
      Program_env.record_embedded scope.program ident ~ty ~mode);
  Option.iter (splice_expansion program generated) ~f:(fun expansion ->
    Program_env.record_splice
      program
      ~viewpoint:scope.module_
      ~loc
      ~code:code_syntax
      expansion);
  let%map.Result () =
    match subs with
    | Implicit _ -> Ok ()
    | Explicit subs ->
      List.find subs ~f:(fun (name, _) ->
        not (Set.mem listed name || Hash_set.mem used name))
      |> Option.value_map
           ~default:(Ok ())
           ~f:(fun (name, (sub : Typed.Expr.t)) ->
             error
               ~loc:(Map.find name_locs name |> Option.value ~default:sub.loc)
               (Unused_substitution name))
  in
  let expansion =
    with_bindings
      scope
      (List.map
         bindings
         ~f:(fun ((ident : Typed.Ident.t), (sub : Typed.Expr.t)) ->
           ident, sub.ty, Map.find_exn modes (Typed.Ident.to_string ident)))
      ~f:(fun () ->
        (* Each expansion's annotations name their own type variables. *)
        let scope =
          { scope with
            annotation_vars =
              Type_env.Annotation_vars.create
                scope.program.type_env
                ~rank:scope.rank
          ; expansion = true
          }
        in
        check_expr t scope ~at ~expr:(Source.Expr.Generated generated) ~ty)
  in
  List.fold_right bindings ~init:expansion ~f:(fun (ident, body) in_ ->
    { Typed.Expr.desc =
        Let
          { ident
          ; args = []
          ; annots = []
          ; result_annot = None
          ; mode = None
          ; generalized = false
          ; body
          ; in_
          }
    ; ty = in_.ty
    ; loc
    ; made = Typed.Expr.Made.none
    })

and labelled_types t scope ~parts fields ~expected ~hint =
  Poly_row.report_duplicate_labels scope fields;
  List.map fields ~f:(fun ((label : Syntax.Name.t), expr) ->
    ( label.txt
    , Mode_rules.Parts.part parts (Label label.txt) Modality.id (fun at ->
        expr_type
          t
          scope
          ~at
          ~expr
          ?expected:(Pattern_check.row_entry expected `Record ~label:label.txt)
          ~hint) ))

(* Checks [expr] has type [ty], [expected] (by default [ty]) being what it is
   known to be. *)
and check_expr ?expected ?hint ?applied ?alias t scope ~at ~expr ~ty =
  let expr =
    expr_type
      ?applied
      ?alias
      t
      scope
      ~at
      ~expr
      ~expected:(Option.value expected ~default:ty)
      ?hint
  in
  if Scope.subtypes t scope ~lower:expr.ty ~upper:ty ~loc:expr.loc
  then expr
  else
    { desc = Error [ expr ]
    ; ty = Type.error
    ; loc = expr.loc
    ; made = Typed.Expr.Made.none
    }

(* Resolves the entries of the context of code spliced outside quotes, which
   runs now, so must be known: the rest of it is empty. *)
and substitute_outside_quotes t (scope : Scope.t) ~at ~context ~loc ~providers =
  let%bind.Result captures, (_ : String.Set.t), tail =
    substitute_entries
      t
      scope
      ~at
      ~row:context
      ~seen:String.Set.empty
      ~loc
      ~providers
  in
  let%map.Result () =
    match tail with
    | None -> Ok ()
    | Some tail -> Unify.unify_row t ~row1:tail ~row2:REmpty |> lift ~loc
  in
  List.rev captures

(* Resolves the code's entries known here, giving the binder each that may be
   captured is captured by and, if the rest of its context isn't known, what
   settles it once the definition the splice is in is inferred (see
   [pending_splice]). [providers]: the static resolutions recorded when the code
   was first checked, of code checked again: they resolve its entries here, as
   they do when it runs, its entries of no binder passing through. The rest is
   sealed for the names the first check's seal kept free ([Provider.Sealed]),
   judged as when they are known here ([recorded_resolution]); the others pass
   through, as when known here: so what an entry resolves to doesn't depend on
   whether it reaches the splice before or after it is checked again. *)
and substitute_in_quote t (scope : Scope.t) quote ~at ~context ~loc ~providers =
  let%bind.Result captures, seen, tail =
    substitute_entries
      t
      scope
      ~at
      ~row:context
      ~seen:String.Set.empty
      ~loc
      ~providers
  in
  let captures = List.rev captures in
  match tail, providers with
  | None, _ -> Ok (captures, None)
  | Some tail, None ->
    let%map.Result tail_captures, settle =
      pending_splice t scope ~at quote ~tail ~seen ~loc
    in
    captures @ tail_captures, Some settle
  | Some tail, Some providers ->
    let bound =
      Map.filteri providers ~f:(fun ~key ~data ->
        (not (Set.mem seen key))
        &&
        match (data : Source.Expr.Subs.Provider.t) with
        | Local _ | Toplevel _ -> true
        | Outside_quote | Sealed -> false)
    in
    let rest = Scope.fresh_row t scope in
    let%bind.Result () =
      Unify.unify_row
        t
        ~row1:tail
        ~row2:
          (Map.fold_right bound ~init:rest ~f:(fun ~key:name ~data:_ rest ->
             Type.RExtend
               ( name
               , Scope.fresh_presence t scope
               , Scope.fresh_presence t scope
               , None
               , Scope.fresh_ty t scope
               , rest )))
      |> lift ~loc
    in
    let%bind.Result bound_captures, seen, (_ : Type.row option) =
      substitute_entries
        t
        scope
        ~at
        ~row:tail
        ~seen
        ~loc
        ~providers:(Some providers)
    in
    let error = late_entry_error scope ~loc in
    Splice_seal.seal
      scope.program.late_splice_entries
      rest
      (Splice_seal.Site.create
         ~error:(fun name ->
           match
             (Map.find providers name : Source.Expr.Subs.Provider.t option)
           with
           | Some Sealed -> error name
           | Some (Local _ | Toplevel _ | Outside_quote) | None -> None)
         ~report:(report_late scope));
    let%map.Result passed = pass_through t scope quote ~tail:rest ~seen ~loc in
    ( captures
      @ List.rev bound_captures
      @ List.map passed ~f:(fun name -> name, Provided.of_provider Sealed)
    , None )

(* Resolves the entries of [row] not [seen], giving the binder each that may be
   captured is captured by, the names of [row] and [seen], and [row]'s tail, if
   it has one. *)
and substitute_entries t scope ~at ~row ~seen ~loc ~providers =
  let rec go row ~seen ~captures =
    match Type.canonical_row row with
    | REmpty -> Ok (captures, seen, None)
    | RVar _ as tail -> Ok (captures, seen, Some tail)
    | RExtend (name, presence, assigned, mode, ty, rest) ->
      let%bind.Result captured =
        match Type.canonical_presence presence with
        | _ when Set.mem seen name -> Ok None
        | Absent -> Ok None
        | Present | PVar _ ->
          substitute_entry
            t
            scope
            ~at
            ~name
            ~presence
            ~assigned
            ~mode
            ~ty
            ~loc
            ~providers
      in
      let captures =
        Option.fold captured ~init:captures ~f:(fun captures provided ->
          (name, provided) :: captures)
      in
      go rest ~seen:(Set.add seen name) ~captures
  in
  go row ~seen ~captures:[]

(* The splice, in [scope], of code whose context's [tail] isn't known there: the
   locals of the quote's stage here, which may capture its entries, are given
   explicit entries now ([capture_tail]). The rest is settled once the
   definition the splice is in is inferred, before it is generalized, from what
   is known then: the entries known are resolved as names written at the splice,
   and the rest passes through to the quote's context ([pass_through]), sealed
   ([Splice_seal]): an entry that reaches it later, from outside the definition,
   is an error if a local or toplevel here would bind it. So whether an entry is
   bound here depends neither on the order the definition is inferred in nor on
   anything outside it, but for the entries of a generalized rest, which are its
   instances', and pass through, as its type promises. [seen]: the entries
   resolved at the splice. Settling gives the captures of the entries it
   resolves. *)
and pending_splice
  t
  (scope : Scope.t)
  ~at
  (quote : Scope.quote)
  ~tail
  ~seen
  ~loc
  =
  let%map.Result tail_captures, rest, seen =
    capture_tail t scope ~at ~tail ~seen ~loc
  in
  let scope = { scope with locals = Env.snapshot scope.locals } in
  let settle () =
    (let%bind.Result captured, seen, rest =
       substitute_entries t scope ~at ~row:rest ~seen ~loc ~providers:None
     in
     match rest with
     | None -> Ok captured
     | Some rest ->
       let%map.Result passed =
         pass_through t scope quote ~tail:rest ~seen ~loc
       in
       Splice_seal.seal
         scope.program.late_splice_entries
         rest
         (Splice_seal.Site.create
            ~error:(late_entry_error scope ~loc)
            ~report:(report_late scope));
       List.map passed ~f:(fun name -> name, Provided.of_provider Sealed)
       @ captured)
    |> Result.map_error ~f:(Scope.report scope)
  in
  tail_captures, settle

(* The error of spliced code's entry [name] reaching the splice at [loc] of
   [scope] once it is settled: [Captured_late] if [name] written there would be
   bound, other than by a local of the quote's stage, which [capture_tail] gives
   an entry; as written there if an include after the splice generates it. Asked
   once every include is expanded ([Splice_seal.Late.within]), of the locals at
   the splice now. *)
and late_entry_error (scope : Scope.t) ~loc =
  let scope = { scope with locals = Env.snapshot scope.locals } in
  fun name ->
    let captured () = Some (Typecheck_error.create ~loc (Captured_late name)) in
    match Env.lookup scope.locals name ~level:scope.level with
    | Bound entry ->
      (match entry.binder with
       | Toplevel _ -> captured ()
       | Local _ -> if entry.level <> scope.level then captured () else None)
    | Forgotten -> None
    | Unbound ->
      let path : Syntax.Decl_path.t = Path (Syntax.Path.name name) in
      (match Module_scope.find_value scope.module_ path ~loc with
       | Ok (Toplevel _) | Error _ -> captured ()
       | Ok (Prim _ | Intrinsic _ | Unbound) ->
         if Module_scope.generated_after_value scope.module_ name
         then Some (Module_scope.unbound_value scope.module_ path ~loc)
         else None)

and report_late (scope : Scope.t) =
  let muted = scope.program.muted in
  fun error ->
    Program_env.with_muted scope.program muted ~f:(fun () ->
      ignore (Scope.report scope error : Error_sink.Reported.t))

and constrain_assigned
  t
  (scope : Scope.t)
  ~held
  ~crossed
  ~ty
  ~name
  ~assigned
  ~loc
  write_mode
  =
  match Type.canonical_presence assigned with
  | Present ->
    Mode_rules.assign_mode
      (Scope.modes scope)
      ~held
      ~crossed
      ~ty
      ~name
      ~loc
      write_mode
  | PVar _ ->
    (match
       Unify.constrain_if_assigned
         t
         ~assigned
         { name
         ; ty
         ; outer = Arrow_modes.Side.Var (held :> Mode.Var.t)
         ; inner = Arrow_modes.Side.Var write_mode
         ; locks = Mode_rules.lock_chain crossed
         ; loc
         ; viewpoint =
             Some (Type_env.viewpoint_path scope.program.type_env scope.module_)
         }
     with
     | Ok () -> ()
     | Error error ->
       ignore
         (Scope.report
            scope
            (Typecheck_error.create ~loc (Unification_error error))
          : Error_sink.Reported.t))
  | Absent -> ()

(* Spliced code's entry [name], in code checked again, resolved as when the code
   was first checked ([providers]), as it is when it runs: by the binder
   recorded then, if any, else a free variable of the quote, passing as
   recorded. *)
and recorded_resolution
  t
  (scope : Scope.t)
  (quote : Scope.quote)
  ~providers
  ~name
  ~presence
  ~loc
  =
  let free = Resolution.Free { quote; name; unusable = None } in
  let passes (resolution : Resolution.t) =
    resolution, Typed.Provider.Outside_quote
  in
  match (Map.find providers name : Source.Expr.Subs.Provider.t option) with
  | Some (Local ident) ->
    Ok
      (passes
         (match Env.find_binder scope.locals (Local ident) ~name with
          | Some entry -> recorded_entry scope ~name entry
          | None -> free))
  | Some (Toplevel canonical) ->
    let seals =
      match
        Module_scope.find_value
          scope.module_
          (Path (Syntax.Path.name name))
          ~loc
      with
      | Ok (Toplevel { name = found; seals; views = _ })
        when Canonical_name.equal found canonical -> seals
      | Ok _ | Error _ -> []
    in
    spliced_toplevel
      t
      scope
      (Program_env.toplevel scope.program canonical)
      ~seals
      ~name
      ~presence
      ~loc
    |> Result.map ~f:passes
  | Some Sealed ->
    (* It reaches the splice, which kept it free as it wasn't in the code's
       context when the splice was settled: an error if bound here, as it was
       then. *)
    let error = late_entry_error scope ~loc in
    Splice_seal.Late.add
      scope.program.late_splice_entries
      presence
      ~check:(fun () -> Option.iter (error name) ~f:(report_late scope));
    Ok (free, Typed.Provider.Sealed)
  | Some Outside_quote | None -> Ok (passes free)

(* The recorded binder [entry] of spliced code's entry [name]. *)
and recorded_entry (scope : Scope.t) ~name (entry : Env.Entry.t) =
  if scope.check_modes
  then Resolution.of_entry scope ~name:(Local name) (Some entry)
  else Resolution.of_static scope Local ~name:(Local name) entry

(* Spliced code's entry [name], no local's here, resolved as the name written
   here: by the toplevel the module's scope names it by, if any. Code that may
   not use it can't if that toplevel can't be used here, as when written (eg.
   one being checked, from compile-time code). Code spliced outside quotes is
   checked and runs now, so if it may use [name], it doesn't: providing it
   anyway could add a dependency on its toplevel, and would depend on whether
   that is checked yet. *)
and spliced_toplevel_resolution t (scope : Scope.t) ~name ~presence ~loc =
  let none () = Ok (Resolution.of_entry scope ~name:(Local name) None) in
  match
    Module_scope.find_value scope.module_ (Path (Syntax.Path.name name)) ~loc
  with
  | Ok (Toplevel _)
    when Option.is_none scope.quote
         &&
         match Type.canonical_presence presence with
         | Present -> false
         | Absent | PVar _ -> true -> none ()
  | Ok (Toplevel { name = canonical; seals; views = _ }) ->
    spliced_toplevel
      t
      scope
      (Program_env.toplevel scope.program canonical)
      ~seals
      ~name
      ~presence
      ~loc
  | Ok Unbound when Option.is_some scope.quote ->
    (* Passed through; but if an include after the splice generates [name], it
       is unbound here as the name written here would be, judged once the
       includes are expanded, whenever they are. *)
    Splice_seal.Late.add
      scope.program.late_splice_entries
      presence
      ~check:(fun () ->
        if Module_scope.generated_after_value scope.module_ name
        then
          report_late
            scope
            (Module_scope.unbound_value
               scope.module_
               (Path (Syntax.Path.name name))
               ~loc));
    none ()
  | Ok (Prim _ | Intrinsic _ | Unbound) -> none ()
  | Error (error : Typecheck_error.t) ->
    (* As for a name written here, eg. one only a splice it is in generates. *)
    (match Type.canonical_presence presence with
     | Present -> Error error
     | Absent | PVar _ -> Ok (Resolution.Unusable error.kind))

and spliced_toplevel t (scope : Scope.t) toplevel ~seals ~name ~presence ~loc =
  match seen_toplevel_entry t scope toplevel ~seals ~loc with
  | Ok entry -> Ok (Resolution.of_entry scope ~name:(Local name) (Some entry))
  | Error (error : Typecheck_error.t) ->
    (match Type.canonical_presence presence with
     | Present -> Error error
     | Absent | PVar _ -> Ok (Resolution.Unusable error.kind))

(* [entry] provides spliced code's entry [name], read at [read_mode] and written
   at [write_mode]: [embedded], as a written name would embed it. *)
and provide_entry
  t
  (scope : Scope.t)
  ~at
  ~name
  ~by_symbol
  ~embedded
  (entry : Env.Entry.t)
  ~presence
  ~assigned
  ~ty
  ~read_mode
  ~write_mode
  ~loc
  =
  let embedding = Uses.embedding ~spliced:true scope entry ~name ~loc in
  Uses.use_entry
    ?embedding
    scope
    ~by_symbol
    ~at:(Mode_rules.Splice.entry read_mode)
    entry
    ~name
    ~loc;
  let%bind.Result () =
    provides_assigned
      t
      ~name
      ~assigned
      ~mutable_:(binder_is_mutable ~views:[] scope entry.binder)
      ~loc
  in
  let instance = Uses.instantiate_entry t scope entry ~loc in
  let%map.Result () =
    Unify.unify_if_present t ~presence ~ty1:ty ~ty2:instance |> lift ~loc
  in
  (match entry.held with
   | Some _ -> Mode_rules.Splice.uses_mutable (Scope.modes scope) at ~name ~loc
   | None -> ());
  Option.iter entry.held ~f:(fun held ->
    constrain_assigned
      t
      scope
      ~held
      ~crossed:(Env.Entry.crossed entry ~locks:scope.locks)
      ~ty
      ~name
      ~assigned
      ~loc
      write_mode);
  match embedded, entry.binder with
  | true, Local _ ->
    (* Of an earlier stage: bound in the quote to the value it embeds. *)
    let ident = Program_env.fresh_ident scope.program name in
    Program_env.add_info scope.program ident ~ty:instance ~level:scope.level;
    { Provided.provider = Local (Local ident)
    ; binding =
        Some
          ( ident
          , { Typed.Expr.desc = Var (Persistent entry.binder, [])
            ; ty = instance
            ; loc
            ; made = Typed.Expr.Made.none
            } )
    }
  | true, Toplevel _ | false, _ -> Provided.of_provider (Local entry.binder)

(* Resolves spliced code's entry [name] as the name written here would be: the
   closest local, then the module's scope; in code checked again, as recorded
   ([providers]). *)
and substitute_entry
  t
  (scope : Scope.t)
  ~at
  ~name
  ~presence
  ~assigned
  ~mode
  ~ty
  ~loc
  ~providers
  =
  let%bind.Result resolution, passes_as =
    match providers, scope.quote with
    | Some providers, Some quote ->
      recorded_resolution t scope quote ~providers ~name ~presence ~loc
    | (Some _ | None), _ ->
      Result.map
        ~f:(fun resolution -> resolution, Typed.Provider.Outside_quote)
        (match Env.lookup scope.locals name ~level:scope.level, scope.quote with
         | Bound entry, _ ->
           Ok (Resolution.of_entry scope ~name:(Local name) (Some entry))
         | Forgotten, None -> Ok (Resolution.Unusable (Forgotten name))
         | Forgotten, Some _ ->
           Ok (Resolution.of_entry scope ~name:(Local name) None)
         | Unbound, _ ->
           spliced_toplevel_resolution t scope ~name ~presence ~loc)
  in
  resolved_entry
    t
    scope
    ~at
    ~name
    ~presence
    ~assigned
    ~mode
    ~ty
    ~loc
    ~passes_as
    resolution

(* Spliced code's entry [name], resolved as [resolution]: the binder that
   provides it, if any; [passes_as] if it stays free. *)
and resolved_entry
  t
  (scope : Scope.t)
  ~at
  ~name
  ~presence
  ~assigned
  ~mode
  ~ty
  ~loc
  ~passes_as
  (resolution : Resolution.t)
  =
  let provide ?(embedded = false) ~by_symbol entry =
    (* Whether the code uses it may not be known yet: assume it does. *)
    let read_mode, write_mode =
      match mode with
      | Some ({ read; write } : Entry_modes.t) ->
        ( Arrow_modes.Side.to_var (Fresh.modes t) ~rank:scope.rank read
        , Arrow_modes.Side.to_var (Fresh.modes t) ~rank:scope.rank write )
      | None ->
        ( Mode_rules.arrow_mode (Scope.modes scope)
        , Mode_rules.arrow_mode (Scope.modes scope) )
    in
    provide_entry
      t
      scope
      ~at
      ~name
      ~by_symbol
      ~embedded
      entry
      ~presence
      ~assigned
      ~ty
      ~read_mode
      ~write_mode
      ~loc
    |> Result.map ~f:Option.some
  in
  match resolution with
  | Unusable kind ->
    (* Code that may use [name] can't, so doesn't. *)
    let kind : Typecheck_error.Kind.t =
      match kind, scope.quote with
      | Not_in_scope _, None ->
        (match Unusable_in_quotes.find ~entry:ty ~name with
         | Some unusable -> Free_in_spliced_code { name; unusable }
         | None -> kind)
      | Not_embeddable not_embeddable, _ ->
        Not_embeddable { not_embeddable with spliced = true }
      | _ -> kind
    in
    let%map.Result () =
      Unify.make_absent t presence ~error:(Typecheck_error.create ~loc kind)
    in
    None
  | Local entry -> provide ~by_symbol:false entry
  | Embedded entry -> provide ~embedded:true ~by_symbol:false entry
  | By_symbol entry -> provide ~by_symbol:true entry
  | Free { quote; _ } ->
    (match Type.canonical_presence presence with
     | Absent -> ()
     | Present | PVar _ ->
       Uses.use_free
         scope
         ~at
         ~why:(sprintf "%s is a free variable of the quote" name)
         ~loc);
    let%map.Result () =
      Unify.constrain_row
        ~locks:(Mode_rules.row_locks scope.locks)
        ~loc
        t
        ~row:(RExtend (name, presence, assigned, mode, ty, REmpty))
        ~bound:quote.context
        ~shadowed:String.Set.empty
      |> lift ~loc
    in
    Some (Provided.of_provider passes_as)

(* The rest of the code's context, [tail], is not known at the splice: as code
   spliced here may yet be given a context naming them, the locals of the
   quote's stage here that may capture its entries are given explicit entries,
   absent if they can't be used. Returns their static resolutions, the rest of
   the context after them, and the names of [seen] and theirs. *)
and capture_tail t (scope : Scope.t) ~at ~tail ~seen ~loc =
  let capture ~name ~by_symbol (entry : Env.Entry.t) =
    (* Whether the code uses it is not known: assume it does. *)
    let read_mode = Mode_rules.arrow_mode (Scope.modes scope) in
    let write_mode = Mode_rules.arrow_mode (Scope.modes scope) in
    let embedding = Uses.embedding ~spliced:true scope entry ~name ~loc in
    Uses.use_entry
      ?embedding
      scope
      ~by_symbol
      ~at:(Mode_rules.Splice.entry read_mode)
      entry
      ~name
      ~loc;
    let ty = Uses.instantiate_entry t scope entry ~loc in
    let assigned = may_be_assigned ~views:[] t scope entry.binder in
    Option.iter entry.held ~f:(fun held ->
      constrain_assigned
        t
        scope
        ~held
        ~crossed:(Env.Entry.crossed entry ~locks:scope.locks)
        ~ty
        ~name
        ~assigned
        ~loc
        write_mode);
    Some
      ( name
      , Scope.fresh_presence t scope
      , assigned
      , Some
          (Entry_modes.create
             ~read:(Arrow_modes.Side.Var read_mode)
             ~write:(Arrow_modes.Side.Var write_mode))
      , ty
      , Some (Typed.Provider.Local entry.binder) )
  in
  let captured =
    Env.visible scope.locals ~level:scope.level
    |> List.filter_map ~f:(fun (name, (entry : Env.Entry.t)) ->
      if Set.mem seen name || entry.level < scope.level
      then None
      else (
        match Resolution.of_entry scope ~name:(Local name) (Some entry) with
        | Local entry -> capture ~name ~by_symbol:false entry
        | By_symbol entry -> capture ~name ~by_symbol:true entry
        | Unusable _ ->
          Some (name, Absent, Absent, None, Scope.fresh_ty t scope, None)
        | Embedded _ | Free _ -> None))
  in
  Uses.use_free
    scope
    ~at
    ~why:"the spliced code may use free variables of the quote"
    ~loc;
  let rest = Scope.fresh_row t scope in
  let%map.Result () =
    Unify.unify_row
      t
      ~row1:tail
      ~row2:
        (List.fold_right
           captured
           ~init:rest
           ~f:(fun (name, presence, assigned, mode, ty, _) rest ->
             Type.RExtend (name, presence, assigned, mode, ty, rest)))
    |> lift ~loc
  in
  ( List.filter_map captured ~f:(fun (name, _, _, _, _, provider) ->
      Option.map provider ~f:(fun provider ->
        name, Provided.of_provider provider))
  , rest
  , List.fold captured ~init:seen ~f:(fun seen (name, _, _, _, _, _) ->
      Set.add seen name) )

(* The rest of the code's context, [tail], once the group owning it is inferred:
   its entries must be free variables of the quote. Returns the names of the
   locals here that don't bind them, as of earlier stages or quotes. *)
and pass_through t (scope : Scope.t) (quote : Scope.quote) ~tail ~seen ~loc =
  let%map.Result () =
    Unify.constrain_row
      ~locks:(Mode_rules.row_locks scope.locks)
      ~loc
      t
      ~row:tail
      ~bound:quote.context
      ~shadowed:seen
    |> lift ~loc
  in
  Env.visible scope.locals ~level:scope.level
  |> List.filter_map ~f:(fun (name, (entry : Env.Entry.t)) ->
    Option.some_if
      ((not (Set.mem seen name))
       && (entry.level < scope.level
           ||
           match Resolution.of_entry scope ~name:(Local name) (Some entry) with
           | Embedded _ | Free _ -> true
           | Local _ | By_symbol _ | Unusable _ -> false))
      name)

and substitute_explicitly t scope ~at ~context ~subs ~loc =
  let%bind.Result () =
    Duplicates.check (List.map subs ~f:fst) ~error:(fun name ->
      Duplicate_substitution name)
  in
  let rec lacks (row : Type.row) name =
    match Type.canonical_row row with
    | REmpty -> true
    | RVar _ -> false
    | RExtend (entry, presence, _, _, _, rest) ->
      if String.equal entry name
      then (
        match Type.canonical_presence presence with
        | Absent -> true
        | Present | PVar _ -> false)
      else lacks rest name
  in
  let%bind.Result () =
    List.find_map subs ~f:(fun ({ txt = name; loc }, _) ->
      Option.some_if (lacks context name) (loc, name))
    |> Option.value_map ~default:(Ok ()) ~f:(fun (loc, name) ->
      error ~loc (Unused_substitution name))
  in
  let bindings = ref String.Map.empty in
  let%bind.Result provided =
    List.fold_result
      subs
      ~init:[]
      ~f:(fun acc ({ txt = name; loc = name_loc }, expr) ->
        let%map.Result expr, entry_mode =
          match expr with
          | None ->
            let entry_mode = Mode_rules.arrow_mode (Scope.modes scope) in
            let%map.Result ty, var_ref, views =
              named_var_type
                t
                scope
                ~at:(Mode_rules.Splice.entry entry_mode)
                ~path:(Path (Syntax.Path.name name))
                ~loc:name_loc
            in
            ( { Typed.Expr.desc = Var (var_ref, views)
              ; ty
              ; loc = name_loc
              ; made = Typed.Expr.Made.none
              }
            , entry_mode )
          | Some expr ->
            let expr, binding =
              Mode_rules.Splice.substitution
                (Scope.modes scope)
                at
                ~loc:name_loc
                (fun at -> expr_type t scope ~at ~expr)
            in
            bindings := Map.set !bindings ~key:name ~data:binding;
            Ok (expr, (binding :> Mode.Var.t))
        in
        (name, expr, entry_mode) :: acc)
  in
  (* Only a variable that is mutable can be assigned, as itself. *)
  let assigned (expr : Typed.Expr.t) : Type.presence =
    match expr.desc with
    | Var ((Bound binder | Persistent binder), views) ->
      may_be_assigned t scope binder ~views
    | Var (By_symbol ident, views) ->
      may_be_assigned t scope (Toplevel ident) ~views
    | _ -> Absent
  in
  let provided_with_assigned =
    List.map provided ~f:(fun (name, expr, value_mode) ->
      let read_mode = Mode_rules.arrow_mode (Scope.modes scope) in
      let write_mode = Mode_rules.arrow_mode (Scope.modes scope) in
      Mode_rules.Splice.provide_entry
        (Scope.modes scope)
        ~entry:read_mode
        ~value:value_mode
        ~ty:expr.ty
        ~loc:expr.loc;
      name, expr, read_mode, write_mode, assigned expr)
  in
  let row =
    List.fold
      provided_with_assigned
      ~init:Type.REmpty
      ~f:(fun rest (name, expr, read_mode, write_mode, assigned) ->
        Type.RExtend
          ( name
          , Scope.fresh_presence t scope
          , assigned
          , Some
              (Entry_modes.create
                 ~read:(Arrow_modes.Side.Var read_mode)
                 ~write:(Arrow_modes.Side.Var write_mode))
          , expr.ty
          , rest ))
  in
  let%map.Result () =
    Unify.unify_row t ~row1:context ~row2:row
    |> Result.map_error ~f:(fun (error : Unification_error.t) ->
      match error with
      | Row_mismatch (_, _, Assigned name) ->
        Typecheck_error.create ~loc (Spliced_code_assigns_immutable name)
      | error -> Typecheck_error.unification_error ~loc error)
  in
  let constrain_assigned = constrain_assigned t scope in
  List.iter
    provided_with_assigned
    ~f:(fun (name, expr, _read_mode, write_mode, assigned) ->
      match expr.desc, Type.canonical_presence assigned with
      | ( Var ((Bound (Local ident) | Persistent (Local ident)), _)
        , (Present | PVar _) ) ->
        Option.iter
          (Env.find_binder
             scope.locals
             (Local ident)
             ~name:(Typed.Ident.to_string ident))
          ~f:(fun entry ->
            Option.iter entry.held ~f:(fun held ->
              Mode_rules.Splice.uses_mutable
                (Scope.modes scope)
                at
                ~name
                ~loc:expr.loc;
              constrain_assigned
                ~held
                ~crossed:(Env.Entry.crossed entry ~locks:scope.locks)
                ~ty:expr.ty
                ~name
                ~loc:expr.loc
                ~assigned
                write_mode))
      | ( Var
            ( ( Bound (Toplevel ident)
              | Persistent (Toplevel ident)
              | By_symbol ident )
            , _ )
        , (Present | PVar _) ) ->
        let toplevel = Program_env.toplevel_of_ident scope.program ident in
        let held =
          match toplevel.state with
          | In_progress { held; _ } -> held
          | Done { entry; _ } ->
            (Program_env.imported_entry scope.program toplevel entry).held
          | Unchecked -> None
        in
        Option.iter held ~f:(fun held ->
          Mode_rules.Splice.uses_mutable
            (Scope.modes scope)
            at
            ~name
            ~loc:expr.loc;
          constrain_assigned
            ~held
            ~crossed:[]
            ~ty:expr.ty
            ~name
            ~loc:expr.loc
            ~assigned
            write_mode)
      | _ -> ());
  List.rev_map provided ~f:(fun (name, expr, _) -> name, expr), !bindings

(* Of a variable the caller names, through [views]. *)
and binder_is_mutable ~views (scope : Scope.t) (binder : Typed.Binder.t) =
  Program_env.is_mutable scope.program binder
  &&
  match binder with
  | Local _ -> true
  | Toplevel ident ->
    not
      (sealed_immutable
         scope
         ~path:(Resolved { name = Typed.Toplevel_ident.name ident; views })
         ~loc:Loc.none)

(* Whether a seal [scope] sees the toplevel [path] names through declares it
   [val], not [val mut], or hides it. *)
and sealed_immutable ~(path : Syntax.Decl_path.t) (scope : Scope.t) ~loc =
  let seals =
    match path with
    | (Path _ | Root _ | Resolved_module _) as path ->
      (match Module_scope.find_value scope.module_ path ~loc with
       | Ok (Toplevel { seals; _ }) -> Some seals
       | Ok (Prim _ | Intrinsic _ | Unbound) | Error _ -> None)
    | Resolved decl ->
      Module_scope.resolved_seen
        scope.module_
        decl
        Value
        ~loc
        ~unbound:(fun path -> Not_in_scope path)
      |> Result.ok
      |> Option.map ~f:snd
  in
  match seals with
  | None -> true
  | Some seals ->
    List.exists
      (List.filter_map seals ~f:Module_scope.sig_val)
      ~f:(fun sig_val -> not sig_val.mut_)

(* The assignedness of an entry provided by [binder]: code may assign it only if
   it is mutable. *)
and may_be_assigned ~views t scope binder : Type.presence =
  if binder_is_mutable ~views scope binder
  then Scope.fresh_presence t scope
  else Absent

and provides_assigned t ~name ~assigned ~mutable_ ~loc =
  if mutable_
  then Ok ()
  else
    Unify.make_absent
      t
      assigned
      ~error:(Typecheck_error.create ~loc (Spliced_code_assigns_immutable name))
;;

module Path_key = struct
  type t = string list [@@deriving compare, sexp_of]

  include functor Comparable.Make_plain
end

module Checked = struct
  type sealed_implementations = Signature.t Path_key.Map.t

  type t =
    { signature : Signature.t
    ; sealed_implementations : sealed_implementations
    ; program : Typed.Program.t
    ; expansions : Expansion.t list
    ; references : (Loc.t * Name_reference.t) list option
    ; crosses_access : Type.ty -> bool
    ; warnings : Typecheck_error.t list
    ; crosses : Type.ty -> bool
    ; interface_crossing :
        ?generated:(Canonical_name.t -> bool)
        -> path:string list
        -> unit
        -> (Type.ty -> bool) * (Type.ty -> bool)
    }

  let implementation t ~path =
    let rec replace items ~prefix = function
      | [] -> items
      | segment :: rest ->
        let next_prefix = prefix @ [ segment ] in
        List.map items ~f:(function
          | Signature.Item.Module { name; implementation = None; items }
            when String.equal name segment ->
            let items =
              Option.value
                (Map.find t.sealed_implementations next_prefix)
                ~default:items
            in
            Signature.Item.Module
              { name
              ; implementation = None
              ; items = replace items ~prefix:next_prefix rest
              }
          | item -> item)
    in
    replace t.signature ~prefix:[] path
  ;;
end

module Failed = struct
  type t =
    { errors : Typecheck_error.t list
    ; partial : Checked.t
    }
end

(* Checks the code of [scope] (see [Uses.code_checked]), settling its splices
   once it is inferred. *)
let checking_code t (scope : Scope.t) f =
  (* Even if [f] raises: the uses it handed on are not left generalized. *)
  Type_env.with_viewpoint scope.program.type_env scope.module_ (fun () ->
    Exn.protect
      ~f:(fun () ->
        let result = f () in
        Pending_splices.settle scope.pending_splices;
        result)
      ~finally:(fun () -> Uses.code_checked t scope))
;;

let toplevel_scope
  ?generated
  ?(check_modes = true)
  t
  program
  module_
  ~level
  ~in_expect_test
  =
  let rank = 1 in
  let scc =
    Scc_frame.create
      (Fresh.id t)
      (Code { within = Stack.top program.Program_env.checking })
  in
  { Scope.program
  ; level
  ; rank
  ; locals = Env.create ()
  ; quote = None
  ; module_
  ; scc
  ; annotation_vars = Type_env.Annotation_vars.create program.type_env ~rank
  ; in_expect_test
  ; generated
  ; syntax_splice = None
  ; locks = []
  ; params = []
  ; allocations = None
  ; owner = None
  ; uses = Uses.of_code program scc
  ; pending_splices = Pending_splices.create ()
  ; expansion = false
  ; warnings = Module_scope.warnings module_
  ; check_modes
  }
;;

let check_expect_test t program module_ ~name ~body ~loc ~generated =
  let scope =
    toplevel_scope ?generated t program module_ ~level:0 ~in_expect_test:true
  in
  let at = Mode_rules.Expected.fresh (Scope.modes scope) in
  let body =
    checking_code t scope (fun () ->
      check_expr t scope ~at ~expr:(Source.Expr.Syntax body) ~ty:Type.unit)
  in
  { Typed.Expect_test.name; body; loc; generated = Option.is_some generated }
;;

let check_bench t program module_ ~name ~param ~body ~loc ~generated =
  let scope =
    toplevel_scope ?generated t program module_ ~level:0 ~in_expect_test:false
  in
  let at = Mode_rules.Expected.fresh (Scope.modes scope) in
  checking_code t scope
  @@ fun () ->
  match (param : Syntax.Bench_param.t option) with
  | None ->
    let body =
      check_expr
        t
        scope
        ~at
        ~expr:(Source.Expr.Syntax body)
        ~ty:(Scope.fresh_ty t scope)
    in
    { Typed.Bench.name
    ; param = None
    ; body
    ; loc
    ; generated = Option.is_some generated
    }
  | Some { name = param; args } ->
    let fn =
      Function_type.create
        ~merge:false
        t
        scope
        ~args:[ Source.Binder.Name param, Syntax.Annot.none ]
        ~annot:None
        ~res_mode:None
        ~body:(Source.Expr.Syntax body)
        ~loc
    in
    let { Function_type.args = params; res_ty; _ } = fn in
    let ident, param_ty = List.hd_exn params in
    let args =
      List.map args ~f:(fun arg ->
        check_expr t scope ~at ~expr:(Source.Expr.Syntax arg) ~ty:param_ty)
    in
    let ( (body, (_ : Typed.Allocation.Id.t list))
        , (_ : Typed.Allocation.Id.t option) )
      =
      Mode_rules.Alloc.closure (Scope.modes scope) at ~loc (fun closure ->
        check_body t scope ~closure ~fn ~loc)
    in
    { Typed.Bench.name
    ; param = Some (ident, args)
    ; body
    ; loc
    ; generated = Option.is_some generated
    }
;;

(* Code run by [Stag.Code.run], checked anew at [ty], the type it is run at, at
   [level], in [module_]: whatever the code it was built from was checked at,
   each piece of it is inferred where it is spliced, as a toplevel splice's code
   is. *)
let check_run_code
  t
  (program : Program_env.t)
  module_
  ({ expr; owner } : Run_code.t)
  ~ty
  ~level
  =
  Program_env.checking_run_code
    program
    ~owner
    ~id:(fun () -> Fresh.id t)
    ~f:(fun () ->
      let ty =
        Option.value_or_thunk ty ~default:(fun () ->
          Type.TVar (Fresh.var t ~rank:0))
      in
      let unfinished = Stack.length program.unfinished in
      let checked, errors =
        Program_env.isolated program ~f:(fun () ->
          Splice_seal.Late.within program.late_splice_entries ~f:(fun () ->
            let scope =
              toplevel_scope t program module_ ~level ~in_expect_test:false
            in
            let at = Mode_rules.Expected.fresh (Scope.modes scope) in
            let loc = Run_code.Expr.loc expr in
            checking_code t scope (fun () ->
              let bind
                (bindings : (Typed.Ident.t * Type.ty * Mode.Const.t) list)
                ~f
                =
                with_bindings
                  scope
                  (List.map bindings ~f:(fun (ident, ty, mode) ->
                     ( ident
                     , ty
                     , Mode_rules.Binding.lifted
                         (Scope.modes scope)
                         mode
                         ~name:(Typed.Ident.to_string ident)
                         ~loc:Loc.none )))
                  ~f
              in
              let embedded_at_unknown_type error =
                ignore (Scope.report scope error : Error_sink.Reported.t);
                { Typed.Expr.desc = Error []
                ; ty
                ; loc
                ; made = Typed.Expr.Made.none
                }
              in
              match expr with
              | Typed { expr; captures } ->
                (match captured_at_unknown_type captures ~loc with
                 | Some error -> embedded_at_unknown_type error
                 | None ->
                   bind
                     (Captures.bindings
                        captures
                        ~id:(fun () -> Fresh.id t)
                        ~modes:scope.program.modes)
                     ~f:(fun () ->
                       check_expr t scope ~at ~expr:(Generated expr) ~ty))
              | Decoded { code; poly_captures } ->
                let recorded = Source.Recorded.create code t in
                let cap_array = Array.of_list code.captures in
                let entries = Array.create ~len:(Array.length cap_array) None in
                Array.iteri
                  cap_array
                  ~f:(fun i { ident = _; direct = _; kind } ->
                    let entry : Captures.Entry.t =
                      match kind with
                      | Plain { ty; binding; box = _ } ->
                        let ty = Source.Recorded.ty recorded ty ~rank:0 in
                        Plain
                          { ty
                          ; modes =
                              { Captures.Modes.binding
                              ; fixed = Int.Map.empty
                              ; bounds = Int.Map.empty
                              }
                          }
                      | Poly { poly_id; sub_captures } ->
                        let ty, modes = Map.find_exn poly_captures poly_id in
                        let reaches =
                          List.map sub_captures ~f:(fun idx ->
                            ( cap_array.(idx).ident
                            , Option.value_exn entries.(idx) ))
                        in
                        Polymorphic { ty; modes; reaches }
                    in
                    entries.(i) <- Some entry);
                let captures =
                  Captures.of_entries
                    (Array.to_list cap_array
                     |> List.filter_mapi ~f:(fun i cap ->
                       if cap.direct
                       then Some (cap.ident, Option.value_exn entries.(i))
                       else None))
                in
                (match captured_at_unknown_type captures ~loc with
                 | Some error -> embedded_at_unknown_type error
                 | None ->
                   let direct_bindings = Queue.create () in
                   Array.iteri cap_array ~f:(fun i { ident; direct; _ } ->
                     let ty, binding =
                       match Option.value_exn entries.(i) with
                       | Plain { ty; modes } -> ty, modes.binding
                       | Polymorphic { ty; modes; reaches = _ } ->
                         ( Captures.Modes.apply
                             modes
                             ty
                             ~id:(fun () -> Fresh.id t)
                             ~modes:scope.program.modes
                         , modes.binding )
                     in
                     Program_env.add_info scope.program ident ~ty ~level:0;
                     if direct
                     then Queue.enqueue direct_bindings (ident, ty, binding)
                     else (
                       let mode =
                         Mode_rules.Binding.lifted
                           (Scope.modes scope)
                           binding
                           ~name:(Typed.Ident.to_string ident)
                           ~loc:Loc.none
                       in
                       Program_env.set_mode
                         scope.program
                         ident
                         (mode :> Mode.Var.t)));
                   bind (Queue.to_list direct_bindings) ~f:(fun () ->
                     check_expr
                       t
                       scope
                       ~at
                       ~expr:
                         (let decoded : Source.Expr.t =
                            Decoded (code.expr, recorded)
                          in
                          match code.viewpoint with
                          | None -> decoded
                          | Some viewpoint ->
                            Within_viewpoint (viewpoint, decoded))
                       ~ty)))))
      in
      while Stack.length program.unfinished > unfinished do
        Unify.lower_ty ~rank:0 (Stack.pop_exn program.unfinished)
      done;
      match errors with
      | [] when Typed.Expr.has_error checked ->
        Or_error.error_s [%message "Stag.Code.run: the code did not check"]
      | [] ->
        Type_env.ensure_expr_types program.type_env checked;
        Ok checked
      | errors ->
        Error
          (Error.of_string
             (String.concat
                ~sep:"\n"
                (List.map errors ~f:(fun error ->
                   sprintf
                     "%s: %s"
                     (Loc.to_string error.loc)
                     (Typecheck_error.message error))))))
;;

let declarations_type =
  Type.TCon
    (Prelude_name.list, [ ATy (TCon (Prelude_name.Stag.Toplevel.t, [])) ])
;;

(* The expansion of [splice], if it has one, and whether it is [generated]. *)
let expansion_status splice generated =
  let toplevel = Module_scope.Splice.toplevel splice in
  match toplevel.txt with
  | Include (_, Some written) | Module_splice (_, _, Some written) ->
    Some
      ( written
      , Expansion.status
          ~written:written.txt
          generated
          ~column:toplevel.loc.start.#col
          ~path:(fun namespace ~modules ~locals path ->
            Module_scope.path_from_splice
              splice
              generated
              (match namespace with
               | Type -> Type
               | Constructor -> Constructor
               | Field -> Field
               | Value -> Value)
              ~modules
              ~locals
              path) )
  | _ -> None
;;

let expansions root =
  Module_scope.splices root
  |> List.filter_map ~f:(fun splice ->
    let%bind.Option generated = Module_scope.Splice.generated splice in
    let%map.Option expansion, status = expansion_status splice generated in
    { Expansion.loc = Module_scope.Splice.loc splice; expansion; status })
  |> List.sort ~compare:(fun (a : Expansion.t) b -> Loc.compare a.loc b.loc)
;;

let stag_type modules =
  Type.TCon (Canonical_name.prelude ("Stag" :: modules) "t", [])
;;

(* Checks [expr], written in [scope], and runs it at compile time, unless it did
   not check. *)
let run_at_compile_time
  t
  (program : Program_env.t)
  scope
  ~expr
  ~ty
  ~loc
  ~ensure_body
  ~error
  =
  let code_syntax = Some expr in
  let mark = Program_env.mark program in
  let expr =
    checking_code t scope (fun () ->
      check_expr
        t
        scope
        ~at:(Mode_rules.Expected.fresh (Scope.modes scope))
        ~expr:(Source.Expr.Syntax expr)
        ~ty)
  in
  Scc_frame.hand_over scope.Scope.scc;
  Var_layout.check_waiting (Type_env.layouts program.type_env);
  match Program_env.reported_since program ~since:mark with
  | Some reported ->
    Program_env.record_splice_failure
      program
      ~viewpoint:scope.module_
      ~loc
      ~code:code_syntax
      reported;
    Error (Typecheck_error.already_reported reported)
  | None ->
    let%bind.Result () =
      ensure_body_splice_ok scope ~loc ~code_syntax ~ensure_body
    in
    Type_env.ensure_expr_types program.type_env expr;
    let res =
      Program_env.at_compile_time
        ~viewpoint:scope.module_
        ~loc
        program
        (fun ~reflect ->
          Interpreter.run
            program.interpreter
            ~viewpoint:(Module_scope.path scope.module_)
            expr
            ~level:(-1)
            ~reflect)
        ~error
    in
    if Result.is_error res
    then
      Program_env.record_splice_failure
        program
        ~viewpoint:scope.module_
        ~loc
        ~code:code_syntax
        (Error_sink.Reported.assume Splice_error);
    let%map.Result value = res in
    Queue.enqueue program.declaration_splices expr;
    value
;;

let compile_time_scope t program module_ =
  toplevel_scope t program module_ ~level:(-1) ~in_expect_test:false
;;

(* The type a type splice [.~expr] at [loc] gives. Not abandoned like a splice
   of declarations: a toplevel it uses that is being checked is a cycle, unless
   an enclosing splice of declarations is abandoned. *)
let evaluate_type_splice t program module_ expr ~loc =
  Result.map_error ~f:(Module_scope.within module_)
  @@
  let scope = compile_time_scope t program module_ in
  let%bind.Result value =
    run_at_compile_time
      t
      program
      scope
      ~expr
      ~ty:(stag_type [ "Type_expr" ])
      ~loc
      ~ensure_body:(fun () ->
        Option.iter (Module_scope.body_scope module_) ~f:(fun body_module ->
          ignore
            (Type_env.evaluate_splice program.type_env body_module expr ~loc
             : (Syntax.Type_expr.t, Typecheck_error.t) Result.t)))
      ~error:(fun error ->
        Typecheck_error.create ~loc (Type_splice_failed error))
  in
  match Interpreter.Value.to_syntax value Generated_syntax.Type_expr ~loc with
  | Error error ->
    Program_env.record_splice_failure
      program
      ~viewpoint:module_
      ~loc
      ~code:(Some expr)
      (Error_sink.Reported.assume Splice_error);
    Error (Typecheck_error.create ~loc (Malformed_type_splice error))
  | Ok ty ->
    Program_env.record_splice
      program
      ~viewpoint:module_
      ~loc
      ~code:(Some expr)
      (Type_expr ty);
    Ok ty
;;

(* Runs [f] in [scope], for [splice]: if its code uses a toplevel being checked
   when it began, it is abandoned, to be forced again once that is finished. *)
let forcing (program : Program_env.t) (scope : Scope.t) splice f
  : (_, Module_scope.Force_error.t) Result.t
  =
  let module_ = Module_scope.Splice.module_ splice in
  let unfinished = Stack.length program.unfinished in
  Stack.push program.splice_starts scope.scc.lowlink;
  Program_env.with_muted
    program
    (Module_scope.in_instance module_)
    ~f:(fun () ->
      match f () with
      | exception Program_env.Uses_unfinished ->
        ignore (Stack.pop_exn program.splice_starts : int);
        abandon program scope.scc ~unfinished;
        Error Module_scope.Force_error.Uses_unfinished
      | result ->
        ignore (Stack.pop_exn program.splice_starts : int);
        Result.map_error result ~f:(fun error : Module_scope.Force_error.t ->
          Failed
            (Typecheck_error.already_reported
               (Program_env.report program (Module_scope.within module_ error)))))
;;

(* The type declaration [type t = .~e] defined by what [e] evaluates to. *)
let define_type t (program : Program_env.t) splice =
  let loc = Module_scope.Splice.loc splice in
  let scope =
    compile_time_scope t program (Module_scope.Splice.module_ splice)
  in
  forcing program scope splice (fun () ->
    let%bind.Result value =
      run_at_compile_time
        t
        program
        scope
        ~expr:(Module_scope.Splice.expr splice)
        ~ty:(stag_type [ "Type_decl"; "Kind" ])
        ~loc
        ~ensure_body:(fun () -> Module_scope.force_body_splice splice)
        ~error:(fun error ->
          Typecheck_error.create ~loc (Type_splice_failed error))
    in
    let%map.Result kind =
      Interpreter.Value.to_syntax value Generated_syntax.Type_decl_kind ~loc
      |> Result.map_error ~f:(fun error ->
        Typecheck_error.create ~loc (Malformed_type_splice error))
    in
    let toplevel = Module_scope.Splice.toplevel splice in
    match toplevel.txt with
    | Type decl ->
      [ { toplevel with txt = Syntax.Toplevel.Type { decl with kind } } ]
    | _ -> raise_s [%message "Typecheck.define_type: not a type declaration"])
;;

(* Checks a declaration splice's expression in the module it is written in, and
   runs it at compile time, to the declarations it generates. *)
let generate_unrecorded t (program : Program_env.t) splice
  : (Syntax.Toplevel.t list, Module_scope.Force_error.t) Result.t
  =
  if Module_scope.Splice.defines_type splice
  then define_type t program splice
  else (
    let loc = Module_scope.Splice.loc splice in
    let scope =
      compile_time_scope t program (Module_scope.Splice.module_ splice)
    in
    forcing program scope splice (fun () ->
      let%bind.Result value =
        run_at_compile_time
          t
          program
          scope
          ~expr:(Module_scope.Splice.expr splice)
          ~ty:declarations_type
          ~loc
          ~ensure_body:(fun () -> Module_scope.force_body_splice splice)
          ~error:(fun error ->
            Typecheck_error.create ~loc (Declaration_splice_failed error))
      in
      let%map.Result generated =
        Interpreter.Value.to_syntax value Generated_syntax.Program ~loc
        |> Result.map_error ~f:(fun error ->
          Typecheck_error.create ~loc (Malformed_declarations error))
      in
      match expansion_status splice generated with
      | Some (written, Up_to_date) ->
        Option.value
          (Relocate.toplevels ~written:written.txt generated)
          ~default:generated
      | Some (_, Stale _) | None -> generated))
;;

let generate t (program : Program_env.t) splice
  : (Syntax.Toplevel.t list, Module_scope.Force_error.t) Result.t
  =
  let%map.Result generated = generate_unrecorded t program splice in
  Program_env.record_splice
    program
    ~viewpoint:(Module_scope.Splice.module_ splice)
    ~loc:(Module_scope.Splice.loc splice)
    ~code:(Some (Module_scope.Splice.expr splice))
    (Toplevels generated);
  generated
;;

(* Reports the errors of the signature [mty] of [name], declared in [module_]. *)
let check_signature
  ?(is_module = false)
  (program : Program_env.t)
  module_
  ~(name : Syntax.Name.t)
  (mty : Syntax.Module_type.t)
  =
  let rec check_mty (mty : Syntax.Module_type.t) =
    match mty.txt with
    | Sig items -> check items
    | Functor ((_, param), result) ->
      check_mty param;
      check_mty result
    | Path _ | With _ -> ()
  and check items =
    List.iter items ~f:(fun (item : Syntax.Module_type.Item.t) ->
      match item.txt with
      | Val
          { ty =
              { txt = Modality (_, { txt = Var _ | Var_at _ | Meet_vars _; loc })
              ; _
              }
          ; _
          } ->
        ignore
          (Program_env.report
             program
             (Typecheck_error.create
                ~loc
                (Invalid_mode "a signature item's modality can't be a variable"))
           : Error_sink.Reported.t)
      | Type { kind = Splice _; _ } ->
        ignore
          (Program_env.report
             program
             (Typecheck_error.create ~loc:item.loc Splice_in_signature)
           : Error_sink.Reported.t)
      | Module (_, mty) | Module_type (_, mty) -> check_mty mty
      | _ -> ())
  in
  let { Module_scope.Elaborated_signature.mty; module_types; complete = _ } =
    Module_scope.elaborate_signature
      ~is_module
      module_
      mty
      ~self:(Module_path.child (Module_scope.path module_) (Name name.txt))
      ~report:(fun error ->
        ignore (Program_env.report program error : Error_sink.Reported.t))
  in
  check_mty mty;
  (* Their definitions' errors are reported with the signature's. *)
  List.iter module_types ~f:(fun name ->
    Program_env.use_seals program (Module_type name))
;;

(* Declares the types and toplevels of declarations as they are added. *)
let declare
  ?(seal = fun _ ~match_:_ ~check -> check ())
  ?(alias = fun _ ~check:_ -> ())
  (program : Program_env.t)
  ~in_prelude
  module_
  (toplevel : Syntax.Toplevel.t)
  ~generated_by
  =
  let toplevel, attrs = Syntax.Toplevel.unattributed toplevel in
  (* An instance the program made of a prelude functor is of the prelude too. *)
  let in_prelude =
    in_prelude
    || Module_path.Root.equal (Module_scope.path module_).root Prelude
  in
  let generated =
    Option.map generated_by ~f:(fun splice -> Generated.create splice toplevel)
  in
  let wrap_error error =
    Module_scope.within
      module_
      (match generated with
       | None -> error
       | Some generated -> Generated.wrap_error generated error)
  in
  let sealed (name : Syntax.Name.t) mty =
    seal
      (Seal_check.submodule (Module_scope.path module_) name.txt)
      ~match_:
        (Option.some_if
           (not (Interface_stub.is_stub attrs))
           (module_, name.txt))
      ~check:(fun () ->
        check_signature ~is_module:true program module_ ~name mty)
  in
  let export_attrs =
    List.filter_map attrs ~f:(fun (attr : Syntax.Attribute.t) ->
      if String.equal attr.name.txt "export"
      then Option.map attr.payload ~f:(fun payload -> attr.name.loc, payload)
      else None)
  in
  let export =
    match export_attrs, toplevel.txt with
    | [], _ -> None
    | (attr_loc, sym) :: _, _
      when Module_scope.in_functor_body module_
           || Module_scope.in_instance module_ ->
      if not (Module_scope.in_instance module_)
      then
        ignore
          (Program_env.report
             program
             (wrap_error
                (Typecheck_error.create
                   ~loc:attr_loc
                   (Invalid_export
                      { symbol = sym.txt
                      ; reason = "cannot export a binding from inside a functor"
                      })))
           : Error_sink.Reported.t);
      None
    | (_, sym) :: rest, (Let (_, _ :: _, _, _) | Let_nonrec (_, _ :: _, _, _))
      ->
      List.iter rest ~f:(fun (attr_loc, extra) ->
        ignore
          (Program_env.report
             program
             (wrap_error
                (Typecheck_error.create
                   ~loc:attr_loc
                   (Invalid_export
                      { symbol = extra.txt
                      ; reason =
                          "a binding can have at most one [@@export] attribute"
                      })))
           : Error_sink.Reported.t));
      (match Hashtbl.find program.exports sym.txt with
       | Some first_loc ->
         ignore
           (Program_env.report
              program
              (wrap_error
                 (Typecheck_error.create
                    ~loc:sym.loc
                    (Duplicate_export { symbol = sym.txt; first_loc })))
            : Error_sink.Reported.t);
         None
       | None ->
         (match Hashtbl.find program.externals sym.txt with
          | Some other_loc ->
            ignore
              (Program_env.report
                 program
                 (wrap_error
                    (Typecheck_error.create
                       ~loc:sym.loc
                       (Export_external_collision
                          { symbol = sym.txt; other_loc })))
               : Error_sink.Reported.t);
            None
          | None ->
            Hashtbl.set program.exports ~key:sym.txt ~data:sym.loc;
            Some sym))
    | (attr_loc, sym) :: _, _ ->
      ignore
        (Program_env.report
           program
           (wrap_error
              (Typecheck_error.create
                 ~loc:attr_loc
                 (Invalid_export
                    { symbol = sym.txt
                    ; reason =
                        "only toplevel function bindings (`let f x = ...`) can \
                         be exported"
                    })))
         : Error_sink.Reported.t);
      None
  in
  let add_toplevel
    ?(nonrec_ = false)
    ?(export = None)
    (kind : Toplevel_binding.Kind.t)
    (name : Syntax.Name.t)
    annot
    expr
    =
    let scope =
      if nonrec_ then Module_scope.without module_ Value name.txt else module_
    in
    let name = Module_scope.canonical_name module_ name.txt in
    let decl_loc = toplevel.loc in
    let toplevel =
      lazy
        (let ident = Program_env.fresh_toplevel_ident program name in
         if in_prelude then Typed.Toplevel_ident.mark_prelude_toplevel ident;
         (match kind with
          | Mut ->
            Hash_set.add
              program.mutable_idents
              (Typed.Toplevel_ident.to_ident ident)
          | Value | Function _ | External _ -> ());
         Toplevel_binding.create
           ~ident
           ~module_:scope
           ~kind
           ~annot:annot.Syntax.Annot.ty
           ~mode:annot.mode
           ~declared:(Interface_stub.is_stub attrs)
           ~loc:decl_loc
           ~expr
           ~export
           ~generated)
    in
    if not in_prelude then ignore (force toplevel : Toplevel_binding.t);
    Hashtbl.add_exn program.toplevels ~key:name ~data:toplevel
  in
  match toplevel.txt, generated_by with
  | Type decl, Some splice when Module_scope.Splice.defines_type splice ->
    Type_env.set_definition
      program.type_env
      (Module_scope.canonical_name module_ decl.name.txt)
      decl.kind
      ~loc:(Module_scope.Splice.loc splice)
      ~wrap_error:(fun error ->
        match generated with
        | None -> error
        | Some generated -> Generated.wrap_error generated error)
  | Type decl, _ ->
    Type_env.declare
      program.type_env
      module_
      decl
      ~lazily:in_prelude
      ~wrap_error
  | Exception (name, args), _ ->
    Type_env.declare_exception
      program.type_env
      module_
      name
      args
      ~malformed:false
      ~wrap_error
  | Malformed_exception (name, args), _ ->
    Type_env.declare_exception
      program.type_env
      module_
      name
      args
      ~malformed:true
      ~wrap_error
  | Let (name, args, annot, expr), _ | Let_nonrec (name, args, annot, expr), _
    ->
    let kind : Toplevel_binding.Kind.t =
      match Nonempty_list.of_list args with
      | None -> Value
      | Some args -> Function args
    in
    let nonrec_ =
      match toplevel.txt with
      | Let_nonrec _ -> true
      | _ -> false
    in
    add_toplevel ~nonrec_ ~export kind name annot expr
  | Let_mut (name, annot, expr), _ -> add_toplevel Mut name annot expr
  | Module_alias (name, mty, _), _ ->
    let check = Seal_check.submodule (Module_scope.path module_) name.txt in
    alias check ~check:(fun () ->
      match Module_scope.resolve_alias module_ name.txt with
      | Error error ->
        ignore (Program_env.report program error : Error_sink.Reported.t)
      | Ok _ -> ());
    Option.iter mty ~f:(fun mty -> sealed name mty)
  | Sealed_module (name, mty, _), _ ->
    if not (Module_scope.is_param module_ name.txt) then sealed name mty
  | Module_apply { name; mty = Some mty; _ }, _ -> sealed name mty
  | Functor { name; params; result; body = _ }, _ ->
    seal
      (Seal_check.submodule (Module_scope.path module_) name.txt)
      ~match_:
        (Option.some_if
           (Option.is_some result && not (Interface_stub.is_stub attrs))
           (module_, name.txt))
      ~check:(fun () ->
        Module_scope.check_functor_signature
          module_
          name.txt
          ~params
          ~result
          ~report:(fun error ->
            ignore (Program_env.report program error : Error_sink.Reported.t)))
  | Module_type (name, mty), _ ->
    seal
      (Seal_check.Module_type
         (Canonical_name.create (Module_scope.path module_) name.txt))
      ~match_:None
      ~check:(fun () ->
        check_signature
          program
          (Module_scope.without module_ Module_type name.txt)
          ~name
          mty)
  | External { name; ty; symbol }, _ ->
    (match Hashtbl.find program.exports symbol.txt with
     | Some other_loc ->
       ignore
         (Program_env.report
            program
            (wrap_error
               (Typecheck_error.create
                  ~loc:symbol.loc
                  (Export_external_collision { symbol = symbol.txt; other_loc })))
          : Error_sink.Reported.t)
     | None -> ());
    if not (Hashtbl.mem program.externals symbol.txt)
    then Hashtbl.set program.externals ~key:symbol.txt ~data:symbol.loc;
    let at_compile_time =
      Compile_time_c_calls.policy
        program.compile_time_c_calls
        ~external_:(Module_scope.canonical_name module_ name.txt)
    in
    add_toplevel
      (External { ty; symbol; at_compile_time })
      name
      Syntax.Annot.none
      (Located.create ~loc:toplevel.loc (Syntax.Expr.Lit Unit))
  | ( ( Module _ | Module_splice _
      | Module_apply { mty = None; _ }
      | Include _ | Expect_test _ | Bench _ | Attributed _ | Attribute _ )
    , _ ) -> ()
;;

(* The type variables of [ty], each once, in order of appearance. *)
let ty_vars (ty : Type.ty) =
  let seen = Int.Hash_set.create () in
  let vars = Queue.create () in
  let (_ : (unit, Nothing.t) Result.t) =
    Type.iter_ty
      { ty =
          (fun ~guarded:_ (var : (Type.ty, Nothing.t) Type.Var.t) ->
            if not (Hash_set.mem seen var.id)
            then (
              Hash_set.add seen var.id;
              Queue.enqueue vars var);
            Ok ())
      ; row = (fun ~guarded:_ _ -> Ok ())
      ; presence = (fun ~guarded:_ _ -> Ok ())
      ; mode = (fun _ -> Ok ())
      }
      ty
  in
  Queue.to_list vars
;;

(* A toplevel's least stage, and the least provenance and access of what its
   uses see: of a [let mut], what it holds. *)
let value_mode ~(mode : Binding.t) ~(held : Binding.t option) =
  let seen =
    Mode.Var.lower
      (Option.value_map
         held
         ~default:(mode :> Mode.Var.t)
         ~f:(fun held -> (held :> Mode.Var.t)))
  in
  (Mode.Var.lower (mode :> Mode.Var.t)).stage, seen.provenance, seen.access
;;

let with_modes ty =
  let printer = Type.Printer.create ~modes:true ~signature:true () in
  let printed = Type.Printer.ty printer ty in
  printed ^ Type.Printer.where printer
;;

(* Of an error elaborating declarations to match, whether it is reported. *)
module Speculation = struct
  type t =
    | Report
    | Trial
  (* Only whether they match is asked: an error is not reported, and is taken as
     their not matching, not as explained. *)
end

(* Whether the type [defined] of [sealed] is the non-abstract [decl] of its
   signature: the same up to alias expansion and renaming of parameters. An
   error elaborating them is reported (taken as matching, the error explaining
   it), or in a [Trial], taken as not matching. *)
let matches_type_decl
  t
  (program : Program_env.t)
  ~(errors : Speculation.t)
  ~sig_module
  ~impl_module
  ~viewpoint
  ~rank
  (decl : Syntax.Type_decl.t)
  (defined : Syntax.Type_decl.t)
  =
  let pairs = Queue.create () in
  let pair a b =
    Queue.enqueue pairs (a, b);
    true
  in
  (* The impl's mode parameters renamed to the sig's; atoms by the modality they
     make, an unwritten one being [Id]. A declaration's modality is neither
     [Var_at] nor [Meet_vars]. *)
  let same_modality
    (m : Syntax.Mode_expr.t option)
    (n : Syntax.Mode_expr.t option)
    =
    let renamed var =
      (match List.zip decl.params defined.params with
       | Ok pairs -> pairs
       | Unequal_lengths -> [])
      |> List.find_map ~f:(fun (a, b) ->
        match a.txt, b.txt with
        | Mode a, Mode b when Syntax.Mode_expr.Var_name.equal (Named b) var ->
          Some (Syntax.Mode_expr.Var_name.Named a)
        | _ -> None)
      |> Option.value ~default:var
    in
    let of_atoms : Syntax.Mode_expr.t option -> Member_modality.t option
      = function
      | None -> Some Id
      | Some { txt = Atoms atoms; loc } ->
        Mode_atoms.declared ~default:Mode.Const.max atoms ~loc
        |> Result.ok
        |> Option.map ~f:Member_modality.of_atoms
      | Some { txt = Var _ | Var_at _ | Meet_vars _; _ } -> None
    in
    match m, n with
    | Some { txt = Var a; _ }, Some { txt = Var b; _ } ->
      Syntax.Mode_expr.Var_name.equal a (renamed b)
    | _ ->
      (match of_atoms m, of_atoms n with
       | Some m, Some n -> Member_modality.equal m n
       | _ -> false)
  in
  let rec member (a : Syntax.Type_expr.t) (b : Syntax.Type_expr.t) =
    let modality (ty : Syntax.Type_expr.t) =
      match ty.txt with
      | Modality (inner, mode) -> Some (inner, mode)
      | _ -> None
    in
    match a.txt, b.txt with
    | Mut a, Mut b | Immut a, Immut b -> member a b
    | (Mut _ | Immut _), _ | _, (Mut _ | Immut _) -> false
    | _ ->
      (match modality a, modality b with
       | None, None -> pair a b
       | m, n ->
         same_modality (Option.map m ~f:snd) (Option.map n ~f:snd)
         && member
              (Option.value_map m ~f:fst ~default:a)
              (Option.value_map n ~f:fst ~default:b))
  in
  let same_names (a : Syntax.Name.t) (b : Syntax.Name.t) =
    String.equal a.txt b.txt
  in
  let same_kinds = Syntax.Type_decl.same_param_kinds decl defined in
  let shapes () =
    match decl.kind, defined.kind with
    | Alias a, Alias b -> pair a b
    | Variant cs, Variant ds ->
      List.length cs = List.length ds
      && List.for_all2_exn cs ds ~f:(fun (c, cargs) (d, dargs) ->
        same_names c d
        && List.length cargs = List.length dargs
        && List.for_all2_exn cargs dargs ~f:member)
    | Record fs, Record gs ->
      List.length fs = List.length gs
      && List.for_all2_exn fs gs ~f:(fun (f, fty) (g, gty) ->
        same_names f g && member fty gty)
    | _ -> false
  in
  if not (same_kinds && shapes ())
  then false
  else
    Type_env.with_viewpoint program.type_env viewpoint
    @@ fun () ->
    let env = program.type_env in
    let make_params (params : Syntax.Type_decl.Param.t Located.t list) =
      List.fold_map
        params
        ~init:String.Map.empty
        ~f:(fun map { txt; loc = _ } ->
          let name, arg =
            match txt with
            | Ty name -> name, Type.ATy (TVar (Fresh.var t ~rank))
            | Row name -> name, Type.ARow (RVar (Fresh.var t ~rank))
            | Mode name ->
              name, Type.AMode (Var (Mode.Var.create (Fresh.modes t) ~rank))
          in
          Map.set map ~key:name ~data:arg, arg)
    in
    match
      Type_equivalence.equivalent t ~rank (fun () ->
        let sig_map, sig_params = make_params decl.params in
        let impl_map, impl_params = make_params defined.params in
        let elaborate module_ params ty =
          Type_env.elaborate_viewed_declared ~params env module_ ty ~viewpoint
        in
        let%map.Result bodies =
          Queue.to_list pairs
          |> List.map ~f:(fun (a, b) ->
            let%bind.Result a = elaborate sig_module sig_map a in
            let%map.Result b = elaborate impl_module impl_map b in
            Type.ATy a, Type.ATy b)
          |> Result.all
        in
        List.zip_exn sig_params impl_params @ bodies)
    with
    | Ok matched -> matched
    | Error error ->
      (match errors with
       | Report ->
         ignore (Program_env.report program error : Error_sink.Reported.t);
         true
       | Trial -> false)
;;

(* Whether [expected], a signature's type, bounds a curry on the result spine
   that [got], its implementation's, leaves unbounded: as of a curried
   function's partial applications, which a signature may bound more than its
   implementation does (its own uses may need them unbounded). [got] bounding
   one [expected] leaves unbounded returns a function value where [expected] has
   a curried function. *)
let curries_relate ~(got : Type.ty) ~(expected : Type.ty) =
  let seen = Type.Link_pairs.Directional.create () in
  let rec go ~(got : Type.ty) ~(expected : Type.ty) =
    if Type.Link_pairs.Directional.ty seen got expected
    then true
    else (
      match Type.canonical_ty got, Type.canonical_ty expected with
      | TArrow (_, got_res, got_modes), TArrow (_, res, modes) ->
        Result.is_ok (Arrow_modes.sub_curry modes.curry got_modes.curry)
        && go ~got:got_res ~expected:res
      | _ -> true)
  in
  go ~got ~expected
;;

(* A value of type [got] used at [expected], a signature's type: by variance,
   its arguments taking at least what [expected]'s do and its results giving at
   most what they give, as OCaml's signature matching. On the arrows of the
   result spine, the axes their sides' types cross are ignored, and the curries
   are left to [curries_relate]. Types are related by [Unify.sub_ty], then the
   signature's variables made equal to the implementation's they are related to
   ([Unify.fix_join]), so that what is attached to those (kinds, layouts)
   reaches the signature's, whose printing then differs. With [exact] (a
   [val mut], whose values flow both ways), the two are unified. *)
let sub_value t (scope : Scope.t) ~exact ~(got : Type.ty) ~(expected : Type.ty) =
  Type_env.with_viewpoint scope.program.type_env scope.module_
  @@ fun () ->
  let seen = Type.Link_pairs.Directional.create () in
  let rec spine ~(lower : Type.ty) ~(upper : Type.ty) =
    if Type.Link_pairs.Directional.ty seen lower upper
    then Ok ()
    else (
      match Type.canonical_ty lower, Type.canonical_ty upper with
      | TArrow (larg, lres, lmodes), TArrow (uarg, ures, umodes) ->
        let modes result =
          Result.map_error result ~f:(fun (_ : Mode.Error.t) -> ())
        in
        let crossing = Scope.mode_crossing scope in
        let%bind.Result () =
          Unify.sub_ty t ~lower:uarg ~upper:larg
          |> Result.map_error ~f:(fun (_ : Unification_error.t) -> ())
        in
        let%bind.Result () = spine ~lower:lres ~upper:ures in
        let%bind.Result () =
          modes
            (Arrow_modes.sub_side
               ~crossing:(crossing uarg)
               umodes.arg
               lmodes.arg)
        in
        modes
          (Arrow_modes.sub_side ~crossing:(crossing ures) lmodes.res umodes.res)
      | _ ->
        Unify.sub_ty t ~lower ~upper
        |> Result.map_error ~f:(fun (_ : Unification_error.t) -> ()))
  in
  if exact
  then
    Unify.unify_ty t ~ty1:got ~ty2:expected
    |> Result.map_error ~f:(fun (_ : Unification_error.t) -> ())
  else (
    let%bind.Result () = spine ~lower:got ~upper:expected in
    List.fold_result (ty_vars expected) ~init:() ~f:(fun () var ->
      Unify.fix_join t var
      |> Result.map_error ~f:(fun (_ : Unification_error.t) -> ())))
;;

(* The value of canonical name [canonical] as [viewpoint] sees it, checked
   against [sig_val], of [sig_module]'s signature. *)
let match_value
  ?(report =
    fun program error ->
      ignore (Program_env.report program error : Error_sink.Reported.t))
  t
  (program : Program_env.t)
  ~viewpoint
  ~sig_module
  ~name
  ~(sig_val : Sig_val.t)
  ~(toplevel : Toplevel_binding.t)
  ~seals
  ~defined_at
  ~loc
  =
  Type_env.with_viewpoint program.type_env viewpoint
  @@ fun () ->
  let ty = sig_val.ty in
  let scope =
    toplevel_scope t program viewpoint ~level:0 ~in_expect_test:false
  in
  let modes = Scope.modes scope in
  let at = Mode_rules.Expected.fresh modes in
  let suggestion =
    let modes =
      (* Through a nested seal, the value's mode is as that seal gives it. *)
      match
        List.find_map seals ~f:(fun seal ->
          match Module_scope.sig_val seal with
          | Some ({ mode = { txt = Atoms _; _ }; _ } as seen) -> Some seen
          | Some _ | None -> None)
      with
      | Some seen ->
        Some (Sig_val.stage seen, Sig_val.provenance seen, Sig_val.access seen)
      | None ->
        (match toplevel.state with
         | Done { entry = { mode; held; scheme; _ }; _ } ->
           let stage, provenance, access = value_mode ~mode ~held in
           (* What reads a [let mut] as a [val] gets may change. *)
           let stage : Mode.Stage.t =
             if Option.is_some held && not sig_val.mut_
             then Nonportable
             else stage
           in
           (* A pointer-free value crosses provenance, one reaching no cell
              access. *)
           let provenance =
             match Type_env.layout_of program.type_env scheme with
             | Pointer_free ->
               (match stage with
                | Const -> Mode.Provenance.Static
                | Portable | Nonportable -> Gc)
             | Has_pointers | Depends _ -> provenance
           in
           let access : Mode.Access.t =
             if Type_env.crosses_access program.type_env scheme
             then Writable
             else access
           in
           Some (stage, provenance, access)
         | In_progress _ | Unchecked -> None)
    in
    match modes with
    | Some (stage, provenance, access) ->
      (match Signature.value_modality_atoms ~stage ~provenance ~access with
       | [] -> " (the value's mode needs no modality)"
       | atoms ->
         sprintf
           " (the value's mode needs `@@ %s`)"
           (String.concat ~sep:" " atoms))
    | None -> ""
  in
  let why mode =
    sprintf "the signature gives %s mode %s%s" name mode suggestion
  in
  let annotated mode =
    Mode_rules.annotated ~why modes (Some mode) ~var:(Scope.mode_var scope)
  in
  let seen = outermost_sig_val seals in
  let got =
    checking_code t scope (fun () ->
      let entry = seen_toplevel_entry t scope toplevel ~seals ~loc in
      let held =
        match entry with
        | Ok { held = Some held; _ } -> Some (held :> Mode.Var.t)
        | Ok { held = None; _ } | Error _ -> None
      in
      let checked =
        match
          Mode_rules.annotated_use
            ~why
            modes
            at
            ~annot:
              (Option.some_if
                 (not (sig_val.mut_ && Option.is_some held))
                 sig_val.mode)
            ~var:(Scope.mode_var scope)
            ~loc
            (fun at ->
              let%bind.Result entry in
              let%map.Result ty, var_ref =
                Uses.resolution_type
                  t
                  scope
                  ~at
                  ~name:(Toplevel_binding.shown_name toplevel)
                  ~loc
                  (toplevel_resolution
                     scope
                     ~name:(Typed.Toplevel_ident.name toplevel.ident)
                     entry)
              in
              let ty =
                Type_env.open_type_for_viewpoint
                  t
                  scope.program.type_env
                  ~viewpoint:scope.module_
                  ty
              in
              expr_node ~loc (Var (var_ref, [])) ty)
        with
        | Ok checked -> checked
        | Error error -> expr_fail scope ~loc error
      in
      let got = checked.ty in
      let assignable ~value ~held ~why =
        Mode_rules.initializes ~ty:got ~why modes ~value ~held ~name ~loc
      in
      Option.iter held ~f:(fun held ->
        assignable
          ~value:held
          ~held:(annotated sig_val.mode)
          ~why:(sprintf "the values %s holds are read at the signature's mode");
        if sig_val.mut_
        then
          assignable
            ~value:(annotated sig_val.mode)
            ~held
            ~why:
              (sprintf "the signature lets %s be assigned values of its mode"));
      got)
  in
  (* As the value is seen: through a seal, the seal's type, which may hide what
     its types are. *)
  let got_scheme =
    match seen with
    | Some seen ->
      (match sig_val_type program seen ~viewpoint ~rank:1 with
       | Ok scheme ->
         Scheme.generalize t ~rank:0 [ scheme ];
         Some scheme
       | Error _ -> None)
    | None ->
      (match toplevel.state with
       | Done { entry; _ } -> Some entry.scheme
       | In_progress _ | Unchecked -> None)
  in
  let got_string = Type.to_string_hum (Option.value got_scheme ~default:got) in
  let got_moded = with_modes (Option.value got_scheme ~default:got) in
  let elaborate ~rank =
    Type_env.elaborate_viewed
      program.type_env
      sig_module
      (Type_env.Annotation_vars.create ~signature:true program.type_env ~rank)
      ty
      ~viewpoint
  in
  match elaborate ~rank:scope.rank with
  | Error error ->
    ignore (Program_env.report program error : Error_sink.Reported.t)
  | Ok (expected, _) ->
    let expected_printed ~print =
      match elaborate ~rank:1 with
      | Ok (printed, _) ->
        Scheme.generalize t ~rank:0 [ printed ];
        print printed
      | Error _ -> print expected
    in
    (match sig_val.mut_ || curries_relate ~got ~expected with
     | false ->
       let suggested =
         expected_printed ~print:(fun ty ->
           let printer = Type.Printer.create ~curried_moded:true () in
           let printed = Type.Printer.ty printer ty in
           printed ^ Type.Printer.where printer)
       in
       report
         program
         (Typecheck_error.create
            ~loc
            (Signature_value_returns_function { name; suggested; defined_at }))
     | true ->
       let bounds = Seal_bounds.take t ~rank:scope.rank [ expected ] in
       let modes_general =
         Mode.Var.Generality.take
           (Scheme.general_modes ~rank:scope.rank [ expected ])
           ~rank:scope.rank
       in
       let layouts_general = Layout_generality.take [ expected ] in
       let types_general =
         Result.is_ok (sub_value t scope ~exact:sig_val.mut_ ~got ~expected)
         && Seal_bounds.implied bounds ~implementation:[ got ]
       in
       let modes_result =
         if types_general
         then Mode.Var.Generality.check modes_general
         else Ok ()
       in
       if not (types_general && Result.is_ok modes_result && layouts_general ())
       then (
         let outer_reasons =
           match modes_result with
           | Error lost -> Mode.Var.Generality.outer_reasons modes_general lost
           | Ok () -> None
         in
         (* Only the modes differing, the implementation's are shown in full,
            with its [with] constraints, to be copied into the signature, and
            the signature's with each mode variable named. *)
         let got, expected =
           if types_general
           then
             ( got_moded
             , expected_printed ~print:(fun ty ->
                 let printer =
                   Type.Printer.create
                     ~modes:true
                     ~signature:true
                     ~name_modes:true
                     ()
                 in
                 let printed = Type.Printer.ty printer ty in
                 printed ^ Type.Printer.where printer) )
           else (
             let expected_string = expected_printed ~print:Type.to_string_hum in
             (* Differing only in modes it leaves out, they are shown. *)
             if String.equal got_string expected_string
             then got_moded, expected_printed ~print:with_modes
             else got_string, expected_string)
         in
         report
           program
           (Typecheck_error.create
              ~loc
              (Signature_value_mismatch
                 { name; got; expected; outer_reasons; defined_at }))))
;;

(* What a module defines, as seen from where a signature is matched against it:
   its declarations, or the items of the seal it is seen through. Each is found
   with the module its types are elaborated in, and its location. *)
module Seen = struct
  let find (view : Module_scope.View.t) ~toplevel ~item =
    match view with
    | Hidden -> None
    | Members module_ ->
      List.find_map
        (Module_scope.declarations module_)
        ~f:(fun (declaration : Syntax.Toplevel.t) ->
          let declaration, _ = Syntax.Toplevel.unattributed declaration in
          Option.map (toplevel declaration.txt) ~f:(fun found ->
            module_, found, declaration.loc))
    | Signature (seal : Module_scope.Seal.t) ->
      List.find_map seal.items ~f:(fun (sig_item : Syntax.Module_type.Item.t) ->
        Option.map (item sig_item.txt) ~f:(fun found ->
          seal.module_, found, sig_item.loc))
  ;;

  let value view name =
    find
      view
      ~toplevel:(function
        | Syntax.Toplevel.Let (name', _, _, _)
        | Let_nonrec (name', _, _, _)
        | Let_mut (name', _, _)
        | External { name = name'; _ }
          when String.equal name'.txt name -> Some ()
        | _ -> None)
      ~item:(function
        | Syntax.Module_type.Item.Val { name = name'; _ }
          when String.equal name'.txt name -> Some ()
        | _ -> None)
  ;;

  let type_ view name =
    find
      view
      ~toplevel:(function
        | Syntax.Toplevel.Type decl when String.equal decl.name.txt name ->
          Some decl
        | _ -> None)
      ~item:(function
        | Syntax.Module_type.Item.Type decl when String.equal decl.name.txt name
          -> Some decl
        | _ -> None)
  ;;

  let exception_ view name =
    find
      view
      ~toplevel:(function
        | Syntax.Toplevel.Exception (name', tys)
          when String.equal name'.txt name -> Some tys
        | _ -> None)
      ~item:(function
        | Syntax.Module_type.Item.Exception (name', tys)
          when String.equal name'.txt name -> Some tys
        | _ -> None)
  ;;

  let module_ view name =
    match view with
    | Module_scope.View.Members module_ when Module_scope.is_param module_ name
      -> None
    | Hidden | Members _ | Signature _ ->
      find
        view
        ~toplevel:(function
          | Syntax.Toplevel.Module (name', _)
          | Sealed_module (name', _, _)
          | Module_alias (name', _, _)
          | Functor { name = name'; _ }
          | Module_apply { name = name'; _ }
          | Module_splice (name', _, _)
            when String.equal name'.txt name -> Some ()
          | _ -> None)
        ~item:(function
          | (Syntax.Module_type.Item.Module (name', _) | Module_alias (name', _))
            when String.equal name'.txt name -> Some ()
          | _ -> None)
  ;;

  (* Elaborated, as signatures' items are, with the path its own items are named
     under. *)
  let module_type view name =
    let found =
      match view with
      | Module_scope.View.Hidden -> None
      | Members module_ ->
        List.find_map
          (Module_scope.declarations module_)
          ~f:(fun (declaration : Syntax.Toplevel.t) ->
            let declaration, _ = Syntax.Toplevel.unattributed declaration in
            match declaration.txt with
            | Syntax.Toplevel.Module_type (name', mty)
              when String.equal name'.txt name ->
              Some
                ( module_
                , Module_scope.path module_
                , `Written mty
                , declaration.loc )
            | _ -> None)
      | Signature (seal : Module_scope.Seal.t) ->
        List.find_map
          seal.items
          ~f:(fun (sig_item : Syntax.Module_type.Item.t) ->
            match sig_item.txt with
            | Syntax.Module_type.Item.Module_type (name', mty)
              when String.equal name'.txt name ->
              Some (seal.module_, seal.self, `Elaborated mty, sig_item.loc)
            | _ -> None)
    in
    Option.map found ~f:(fun (module_, base_self, mty, loc) ->
      let self = Module_path.child base_self (Name name) in
      let mty, complete =
        match mty with
        | `Elaborated mty -> mty, not (Module_scope.dropped_within module_ self)
        | `Written (mty : Syntax.Module_type.t) ->
          let elaborated =
            Module_scope.elaborate_signature
              (Module_scope.module_type_scope module_ name)
              mty
              ~self
              ~report:(Typecheck_error.explained_by Signature_check)
          in
          elaborated.mty, elaborated.complete
      in
      module_, self, (mty, complete), loc)
  ;;
end

(* Structural equivalence of elaborated module types: item by item, alpha-
   renaming functor parameters and type/row/presence/mode variables, normalizing
   value modalities and mode atom order, and falling back to [matches_type_decl]
   for resolved type abbreviations. *)
let equivalent_module_types
  t
  (program : Program_env.t)
  ~sig_module
  ~impl_module
  ~self_a
  ~self_b
  ~viewpoint
  ~rank
  (a : Syntax.Module_type.t)
  (b : Syntax.Module_type.t)
  =
  Type_env.with_viewpoint program.type_env viewpoint
  @@ fun () ->
  let module Bijection = struct
    type t =
      { forward : string String.Map.t
      ; backward : string String.Map.t
      }

    let empty = { forward = String.Map.empty; backward = String.Map.empty }

    let relate t a b =
      match Map.find t.forward a, Map.find t.backward b with
      | Some b', Some a' ->
        Option.some_if (String.equal b' b && String.equal a' a) t
      | None, None ->
        Some
          { forward = Map.set t.forward ~key:a ~data:b
          ; backward = Map.set t.backward ~key:b ~data:a
          }
      | Some _, None | None, Some _ -> None
    ;;
  end
  in
  let module Alpha = struct
    type t =
      { ty : Bijection.t
      ; row : Bijection.t
      ; pres : Bijection.t
      ; mode : Bijection.t
      }

    let empty =
      { ty = Bijection.empty
      ; row = Bijection.empty
      ; pres = Bijection.empty
      ; mode = Bijection.empty
      }
    ;;
  end
  in
  let relate_ty alpha a b =
    Option.map (Bijection.relate alpha.Alpha.ty a b) ~f:(fun ty ->
      { alpha with Alpha.ty })
  in
  let relate_row alpha a b =
    Option.map (Bijection.relate alpha.Alpha.row a b) ~f:(fun row ->
      { alpha with Alpha.row })
  in
  let relate_pres alpha a b =
    Option.map (Bijection.relate alpha.Alpha.pres a b) ~f:(fun pres ->
      { alpha with Alpha.pres })
  in
  let relate_mode_var
    alpha
    (a : Syntax.Mode_expr.Var_name.t)
    (b : Syntax.Mode_expr.Var_name.t)
    =
    match a, b with
    | Anonymous, Anonymous -> Some alpha
    | Named a, Named b ->
      Option.map (Bijection.relate alpha.Alpha.mode a b) ~f:(fun mode ->
        { alpha with Alpha.mode })
    | Anonymous, Named _ | Named _, Anonymous -> None
  in
  let fold_pairs alpha xs ys ~f =
    match List.zip xs ys with
    | Unequal_lengths -> None
    | Ok pairs ->
      List.fold pairs ~init:(Some alpha) ~f:(fun acc (x, y) ->
        Option.bind acc ~f:(fun alpha -> f alpha x y))
  in
  let rename_decl_path renaming (path : Syntax.Decl_path.t) : Syntax.Decl_path.t
    =
    match path with
    | Resolved decl ->
      let sub p = Module_path.substitute p renaming in
      Resolved
        { name = { decl.name with module_ = sub decl.name.module_ }
        ; views =
            List.map decl.views ~f:(fun (v : Syntax.Decl_name.View.t) ->
              { Syntax.Decl_name.View.path = sub v.path; target = sub v.target })
        }
    | Resolved_module path ->
      Resolved_module (Module_path.substitute path renaming)
    | Path _ | Root _ -> path
  in
  let same_decl_path renaming (a : Syntax.Decl_path.t) (b : Syntax.Decl_path.t) =
    let rev_renaming = List.map renaming ~f:(fun (pb, pa) -> pa, pb) in
    Syntax.Decl_path.equal a (rename_decl_path renaming b)
    && Syntax.Decl_path.equal b (rename_decl_path rev_renaming a)
  in
  let same_mode_atoms a b =
    [%equal: Syntax.Mode_expr.Atom.t list]
      (List.sort a ~compare:Syntax.Mode_expr.Atom.compare)
      (List.sort b ~compare:Syntax.Mode_expr.Atom.compare)
  in
  let same_mode alpha (a : Syntax.Mode_expr.t) (b : Syntax.Mode_expr.t) =
    match a.txt, b.txt with
    | Atoms xs, Atoms ys -> Option.some_if (same_mode_atoms xs ys) alpha
    | Var a, Var b -> relate_mode_var alpha a b
    | Var_at (atom_a, var_a), Var_at (atom_b, var_b)
      when Syntax.Mode_expr.Atom.equal atom_a atom_b ->
      relate_mode_var alpha var_a var_b
    | Meet_vars (a1, a2), Meet_vars (b1, b2) ->
      Option.bind (relate_mode_var alpha a1 b1) ~f:(fun alpha ->
        relate_mode_var alpha a2 b2)
    | _ -> None
  in
  let rec same_mode_term
    alpha
    (a : Syntax.Mode_expr.Term.t)
    (b : Syntax.Mode_expr.Term.t)
    =
    match a, b with
    | Mode m1, Mode m2 -> same_mode alpha m1 m2
    | Axis (ax1, m1), Axis (ax2, m2) when Syntax.Mode_expr.Axis.equal ax1 ax2 ->
      same_mode alpha m1 m2
    | Meet (t1, atom1), Meet (t2, atom2)
      when Syntax.Mode_expr.Atom.equal atom1 atom2 -> same_mode_term alpha t1 t2
    | Meet_terms (l1, r1), Meet_terms (l2, r2) ->
      Option.bind (same_mode_term alpha l1 l2) ~f:(fun alpha ->
        same_mode_term alpha r1 r2)
    | Release t1, Release t2
    | Static_if_const t1, Static_if_const t2
    | Const_if_static t1, Const_if_static t2 -> same_mode_term alpha t1 t2
    | _ -> None
  in
  let same_constraint
    alpha
    (a : Syntax.Mode_expr.Constraint.t)
    (b : Syntax.Mode_expr.Constraint.t)
    =
    match a, b with
    | Submode { lower = l1; upper = u1 }, Submode { lower = l2; upper = u2 } ->
      Option.bind (same_mode_term alpha l1 l2) ~f:(fun alpha ->
        same_mode_term alpha u1 u2)
    | Pointer_free (Ty a), Pointer_free (Ty b) -> relate_ty alpha a b
    | Pointer_free (Row a), Pointer_free (Row b) -> relate_row alpha a b
    | _ -> None
  in
  let same_lock
    alpha
    (a : Syntax.Type_expr.Bound.Lock.t Located.t)
    (b : Syntax.Type_expr.Bound.Lock.t Located.t)
    =
    match a.txt, b.txt with
    | Region, Region | Exclave, Exclave -> Some alpha
    | Closure None, Closure None -> Some alpha
    | Closure (Some m1), Closure (Some m2) -> same_mode alpha m1 m2
    | _ -> None
  in
  let same_opt_pres alpha (a : Syntax.Name.t option) (b : Syntax.Name.t option) =
    match a, b with
    | None, None -> Some alpha
    | Some a, Some b -> relate_pres alpha a.txt b.txt
    | Some _, None | None, Some _ -> None
  in
  let rec same_type_expr
    renaming
    alpha
    (a : Syntax.Type_expr.t)
    (b : Syntax.Type_expr.t)
    =
    match a.txt, b.txt with
    | Var a, Var b -> relate_ty alpha a b
    | Con (pa, args_a), Con (pb, args_b)
      when same_decl_path renaming pa.txt pb.txt ->
      fold_pairs alpha args_a args_b ~f:(same_arg renaming)
    | Arrow (a1, a2), Arrow (b1, b2) ->
      Option.bind (same_type_expr renaming alpha a1 b1) ~f:(fun alpha ->
        same_type_expr renaming alpha a2 b2)
    | Curried_arrow (a1, m1, a2), Curried_arrow (b1, m2, b2) ->
      Option.bind (same_type_expr renaming alpha a1 b1) ~f:(fun alpha ->
        Option.bind (same_mode alpha m1 m2) ~f:(fun alpha ->
          same_type_expr renaming alpha a2 b2))
    | Tuple ts_a, Tuple ts_b ->
      fold_pairs alpha ts_a ts_b ~f:(same_type_expr renaming)
    | Code { inner = i1; context = c1 }, Code { inner = i2; context = c2 } ->
      Option.bind (same_type_expr renaming alpha i1 i2) ~f:(fun alpha ->
        same_row renaming alpha c1 c2)
    | Record r1, Record r2 | Variant r1, Variant r2 ->
      same_row renaming alpha r1 r2
    | Mut t1, Mut t2 | Immut t1, Immut t2 -> same_type_expr renaming alpha t1 t2
    | Maybe_mut (p1, t1), Maybe_mut (p2, t2)
    | Maybe_present (p1, t1), Maybe_present (p2, t2) ->
      Option.bind (relate_pres alpha p1.txt p2.txt) ~f:(fun alpha ->
        same_type_expr renaming alpha t1 t2)
    | Moded (t1, m1), Moded (t2, m2)
    | Write_mode (t1, m1), Write_mode (t2, m2)
    | Modality (t1, m1), Modality (t2, m2) ->
      Option.bind (same_type_expr renaming alpha t1 t2) ~f:(fun alpha ->
        same_mode alpha m1 m2)
    | Constrained (t1, cs1), Constrained (t2, cs2) ->
      Option.bind (same_type_expr renaming alpha t1 t2) ~f:(fun alpha ->
        fold_pairs alpha cs1 cs2 ~f:same_constraint)
    | Bounded (t1, bs1), Bounded (t2, bs2) ->
      Option.bind (same_type_expr renaming alpha t1 t2) ~f:(fun alpha ->
        fold_pairs alpha bs1 bs2 ~f:(same_bound renaming))
    | Recursive (t1, v1), Recursive (t2, v2) ->
      Option.bind (relate_ty alpha v1.txt v2.txt) ~f:(fun alpha ->
        same_type_expr renaming alpha t1 t2)
    | Splice _, _ | _, Splice _ -> None
    | _ -> None
  and same_arg renaming alpha (a : Syntax.Type_expr.arg) b =
    match a, b with
    | Ty t1, Ty t2 -> same_type_expr renaming alpha t1 t2
    | Row r1, Row r2 -> same_row renaming alpha r1 r2
    | Mode m1, Mode m2 -> same_mode alpha m1 m2
    | _ -> None
  and same_row
    renaming
    alpha
    (a : Syntax.Type_expr.row)
    (b : Syntax.Type_expr.row)
    =
    match a.txt, b.txt with
    | Empty, Empty -> Some alpha
    | Var a, Var b -> relate_row alpha a.txt b.txt
    | Extend (n1, t1, r1), Extend (n2, t2, r2) when String.equal n1.txt n2.txt
      ->
      Option.bind (same_type_expr renaming alpha t1 t2) ~f:(fun alpha ->
        same_row renaming alpha r1 r2)
    | Absent (n1, r1), Absent (n2, r2) when String.equal n1.txt n2.txt ->
      same_row renaming alpha r1 r2
    | _ -> None
  and same_bound
    renaming
    alpha
    (a : Syntax.Type_expr.Bound.t)
    (b : Syntax.Type_expr.Bound.t)
    =
    match a.txt, b.txt with
    | ( Row_bound { lower = l1; upper = u1; except = e1; locks = k1 }
      , Row_bound { lower = l2; upper = u2; except = e2; locks = k2 } )
      when List.equal
             (fun (x : Syntax.Name.t) y -> String.equal x.txt y.txt)
             e1
             e2 ->
      Option.bind (same_row renaming alpha l1 l2) ~f:(fun alpha ->
        Option.bind (same_row renaming alpha u1 u2) ~f:(fun alpha ->
          fold_pairs alpha k1 k2 ~f:same_lock))
    | ( Presence_bound { lower = l1; upper = u1 }
      , Presence_bound { lower = l2; upper = u2 } ) ->
      Option.bind (relate_pres alpha l1.txt l2.txt) ~f:(fun alpha ->
        relate_pres alpha u1.txt u2.txt)
    | ( Equal { guard = g1; left = l1; right = r1 }
      , Equal { guard = g2; left = l2; right = r2 } ) ->
      Option.bind (same_opt_pres alpha g1 g2) ~f:(fun alpha ->
        Option.bind (same_type_expr renaming alpha l1 l2) ~f:(fun alpha ->
          same_type_expr renaming alpha r1 r2))
    | ( Assign
          { guard = g1; name = n1; ty = t1; inner = i1; outer = o1; locks = k1 }
      , Assign
          { guard = g2; name = n2; ty = t2; inner = i2; outer = o2; locks = k2 }
      )
      when String.equal n1.txt n2.txt ->
      Option.bind (same_opt_pres alpha g1 g2) ~f:(fun alpha ->
        Option.bind (same_type_expr renaming alpha t1 t2) ~f:(fun alpha ->
          Option.bind (same_mode alpha i1 i2) ~f:(fun alpha ->
            Option.bind (same_mode alpha o1 o2) ~f:(fun alpha ->
              fold_pairs alpha k1 k2 ~f:same_lock))))
    | _ -> None
  in
  let same_type_decl_structural
    renaming
    (d : Syntax.Type_decl.t)
    (e : Syntax.Type_decl.t)
    =
    let alpha =
      fold_pairs Alpha.empty d.params e.params ~f:(fun alpha p1 p2 ->
        match p1.txt, p2.txt with
        | Ty a, Ty b -> relate_ty alpha a b
        | Row a, Row b -> relate_row alpha a b
        | Mode a, Mode b -> relate_mode_var alpha (Named a) (Named b)
        | _ -> None)
    in
    Option.exists alpha ~f:(fun alpha ->
      match d.kind, e.kind with
      | Abstract, Abstract -> true
      | Alias t1, Alias t2 ->
        Option.is_some (same_type_expr renaming alpha t1 t2)
      | Variant cs1, Variant cs2 ->
        Option.is_some
          (fold_pairs alpha cs1 cs2 ~f:(fun alpha (n1, ts1) (n2, ts2) ->
             if String.equal n1.txt n2.txt
             then fold_pairs alpha ts1 ts2 ~f:(same_type_expr renaming)
             else None))
      | Record fs1, Record fs2 ->
        Option.is_some
          (fold_pairs alpha fs1 fs2 ~f:(fun alpha (n1, t1) (n2, t2) ->
             if String.equal n1.txt n2.txt
             then same_type_expr renaming alpha t1 t2
             else None))
      | _ -> false)
  in
  let same_decls (d : Syntax.Type_decl.t) (e : Syntax.Type_decl.t) =
    let matches ~sig_module ~impl_module d e =
      matches_type_decl
        t
        program
        ~errors:Trial
        ~sig_module
        ~impl_module
        ~viewpoint
        ~rank
        d
        e
    in
    match d.kind, e.kind with
    | Abstract, Abstract -> Syntax.Type_decl.same_param_kinds d e
    | _ ->
      Module_scope.all_paths_resolved viewpoint d
      && Module_scope.all_paths_resolved viewpoint e
      && matches ~sig_module ~impl_module d e
      && matches ~sig_module:impl_module ~impl_module:sig_module e d
  in
  let split_val_modality ~mut_ (ty : Syntax.Type_expr.t) =
    match ty.txt with
    | Modality (inner, ({ txt = Var _ | Var_at _ | Meet_vars _; _ } as mode)) ->
      inner, `Raw mode
    | _ ->
      let sig_val = Sig_val.create ~mut_ ty in
      let atoms =
        match sig_val.mode.txt with
        | Atoms atoms -> atoms
        | Var _ | Var_at _ | Meet_vars _ -> []
      in
      sig_val.ty, `Atoms atoms
  in
  let rec same_mty
    renaming
    ~self_a
    ~self_b
    (a : Syntax.Module_type.t)
    (b : Syntax.Module_type.t)
    =
    match a.txt, b.txt with
    | Sig xs, Sig ys -> same_items renaming ~self_a ~self_b xs ys
    | Functor ((na, pa), ra), Functor ((nb, pb), rb) ->
      let param_a = Module_path.child self_a (Name na.txt) in
      let param_b = Module_path.child self_b (Name nb.txt) in
      let renaming =
        (param_b, param_a)
        :: List.filter renaming ~f:(fun (pb, pa) ->
          not (Module_path.equal pb param_b || Module_path.equal pa param_a))
      in
      same_mty renaming ~self_a:param_a ~self_b:param_b pa pb
      && same_mty renaming ~self_a ~self_b ra rb
    | _ -> false
  and same_items renaming ~self_a ~self_b a b =
    List.length a = List.length b
    && List.for_all2_exn a b ~f:(fun (x : Syntax.Module_type.Item.t) y ->
      match x.txt, y.txt with
      | Type d, Type e ->
        String.equal d.name.txt e.name.txt
        && (same_type_decl_structural renaming d e || same_decls d e)
      | Val v, Val w ->
        String.equal v.name.txt w.name.txt
        && Bool.equal v.mut_ w.mut_
        &&
        let ty_a, mod_a = split_val_modality ~mut_:v.mut_ v.ty in
        let ty_b, mod_b = split_val_modality ~mut_:w.mut_ w.ty in
        let structural () =
          let alpha =
            match mod_a, mod_b with
            | `Atoms xs, `Atoms ys ->
              Option.some_if (same_mode_atoms xs ys) Alpha.empty
            | `Raw m1, `Raw m2 -> same_mode Alpha.empty m1 m2
            | `Atoms _, `Raw _ | `Raw _, `Atoms _ -> None
          in
          Option.exists alpha ~f:(fun alpha ->
            Option.is_some (same_type_expr renaming alpha ty_a ty_b))
        in
        let by_abbrev () =
          let same_mod =
            match mod_a, mod_b with
            | `Atoms xs, `Atoms ys -> same_mode_atoms xs ys
            | `Raw _, _ | _, `Raw _ -> false
          in
          let all_resolved (name : Syntax.Name.t) ty =
            Module_scope.all_paths_resolved
              viewpoint
              { Syntax.Type_decl.name
              ; params = []
              ; kind = Alias ty
              ; nonrec_ = true
              }
          in
          let same_val_types () =
            let env = program.type_env in
            let elaborate module_ ty =
              let%map.Result ty, _ =
                Type_env.elaborate_viewed
                  env
                  module_
                  (Type_env.Annotation_vars.create ~signature:true env ~rank)
                  ty
                  ~viewpoint
              in
              Type.ATy ty
            in
            match
              Type_equivalence.equivalent t ~rank (fun () ->
                let%bind.Result a = elaborate sig_module ty_a in
                let%map.Result b = elaborate impl_module ty_b in
                [ a, b ])
            with
            | Ok matched -> matched
            | Error (_ : Typecheck_error.t) -> false
          in
          same_mod
          && all_resolved v.name ty_a
          && all_resolved w.name ty_b
          && same_val_types ()
        in
        structural () || by_abbrev ()
      | Exception (n, xs), Exception (m, ys) ->
        let as_decl (name : Syntax.Name.t) tys =
          { Syntax.Type_decl.name
          ; params = []
          ; kind = Variant [ name, tys ]
          ; nonrec_ = true
          }
        in
        String.equal n.txt m.txt
        && (Option.is_some
              (fold_pairs Alpha.empty xs ys ~f:(same_type_expr renaming))
            || same_decls (as_decl n xs) (as_decl m ys))
      | Module (n, mty_a), Module (m, mty_b)
      | Module_type (n, mty_a), Module_type (m, mty_b) ->
        String.equal n.txt m.txt
        &&
        let sub_a = Module_path.child self_a (Name n.txt) in
        let sub_b = Module_path.child self_b (Name m.txt) in
        same_mty renaming ~self_a:sub_a ~self_b:sub_b mty_a mty_b
      | Module_alias (n, p_a), Module_alias (m, p_b) ->
        String.equal n.txt m.txt && same_decl_path renaming p_a.txt p_b.txt
      | _ -> false)
  in
  let renaming =
    if Module_path.equal self_a self_b then [] else [ self_b, self_a ]
  in
  same_mty renaming ~self_a ~self_b a b
;;

(* Checks the signature [items] of [target], seen from [viewpoint] (which sees
   through every seal on the way but the one being checked), against what
   [target] defines as seen from there, where [path] names it, if a path does.
   [self] is the path [items] name [target] by (by default its own). *)
let rec match_items
  ?(report =
    fun program error ->
      ignore (Program_env.report program error : Error_sink.Reported.t))
  ?self
  t
  (program : Program_env.t)
  ~viewpoint
  ~path:target_path
  target
  ~items
  =
  Type_env.with_viewpoint program.type_env viewpoint
  @@ fun () ->
  let self = Option.value self ~default:(Module_scope.path target) in
  let view = Module_scope.view viewpoint (Module_scope.path target) in
  let missing ?namespace ~kind (item_name : Syntax.Name.t) =
    let error : Typecheck_error.Kind.t =
      Signature_missing { kind; name = item_name.txt }
    in
    let error : Typecheck_error.Kind.t =
      (* Missing as a seal within dropped it: that seal's check reports why. *)
      match
        Option.bind namespace ~f:(fun namespace ->
          Module_scope.hiding_seal
            viewpoint
            (Module_scope.canonical_name target item_name.txt)
            namespace)
      with
      | Some (module_, true) ->
        Hidden_by_signature { error; module_; erroneous = true }
      | Some (_, false) | None -> error
    in
    report program (Typecheck_error.create ~loc:item_name.loc error)
  in
  let mismatch ~loc kind = report program (Typecheck_error.create ~loc kind) in
  let rank () =
    (toplevel_scope t program viewpoint ~level:0 ~in_expect_test:false).rank
  in
  let matches_type_decl ~impl_module decl defined =
    matches_type_decl
      t
      program
      ~errors:Report
      ~sig_module:target
      ~impl_module
      ~viewpoint
      ~rank:(rank ())
      decl
      defined
  in
  List.iter items ~f:(fun (item : Syntax.Module_type.Item.t) ->
    match item.txt with
    | Val { name = item_name; mut_; ty } ->
      (* The value and the seals it is seen through, found as [path] finds it:
         through a sealed alias, its canonical name is its target's. *)
      let found =
        match target_path with
        | None ->
          let resolved_target =
            Option.value
              (Module_scope.followed_path viewpoint (Module_scope.path target))
              ~default:(Module_scope.path target)
          in
          let canonical = Canonical_name.create resolved_target item_name.txt in
          Some
            (canonical, Module_scope.member_seals viewpoint target item_name.txt)
        | Some path ->
          (match
             Module_scope.find_value
               viewpoint
               (Module_scope.member_path path item_name.txt)
               ~loc:item.loc
           with
           | Ok (Toplevel { name; seals; views = _ }) -> Some (name, seals)
           | Ok (Prim _ | Intrinsic _ | Unbound) | Error _ -> None)
      in
      (match
         ( Seen.value view item_name.txt
         , Option.bind found ~f:(fun (canonical, seals) ->
             Option.map
               (Program_env.find_toplevel program canonical)
               ~f:(fun toplevel -> toplevel, seals)) )
       with
       | Some (_, (), defined_at), Some (toplevel, seals) ->
         let mutable_ =
           Program_env.is_mutable program (Toplevel toplevel.ident)
           && List.for_all seals ~f:(fun seal ->
             match Module_scope.sig_val seal with
             | Some sig_val -> sig_val.mut_
             | None -> true)
         in
         if mut_ && not mutable_
         then
           mismatch
             ~loc:item.loc
             (Signature_not_mutable { name = item_name.txt; defined_at })
         else
           match_value
             ~report
             t
             program
             ~viewpoint
             ~sig_module:target
             ~name:item_name.txt
             ~sig_val:(Sig_val.create ~mut_ ty)
             ~toplevel
             ~seals
             ~defined_at
             ~loc:item.loc
       | _ -> missing ~namespace:Value ~kind:"value" item_name)
    (* Its error is reported where the signature is elaborated. *)
    | Type { kind = Malformed _; _ } -> ()
    | Type decl ->
      (match Seen.type_ view decl.name.txt with
       | None -> missing ~namespace:Type ~kind:"type" decl.name
       | Some (impl_module, defined, defined_at) ->
         let defined =
           match defined.kind, decl.kind with
           | Abstract, (Alias _ | Variant _ | Record _ | Splice _ | Malformed _)
             ->
             Module_scope.strengthened
               defined
               ~name:(Module_scope.canonical_name target decl.name.txt)
           | _ -> defined
         in
         let same_kinds = Syntax.Type_decl.same_param_kinds decl defined in
         let matches =
           match decl.kind with
           | Abstract -> same_kinds
           | Splice _ -> true (* [Splice_in_signature]. *)
           | _ -> matches_type_decl ~impl_module decl defined
         in
         if not matches
         then
           mismatch
             ~loc:item.loc
             (Signature_type_mismatch { name = decl.name.txt; defined_at }))
    | Exception (exn_name, tys) ->
      let elaborated =
        List.map tys ~f:(fun ty ->
          Type_env.elaborate_viewed_declared
            program.type_env
            target
            ty
            ~viewpoint)
        |> Result.all
      in
      (match elaborated, Seen.exception_ view exn_name.txt with
       | Error error, _ -> report program error
       | Ok _, None -> missing ~namespace:Constructor ~kind:"exception" exn_name
       | Ok _, Some (impl_module, defined, defined_at) ->
         let as_decl tys =
           { Syntax.Type_decl.name = exn_name
           ; params = []
           ; kind = Variant [ exn_name, tys ]
           ; nonrec_ = true
           }
         in
         if not (matches_type_decl ~impl_module (as_decl tys) (as_decl defined))
         then
           mismatch
             ~loc:item.loc
             (Signature_exception_mismatch { name = exn_name.txt; defined_at }))
    | Module (module_name, ({ txt = Functor _; _ } as spec)) ->
      (match Seen.module_ view module_name.txt with
       | None -> missing ~kind:"module" module_name
       | Some _ ->
         (* As below, an alias that fails to resolve is reported by its
            declaration. *)
         (match Module_scope.resolve_alias target module_name.txt with
          | Error _ -> ()
          | Ok _ ->
            let rec arity (mty : Syntax.Module_type.t) =
              match mty.txt with
              | Functor (_, result) -> 1 + arity result
              | Path _ | Sig _ | With _ -> 0
            in
            let expected = arity spec in
            let reason =
              match
                Module_scope.functor_params target (Name module_name.txt)
              with
              | Some params when List.length params = expected -> None
              | Some params ->
                Some
                  (sprintf
                     "it takes %d arguments, not %d"
                     (List.length params)
                     expected)
              | None -> Some "it is not a functor"
            in
            (match reason with
             | Some reason ->
               mismatch
                 ~loc:item.loc
                 (Functor_signature_mismatch { name = module_name.txt; reason })
             | None ->
               Option.iter
                 (Module_scope.functor_match
                    ~viewer:viewpoint
                    target
                    module_name.txt
                    spec
                    ~self)
                 ~f:(fun { stub = _; params; result = instance, result } ->
                   let failed = ref false in
                   let nested ~kind _ (error : Typecheck_error.t) =
                     failed := true;
                     match Typecheck_error.reported error with
                     | Some reported ->
                       Program_env.note_explained program ~loc:item.loc reported
                     | None -> mismatch ~loc:item.loc (kind error.kind)
                   in
                   List.iter
                     params
                     ~f:(fun (param, impl_param, module_, items) ->
                       (* Its values are stubs: errors of their modes too are
                          the parameter's. *)
                       let reported = Queue.create () in
                       let (), errors =
                         Program_env.isolated program ~f:(fun () ->
                           match_items
                             ~report:(fun _ error ->
                               Queue.enqueue reported error)
                             t
                             program
                             ~viewpoint
                             ~path:None
                             module_
                             ~items)
                       in
                       List.iter
                         (Queue.to_list reported @ errors)
                         ~f:
                           (nested program ~kind:(fun error ->
                              Functor_signature_param_mismatch
                                { name = module_name.txt
                                ; param
                                ; impl_param
                                ; error
                                })));
                   (* Its body may not check against parameters it doesn't
                      accept. *)
                   if not !failed
                   then
                     match_items
                       ~report:
                         (nested ~kind:(fun error ->
                            Functor_signature_result_mismatch
                              { name = module_name.txt; error }))
                       t
                       program
                       ~viewpoint
                       ~path:None
                       instance
                       ~items:result))))
    | Module (module_name, { txt = sub_items; _ }) ->
      (match Seen.module_ view module_name.txt with
       | None -> missing ~kind:"module" module_name
       | Some _ ->
         let items =
           match sub_items with
           | Sig items -> items
           | Path _ | With _ | Functor _ -> []
         in
         let match_ target =
           match_items
             ~report
             ~self:(Module_path.child self (Name module_name.txt))
             t
             program
             ~viewpoint
             ~path:
               (Option.map target_path ~f:(fun path ->
                  Module_scope.member_path path module_name.txt))
             target
             ~items
         in
         let sub = Module_scope.enter target module_name.txt in
         (* A view has its own types: its signature's. An alias that fails to
            resolve has nothing to match: its declaration reports why. *)
         (match Module_scope.resolve_alias target module_name.txt with
          | Ok (Some aliased)
            when (not (Module_scope.is_view target module_name.txt))
                 || Module_scope.checked_as_target
                      target
                      module_name.txt
                      ~viewpoint -> match_ aliased
          | Ok _ -> match_ sub
          | Error _ -> ()))
    | Module_type (mty_name, mty) ->
      (match Seen.module_type view mty_name.txt with
       | None -> missing ~namespace:Module_type ~kind:"module type" mty_name
       | Some (impl_module, self_b, (defined, complete), defined_at) ->
         let self_a = Module_path.child self (Name mty_name.txt) in
         (* One left incomplete by errors is reported by them. *)
         if complete
            && (not (Module_scope.dropped_within target self_a))
            && not
                 (equivalent_module_types
                    t
                    program
                    ~sig_module:target
                    ~impl_module
                    ~self_a
                    ~self_b
                    ~viewpoint
                    ~rank:(rank ())
                    mty
                    defined)
         then
           mismatch
             ~loc:item.loc
             (Signature_module_type_mismatch { name = mty_name.txt; defined_at }))
    | Module_alias (alias_name, { txt = expected; _ }) ->
      let mismatch ~loc kind =
        ignore
          (Program_env.report
             program
             (Module_scope.within viewpoint (Typecheck_error.create ~loc kind))
           : Error_sink.Reported.t)
      in
      let expected_path =
        match expected with
        | Resolved_module path -> Some path
        | Resolved decl -> Some (Canonical_name.path decl.name)
        | Path _ | Root _ -> None
      in
      let expected : Syntax.Decl_path.t =
        match expected_path with
        | Some path -> Resolved_module path
        | None -> expected
      in
      let expected_resolved =
        Option.bind expected_path ~f:(fun path ->
          let path =
            match Module_path.chop_prefix path ~prefix:self with
            | Some rest
              when not (Module_path.equal self (Module_scope.path target)) ->
              Module_path.append (Module_scope.path target) rest
            | Some _ | None -> path
          in
          Module_scope.transparent_path viewpoint path)
      in
      (match Seen.module_ view alias_name.txt with
       | None -> missing ~kind:"module" alias_name
       | Some _ ->
         (match
            Module_scope.transparent_alias ~viewpoint target alias_name.txt
          with
          | Error _ -> ()
          | Ok (Some sub)
            when [%equal: Module_path.t option]
                   (Some (Module_scope.instance_arg_path sub))
                   expected_resolved -> ()
          | Ok _ ->
            mismatch
              ~loc:item.loc
              (Signature_module_alias_mismatch
                 { name = alias_name.txt; expected })))
    | Include _ -> ())
;;

(* Matches a functor application's argument against its parameter's signature,
   reporting mismatches where it is applied. *)
let rec has_values (items : Syntax.Module_type.Item.t list) =
  List.exists items ~f:(fun item ->
    match item.txt with
    | Val _ -> true
    | Module (_, { txt = Sig items; _ }) -> has_values items
    | Type _
    | Exception _
    | Module _
    | Module_alias _
    | Module_type _
    | Include _ -> false)
;;

let check_argument
  t
  program
  ~viewpoint
  ~path
  ~loc
  ~cut_only
  ~param
  ~functor_
  arg
  ~items
  =
  if Module_scope.in_cut arg && has_values items
  then (
    let error =
      Typecheck_error.create
        ~loc
        (Functor_argument_cut (Syntax.Decl_path.to_string path))
    in
    (* Made by an instance's code, whose errors are muted: no check of the
       functor's body finds it. *)
    ignore
      (if cut_only
       then Program_env.report_unmuted ~once:(Functor_cut loc) program error
       else Program_env.report program error
       : Error_sink.Reported.t))
  else if not cut_only
  then
    match_items
      t
      program
      ~viewpoint
      ~path:(Some path)
      arg
      ~items
      ~report:(fun program error ->
        if not (Typecheck_error.is_already_reported error)
        then (
          let error =
            Typecheck_error.create
              ~loc
              (Functor_argument_mismatch { functor_; param; error = error.kind })
          in
          ignore
            (Program_env.report
               program
               (match Hashtbl.find program.syntax_splices loc with
                | Some splice -> Syntax_splice.wrap_error splice error
                | None -> error)
             : Error_sink.Reported.t)))
;;

(* The items of the sealed module [sealed], of [signature], as [outside] sees
   them. *)
let module_type_item scope ~(loc : Loc.t) ~name (mty : Syntax.Module_type.t)
  : Signature.Item.t
  =
  let self = Module_path.child (Module_scope.path scope) (Name name) in
  let printed =
    Stag_syntax.Printer.toplevel
      { txt =
          Module_type
            ({ txt = name; loc }, Module_scope.printable scope ~self mty)
      ; loc
      }
  in
  Module_type { name; lines = String.split_lines printed }
;;

(* [decl], the declaration of a type the signature item [sig_decl] declares
   manifest, with the member types [sig_decl] writes, as [outside] sees them,
   rather than the module's. *)
let sig_viewed_decl
  (program_env : Program_env.t)
  ~sealed
  ~outside
  (sig_decl : Syntax.Type_decl.t)
  (decl : Signature.Type_decl.t)
  =
  let env = program_env.type_env in
  let rec bare (ty : Syntax.Type_expr.t) =
    match ty.txt with
    | Mut ty | Immut ty | Write_mode (ty, _) | Modality (ty, _) -> bare ty
    | _ -> ty
  in
  (* Of a [decl] that is not as [sig_decl] writes it. *)
  let mismatch = Error_sink.Reported.assume Seal_match in
  let kind : (Signature.Type_decl.Kind.t, _) Result.t =
    match List.zip sig_decl.params decl.params with
    | Unequal_lengths -> Error (Typecheck_error.already_reported mismatch)
    | Ok params ->
      let params =
        List.map params ~f:(fun (param, arg) ->
          Syntax.Type_decl.Param.name param.txt, arg)
        |> String.Map.of_alist_reduce ~f:(fun first _ -> first)
      in
      let elaborate ty =
        Type_env.elaborate_viewed_declared
          ~params
          env
          sealed
          (bare ty)
          ~viewpoint:outside
      in
      (match sig_decl.kind, decl.kind with
       | Alias body, Alias _ ->
         Result.map (elaborate body) ~f:(fun body ->
           Signature.Type_decl.Kind.Alias body)
       | Variant written, Variant constructors
         when List.length written = List.length constructors ->
         List.map2_exn written constructors ~f:(fun (_, tys) constructor ->
           let%map.Result args = List.map tys ~f:elaborate |> Result.all in
           { constructor with Signature.Constructor.args })
         |> Result.all
         |> Result.map ~f:(fun constructors ->
           Signature.Type_decl.Kind.Variant constructors)
       | Record written, Record fields
         when List.length written = List.length fields ->
         List.map2_exn written fields ~f:(fun (_, ty) field ->
           let%map.Result ty = elaborate ty in
           { field with Signature.Field.ty })
         |> Result.all
         |> Result.map ~f:(fun fields -> Signature.Type_decl.Kind.Record fields)
       | _ -> Error (Typecheck_error.already_reported mismatch))
  in
  Result.map kind ~f:(fun kind -> { decl with kind })
;;

(* A signature shown of a sealed module leaves out what
   [check_seen_through_seal] reports. *)
let seal_checked (_ : Syntax.Module_type.Item.t) =
  Typecheck_error.explained_by Seal_check
;;

(* [exceptions_in]: the module holding [sealed]'s exceptions, when [sealed] is a
   sealed alias. An item that [outside] can't see, as its types are cyclic seen
   through the seal, is left out (an abstract type for a type), and its error
   passed to [report] with the item. *)
let rec sealed_signature
  ?exceptions_in
  ~(report : Syntax.Module_type.Item.t -> Typecheck_error.t -> unit)
  ?(functors = true)
  t
  (program_env : Program_env.t)
  outside
  sealed
  ~items
  =
  let declared type_name =
    List.exists (Module_scope.declarations sealed) ~f:(fun toplevel ->
      match (fst (Syntax.Toplevel.unattributed toplevel)).txt with
      | Type decl -> String.equal decl.name.txt type_name
      | _ -> false)
  in
  List.filter_map
    items
    ~f:(fun (item : Syntax.Module_type.Item.t) : Signature.Item.t option ->
      match item.txt with
      | Val { name; mut_; ty } ->
        let sig_val = Sig_val.create ~mut_ ty in
        (match
           Type_env.elaborate_viewed
             program_env.type_env
             sealed
             (Type_env.Annotation_vars.create
                ~signature:true
                program_env.type_env
                ~rank:1)
             sig_val.ty
             ~viewpoint:outside
         with
         | Ok (scheme, _) ->
           Scheme.generalize t ~rank:0 [ scheme ];
           Some
             (Value
                { name = name.txt
                ; mut_ = sig_val.mut_
                ; scheme
                ; stage = Sig_val.stage sig_val
                ; provenance = Sig_val.provenance sig_val
                ; access = Sig_val.access sig_val
                })
         | Error error ->
           report item error;
           None)
      | Type sig_decl when not (declared sig_decl.name.txt) -> None
      | Type sig_decl ->
        (match
           Type_env.check
             program_env.type_env
             (Module_scope.canonical_name sealed sig_decl.name.txt)
         with
         | Ok decl ->
           let canonical_name =
             Canonical_name.create (Module_scope.path sealed) sig_decl.name.txt
           in
           (match sig_decl.kind with
            | Abstract -> Some (Type { decl with kind = Abstract })
            | _
              when Module_scope.Type_visibility.equal
                     (Module_scope.type_visibility outside canonical_name)
                     Abstract ->
              Some
                (Type
                   { decl with
                     kind = Alias (TCon (canonical_name, decl.params))
                   })
            | _ ->
              (match
                 sig_viewed_decl program_env ~sealed ~outside sig_decl decl
               with
               | Ok decl -> Some (Type decl)
               | Error error ->
                 report item error;
                 Some (Type { decl with kind = Abstract })))
         | Error _ -> None)
      | Exception (name, tys) ->
        let canonical =
          Module_scope.canonical_name
            (Option.value exceptions_in ~default:sealed)
            name.txt
        in
        (match
           if Type_env.has_exception program_env.type_env canonical
           then
             List.map tys ~f:(fun ty ->
               Type_env.elaborate_viewed_declared
                 program_env.type_env
                 sealed
                 ty
                 ~viewpoint:outside)
             |> Result.all
           else
             Error
               (Typecheck_error.already_reported
                  (Error_sink.Reported.assume Seal_match))
         with
         | Ok args ->
           Some
             (Exception
                { name = name.txt
                ; args
                ; modalities = List.map args ~f:(fun _ -> Member_modality.Id)
                })
         | Error error ->
           report item error;
           None)
      | Module (name, { txt = Sig items; _ })
        when List.exists (Module_scope.declarations sealed) ~f:(fun toplevel ->
               match (fst (Syntax.Toplevel.unattributed toplevel)).txt with
               | Module (name', _)
               | Sealed_module (name', _, _)
               | Module_alias (name', _, _)
               | Module_splice (name', _, _)
               | Module_apply { name = name'; _ } ->
                 String.equal name'.txt name.txt
               | _ -> false) ->
        let target, implementation, exceptions_in =
          match Module_scope.resolve_alias sealed name.txt with
          | Ok (Some target) when Module_scope.is_view sealed name.txt ->
            Module_scope.enter sealed name.txt, None, Some target
          | Ok (Some target) -> target, Some (Module_scope.path target), None
          | Ok None | Error _ -> Module_scope.enter sealed name.txt, None, None
        in
        Some
          (Module
             { name = name.txt
             ; implementation
             ; items =
                 sealed_signature
                   ?exceptions_in
                   ~report
                   ~functors
                   t
                   program_env
                   outside
                   target
                   ~items
             })
      | Module_alias (name, { txt = Resolved_module target; _ }) ->
        Some (Module_alias { name = name.txt; target })
      | Module_alias (name, { txt = Resolved target; _ }) ->
        Some
          (Module_alias
             { name = name.txt; target = Canonical_name.path target.name })
      | Module_type (name, mty) ->
        Some (module_type_item sealed ~loc:name.loc ~name:name.txt mty)
      | Module (_, { txt = Functor _; _ }) when not functors -> None
      | Module (name, ({ txt = Functor _; _ } as mty))
        when Option.is_some (Module_scope.functor_params sealed (Name name.txt))
        ->
        Some
          (match
             Module_scope.declared_functor
               ~viewer:outside
               sealed
               name.txt
               mty
               ~self:(Module_scope.path sealed)
           with
           | Some (holder, stub, result) ->
             functor_signature
               ~viewer:outside
               ~declared:(name.txt, result)
               t
               program_env
               holder
               stub
               ~complete:true
           | None ->
             functor_signature
               t
               program_env
               sealed
               (Name name.txt)
               ~complete:true)
      | Module _ | Module_alias _ | Include _ -> None)

(* Without [complete], what did not check is left out. *)
and signature t (program_env : Program_env.t) module_ ~complete =
  let canonical_name = Module_scope.canonical_name module_ in
  let missing what sexp =
    if complete
    then raise_s [%message "typecheck: not checked" what (sexp : Sexp.t)]
    else None
  in
  List.filter_map
    (Module_scope.declarations module_)
    ~f:(fun (toplevel : Syntax.Toplevel.t) : Signature.Item.t option ->
      match (fst (Syntax.Toplevel.unattributed toplevel)).txt with
      | Expect_test _ | Bench _ | Include _ | Attributed _ | Attribute _ -> None
      | Module_type (name, mty) ->
        Some
          (module_type_item
             module_
             ~loc:name.loc
             ~name:name.txt
             (Module_scope.elaborate_signature
                (Module_scope.module_type_scope module_ name.txt)
                mty
                ~self:
                  (Module_path.child
                     (Module_scope.path module_)
                     (Name name.txt))
                ~report:(Typecheck_error.explained_by Signature_check))
               .mty)
      | Functor { name = { txt = name; loc = _ }; _ } ->
        Some (functor_signature t program_env module_ (Name name) ~complete)
      | Module_apply { name = { txt = name; loc = _ }; mty = None; _ }
      | Module_alias ({ txt = name; loc = _ }, None, _) ->
        let expand_module instance =
          if Module_scope.is_cut instance
          then None
          else (
            let items =
              match
                ( Module_scope.outer_view module_ instance
                , Module_scope.sealed_items instance )
              with
              | Some seal, _ ->
                sealed_signature
                  ~report:seal_checked
                  t
                  program_env
                  module_
                  seal.module_
                  ~items:seal.items
              | None, Some items ->
                sealed_signature
                  ~report:seal_checked
                  t
                  program_env
                  module_
                  instance
                  ~items
              | None, None -> signature t program_env instance ~complete
            in
            Some
              (Signature.Item.Module
                 { name
                 ; implementation = Some (Module_scope.path instance)
                 ; items
                 }))
        in
        (match Module_scope.resolve_alias module_ name with
         | Ok (Some target)
           when (not (Module_path.is_source_path (Module_scope.path target)))
                || Module_scope.is_instance_param target ->
           (* No source path names a generative instance or an instance
              parameter: shown by its items. *)
           expand_module target
         | Ok (Some target) ->
           Some (Module_alias { name; target = Module_scope.path target })
         | Ok None | Error _ -> None)
      | Module_apply { name = { txt = name; loc = _ }; mty = Some _; _ }
      | Module_alias ({ txt = name; loc = _ }, Some _, _) ->
        let sealed = Module_scope.enter module_ name in
        let exceptions_in =
          match Module_scope.resolve_alias module_ name with
          | Ok target -> target
          | Error _ -> None
        in
        Option.map (Module_scope.sealed_items sealed) ~f:(fun items ->
          Signature.Item.Module
            { name
            ; implementation = None
            ; items =
                sealed_signature
                  ?exceptions_in
                  ~report:seal_checked
                  t
                  program_env
                  module_
                  sealed
                  ~items
            })
      | Let ({ txt = name; loc = _ }, _, _, _)
      | Let_nonrec ({ txt = name; loc = _ }, _, _, _)
      | Let_mut ({ txt = name; loc = _ }, _, _)
      | External { name = { txt = name; loc = _ }; _ } ->
        let toplevel = Program_env.toplevel program_env (canonical_name name) in
        (match toplevel.state with
         | Done { entry = { scheme; mode; held; _ }; _ } ->
           let stage, provenance, access = value_mode ~mode ~held in
           Some
             (Value
                { name
                ; mut_ =
                    (match toplevel.kind with
                     | Mut -> true
                     | Value | Function _ | External _ -> false)
                ; scheme
                ; stage
                ; provenance
                ; access
                })
         | Unchecked | In_progress _ ->
           missing "toplevel" [%sexp (toplevel : Toplevel_binding.t)])
      | Type decl ->
        (match
           Type_env.check program_env.type_env (canonical_name decl.name.txt)
         with
         | Ok decl -> Some (Type decl)
         (* [Malformed], whose syntax error is the parser's. *)
         | Error error when Typecheck_error.is_already_reported error -> None
         | Error error -> missing "type" [%sexp (error : Typecheck_error.t)])
      | Exception ({ txt = name; loc = _ }, _)
      | Malformed_exception ({ txt = name; loc = _ }, _) ->
        (match
           Type_env.check_exception program_env.type_env (canonical_name name)
         with
         | Ok { args; _ } ->
           Some
             (Exception
                { name
                ; args
                ; modalities = List.map args ~f:(fun _ -> Member_modality.Id)
                })
         | Error error when Typecheck_error.is_already_reported error -> None
         | Error error ->
           missing "exception" [%sexp (error : Typecheck_error.t)])
      | Sealed_module ({ txt = name; loc = _ }, _, _) ->
        let sealed = Module_scope.enter module_ name in
        Some
          (Module
             { name
             ; implementation = None
             ; items =
                 (match Module_scope.sealed_items sealed with
                  | None -> signature t program_env sealed ~complete
                  | Some items ->
                    sealed_signature
                      ~report:seal_checked
                      t
                      program_env
                      module_
                      sealed
                      ~items)
             })
      | Module ({ txt = name; loc = _ }, _)
      | Module_splice ({ txt = name; loc = _ }, _, _) ->
        Some
          (Module
             { name
             ; implementation = None
             ; items =
                 signature
                   t
                   program_env
                   (Module_scope.enter module_ name)
                   ~complete
             }))

(* [declared]: the name of the functor of a signature [name] is the stub of, and
   its result's items. *)
and functor_signature ?viewer ?declared t program_env module_ segment ~complete
  : Signature.Item.t
  =
  let name = Module_path.Segment.name segment in
  let functor_ = Module_scope.enter_segment ?viewer module_ segment in
  let param_names =
    Option.value
      (Module_scope.functor_params ?viewer module_ segment)
      ~default:[]
  in
  let params =
    List.map param_names ~f:(fun param ->
      let sealed = Module_scope.enter functor_ param in
      ( param
      , match Module_scope.sealed_items sealed with
        | Some items ->
          sealed_signature
            ~report:seal_checked
            t
            program_env
            functor_
            sealed
            ~items
        | None -> [] ))
  in
  let outside = Option.value viewer ~default:module_ in
  let items =
    match
      Option.first_some
        (Option.map declared ~f:snd)
        (Module_scope.sealed_items functor_)
    with
    | Some items ->
      sealed_signature
        ~report:seal_checked
        t
        program_env
        outside
        functor_
        ~items
    | None ->
      List.filter (signature t program_env functor_ ~complete) ~f:(function
        | Signature.Item.Module { name; _ } ->
          not (List.mem param_names name ~equal:String.equal)
        | _ -> true)
  in
  match declared with
  | None -> Functor { name; implementation = None; params; items }
  | Some (shown_as, _) ->
    Functor
      { name = shown_as
      ; implementation = Some (Module_scope.path functor_)
      ; params
      ; items
      }
;;

(* Reports the errors of the items of the signature of the sealed module [name]
   of [module_] (at its end, [sealed]) that [module_] can't see through the
   seal, as an item whose type abbreviation is cyclic: [type t = t]. *)
let check_seen_through_seal
  t
  (program : Program_env.t)
  module_
  sealed
  ~name
  ~items
  =
  let exceptions_in =
    match Module_scope.resolve_alias module_ name with
    | Ok target -> target
    | Error _ -> None
  in
  let report (item : Syntax.Module_type.Item.t) (error : Typecheck_error.t) =
    if not (Typecheck_error.is_already_reported error)
    then (
      let within =
        Loc.File.equal error.loc.file item.loc.file
        && item.loc.start.#offset <= error.loc.start.#offset
        && error.loc.stop.#offset <= item.loc.stop.#offset
      in
      let error =
        if within
        then error
        else Typecheck_error.create ~loc:item.loc error.kind
      in
      (* An abbreviation's cycle is reported once, at its first item. *)
      ignore
        (Program_env.report
           program
           ~once:
             (Seal_item
                { path = Module_scope.path sealed
                ; kind = Once_key.Error_key.Kind.of_kind error.kind
                })
           (Module_scope.within module_ error)
         : Error_sink.Reported.t))
  in
  ignore
    (sealed_signature ?exceptions_in ~report t program module_ sealed ~items
     : Signature.Item.t list)
;;

(* Checks the sealed module [name] of [module_] against its signature: a sealed
   module's body (or a functor's, its result) from within it, and a sealed
   alias's target as the alias's module sees it, through the target's own seals. *)
let match_seal t program module_ ~name =
  let sealed = Module_scope.enter module_ name in
  Option.iter (Module_scope.sealed_items sealed) ~f:(fun items ->
    check_seen_through_seal t program module_ sealed ~name ~items;
    match
      ( Module_scope.resolve_alias module_ name
      , Module_scope.alias_source module_ name )
    with
    | Ok None, _ ->
      let path =
        (* No path names a functor's members. *)
        match
          ( Module_scope.functor_params module_ (Name name)
          , Module_scope.in_functor_body module_ )
        with
        | Some _, _ | _, true -> None
        | None, false ->
          Module_scope.root_path sealed (Module_scope.path sealed)
      in
      match_items t program ~viewpoint:sealed ~path sealed ~items
    | Ok (Some _), Some _
      when Option.is_some (Module_scope.functor_params module_ (Name name)) ->
      (* A view of a functor: its signature's functor type is matched with the
         seal declaring it. *)
      ()
    | Ok (Some target), Some (_, path)
      when Module_scope.in_cut target && has_values items ->
      (* Reported once, here: not its values the signature describes, nor their
         uses through it. Maybe in an instance, whose errors are muted. *)
      let loc = Module_scope.loc sealed in
      ignore
        (Program_env.with_muted program false ~f:(fun () ->
           Program_env.report
             ~once:(Functor_cut loc)
             program
             (Typecheck_error.create
                ~loc
                (Functor_argument_cut (Syntax.Decl_path.to_string path))))
         : Error_sink.Reported.t)
    | Ok (Some target), Some (from, path) ->
      Option.iter
        (match path with
         | Resolved decl ->
           Module_scope.root_path from (Canonical_name.path decl.name)
         | Resolved_module target -> Module_scope.root_path from target
         | Path _ | Root _ -> Some path)
        ~f:(fun path ->
          match_items
            ~self:(Module_scope.path sealed)
            t
            program
            ~viewpoint:from
            ~path:(Some path)
            target
            ~items)
    | Ok (Some _), None | Error _, _ -> ())
;;

module Deferred = struct
  type t =
    | Expect_test of Syntax.Name.t * Syntax.Expr.t
    | Bench of Syntax.Name.t * Syntax.Bench_param.t option * Syntax.Expr.t
end

(* What checking declarations leaves to check after them all: the expect tests
   and benches, the seals and the exception views. *)
module Pending = struct
  type t =
    { deferred :
        (Module_scope.t * Deferred.t * Loc.t * Generated.t option) Queue.t
    ; seals : (Module_scope.t * string) Queue.t
    ; views : (Module_scope.t * string) Queue.t
    }

  let create () =
    { deferred = Queue.create ()
    ; seals = Queue.create ()
    ; views = Queue.create ()
    }
  ;;
end

(* Checks [toplevel], of [module_], if not yet checked on demand, adding what is
   checked after all declarations to [pending]. *)
let check_declaration t (program : Program_env.t) ~(pending : Pending.t) =
  let report_if_error = function
    | Ok _ -> ()
    | Error error ->
      ignore (Program_env.report program error : Error_sink.Reported.t)
  in
  let deferred = pending.deferred in
  let seals = pending.seals in
  let views = pending.views in
  fun module_ (toplevel : Syntax.Toplevel.t) ~generated_by ->
    let toplevel, attributes = Syntax.Toplevel.unattributed toplevel in
    let defer (kind : Deferred.t) =
      let generated =
        Option.map generated_by ~f:(fun splice ->
          Generated.create splice toplevel)
      in
      Queue.enqueue deferred (module_, kind, toplevel.loc, generated)
    in
    match toplevel.txt with
    | Type decl ->
      (match decl.kind with
       | Malformed _ -> Program_env.mark_syntax_errors program
       | Variant _ | Record _ | Alias _ | Abstract | Splice _ -> ());
      let name = Module_scope.canonical_name module_ decl.name.txt in
      Type_env.check program.type_env name |> report_if_error;
      Type_env.ensure_decl program.type_env name
    | Malformed_exception _ -> Program_env.mark_syntax_errors program
    | Exception (name, _) ->
      Type_env.check_exception
        program.type_env
        (Module_scope.canonical_name module_ name.txt)
      |> report_if_error
    | Let (name, _, _, _)
    | Let_nonrec (name, _, _, _)
    | Let_mut (name, _, _)
    | External { name; _ } ->
      let toplevel =
        Program_env.toplevel
          program
          (Module_scope.canonical_name module_ name.txt)
      in
      (match toplevel.state with
       | Unchecked -> ignore (check_toplevel t program toplevel : Scc_frame.t)
       | In_progress _ | Done _ -> ())
    | Expect_test { name; body } -> defer (Deferred.Expect_test (name, body))
    | Bench { name; param; body } -> defer (Deferred.Bench (name, param, body))
    | Sealed_module (name, _, _) ->
      if not (Interface_stub.is_stub attributes)
      then Queue.enqueue seals (module_, name.txt)
    | Module_alias (name, mty, _) | Module_apply { name; mty; _ } ->
      (match Module_scope.resolve_alias module_ name.txt with
       | Error error ->
         ignore (Program_env.report program error : Error_sink.Reported.t)
       | Ok None -> ()
       | Ok (Some target) ->
         Program_env.use_seals program (Module (Module_scope.path target)));
      if Option.is_some mty then Queue.enqueue seals (module_, name.txt);
      Queue.enqueue views (module_, name.txt)
    | Functor { name; result = Some _; _ } ->
      if not (Interface_stub.is_stub attributes)
      then Queue.enqueue seals (module_, name.txt)
    | Functor { result = None; _ }
    | Module _
    | Module_type _
    | Module_splice _
    | Include _
    | Attributed _
    | Attribute _ -> ()
;;

let check_pending_applications
  ?(within_seal = fun _ ~f -> f ())
  t
  (program : Program_env.t)
  module_
  =
  let apps =
    Module_scope.check_applications
      module_
      ~f:
        (fun
          ~viewpoint
          ~applied
          ~path
          ~loc
          ~cut_only
          ~param
          ~functor_
          arg
          ~items
        ->
        within_seal (Seal_check.Module applied) ~f:(fun () ->
          check_argument
            t
            program
            ~viewpoint
            ~path
            ~loc
            ~cut_only
            ~param
            ~functor_
            arg
            ~items))
  in
  let with_modules =
    Module_scope.check_with_modules
      module_
      ~f:(fun ~viewpoint ~target ~decl ~loc ->
        let check_defined
          ~sig_module
          ~impl_module
          ~target_path
          defined
          defined_at
          =
          let defined =
            match defined.Syntax.Type_decl.kind with
            | Abstract ->
              Module_scope.strengthened
                defined
                ~name:(Canonical_name.create target_path decl.name.txt)
            | _ -> defined
          in
          let rank =
            (toplevel_scope t program viewpoint ~level:0 ~in_expect_test:false)
              .rank
          in
          let matches =
            match target with
            | `Module _ ->
              matches_type_decl
                t
                program
                ~errors:Trial
                ~sig_module
                ~impl_module
                ~viewpoint
                ~rank
                decl
                defined
            | `Items _ ->
              let single d =
                Located.create
                  ~loc
                  (Syntax.Module_type.Sig
                     [ Located.create ~loc (Syntax.Module_type.Item.Type d) ])
              in
              equivalent_module_types
                t
                program
                ~sig_module
                ~impl_module
                ~viewpoint
                ~rank
                ~self_a:target_path
                ~self_b:target_path
                (single decl)
                (single defined)
          in
          if not matches
          then
            ignore
              (Program_env.report
                 program
                 (Typecheck_error.create
                    ~loc
                    (Signature_type_mismatch
                       { name = decl.name.txt; defined_at }))
               : Error_sink.Reported.t)
        in
        match target with
        | `Module target ->
          let view = Module_scope.view viewpoint (Module_scope.path target) in
          (match Seen.type_ view decl.name.txt with
           | None ->
             ignore
               (Program_env.report
                  program
                  (Typecheck_error.create
                     ~loc
                     (Signature_missing { kind = "type"; name = decl.name.txt }))
                : Error_sink.Reported.t)
           | Some (impl_module, defined, defined_at) ->
             check_defined
               ~sig_module:target
               ~impl_module
               ~target_path:(Module_scope.path target)
               defined
               defined_at)
        | `Items (target_path, items) ->
          (match
             List.find_map items ~f:(fun (item : Syntax.Module_type.Item.t) ->
               match item.txt with
               | Type d when String.equal d.name.txt decl.name.txt ->
                 Some (d, item.loc)
               | _ -> None)
           with
           | None ->
             ignore
               (Program_env.report
                  program
                  (Typecheck_error.create
                     ~loc
                     (Signature_missing { kind = "type"; name = decl.name.txt }))
                : Error_sink.Reported.t)
           | Some (defined, defined_at) ->
             check_defined
               ~sig_module:viewpoint
               ~impl_module:viewpoint
               ~target_path
               defined
               defined_at))
  in
  apps || with_modules
;;

(* Matches the seals and checks the exception views [pending] holds, returning
   the expect tests and benches to check after. *)
let check_pending
  ?(within_seal = fun _ ~f -> f ())
  t
  (program : Program_env.t)
  module_
  (pending : Pending.t)
  =
  ignore (check_pending_applications ~within_seal t program module_ : bool);
  Queue.iter pending.seals ~f:(fun (module_, name) ->
    within_seal
      (Seal_check.submodule (Module_scope.path module_) name)
      ~f:(fun () -> match_seal t program module_ ~name));
  Exception_views.check program (Queue.to_list pending.views);
  while check_pending_applications ~within_seal t program module_ do
    ()
  done;
  Queue.to_list pending.deferred
;;

(* Checks any newly instantiated functor instances and pending functor
   applications / [with module] checks until quiescent, returning whether any
   work ran and any deferred expect tests or benches found in new instances. *)
let drain_instances t (program : Program_env.t) module_ =
  let rec loop ran deferred =
    let pending = Pending.create () in
    let had_new =
      Module_scope.iter_new_instances
        module_
        ~f:(check_declaration t program ~pending)
    in
    let had_apps = check_pending_applications t program module_ in
    if had_new || had_apps
    then loop true (deferred @ check_pending t program module_ pending)
    else ran, deferred
  in
  loop false []
;;

(* Checks the declarations of [module_] and its modules not yet checked on
   demand, depth first in order, then its seals and exception views, returning
   the expect tests and benches to check after. *)
let check_declarations t (program : Program_env.t) module_ =
  let pending = Pending.create () in
  Module_scope.iter_declarations
    module_
    ~f:(check_declaration t program ~pending);
  let deferred = check_pending t program module_ pending in
  let _, more = drain_instances t program module_ in
  deferred @ more
;;

let rec items (program_env : Program_env.t) module_ =
  List.filter_map
    (Module_scope.declarations module_)
    ~f:(fun (toplevel : Syntax.Toplevel.t) : Typed.Program.Item.t option ->
      match (fst (Syntax.Toplevel.unattributed toplevel)).txt with
      | Let ({ txt = name; loc = _ }, _, _, _)
      | Let_nonrec ({ txt = name; loc = _ }, _, _, _)
      | Let_mut ({ txt = name; loc = _ }, _, _)
      | External { name = { txt = name; loc = _ }; _ } ->
        Program_env.find_toplevel
          program_env
          (Module_scope.canonical_name module_ name)
        |> Option.map ~f:(fun (toplevel : Toplevel_binding.t) ->
          Typed.Program.Item.Toplevel toplevel.ident)
      | Module ({ txt = name; loc = _ }, _)
      | Sealed_module ({ txt = name; loc = _ }, _, _)
      | Module_splice ({ txt = name; loc = _ }, _, _) ->
        Some
          (Module (name, items program_env (Module_scope.enter module_ name)))
      | Module_apply { name = { txt = name; loc = _ }; args; _ } ->
        let args =
          List.concat_mapi args ~f:(fun i (arg : Syntax.Module_arg.t) ->
            match arg with
            | Arg_path _ -> []
            | Arg_struct _ ->
              let arg : Module_path.segment = Struct_arg (name, i) in
              [ Typed.Program.Item.Module
                  ( Module_path.Segment.to_string arg
                  , items program_env (Module_scope.enter_segment module_ arg)
                  )
              ])
        in
        let instance =
          match Module_scope.underlying module_ name with
          | Ok instance when Module_scope.first_emitted instance ~from:module_
            -> [ Typed.Program.Item.Module (name, items program_env instance) ]
          | Ok _ | Error _ -> []
        in
        (match args @ instance with
         | [] -> None
         | [ item ] -> Some item
         | items -> Some (Module (name, items)))
      | Functor _ -> None
      | Type _
      | Exception _
      | Malformed_exception _
      | Expect_test _
      | Bench _
      | Include _
      | Attributed _
      | Module_alias _
      | Attribute _
      | Module_type _ -> None)
;;

let invalid_prelude error =
  raise_s [%message "The prelude is invalid" (error : Typecheck_error.t)]
;;

(* The prelude, outside the program's root module, sees the builtin types as the
   program does. *)
let add_prelude ?seal ?alias (program : Program_env.t) toplevels ~warnings =
  let builtins =
    Module_scope.create_root
      ~types:(List.map Type_env.builtins ~f:(fun decl -> decl.name.txt))
      ~declare:(fun _ _ ~generated_by:_ -> ())
      ~force:Prelude_units.no_splices
      ~report:invalid_prelude
      ()
  in
  List.iter Type_env.builtins ~f:(Type_env.declare program.type_env builtins);
  let prelude =
    Module_scope.create_root
      ~enclosing:builtins
      ~path:(Module_path.prelude [])
      ~warnings
      ~types:[]
      ~declare:(declare ?seal ?alias program ~in_prelude:true)
      ~force:Prelude_units.no_splices
      ~report:(Program_env.report program)
      ~report_always:(Program_env.report_unmuted program)
      ()
  in
  Timings.record Module_scope (fun () -> Module_scope.add prelude toplevels);
  prelude
;;

(* A witness that stood in for an error must be of a report kept. *)
let dangling_explanations program_env module_ =
  List.map
    (Program_env.dangling_explanations program_env)
    ~f:(fun (loc, explanation) ->
      Module_scope.within
        module_
        (Typecheck_error.create
           ~loc
           (Internal_error
              (Error.create_s
                 [%message
                   "an error was suppressed as explained by a report since \
                    dropped"
                     (explanation : Error_sink.Reported.t)]))))
;;

let program_env
  t
  ~stamps
  ~modes
  ~const_toplevels
  ~compile_time_c_calls
  ?record_references
  interpreter
  =
  Program_env.create
    ~type_env:(fun program_env ->
      Type_env.create
        ?record_references
        t
        ~report:(fun error ->
          Program_env.report_declaration (force program_env) error)
        ~evaluate_splice:(fun module_ expr ~loc ->
          evaluate_type_splice t (force program_env) module_ expr ~loc)
        ~on_type_decl:(fun ~name ~decl ->
          Interpreter.add_type_decl interpreter ~name ~decl))
    ~stamps
    ~modes
    ~const_toplevels
    ~compile_time_c_calls
    interpreter
;;

(* Checks the unit [name] of the prelude, in an environment of its own whose ids
   start at [first_id]. *)
let rec check_unit
  units
  ~session
  ~name
  ~made
  ~first_id
  ~stamps
  ~interpreter
  ~on_type_decl
  items
  =
  let fresh = Fresh.create ~first_id () in
  let program_env =
    Program_env.create
      ~first_allocation_id:first_id
      ~type_env:(fun program_env ->
        Type_env.create
          ~first_layout_id:first_id
          fresh
          ~report:(fun error ->
            Program_env.report_declaration (force program_env) error)
          ~evaluate_splice:(fun module_ expr ~loc ->
            evaluate_type_splice fresh (force program_env) module_ expr ~loc)
          ~on_type_decl:(fun ~name ~decl ->
            on_type_decl ~name ~decl;
            Interpreter.add_type_decl interpreter ~name ~decl))
      ~stamps
      ~modes:(Fresh.modes fresh)
      ~const_toplevels:(Prelude_units.const_toplevels units)
      ~compile_time_c_calls:Compile_time_c_calls.none
      interpreter
  in
  let within_seal name ~f = Imports.within program_env.imports (Seal name) ~f in
  let declare =
    declare
      program_env
      ~in_prelude:true
      ~seal:(fun check ~match_:_ ~check:run -> within_seal check ~f:run)
  in
  let layer =
    Module_scope.create_layer
      (Prelude_units.scope units)
      ~declare
      ~owns:(Prelude_units.owns units ~name)
      ~made
      ~import:(fun path ->
        ignore (Imports.import program_env.imports path : bool))
  in
  let root = Module_scope.in_layer (Prelude_units.scope units) layer in
  let items =
    List.map items ~f:(fun (module_, toplevel) ->
      Module_scope.in_layer module_ layer, toplevel)
  in
  Interpreter.set_check_code interpreter (check_run_code fresh program_env root);
  Interpreter.set_viewpoint_seal
    interpreter
    (Viewpoint_seals.create fresh program_env.type_env root);
  Interpreter.set_fresh_type_id interpreter (fun () -> Fresh.id fresh);
  Splice_seal.Late.within program_env.late_splice_entries ~f:(fun () ->
    Prelude_units.prepare
      units
      program_env
      ~session
      ~own:name
      ~made
      ~check:check_unit
      ();
    List.iter items ~f:(fun (module_, toplevel) ->
      declare module_ toplevel ~generated_by:None);
    let pending = Pending.create () in
    List.iter items ~f:(fun (module_, (toplevel : Syntax.Toplevel.t)) ->
      let check () =
        check_declaration
          fresh
          program_env
          ~pending
          module_
          toplevel
          ~generated_by:None
      in
      match (fst (Syntax.Toplevel.unattributed toplevel)).txt with
      | Type { name; _ } | Exception (name, _) | Malformed_exception (name, _)
        ->
        Imports.within
          program_env.imports
          (Decl (Module_scope.canonical_name module_ name.txt))
          ~f:check
      | Module_alias (name, _, _) | Module_apply { name; _ } ->
        within_seal
          (Seal_check.submodule (Module_scope.path module_) name.txt)
          ~f:check
      | _ -> check ());
    let (_ : _ list) =
      check_pending ~within_seal fresh program_env root pending
    in
    ());
  program_env, fresh
;;

(* The program's root module, within the prelude. *)
let root ?made t program_env ~enclosing ~warnings =
  Module_scope.create_root
    ?made
    ~enclosing
    ~warnings
    ~types:(List.map Type_env.builtins ~f:(fun decl -> decl.name.txt))
    ~declare:(declare program_env ~in_prelude:false)
    ~force:(generate t program_env)
    ~report:(Program_env.report program_env)
    ~report_always:(Program_env.report_unmuted program_env)
    ~import:(fun path ->
      ignore (Imports.import program_env.imports path : bool))
    ()
;;

(* Each once, by location, then in the order reported. A splice blocking one
   name its code uses blocks the others too, and doesn't run, so the first is
   enough. *)
let sorted_errors errors ~root =
  let seen = Once_key.Error_key.Hash_set.create () in
  let blocking = Loc.Hash_set.create () in
  List.rev_map errors ~f:(Module_scope.within root)
  |> List.stable_sort ~compare:(fun (a : Typecheck_error.t) b ->
    Loc.compare a.loc b.loc)
  |> List.filter ~f:(fun (error : Typecheck_error.t) ->
    let blocked_again =
      match error.kind with
      | Maybe_generated_by_running_include { include_ = splice; error = _ }
      | Declaration_splice_cycle { splice; name = _; module_ = _ } ->
        Hash_set.strict_add blocking splice
        |> Hash_set.Ok_or_duplicate.is_duplicate
      | _ -> false
    in
    (not blocked_again)
    && Hash_set.strict_add seen (Once_key.Error_key.of_error error)
       |> Hash_set.Ok_or_duplicate.is_ok)
;;

let prelude_and_root ?seal ?alias t program_env =
  let prelude =
    add_prelude
      ?seal
      ?alias
      program_env
      (force t.prelude)
      ~warnings:Warning.Settings.off
  in
  prelude, root t.fresh program_env ~enclosing:prelude ~warnings:t.warnings
;;

let prelude_signature ({ fresh; stamps; interpreter; _ } as t) =
  let program_env =
    program_env
      fresh
      ~stamps
      ~modes:t.modes
      ~const_toplevels:t.const_toplevels
      ~compile_time_c_calls:t.compile_time_c_calls
      interpreter
  in
  let prelude, (_ : Module_scope.t) = prelude_and_root t program_env in
  let (_ : _ list) =
    Splice_seal.Late.within program_env.late_splice_entries ~f:(fun () ->
      check_declarations fresh program_env prelude)
  in
  match
    Program_env.errors program_env @ dangling_explanations program_env prelude
  with
  | [] -> signature t.fresh program_env prelude ~complete:true
  | error :: _ -> invalid_prelude error
;;

(* Checks [module_]'s declarations, then its expect tests and benches. *)
let check_module t (program_env : Program_env.t) module_
  : (Checked.t, Failed.t) Result.t
  =
  let checked =
    Splice_seal.Late.within program_env.late_splice_entries ~f:(fun () ->
      let deferred = check_declarations t program_env module_ in
      let rec check_deferred acc deferred =
        let checked =
          List.map
            deferred
            ~f:(fun (module_, (kind : Deferred.t), loc, generated) ->
              match kind with
              | Expect_test (name, body) ->
                let test =
                  check_expect_test
                    t
                    program_env
                    module_
                    ~name
                    ~body
                    ~loc
                    ~generated
                in
                Type_env.ensure_expr_types program_env.type_env test.body;
                Either.First test
              | Bench (name, param, body) ->
                let bench =
                  check_bench
                    t
                    program_env
                    module_
                    ~name
                    ~param
                    ~body
                    ~loc
                    ~generated
                in
                Type_env.ensure_expr_types program_env.type_env bench.body;
                Option.iter bench.param ~f:(fun (_, args) ->
                  List.iter
                    args
                    ~f:(Type_env.ensure_expr_types program_env.type_env));
                Either.Second bench)
        in
        let acc = acc @ checked in
        let ran_seals = Deferred_seals.run_used program_env.deferred_seals in
        let had_work, more = drain_instances t program_env module_ in
        if ran_seals || had_work || not (List.is_empty more)
        then check_deferred acc more
        else acc
      in
      check_deferred [] deferred)
  in
  let expect_tests, benches = List.partition_map checked ~f:Fn.id in
  let program =
    { Typed.Program.sccs = Queue.to_list program_env.sccs |> List.map ~f:fst
    ; items = items program_env module_
    ; expect_tests
    ; benches
    ; declaration_splices = Queue.to_list program_env.declaration_splices
    ; allocations = Queue.to_list program_env.allocations
    }
  in
  let errors =
    match
      ( sorted_errors (Program_env.errors program_env) ~root:module_
      , Program_env.muted_errors program_env )
    with
    | [], (_ :: _ as muted_errors) when not program_env.syntax_errors ->
      (* An instance's code checks where its functor's body and its application
         do, so fails only with them. *)
      List.map muted_errors ~f:(fun error ->
        Module_scope.within
          module_
          (Typecheck_error.create
             ~loc:error.loc
             (Internal_error
                (Error.create_s
                   [%message
                     "a functor instance's code failed to check"
                       ~error:
                         (Typecheck_error.message
                            (Module_scope.within module_ error)
                          : string)]))))
    | [], _
      when (not program_env.syntax_errors)
           && not
                (List.is_empty
                   (Splice_agreement.unmatched program_env.splice_agreement)) ->
      (* A splice of an instance is one of its functor's body, checked too. *)
      List.map
        (Splice_agreement.unmatched program_env.splice_agreement)
        ~f:(fun (loc, instance) ->
          Module_scope.within
            module_
            (Typecheck_error.create
               ~loc
               (Internal_error
                  (Error.create_s
                     [%message
                       "a splice of a functor instance was not expanded in its \
                        functor's body"
                         (instance : string)]))))
    | [], _
      when (not program_env.syntax_errors) && Typed.Program.has_error program ->
      (* Something failed to check, so the program must not run, though its
         error was lost. *)
      [ Module_scope.within
          module_
          (Typecheck_error.create
             ~loc:Loc.none
             (Internal_error
                (Error.of_string
                   "code failed to check but no error was reported")))
      ]
    | errors, _ -> errors
  in
  let errors = errors @ dangling_explanations program_env module_ in
  let rec collect_sealed_implementations module_ ~prefix =
    List.concat_map (Module_scope.declarations module_) ~f:(fun toplevel ->
      match (fst (Syntax.Toplevel.unattributed toplevel)).txt with
      | Sealed_module (name, _, _) ->
        let child = Module_scope.enter module_ name.txt in
        let path = prefix @ [ name.txt ] in
        (path, signature t program_env child ~complete:false)
        :: collect_sealed_implementations child ~prefix:path
      | Module (name, _) | Module_splice (name, _, _) ->
        let child = Module_scope.enter module_ name.txt in
        let path = prefix @ [ name.txt ] in
        collect_sealed_implementations child ~prefix:path
      | _ -> [])
  in
  let checked =
    { Checked.signature =
        signature t program_env module_ ~complete:(List.is_empty errors)
    ; sealed_implementations =
        Path_key.Map.of_alist_reduce
          (collect_sealed_implementations module_ ~prefix:[])
          ~f:(fun first _ -> first)
    ; program
    ; expansions = expansions module_
    ; references = Type_env.references program_env.type_env
    ; crosses_access =
        Type_env.crosses_access ~viewpoint:module_ program_env.type_env
    ; warnings = sorted_errors (Program_env.warnings program_env) ~root:module_
    ; crosses =
        (fun ty ->
          match
            Type_env.layout_of ~viewpoint:module_ program_env.type_env ty
          with
          | Pointer_free -> true
          | Has_pointers | Depends _ -> false)
    ; interface_crossing =
        (fun ?generated ~path () ->
          let parent_path = Option.value (List.drop_last path) ~default:[] in
          let parent_module_path =
            Module_path.append
              (Module_scope.path module_)
              (List.map parent_path ~f:(fun name ->
                 Module_path.Segment.Name name))
          in
          let viewpoint =
            Module_scope.at_path module_ parent_module_path
            |> Option.value ~default:module_
          in
          let crosses ty =
            match
              Type_env.layout_of ~viewpoint ?generated program_env.type_env ty
            with
            | Pointer_free -> true
            | Has_pointers | Depends _ -> false
          in
          let crosses_access ty =
            Type_env.crosses_access
              ~viewpoint
              ?generated
              program_env.type_env
              ty
          in
          crosses, crosses_access)
    }
  in
  match errors with
  | [] -> Ok checked
  | errors -> Error { Failed.errors; partial = checked }
;;

let typecheck ({ fresh; stamps; interpreter; _ } as t) ~program =
  Timings.record Typecheck
  @@ fun () ->
  let program_env =
    program_env
      fresh
      ~stamps
      ~modes:t.modes
      ~const_toplevels:t.const_toplevels
      ~compile_time_c_calls:t.compile_time_c_calls
      ~record_references:t.record_references
      interpreter
  in
  let root, check_ids =
    match t.prelude_checking with
    | With_program ->
      Type_env.set_found program_env.type_env (fun name ->
        Deferred_seals.use
          program_env.deferred_seals
          (Seal_check.enclosing (Type_env.owner_decl program_env.type_env name)));
      ( snd
          (prelude_and_root
             t
             program_env
             ~seal:(fun seal ~match_ ~check ->
               Deferred_seals.add program_env.deferred_seals seal (fun () ->
                 check ();
                 Option.iter match_ ~f:(fun (module_, name) ->
                   match_seal fresh program_env module_ ~name)))
             ~alias:(fun alias ~check ->
               Deferred_seals.add program_env.deferred_seals alias check))
      , ignore )
    | Units settings ->
      let units =
        Prelude_units.find
          (force t.prelude)
          ~const_toplevels:t.const_toplevels
          ~interpreter
          ~settings
      in
      let made = Module_scope.Made.create () in
      Prelude_units.prepare
        units
        program_env
        ~session:(Prelude_units.Session.create ())
        ~made
        ~check:check_unit
        ();
      ( root
          ~made
          fresh
          program_env
          ~enclosing:(Prelude_units.scope units)
          ~warnings:t.warnings
      , fun () -> Prelude_units.check_program_ids units program_env ~fresh )
  in
  Timings.record Module_scope (fun () -> Module_scope.add root program);
  Interpreter.set_check_code interpreter (check_run_code fresh program_env root);
  Interpreter.set_viewpoint_seal
    interpreter
    (Viewpoint_seals.create fresh program_env.type_env root);
  let checked = check_module fresh program_env root in
  check_ids ();
  checked
;;

let check_prelude
  { fresh
  ; stamps
  ; interpreter
  ; prelude
  ; modes
  ; const_toplevels
  ; compile_time_c_calls
  ; record_references
  ; warnings
  ; prelude_checking = _
  }
  =
  Timings.record Typecheck
  @@ fun () ->
  let program_env =
    program_env
      fresh
      ~stamps
      ~modes
      ~const_toplevels
      ~compile_time_c_calls
      ~record_references
      interpreter
  in
  let prelude = add_prelude program_env (force prelude) ~warnings in
  check_module fresh program_env prelude
;;
