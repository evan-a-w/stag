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

let package_slot_modalities (ty : Type.ty) (index : int) =
  let default =
    Mode.Stage.Nonportable, Mode.Provenance.Gc, Mode.Access.Writable
  in
  match Type.canonical_ty ty with
  | TPackage psig ->
    let rec collect (s : Type.package_sig) acc =
      List.fold s.items ~init:acc ~f:(fun acc item ->
        match item with
        | Type.PVal { stage; provenance; access; _ } ->
          Some (stage, provenance, access) :: acc
        | PException _ -> None :: acc
        | PModule { sig_; _ } -> collect sig_ acc
        | PType _ | PModule_alias _ | PModule_type _ -> acc)
    in
    let mods = List.rev (collect psig []) in
    Option.value (Option.join (List.nth mods index)) ~default
  | _ -> default
;;

let package_slot_name (kinds : Type.Package_slot.t list) (index : int) =
  match List.nth kinds index with
  | Some { path; _ } when not (List.is_empty path) ->
    String.concat ~sep:"." path
  | Some _ | None -> sprintf "slot#%d" index
;;

let expr_node ~loc ?(made = Typed.Expr.Made.none) desc ty =
  { Typed.Expr.desc; ty; loc; made }
;;

(* A hole of type [fn_ty], filled ([fill]) once the component being inferred
   [into] (by default the innermost) is: if it is filled before the seal can be
   matched, of values of a component enclosing that one, [fill] defers again. *)
let defer_instance ?into t (program : Program_env.t) ~viewpoint ~loc
  : Implicit_synth.defer
  =
  fun ~fn_ty fill ->
  match
    match into with
    | Some scc -> Some scc
    | None -> Program_env.innermost_open_check program
  with
  | None ->
    ignore
      (Program_env.report program (Implicit_synth.frame_not_ready ~loc)
       : Error_sink.Reported.t);
    expr_node ~loc (Error []) fn_ty
  | Some scc ->
    let hole =
      Typed.Expr.Settled_splice.create ~code:(expr_node ~loc (Error []) fn_ty)
    in
    Scc_frame.add_deferred_instance scc (fun () ->
      let filled = fill () in
      Type_env.with_viewpoint program.type_env viewpoint (fun () ->
        match Unify.sub_ty t ~lower:filled.Typed.Expr.ty ~upper:fn_ty with
        | Ok () -> ()
        | Error error ->
          ignore
            (Program_env.report
               program
               (Typecheck_error.unification_error ~loc error)
             : Error_sink.Reported.t));
      Typed.Expr.Settled_splice.settle hole filled);
    expr_node ~loc (Settled_splice hole) fn_ty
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

let use_seals (program : Program_env.t) seals =
  List.iter seals ~f:(fun (seal : Module_scope.Seal.t) ->
    Program_env.use_seals program (Module (Module_scope.path seal.module_)))
;;

(* Already-typechecked expressions (splices and [Stag.Code.run] bodies) have had
   [let module] unpacks erased to plain [Let] bindings whose abstract types
   still carry [Module_path.Root.Local { rank; _ }] from their original nesting
   depth. Re-checking them at a lower outer [scope.rank] would spuriously reject
   intra-code fresh unification variables against those local abstract types
   while the outer expected type [ty] still guards against escape into the
   enclosing scope. *)
let max_local_rank_of_typed (root : Typed.Expr.t) =
  let max_rank = ref 0 in
  let check_path path =
    match Module_path.max_local_rank path with
    | Some r when r > !max_rank -> max_rank := r
    | _ -> ()
  in
  let check_ty ty =
    ignore
      (Type.iter_scoped_paths_ty ty ~f:(fun path ->
         check_path path;
         Ok ())
       : (unit, Nothing.t) Result.t)
  in
  let check_views (views : Syntax.Decl_name.View.t list) =
    List.iter views ~f:(fun (v : Syntax.Decl_name.View.t) ->
      check_path v.path;
      check_path v.target)
  in
  let check_var_ref = function
    | Typed.Var_ref.Bound (Toplevel tid)
    | Persistent (Toplevel tid)
    | By_symbol tid -> check_path (Typed.Toplevel_ident.name tid).module_
    | Bound (Local _) | Persistent (Local _) | Free _ | Prim _ | Intrinsic _ ->
      ()
  in
  let check_syntax_ty (syn : Syntax.Type_expr.t) =
    ignore
      (Type_expr_paths.map_type_paths syn ~f:(fun p ->
         (match p.txt with
          | Resolved { name; views } ->
            check_path name.module_;
            check_views views
          | Resolved_module path -> check_path path
          | Path _ | Root _ -> ());
         p)
       : Syntax.Type_expr.t)
  in
  let check_slot_kinds (slot_kinds : Type.Package_slot.t list) =
    List.iter slot_kinds ~f:(fun (slot : Type.Package_slot.t) ->
      match slot.kind with
      | Val ty | Unsized_val ty | Mut ty | Unsized_mut ty -> check_ty ty
      | Exn -> ())
  in
  let rec check_pattern (pat : Typed.Pattern.t) =
    check_ty pat.ty;
    match pat.desc with
    | Dynamic_exception { tag; arg_tys; modalities = _; args } ->
      (match tag with
       | Package_slot { slot_kinds; _ } -> check_slot_kinds slot_kinds
       | Local _ -> ());
      List.iter arg_tys ~f:check_ty;
      List.iter args ~f:check_pattern
    | Construct (ctor, ps) ->
      check_path ctor.type_name.module_;
      check_path ctor.name.module_;
      check_views ctor.views;
      List.iter ps ~f:check_pattern
    | Record fields ->
      List.iter fields ~f:(fun ((field : Typed.Field_ref.t), p) ->
        check_path field.record.name.module_;
        check_pattern p)
    | Any | Var _ | Lit _ | Poly_variant (_, None) -> ()
    | Tuple ps | Array { items = ps; open_ = _ } | Error ps ->
      List.iter ps ~f:check_pattern
    | Deref p | Poly_variant (_, Some p) -> check_pattern p
    | Or (p, q) ->
      check_pattern p;
      check_pattern q
    | Poly_record { fields; rest = _ } ->
      List.iter fields ~f:(fun (_, p) -> check_pattern p)
  in
  let rec visit (e : Typed.Expr.t) =
    check_ty e.ty;
    (match e.desc with
     | Pack { slot_kinds; slots } ->
       check_slot_kinds slot_kinds;
       List.iter slots ~f:(function
         | Typed.Expr.Pack_slot.Mut (Package_slot { slot_kinds; content_ty; _ })
           ->
           check_slot_kinds slot_kinds;
           check_ty content_ty
         | Mut (Toplevel tid) ->
           check_path (Typed.Toplevel_ident.name tid).module_
         | Exn (Package_slot { slot_kinds; _ }) -> check_slot_kinds slot_kinds
         | Exn (Static cn) -> check_path cn.module_
         | Val _ | Mut (Local _) | Exn (Local _) -> ())
     | Package_get { slot_kinds; _ } -> check_slot_kinds slot_kinds
     | Package_get_mut { slot_kinds; content_ty; _ }
     | Package_set_mut { slot_kinds; content_ty; _ }
     | Package_addr { slot_kinds; content_ty; _ }
     | Package_addr_mut { slot_kinds; content_ty; _ } ->
       check_slot_kinds slot_kinds;
       check_ty content_ty
     | Dynamic_exn_construct { source; _ } ->
       (match source with
        | Package_slot { slot_kinds; _ } -> check_slot_kinds slot_kinds
        | Static cn -> check_path cn.module_
        | Local _ -> ())
     | Fresh_exn { name } -> check_path name.module_
     | Match { cases; exception_cases; _ } ->
       List.iter cases ~f:(fun (p, _) -> check_pattern p);
       List.iter exception_cases ~f:(fun (p, _) -> check_pattern p)
     | Type syn -> check_syntax_ty syn
     | Let { annots; result_annot; _ } ->
       List.iter annots ~f:(fun (_, (a : Syntax.Annot.t)) ->
         Option.iter a.ty ~f:check_syntax_ty);
       Option.iter result_annot ~f:check_syntax_ty
     | Let_mut { annot; _ } -> Option.iter annot ~f:check_syntax_ty
     | Fun { annots; _ } ->
       List.iter annots ~f:(fun (_, (a : Syntax.Annot.t)) ->
         Option.iter a.ty ~f:check_syntax_ty)
     | Coroutine { arg; arg_annot; ret_annot; _ } ->
       check_pattern arg;
       Option.iter arg_annot.ty ~f:check_syntax_ty;
       Option.iter ret_annot ~f:check_syntax_ty
     | Annotated (_, a) -> Option.iter a.ty ~f:check_syntax_ty
     | Quote { viewpoint; _ } -> check_path viewpoint
     | In_viewpoint { viewpoint; sealed_ty; _ } ->
       check_path viewpoint;
       Option.iter sealed_ty ~f:check_ty
     | Construct (ctor, _) ->
       check_path ctor.type_name.module_;
       check_path ctor.name.module_;
       check_views ctor.views
     | Record { record; fields } | Record_update { record; fields; _ } ->
       check_path record.name.module_;
       List.iter fields ~f:(fun ((field : Typed.Field_ref.t), _) ->
         check_path field.record.name.module_)
     | Field (_, field) -> check_path field.record.name.module_
     | Var (var_ref, views) | Assign (var_ref, views, _) ->
       check_var_ref var_ref;
       check_views views
     | Lit _
     | App _
     | Seq _
     | Marked _
     | Splice _
     | Settled_splice _
     | Toplevel_splice _
     | Tuple _
     | Array _
     | Index _
     | Index_set _
     | Deref _
     | Addr _
     | Offset_base
     | Offset _
     | At_offset _
     | Store _
     | Poly_record _
     | Poly_field _
     | Poly_extend _
     | Poly_restrict _
     | Poly_update _
     | Poly_variant _
     | Yield _
     | Yield_from _
     | Coroutine_frame _
     | Expect _
     | External _
     | Error _ -> ());
    Typed.Expr.iter_children e ~f:(fun _ child -> visit child)
  in
  visit root;
  !max_rank
;;

let max_local_rank_of_type_table (table : Type_table.t) =
  let max_rank = ref 0 in
  let check_path path =
    match Module_path.max_local_rank path with
    | Some r when r > !max_rank -> max_rank := r
    | _ -> ()
  in
  let rec check_psig (psig : Type_table.Package_sig.t) =
    check_path psig.self;
    Option.iter psig.name ~f:(fun cn -> check_path cn.module_);
    List.iter psig.items ~f:(function
      | Module { sig_; _ } | Module_type { sig_; _ } -> check_psig sig_
      | Module_alias { target; _ } -> check_path target
      | Type _ | Val _ | Exception _ -> ())
  in
  Array.iter (Type_table.entries table) ~f:(function
    | Con (cn, _) -> check_path cn.module_
    | Package psig -> check_psig psig
    | Arrow _
    | Tuple _
    | Coroutine _
    | Frame _
    | Code _
    | Record _
    | Variant _
    | Ty_var _
    | Row_empty
    | Row_extend _
    | Row_var _
    | Present
    | Absent
    | Presence_var _ -> ());
  !max_rank
;;

let check_application t scope ~loc ~at ~curried ~callee ~arg =
  let arg_ty = Scope.fresh_ty t scope in
  let res_ty = Scope.fresh_ty t scope in
  let arg_mode = Scope.arrow_mode scope in
  let res_mode = Scope.arrow_mode scope in
  let curry = Scope.arrow_mode scope in
  let ty =
    Type.TArrow
      ( arg_ty
      , res_ty
      , { arg = Var arg_mode; res = Var res_mode; curry = Var curry } )
  in
  let f, x, allocation =
    Mode_rules.apply
      (Scope.modes scope)
      at
      ~loc
      ~curried
      ~arg_mode
      ~res_mode
      ~curry
      ~arg_ty
      ~res_ty
      ~callee:(fun at -> callee at ty)
      ~arg:(fun at -> arg at arg_ty res_ty)
  in
  f, x, allocation, res_ty, res_mode
;;

(* A recursive code key can forget a fresh module path only when every
   invocation supplies the values behind that path. Keep the order used to apply
   the function and the order of its hidden parameters together. *)
module Inline_evidence = struct
  module Member = struct
    type t =
      { member : string
      ; entry : Env.Entry.t
      ; sealed_modality : Local_module.Sealed_modality.t option
      }
  end

  type t =
    { site : Local_module.Evidence_site.t
    ; name : string
    ; lm : Local_module.t
    ; members : Member.t list
    }

  let of_resolved = function
    | Implicit_resolve.Resolved.Local { lm; name; _ } ->
      let%bind.Option site = lm.evidence_site in
      let%map.Option members =
        Map.to_alist lm.values
        |> List.map ~f:(function
          | ( member
            , Local_module.Value_binding.Local
                { mut_ = false; entry; sealed_modality } ) ->
            Some { Member.member; entry; sealed_modality }
          | _ -> None)
        |> Option.all
      in
      { site; name; lm; members }
    | _ -> None
  ;;

  let bind ~component ~forward t (base : Scope.t) ~loc evidence_args arg_infos =
    let params = Queue.create () in
    let edges = Queue.create () in
    Queue.enqueue edges forward;
    let index = ref 0 in
    let arg_infos =
      List.map2_exn evidence_args arg_infos ~f:(fun r ((lm, _) as info) ->
        match r with
        | Some { name; members; _ } ->
          let values =
            List.map
              members
              ~f:(fun { Member.member = key; entry = v; sealed_modality } ->
                let slot = !index in
                Int.incr index;
                let parameter demand ~retain scheme =
                  let ident =
                    Program_env.bind
                      base.program
                      (Source.Binder.Name (Located.create ~loc key))
                      scheme
                      ~level:base.level
                  in
                  let arg_mode = Scope.arrow_mode base in
                  let mode =
                    Mode_rules.Function.param
                      (Scope.modes base)
                      ~arg_mode
                      ~name:key
                      ~loc
                  in
                  let entry = Scope.entry base ~ident ~scheme ~mode in
                  let slot = { Scope.Inline_call.Slot.index = slot; demand } in
                  Queue.enqueue params (retain, slot, (ident, scheme, arg_mode));
                  Option.iter component ~f:(fun c ->
                    Scope.Inline_call.Component.propagate c (fun () ->
                      if retain ()
                      then Queue.iter edges ~f:(fun send -> send slot)));
                  entry
                in
                let entry =
                  if Type.has_generic_variable v.scheme
                  then (
                    let requests = Int.Table.create () in
                    let request ~demand ~rank ~retain =
                      Hashtbl.find_or_add requests demand ~default:(fun () ->
                        parameter
                          (Some demand)
                          ~retain
                          (Scheme.instantiate ~at:loc t ~rank v.scheme))
                    in
                    { v with evidence = Some request })
                  else parameter None ~retain:(fun () -> true) v.scheme
                in
                ( key
                , Local_module.Value_binding.Local
                    { entry; mut_ = false; sealed_modality } ))
            |> String.Map.of_alist_exn
          in
          let lm = { lm with Local_module.values } in
          lm, Implicit_resolve.Local_implicit.Local_struct { name; lm }
        | None -> info)
    in
    ( (fun () ->
        Queue.to_list params
        |> List.filter_map ~f:(fun (retain, slot, param) ->
          Option.some_if (retain ()) (slot, param))
        |> List.unzip)
    , Queue.enqueue edges
    , arg_infos )
  ;;

  let use t (caller_scope : Scope.t) ~loc ~at name entry =
    match
      Uses.resolution_type
        t
        caller_scope
        ~at
        ~name
        ~loc
        (Resolution.of_entry caller_scope ~name:(Local name) (Some entry))
    with
    | Ok (ty, var) -> expr_node ~loc (Var (var, [])) ty
    | Error err -> expr_fail caller_scope ~loc err
  ;;

  let apply t (caller_scope : Scope.t) ~loc ~at actuals callee =
    let call =
      List.fold
        actuals
        ~init:(callee, false)
        ~f:(fun (callee, curried) { Member.member; entry; _ } ->
          let app at =
            let f, x, _, res_ty, _ =
              check_application
                t
                caller_scope
                ~loc
                ~at
                ~curried
                ~callee:(fun at ty ->
                  let (f : Typed.Expr.t) = callee at in
                  ignore
                    (Scope.unifies t caller_scope ~loc ~ty1:f.ty ~ty2:ty : bool);
                  f, None)
                ~arg:(fun at arg_ty _ ->
                  let x = use t caller_scope ~loc ~at member entry in
                  ignore
                    (Scope.subtypes
                       t
                       caller_scope
                       ~lower:x.ty
                       ~upper:arg_ty
                       ~loc
                     : bool);
                  x)
            in
            expr_node ~loc (App (f, x)) res_ty
          in
          app, true)
    in
    fst call at
  ;;
end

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
    (match
       Sig_match.outermost_sig_val
         t
         scope.program
         ~viewpoint:scope.module_
         seals
     with
     | None -> Ok entry
     | Some (_, compiled_val) ->
       let mode =
         Mode_rules.Binding.closure
           (Mode_rules.annotated_sig
              ~why:
                (sprintf
                   "the signature gives %s mode %s"
                   (Toplevel_binding.shown_name toplevel))
              (Scope.modes scope)
              ~stage:compiled_val.stage
              ~provenance:compiled_val.provenance
              ~access:compiled_val.access
              ~loc:compiled_val.mode_loc)
       in
       let entry = { entry with scheme = compiled_val.scheme; sealed = true } in
       Ok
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
    if Toplevel_binding.is_specialization toplevel
    then seen_toplevel_type ?static t scope ~at toplevel ~seals:[] ~loc
    else (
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
      seen_toplevel_type ?static t scope ~at toplevel ~seals ~loc)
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
            ; evidence = None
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
  if Hashtbl.mem scope.program.synth_builders toplevel.ident
     || Toplevel_binding.is_specialization toplevel
  then
    Program_env.demand_emission_dep
      scope.program
      ~viewpoint:scope.module_
      (Specialization (Typed.Toplevel_ident.name toplevel.ident))
  else
    Option.iter
      (Module_scope.enclosing_implicit_instance toplevel.module_)
      ~f:(fun inst ->
        Program_env.demand_emission_dep
          scope.program
          ~viewpoint:scope.module_
          (Instance inst));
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
     | Some (Interface_stub interface), _ when at_compile_time ->
       error
         ~loc
         (Compile_time_use_of_interface_stub
            { toplevel = Typed.Toplevel_ident.name toplevel.ident; interface })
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
            (let instance path =
               Hashtbl.find scope.program.synth_instances path
             in
             match
               match instance (Module_scope.path toplevel.module_) with
               | Some _ as found -> found
               | None ->
                 List.find_map
                   (Option.value_map
                      toplevel.bound_implicits
                      ~default:[]
                      ~f:snd)
                   ~f:(fun (path, _) -> instance path)
             with
             | Some (kind, ty) ->
               Compile_time_use_of_instance_being_checked { kind; ty }
             | None ->
               Compile_time_use_of_toplevel_being_checked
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

(* The code of [toplevel] as its checks index its sites, and the choices of
   implicit arguments they record or replay there: [None] if they do neither. *)
and code_sites (toplevel : Toplevel_binding.t) =
  if not toplevel.of_module_code
  then None
  else (
    let body, index = Implicit_specialize.index_sites toplevel.expr in
    if Module_scope.in_instance toplevel.module_
       || (Module_scope.in_functor_body toplevel.module_
           && not (Toplevel_binding.is_specialization toplevel))
    then Some (body, index, None)
    else (
      let choices : Scope.Implicit_choices.t =
        match toplevel.specialises with
        | Some template -> { template; replay = true }
        | None ->
          { template = Typed.Toplevel_ident.name toplevel.ident
          ; replay = false
          }
      in
      Some (body, index, Some choices)))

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

(* Elaborates [{M1 : S1} {M2 : S2} ...] left-to-right into [scope], sharing
   [scope.annotation_vars] with subsequent value parameters and return
   annotations. Each parameter is added both to [local_modules] and as a
   highest-precedence [local_implicits] entry carrying all transitive
   [named_sigs]. *)
and elaborate_implicit_params_into_scope
  t
  (scope : Scope.t)
  (iparams : Syntax.Implicit_param.t list)
  : Scope.t * Type.Implicit_sig.t list
  =
  Duplicates.report scope (List.map iparams ~f:fst) ~error:(fun name ->
    Duplicate_parameter name);
  let cur_scope, rev_isigs, rev_local_imps =
    List.fold
      iparams
      ~init:(scope, [], [])
      ~f:(fun (cur_scope, rev_isigs, rev_imps) (pname, pmty) ->
        match
          Type_env.elaborate_implicit_param
            ~local_lookup:(Scope.local_lookup cur_scope)
            cur_scope.program.type_env
            cur_scope.module_
            cur_scope.annotation_vars
            ~param_name:pname.txt
            pmty
            ~loc:pmty.loc
        with
        | Error err ->
          ignore (Scope.report cur_scope err : Error_sink.Reported.t);
          cur_scope, rev_isigs, rev_imps
        | Ok (isig, compiled, _mod_handle) ->
          let lm =
            Local_module.of_compiled_param
              ~find_outer_local:(Scope.find_local_module_by_path cur_scope)
              cur_scope.program
              ~enclosing:cur_scope.module_
              ~level:cur_scope.level
              ~modes:(Scope.modes cur_scope)
              ~loc:pmty.loc
              compiled
          in
          let local_imp : Implicit_resolve.Local_implicit.t =
            { name = pname.txt
            ; source = Param { name = pname.txt; self = isig.self; lm }
            ; sig_ = compiled
            ; named_sigs = isig.named_sigs
            ; direct_sigs = Compiled_sig.direct_sigs compiled
            ; type_params = []
            ; implicit_params = []
            ; loc = pmty.loc
            }
          in
          let next_scope =
            { (Scope.add_local_module cur_scope pname.txt lm) with
              instance_params =
                cur_scope.instance_params
                @ [ Instance_param.create
                      ~name:pname.txt
                      ~loc:pname.loc
                      ~sig_:compiled
                      ~argument:lm
                  ]
            }
          in
          next_scope, isig :: rev_isigs, local_imp :: rev_imps)
  in
  let extended_scope =
    Scope.push_local_implicits cur_scope (List.rev rev_local_imps)
  in
  extended_scope, List.rev rev_isigs

(* Binds concrete resolved module arguments to [{M1 : S1} ...] in [spec_scope]
   for specialisation: elaborates each [Si] against [spec_scope.annotation_vars]
   so shared type variables (e.g. [{E : Eq with type t = 'a}]) unify with the
   concrete argument's type members, registers each [Mi] in [local_modules], and
   pushes [Mi] into Level-1 [local_implicits] so overrides propagate
   transitively through inner implicit calls. *)
(* A type of [lm] as the scope that made it sees it: it may see through seals
   [scope] does not. *)
and local_module_type t (scope : Scope.t) (lm : Local_module.t) cn args =
  let viewpoint = Option.value lm.viewpoint ~default:scope.module_ in
  Type_env.con scope.program.type_env ~viewpoint cn args
  |> Type_env.open_type_for_viewpoint t scope.program.type_env ~viewpoint

and bind_specialised_implicits_into_scope
  t
  (spec_scope : Scope.t)
  (iparams : Syntax.Implicit_param.t list)
  (bound_args : (Local_module.t * Implicit_resolve.Local_implicit.source) list)
  : Scope.t
  =
  let cur_scope, rev_local_imps =
    List.fold2_exn
      iparams
      bound_args
      ~init:(spec_scope, [])
      ~f:(fun (cur_scope, rev_imps) (pname, pmty) (lm, source) ->
        let arg_type = local_module_type t cur_scope lm in
        let compiled_opt, isig_opt =
          match
            Type_env.elaborate_implicit_param
              ~local_lookup:(Scope.local_lookup cur_scope)
              cur_scope.program.type_env
              cur_scope.module_
              cur_scope.annotation_vars
              ~param_name:pname.txt
              pmty
              ~loc:pmty.loc
          with
          | Ok (isig, compiled, _) ->
            (* Unify any manifest [with type t = rhs] against [lm]'s type member
               so shared annotation variables like ['a] become bound. *)
            List.iter isig.with_types ~f:(fun (w : Type.Implicit_with_type.t) ->
              if List.is_empty w.module_path && List.is_empty w.params
              then
                Option.iter (Local_module.find_type lm [ w.name ]) ~f:(fun cn ->
                  let arg_ty = arg_type cn [] in
                  ignore
                    (Scope.unifies
                       t
                       cur_scope
                       ~ty1:arg_ty
                       ~ty2:w.rhs
                       ~loc:pmty.loc
                     : bool)));
            Some compiled, Some isig
          | Error err ->
            ignore (Scope.report cur_scope err : Error_sink.Reported.t);
            None, None
        in
        let named_sigs =
          match isig_opt with
          | Some isig -> isig.named_sigs
          | None -> Canonical_name.Set.empty
        in
        let direct_sigs =
          match compiled_opt with
          | Some compiled -> Compiled_sig.direct_sigs compiled
          | None -> Canonical_name.Set.empty
        in
        (* Strengthen [compiled] with [lm]'s actual types so Level-1 resolution
           inside the specialised body matches the concrete target types. *)
        let sig_for_resolve =
          let base_sig =
            match compiled_opt with
            | Some compiled -> compiled
            | None ->
              Compiled_sig.Sig
                { self = lm.path
                ; items = []
                ; named_sigs
                ; direct_sigs
                ; sig_origin = None
                ; dropped = Intact
                ; witness = None
                }
          in
          let resolve_type (cn : Canonical_name.t) args =
            match Local_module.find_type lm [ cn.name ] with
            | Some real_cn -> arg_type real_cn args
            | None -> Type.TCon (cn, args)
          in
          Compiled_sig.strengthen
            t
            ~target:lm.path
            ~submodule_target:(fun ~prefix:_ -> None)
            ~resolve_type
            base_sig
        in
        let local_imp : Implicit_resolve.Local_implicit.t =
          { name = pname.txt
          ; source
          ; sig_ = sig_for_resolve
          ; named_sigs
          ; direct_sigs
          ; type_params = []
          ; implicit_params = []
          ; loc = pmty.loc
          }
        in
        let next_scope =
          { (Scope.add_local_module cur_scope pname.txt lm) with
            instance_params =
              cur_scope.instance_params
              @ [ Instance_param.create
                    ~name:pname.txt
                    ~loc:pname.loc
                    ~sig_:sig_for_resolve
                    ~argument:lm
                ]
          }
        in
        next_scope, local_imp :: rev_imps)
  in
  Scope.push_local_implicits cur_scope (List.rev rev_local_imps)

(* [ty] with each sealed frame in it replaced by what it stands for, its seal
   matched first if it has not been; one whose seal can't be matched yet (of the
   recursive component being inferred) is kept. *)
and see_through_sealed_frames t (scope : Scope.t) ty =
  let resolved =
    Frames.resolve_deep scope.program.frames ~id:(fun () -> Fresh.id t) ty
  in
  if match_frame_seals scope resolved
  then see_through_sealed_frames t scope resolved
  else resolved

(* Matches the seals of the sealed frames of [ty] not matched yet, where they
   can be: whether any was. *)
and match_frame_seals (scope : Scope.t) ty =
  let frames = scope.program.frames in
  let matched = ref false in
  let (Ok () : (unit, Nothing.t) Result.t) =
    Type.iter_frames_ty ty ~f:(fun frame ->
      (match frame with
       | Sealed _ when Option.is_none (Frames.find_sealed frames frame) ->
         (match
            Program_env.match_frame_seal
              scope.program
              ~viewpoint:scope.module_
              frame
          with
          | `Ready ->
            if Option.is_some (Frames.find_sealed frames frame)
            then matched := true
          | `Not_ready -> ())
       | Sealed _ | Literal _ -> ());
      Ok ())
  in
  !matched

and wrap_implicit_sigs (isigs : Type.Implicit_sig.t list) (inner_ty : Type.ty) =
  List.fold_right isigs ~init:inner_ty ~f:(fun param body ->
    Type.TImplicit { param; body })

and check_toplevel_in
  t
  program
  (toplevel : Toplevel_binding.t)
  scc
  ~index
  ~layouts
  =
  (* For a functor instance's toplevel (including specializations of a functor
     instance's template), ensure the corresponding functor-body toplevel has
     been checked first so its implicit resolutions are recorded for
     functor-instance & [Splice_agreement] coherence. *)
  if Module_scope.in_instance toplevel.module_
  then (
    let template_cn =
      Module_scope.canonical_name
        toplevel.module_
        (Typed.Toplevel_ident.name toplevel.ident).name
    in
    Option.iter
      (Module_scope.in_body toplevel.module_ template_cn)
      ~f:(fun (body_cn, _, _) ->
        match Program_env.find_toplevel program body_cn with
        | Some body_tl
          when match body_tl.state with
               | Unchecked -> true
               | In_progress _ | Done _ -> false ->
          ignore (check_toplevel t program body_tl : Scc_frame.t)
        | _ -> ()));
  let emission_owner =
    if Toplevel_binding.is_specialization toplevel
       || Hashtbl.mem program.synth_builders toplevel.ident
    then Some (Typed.Toplevel_ident.name toplevel.ident)
    else None
  in
  let run () =
    Type_env.with_viewpoint program.type_env toplevel.module_
    @@ fun () ->
    let active_implicit_modes =
      if toplevel.declared
      then []
      else (
        let seen_ids = Int.Hash_set.create () in
        List.filter_map
          (Type_env.enclosing_implicit_type_params
             program.type_env
             toplevel.module_)
          ~f:(function
          | Type_env.Implicit_param.Mode (pname, mv) ->
            let id = Mode.Var.id mv in
            if Hash_set.strict_add seen_ids id |> Hash_set.Ok_or_duplicate.is_ok
            then (
              let v =
                Mode.Var.create program.modes ~rank:Scc_frame.toplevel_rank
              in
              Some (pname, mv, v))
            else None
          | Ty _ -> None))
    in
    Scc_frame.add_implicit_mode_vars
      scc
      (List.map active_implicit_modes ~f:(fun (pname, _, v) -> pname, v));
    Type_env.with_active_implicit_modes
      program.type_env
      (List.map active_implicit_modes ~f:(fun (_, mv, v) -> mv, v))
      ~f:(fun () ->
        let unfinished = Stack.length program.unfinished in
        let mark = Program_env.mark program in
        let rank = Scc_frame.toplevel_rank in
        let sites =
          Allocation_sites.create toplevel.ident ~fresh:(fun () ->
            Program_env.allocation_id program)
        in
        let body, functor_body_sites, implicit_choices =
          match code_sites toplevel with
          | None -> toplevel.expr, None, None
          | Some (body, index, choices) -> body, Some index, choices
        in
        let base_scope =
          { Scope.program
          ; level = 0
          ; rank
          ; locals = Env.create ()
          ; local_modules = String.Map.empty
          ; local_modules_by_path = Module_path.Map.empty
          ; local_implicits = []
          ; row_args =
              Row_argument.environment toplevel.bound_row_scheme ~f:(fun path ->
                Implicit_resolve.Resolved.Static path)
          ; local_implicit_funs = String.Map.empty
          ; local_spec_memo = Scope.Local_spec_key.Table.create ()
          ; evidence_component = None
          ; local_struct = None
          ; expanding_functors = Module_path.Set.empty
          ; implicit_instance = None
          ; quote = None
          ; module_ = toplevel.module_
          ; scc
          ; annotation_vars =
              Type_env.Annotation_vars.create
                ~signature:toplevel.declared
                program.type_env
                ~module_:toplevel.module_
                ~rank
          ; in_expect_test = false
          ; in_generic_implicit_body =
              Toplevel_binding.has_implicit_params toplevel
          ; instance_params = []
          ; in_functor_specialization =
              toplevel.of_module_code
              && Module_scope.in_instance toplevel.module_
              && Toplevel_binding.is_specialization toplevel
          ; generated = toplevel.generated
          ; syntax_splice = None
          ; macro_depth = 0
          ; locks = []
          ; params = []
          ; allocations = Some sites
          ; owner = None
          ; uses = Uses.of_code program scc
          ; pending_splices = Pending_splices.create ()
          ; pending_implicits = Pending_implicits.create ()
          ; functor_body_binding =
              (Typed.Toplevel_ident.name toplevel.ident).name
          ; functor_body_sites
          ; functor_body_site = None
          ; implicit_choices
          ; expansion = false
          ; warnings = Module_scope.warnings toplevel.module_
          ; yield_target = Outside
          ; chosen_into = []
          ; check_modes = true
          }
        in
        match Hashtbl.find program.synth_builders toplevel.ident with
        | Some (builder : Program_env.Synth_builder.t) ->
          let mode_var =
            match Mode.Var.of_const program.modes ~rank:0 Mode.Const.min with
            | Ok v -> v
            | Error err -> raise_s [%message "synth mode" (err : Mode.Error.t)]
          in
          let binding_mode = Binding.of_mode mode_var in
          Toplevel_binding.set_state
            toplevel
            (In_progress
               { index
               ; ty = builder.ty
               ; args = [ builder.arg ]
               ; mode = binding_mode
               ; init_mode = mode_var
               ; held = None
               ; body = None
               ; pending_implicits = base_scope.pending_implicits
               ; partials = []
               ; recursive = false
               ; sites
               ; export_c_ints = None
               });
          Type_env.ensure_types program.type_env builder.ty;
          let resolve_toplevel (callee_tl : Toplevel_binding.t) =
            ignore
              (toplevel_entry t base_scope callee_tl ~loc:toplevel.loc
               : (Env.Entry.t, Typecheck_error.t) Result.t);
            callee_tl.ident
          in
          let body =
            builder.build
              ~resolve_toplevel
              ~defer:
                (defer_instance
                   t
                   program
                   ~viewpoint:base_scope.module_
                   ~loc:toplevel.loc)
          in
          (match toplevel.state with
           | In_progress in_progress -> in_progress.body <- Some body
           | Unchecked | Done _ -> assert false);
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
              ~reopened:scc.reopened
              ~implicit_mode_vars:scc.implicit_mode_vars
              ~frame_checks:(Scc_frame.frame_checks scc)
              ~deferred_instances:(Scc_frame.take_deferred_instances scc);
            Scc_frame.clear scc;
            Scc_finish.settle t program members);
          scc
        | None ->
          (* Before the implicit parameters' signatures, which may mention the
             variables a [with 'a : unsized] of the result declares. *)
          List.iter
            (Option.to_list toplevel.annot
             @ List.filter_map (Toplevel_binding.args toplevel) ~f:(fun arg ->
               (snd (Source.Expr.binding arg) : Syntax.Annot.t).ty))
            ~f:
              (Type_env.Annotation_vars.pre_register_unsized
                 base_scope.annotation_vars);
          let scope, implicit_sigs =
            match toplevel.implicit_params, toplevel.bound_implicits with
            | (_ :: _ as iparams), _ ->
              elaborate_implicit_params_into_scope t base_scope iparams
            | [], Some (iparams, arg_path_and_viewpoints) ->
              let bound_args =
                List.map
                  arg_path_and_viewpoints
                  ~f:(fun (arg_path, caller_vp) ->
                    let lm =
                      Implicit_specialize.local_module_of_static
                        t
                        program
                        ~viewpoint:caller_vp
                        ~rank:base_scope.rank
                        arg_path
                    in
                    let source : Implicit_resolve.Local_implicit.source =
                      match
                        Module_scope.find_module_at_path caller_vp arg_path
                      with
                      | Some _ ->
                        Static_alias
                          { name = Module_path.to_string arg_path
                          ; path = arg_path
                          }
                      | None ->
                        Local_struct
                          { name = Module_path.to_string arg_path; lm }
                    in
                    lm, source)
              in
              ( bind_specialised_implicits_into_scope
                  t
                  base_scope
                  iparams
                  bound_args
              , [] )
            | [], None -> base_scope, []
          in
          let modes = Scope.modes scope in
          let fn_annot =
            if toplevel.whole_annot then None else toplevel.annot
          in
          let fn =
            Function_type.create
              ~result:
                (if Toplevel_binding.is_mut toplevel then `Join else `Fresh)
              ~c_export:(Option.is_some toplevel.export)
              t
              scope
              ~args:
                (List.map
                   (Toplevel_binding.args toplevel)
                   ~f:Source.Expr.binding)
              ~annot:fn_annot
              ~res_mode:
                (if Toplevel_binding.is_function toplevel
                 then toplevel.mode
                 else None)
              ~body:(Source.Expr.Syntax body)
              ~loc:(Toplevel_binding.error_loc toplevel)
          in
          let { Function_type.args; res_ty; ty = inner_ty; export_c_ints; _ } =
            fn
          in
          Option.iter
            toplevel.bound_row_scheme
            ~f:(fun { scheme = concrete_ty; _ } ->
              ignore
                (Unify.unify_ty t ~ty1:inner_ty ~ty2:concrete_ty
                 : (unit, _) Result.t));
          let ty = wrap_implicit_sigs implicit_sigs inner_ty in
          (* If [let f : {M : S} -> ... = fun {M : S} ...], check whole annotation. *)
          if toplevel.whole_annot
             && Toplevel_binding.has_implicit_params toplevel
          then
            Option.iter toplevel.annot ~f:(fun whole_annot ->
              match
                Scope.elaborate_resolved
                  ~allow_implicit:true
                  base_scope
                  whole_annot
              with
              | Error err ->
                ignore (Scope.report scope err : Error_sink.Reported.t)
              | Ok (annot_ty, _) ->
                ignore
                  (Scope.unifies
                     t
                     scope
                     ~ty1:ty
                     ~ty2:annot_ty
                     ~loc:whole_annot.loc
                   : bool));
          (match toplevel.state with
           | In_progress _ | Done _ ->
             (* Checked while elaborating its annotations, through a type splice
                that uses it: the cycle is reported. *)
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
                  ; pending_implicits = scope.pending_implicits
                  ; partials = []
                  ; recursive = false
                  ; sites
                  ; export_c_ints
                  });
             let body =
               match
                 match toplevel.kind with
                 | External external_ ->
                   check_external t scope external_ ~ty:res_ty
                 | Function _ ->
                   let body, partials =
                     check_body
                       t
                       scope
                       ~closure:rules.value
                       ~fn
                       ~loc:toplevel.expr.loc
                   in
                   (match toplevel.state with
                    | In_progress in_progress ->
                      in_progress.partials <- partials
                    | Unchecked | Done _ -> ());
                   body
                 | Value ->
                   check_expr
                     ~alias:true
                     t
                     scope
                     ~at:rules.expected
                     ~expr:(Source.Expr.Syntax body)
                     ~ty:res_ty
                 | Mut ->
                   check_expr
                     t
                     scope
                     ~at:rules.expected
                     ~expr:(Source.Expr.Syntax body)
                     ~ty:res_ty
               with
               | body -> body
               | exception Program_env.Uses_unfinished ->
                 Compile_time.abandon program scc ~unfinished;
                 raise Program_env.Uses_unfinished
             in
             Scope.settle_pending ~escaping_tys:[ inner_ty ] scope;
             Uses.code_checked t scope;
             Mode_rules.Toplevel.outlives modes rules ~ty:inner_ty ~name ~loc;
             Option.iter
               (Program_env.reported_since program ~since:mark)
               ~f:(Component.fail scc.component);
             (match toplevel.state with
              | In_progress in_progress -> in_progress.body <- Some body
              | Unchecked | Done _ ->
                raise_s
                  [%message
                    "check_toplevel: not in progress"
                      (toplevel : Toplevel_binding.t)]);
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
                 ~reopened:scc.reopened
                 ~implicit_mode_vars:scc.implicit_mode_vars
                 ~frame_checks:(Scc_frame.frame_checks scc)
                 ~deferred_instances:(Scc_frame.take_deferred_instances scc);
               Scc_frame.clear scc;
               while Stack.length program.unfinished > unfinished do
                 Unify.lower_ty ~rank:0 (Stack.pop_exn program.unfinished)
               done;
               Scc_finish.settle t program members);
             scc))
  in
  let run () = Program_env.with_emission_owner program emission_owner ~f:run in
  if Toplevel_binding.is_specialization toplevel
  then Program_env.with_specialize_depth program ~f:(fun _ -> run ())
  else run ()

(* Its modes are as declared: external code is trusted to keep to them. *)
and check_external
  t
  (scope : Scope.t)
  ({ ty = declared; symbol; abi } : Toplevel_binding.External.t)
  ~ty
  : Typed.Expr.t
  =
  let loc = Loc.merge declared.loc symbol.loc in
  let error error =
    ignore (Scope.report scope error : Error_sink.Reported.t);
    ignore (Scope.unifies t scope ~ty1:ty ~ty2:Type.error ~loc : bool);
    { Typed.Expr.desc = Error []; ty; loc; made = Typed.Expr.Made.none }
  in
  let elaborated =
    match abi with
    | C _ ->
      Type_env.elaborate_declared scope.program.type_env scope.module_ declared
    | Js ->
      let vars =
        Type_env.Annotation_vars.create
          ~signature:true
          scope.program.type_env
          ~module_:scope.module_
          ~rank:scope.rank
      in
      Type_env.Annotation_vars.pre_register_unsized vars declared;
      let open Result.Let_syntax in
      let%bind ty, _ =
        Type_env.elaborate
          scope.program.type_env
          scope.module_
          vars
          declared
          ~splices:true
      in
      let%map () = Type_env.Annotation_vars.verify_unsized vars in
      ty
  in
  match elaborated with
  | Error e -> error e
  | Ok _ when String.is_empty symbol.txt || String.mem symbol.txt '\000' ->
    error
      (Typecheck_error.create
         ~loc:symbol.loc
         (Invalid_external_symbol symbol.txt))
  | Ok declared_ty ->
    (match abi with
     | Js ->
       let js_sig = Js_signature.of_type declared_ty in
       ignore (Scope.unifies t scope ~ty1:ty ~ty2:declared_ty ~loc : bool);
       { desc = External { symbol = symbol.txt; kind = Js js_sig }
       ; ty
       ; loc
       ; made = Typed.Expr.Made.none
       }
     | C { at_compile_time } ->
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
          { desc =
              External
                { symbol = symbol.txt; kind = C { signature; at_compile_time } }
          ; ty
          ; loc
          ; made = Typed.Expr.Made.none
          }))

(* A function's body, in a closure of mode [closure]. Its parameters are of the
   modes of its arrows' arguments, and its value of the last one's result. The
   closure of a partial application holds what the function captures and the
   arguments given so far. With the sites of those, as
   [Typed.Expr.Made.partials]. *)
and check_body
  ?(entered = false)
  t
  (scope : Scope.t)
  ~closure
  ~(fn : Function_type.t)
  ~loc
  =
  let partials =
    if entered
    then []
    else
      Mode_rules.Function.partial_applications
        (Scope.modes scope)
        ~closure
        ~arg_modes:fn.arg_modes
        ~partial_modes:fn.partial_modes
        ~loc
  in
  let fn_params = Function_type.params fn in
  let scope =
    { (if entered then scope else Scope.enter_closure t scope closure) with
      yield_target =
        (* A [fun] in a function's body is one function with it, but a [->]
           function for [yield] all the same. *)
        (match fn.inner with
         | [] -> scope.yield_target
         | { loc; _ } :: _ ->
           Scope.Yield_target.enter_function scope.yield_target ~loc)
    ; params =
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

and require_sized_expr t (scope : Scope.t) (typed : Typed.Expr.t) =
  if not scope.check_modes
  then typed
  else (
    (* Structural induction: compound/binding-preserving forms derive their
       sizedness from their already-checked subexpressions and binders, so we
       only walk leaves, unboxing forms ([Deref]), and fresh-type/boundary forms
       (keeping chains like [let a1 = (a0, 1) in ...] strictly linear). *)
    let needs_check =
      match typed.desc with
      | Lit _
      | Var (Bound (Local _), _)
      | App _
      | Let _
      | Seq _
      | Let_mut _
      | Assign _
      | Fun _
      | Coroutine _
      | Annotated _
      | Marked _
      | Settled_splice _
      | Toplevel_splice _
      | In_viewpoint _
      | Tuple _
      | Index_set _
      | Addr _
      | Offset_base
      | Offset _
      | At_offset _
      | Record _
      | Field _
      | Record_update _
      | Store _
      | Match { cases = _ :: _; _ }
      | Poly_record _
      | Poly_field _
      | Poly_extend _
      | Poly_restrict _
      | Poly_update _
      | Package_set_mut _
      | Fresh_exn _
      | Expect _
      | Type _
      | Error _ -> false
      | Var
          ( ( Bound (Toplevel _)
            | Persistent _ | By_symbol _ | Free _ | Prim _ | Intrinsic _ )
          , _ )
      | Splice _ | Quote _ | Array _ | Index _ | Deref _ | Construct _
      | Match { cases = []; _ }
      | Poly_variant _
      | Pack _
      | Package_get _
      | Package_get_mut _
      | Package_addr _
      | Package_addr_mut _
      | Dynamic_exn_construct _
      | Yield _
      | Yield_from _
      | Coroutine_frame _
      | External _ -> true
    in
    if not needs_check
    then typed
    else (
      match
        Package_sig.require_sized_result t scope.program.type_env typed.ty
      with
      | Ok () -> typed
      | Error error ->
        ignore
          (Scope.report
             scope
             (Typecheck_error.unification_error ~loc:typed.loc error)
           : Error_sink.Reported.t);
        { typed with desc = Error [ typed ]; ty = Type.error }))

(* Decoded code is checked at the types it recorded of its nodes: the types its
   instance had them at, which this check, of the same code, must find too (see
   [docs/plans.md], "Code wire format"). *)
and expr_type ?expected ?hint ?applied ?alias t (scope : Scope.t) ~at ~expr =
  let typed =
    expr_type_of_view ?expected ?hint ?applied ?alias t scope ~at ~expr
  in
  let typed = require_sized_expr t scope typed in
  let typed =
    match scope.yield_target with
    | Coroutine _ | Behind_region _ ->
      { typed with
        made = { typed.made with at = Some (Mode_rules.Expected.mode at) }
      }
    | Outside | Behind_function _ -> typed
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
  let scope =
    match scope.functor_body_sites, expr with
    | None, _ -> scope
    | Some index, Syntax e -> { scope with functor_body_site = index e }
    | Some _, _ -> { scope with functor_body_site = None }
  in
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
    (* Only where it runs as part of the test: not at compile time nor in code.
       User-written [%expect] inside a macro body retains its original loc via
       [Relocate.preserve_expr]; only synthesized [%expect] at [s.splice] is
       rejected. *)
    if Option.exists scope.syntax_splice ~f:(fun s -> Loc.equal loc s.splice)
    then fail (Typecheck_error.create ~loc Expect_in_syntax_splice)
    else if scope.in_expect_test
            && scope.level = 0
            && Option.is_none scope.quote
    then node (Expect expected) Type.unit
    else fail (Typecheck_error.create ~loc Expect_outside_expect_test)
  | Struct_quote toplevels ->
    (match Struct_quote.expand toplevels ~loc with
     | Ok expanded ->
       let scope, expanded = synthesized_sites scope expanded in
       expr_type ?expected ~hint t scope ~at ~expr:(Source.Expr.Syntax expanded)
     | Error (loc, message) ->
       fail (Typecheck_error.create ~loc (Malformed_struct_quote message)))
  | Apply_macro (macro, inner) ->
    apply_macro_type ?expected ~hint t scope ~at ~loc macro inner
  | Coroutine { literal; arg; arg_annot; ret_annot; body; unboxed_closure } ->
    coroutine_type
      ?literal
      t
      scope
      ~at
      ~loc
      ~arg
      ~arg_annot
      ~ret_annot
      ~body
      ~unboxed_closure
  | Yield value -> yield_type t scope ~at ~loc value
  | Yield_from (child, arg) -> yield_from_type t scope ~at ~loc child arg
  | Type ty ->
    (match
       Type_env.elaborate
         ~local_lookup:(Scope.local_lookup scope)
         scope.program.type_env
         scope.module_
         (Type_env.Annotation_vars.create
            scope.program.type_env
            ~module_:scope.module_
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
    var_or_implicit_app_type
      ?expected
      ~hint
      ~applied
      ~alias
      t
      scope
      ~at
      ~loc
      ~path
      ~annot
      ~explicit_args:[]
  | Implicit_app (f, arg) ->
    let rec collect expr acc =
      match Source.Expr.view expr with
      | Implicit_app (inner, m) -> collect inner (m :: acc)
      | _ -> expr, acc
    in
    let head, explicit_args = collect f [ arg ] in
    (match Source.Expr.view head with
     | Var (Path (path, annot)) ->
       var_or_implicit_app_type
         ?expected
         ~hint
         ~applied
         ~alias
         t
         scope
         ~at
         ~loc
         ~path
         ~annot
         ~explicit_args
     | Fun { implicit_params = _ :: _ as iparams; args; body } ->
       check_anon_implicit_fun
         ?expected
         ~hint
         t
         scope
         ~at
         ~loc
         ~fn_loc:(Source.Expr.loc head)
         ~implicit_params:iparams
         ~args
         ~body
         ~explicit_args
     | _ ->
       let head_typed = expr_type t scope ~at ~expr:head in
       fail
         ~children:[ head_typed ]
         (Typecheck_error.create ~loc Not_an_implicit_function))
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
     | Ok inner ->
       let rec push_stack_to_pack (e : Typed.Expr.t) : Typed.Expr.t option =
         match e.desc with
         | Pack _ ->
           Some { e with desc = Marked (Stack, e); made = Typed.Expr.Made.none }
         | Let l ->
           Option.map (push_stack_to_pack l.in_) ~f:(fun in_ ->
             { e with desc = Let { l with in_ } })
         | Let_mut l ->
           Option.map (push_stack_to_pack l.in_) ~f:(fun in_ ->
             { e with desc = Let_mut { l with in_ } })
         | _ -> None
       in
       (match inner.desc with
        | Let _ | Let_mut _ ->
          (match push_stack_to_pack inner with
           | Some wrapped -> wrapped
           | None -> node (Marked (Stack, inner)) inner.ty)
        | _ -> node (Marked (Stack, inner)) inner.ty)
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
          ; yield_target =
              Scope.Yield_target.enter_region scope.yield_target Region ~loc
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
           ; yield_target =
               Scope.Yield_target.enter_region scope.yield_target Exclave ~loc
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
    let scope =
      { scope with
        warnings = Syntax.Attribute.apply_warnings attributes scope.warnings
      }
    in
    (match
       List.find attributes ~f:(fun a ->
         String.equal a.name.txt "implicit.fallback")
     with
     | Some attr ->
       (match Source.Expr.view inner with
        | Let_module { name; mty = Some mty; mod_expr; body; implicit_ = true }
          ->
          Pack_check.let_module_type
            (pack_callbacks ())
            t
            scope
            ~at
            ~loc
            ~implicit_:true
            ~fallback:true
            ~name
            ~mty:(Some mty)
            ~mod_expr
            ~check_body:(fun body_scope ~at ->
              let expected =
                if body_scope.rank > scope.rank
                then
                  Option.filter expected ~f:(fun ty ->
                    match Type.canonical_ty ty with
                    | TVar _ -> false
                    | _ -> true)
                else expected
              in
              expr_type t body_scope ~at ~expr:body ?expected ~hint)
        | _ ->
          fail
            (Typecheck_error.create
               ~loc:attr.name.loc
               (Invalid_constraint
                  "`[@implicit.fallback]` requires an annotated let implicit \
                   module")))
     | None -> expr_type ?expected ~hint ~applied ~alias t scope ~at ~expr:inner)
  | Var (Ref (var_ref, views)) ->
    (match var_ref_type t scope ~at ~views var_ref ~loc with
     | Error error -> fail error
     | Ok (ty, var_ref) ->
       let var = node (Var (var_ref, views)) ty in
       if applied then var else Prim_types.value_sites ~alias scope var)
  | App (f, x) ->
    (match callable_application t scope ~loc f x with
     | `Arrow -> application_type ?expected ~hint ~applied t scope ~at ~loc f x
     | `Call call ->
       let scope, call = synthesized_sites scope call in
       expr_type
         ?expected
         ~hint
         ~applied
         t
         scope
         ~at
         ~expr:(Source.Expr.Syntax call)
     | `Error error -> expr_fail scope ~loc error)
  | Let
      { binder
      ; nonrec_
      ; implicit_params
      ; args
      ; annot
      ; mode = mode_annot
      ; body
      ; in_
      } ->
    let implicit_params, args, body, whole_annot =
      match implicit_params, args, Source.Expr.view body with
      | [], [], Fun { implicit_params = _ :: _ as iparams; args = fargs; body }
        -> iparams, fargs, body, true
      | _ -> implicit_params, args, body, false
    in
    if List.is_empty implicit_params
    then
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
    else
      check_local_implicit_let
        ?expected
        ~hint
        t
        scope
        ~at
        ~loc
        ~nonrec_
        ~binder
        ~implicit_params
        ~args
        ~annot
        ~mode_annot
        ~whole_annot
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
  | Fun { implicit_params = _ :: _ as iparams; args; body } ->
    check_anon_implicit_fun
      ?expected
      ~hint
      t
      scope
      ~at
      ~loc
      ~fn_loc:loc
      ~implicit_params:iparams
      ~args
      ~body
      ~explicit_args:[]
  | Fun { implicit_params = []; args; body } ->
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
    let scope =
      { scope with
        yield_target = Scope.Yield_target.enter_function scope.yield_target ~loc
      }
    in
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
    (match Members.find_dynamic_exception scope constructor with
     | Some exn_binding ->
       Pack_check.dynamic_exn_construct
         (pack_callbacks ())
         t
         scope
         ~at
         ~loc
         exn_binding
         args
     | None ->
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
               (Functor_application_in_value_path
                  (Syntax.Decl_path.to_string path)))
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
          node (Construct (constructor, args)) result))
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
  | Pack_syntax (mod_expr, mty_opt) ->
    Pack_check.pack_syntax_type
      ?expected
      (pack_callbacks ())
      t
      scope
      ~at
      ~loc
      mod_expr
      mty_opt
  | Let_module { name; mty; mod_expr; body; implicit_ } ->
    Pack_check.let_module_type
      (pack_callbacks ())
      ~fallback:false
      t
      scope
      ~at
      ~loc
      ~implicit_
      ~name
      ~mty
      ~mod_expr
      ~check_body:(fun body_scope ~at ->
        let expected =
          if body_scope.rank > scope.rank
          then
            Option.filter expected ~f:(fun ty ->
              match Type.canonical_ty ty with
              | TVar _ -> false
              | _ -> true)
          else expected
        in
        expr_type t body_scope ~at ~expr:body ?expected ~hint)
  | Pack_ir { slots; slot_kinds; pkg_ty } ->
    let check_slot
      ~pkg_mode
      index
      (slot : Source.Expr.t Source.Expr.Pack_slot.t)
      : Typed.Expr.t Typed.Expr.Pack_slot.t
      =
      let stage, provenance, access = package_slot_modalities pkg_ty index in
      let name = package_slot_name slot_kinds index in
      let slot_ty, is_unsized_val =
        match List.nth slot_kinds index with
        | Some { kind = Val ty | Mut ty | Unsized_mut ty; _ } -> ty, false
        | Some { kind = Unsized_val ty; _ } -> ty, true
        | Some { kind = Exn; _ } | None -> Type.error, false
      in
      match slot with
      | Val e ->
        let e =
          Mode_rules.Package.pack_val
            modes
            at
            ~pkg_mode
            ~ty:slot_ty
            ~stage
            ~provenance
            ~access
            ~name
            ~loc
            (fun slot_at ->
               let allow_unsized_source =
                 is_unsized_val
                 &&
                 match Source.Expr.view e with
                 | Package_get _ -> true
                 | Var (Ref (var_ref, _)) ->
                   (match var_ref with
                    | Bound (Toplevel tl)
                    | Persistent (Toplevel tl)
                    | By_symbol tl ->
                      (match
                         Program_env.find_toplevel
                           scope.program
                           (Typed.Toplevel_ident.name tl)
                       with
                       | Some toplevel -> not (Toplevel_binding.is_mut toplevel)
                       | None -> true)
                    | Bound (Local _)
                    | Persistent (Local _)
                    | Free _ | Prim _ | Intrinsic _ -> false)
                 | _ -> false
               in
               if allow_unsized_source
               then (
                 let typed = expr_type_of_view t scope ~at:slot_at ~expr:e in
                 match Source.Expr.recorded e ~rank:scope.rank with
                 | None -> typed
                 | Some recorded -> at_recorded t scope typed ~recorded)
               else expr_type t scope ~at:slot_at ~expr:e)
        in
        Val e
      | Mut (Local ident) ->
        (match
           Env.find_binder
             scope.locals
             (Local ident)
             ~name:(Typed.Ident.to_string ident)
         with
         | Some ({ held = Some entry_held; _ } as entry) ->
           Mode_rules.Package.pack_local_mut
             modes
             at
             ~pkg_mode
             ~entry
             ~held:(entry_held :> Mode.Var.t)
             ~locks:scope.locks
             ~ty:slot_ty
             ~stage
             ~provenance
             ~access
             ~name
             ~loc
         | Some _ | None ->
           Mode_rules.Package.pack_mut_pkg_mode modes ~pkg_mode ~name ~loc);
        Mut (Local ident)
      | Mut (Toplevel var) ->
        let ident =
          match var with
          | Ref (Bound (Toplevel ident), _)
          | Ref (Persistent (Toplevel ident), _)
          | Ref (By_symbol ident, _) -> ident
          | Path (Resolved { name; _ }, _) ->
            (Program_env.toplevel scope.program name).ident
          | _ ->
            raise_s
              [%message "Pack_ir: unexpected non-toplevel Mut_target.Toplevel"]
        in
        (match
           Program_env.find_toplevel
             scope.program
             (Typed.Toplevel_ident.name ident)
         with
         | Some tl ->
           (match seen_toplevel_entry t scope tl ~seals:[] ~loc with
            | Ok entry ->
              let (), _ =
                Mode_rules.evaluate
                  modes
                  at
                  ~loc
                  ~why:
                    (sprintf "mutable %s is packed into a module package" name)
                  (fun tl_at ->
                     Mode_rules.use
                       modes
                       tl_at
                       entry
                       ~locks:scope.locks
                       ~by_symbol:false
                       ~toplevel:true
                       ~name
                       ~loc)
              in
              (match entry.held with
               | Some held ->
                 Mode_rules.Package.pack_mut
                   modes
                   ~pkg_mode
                   ~held:(held :> Mode.Var.t)
                   ~ty:slot_ty
                   ~stage
                   ~provenance
                   ~access
                   ~name
                   ~loc
               | None ->
                 Mode_rules.Package.pack_mut_pkg_mode modes ~pkg_mode ~name ~loc)
            | Error err ->
              ignore (Scope.report scope err : Error_sink.Reported.t);
              Mode_rules.Package.pack_mut_pkg_mode modes ~pkg_mode ~name ~loc)
         | None ->
           Mode_rules.Package.pack_mut_pkg_mode modes ~pkg_mode ~name ~loc);
        Mut (Toplevel ident)
      | Mut
          (Package_slot
            { pkg; index = src_idx; slot_kinds = src_slots; content_ty }) ->
        let pkg, pkg_use_mode =
          Mode_rules.evaluate
            modes
            at
            ~loc
            ~why:(sprintf "mutable %s is packed into a module package" name)
            (fun pkg_at -> expr_type t scope ~at:pkg_at ~expr:pkg)
        in
        let src_stage, src_prov, src_acc =
          package_slot_modalities pkg.ty src_idx
        in
        let held =
          Mode_rules.annotated_sig
            modes
            ~stage:src_stage
            ~provenance:src_prov
            ~access:src_acc
            ~loc
        in
        Mode_rules.Package.pack_mut
          ~cell_mode:pkg_use_mode
          modes
          ~pkg_mode
          ~held
          ~ty:content_ty
          ~stage
          ~provenance
          ~access
          ~name
          ~loc;
        Mut
          (Package_slot
             { pkg; index = src_idx; slot_kinds = src_slots; content_ty })
      | Exn (Static cn) -> Exn (Static cn)
      | Exn (Local vr) ->
        let vr_res, _ =
          Mode_rules.evaluate
            modes
            at
            ~loc
            ~why:(sprintf "exception %s is packed into a module package" name)
            (fun sub_at -> var_ref_type t scope ~at:sub_at ~views:[] vr ~loc)
        in
        let vr =
          match vr_res with
          | Ok (_, vr') -> vr'
          | Error err ->
            ignore (Scope.report scope err : Error_sink.Reported.t);
            vr
        in
        Exn (Local vr)
      | Exn (Package_slot { pkg; index = src_idx; slot_kinds = src_slots }) ->
        let pkg, _ =
          Mode_rules.evaluate
            modes
            at
            ~loc
            ~why:(sprintf "exception %s is packed from a module package" name)
            (fun pkg_at -> expr_type t scope ~at:pkg_at ~expr:pkg)
        in
        Exn (Package_slot { pkg; index = src_idx; slot_kinds = src_slots })
    in
    let slots, alloc_id =
      Mode_rules.Alloc.package modes at ~loc (fun pkg_mode ->
        List.mapi slots ~f:(check_slot ~pkg_mode))
    in
    node
      ~made:{ Typed.Expr.Made.none with made = alloc_id }
      (Pack { slots; slot_kinds })
      pkg_ty
  | Package_get { pkg; index; slot_kinds } ->
    let name = package_slot_name slot_kinds index in
    let pkg, pkg_mode =
      Mode_rules.evaluate
        modes
        at
        ~loc
        ~why:(sprintf "%s is accessed" name)
        (fun pkg_at -> expr_type t scope ~at:pkg_at ~expr:pkg)
    in
    let ty =
      match List.nth slot_kinds index with
      | Some { kind = Val ty | Unsized_val ty; _ } -> ty
      | _ -> Scope.fresh_ty t scope
    in
    let stage, provenance, access = package_slot_modalities pkg.ty index in
    Mode_rules.Package.get_of_mode
      modes
      at
      ~pkg_mode
      ~ty
      ~stage
      ~provenance
      ~access
      ~name
      ~loc;
    node (Package_get { pkg; index; slot_kinds }) ty
  | Package_get_mut { pkg; index; slot_kinds; content_ty } ->
    let name = package_slot_name slot_kinds index in
    let pkg, pkg_mode =
      Mode_rules.evaluate
        modes
        at
        ~loc
        ~why:(sprintf "%s is accessed" name)
        (fun pkg_at -> expr_type t scope ~at:pkg_at ~expr:pkg)
    in
    let stage, provenance, access = package_slot_modalities pkg.ty index in
    Mode_rules.Package.get_mut_of_mode
      modes
      at
      ~pkg_mode
      ~ty:content_ty
      ~stage
      ~provenance
      ~access
      ~name
      ~loc;
    node (Package_get_mut { pkg; index; slot_kinds; content_ty }) content_ty
  | Package_set_mut { pkg; index; slot_kinds; content_ty; value } ->
    let name = package_slot_name slot_kinds index in
    let pkg, pkg_mode =
      Mode_rules.evaluate
        modes
        at
        ~loc
        ~why:(sprintf "%s is accessed" name)
        (fun pkg_at -> expr_type t scope ~at:pkg_at ~expr:pkg)
    in
    let stage, provenance, access = package_slot_modalities pkg.ty index in
    let value =
      Mode_rules.Package.set_mut_of_mode
        modes
        at
        ~pkg_mode
        ~ty:content_ty
        ~stage
        ~provenance
        ~access
        ~name
        ~loc
        (fun val_at -> check_expr t scope ~at:val_at ~expr:value ~ty:content_ty)
    in
    let set_node =
      node
        (Package_set_mut { pkg; index; slot_kinds; content_ty; value })
        Type.unit
    in
    if not scope.check_modes
    then set_node
    else (
      match
        Package_sig.require_sized_result t scope.program.type_env content_ty
      with
      | Ok () -> set_node
      | Error error ->
        ignore
          (Scope.report scope (Typecheck_error.unification_error ~loc error)
           : Error_sink.Reported.t);
        node (Error [ set_node ]) Type.error)
  | Package_addr { pkg; index; slot_kinds; content_ty; ptr_ty } ->
    let name = package_slot_name slot_kinds index in
    let pkg, pkg_mode =
      Mode_rules.evaluate
        modes
        at
        ~loc
        ~why:(sprintf "%s is accessed" name)
        (fun pkg_at -> expr_type t scope ~at:pkg_at ~expr:pkg)
    in
    let ty =
      match Type.of_ptr ptr_ty with
      | Some (_, held) -> Type.ptr ~held content_ty
      | None -> Type.ptr content_ty
    in
    let slot_is_mut =
      match List.nth slot_kinds index with
      | Some { kind = Mut _ | Unsized_mut _; _ } -> true
      | Some { kind = Val _ | Unsized_val _ | Exn; _ } | None -> false
    in
    Mode_rules.Package.addr_of_mode
      modes
      at
      ~pkg_mode
      ~slot_is_mut
      ~content_ty
      ~ptr_ty:ty
      ~name
      ~loc;
    node (Package_addr { pkg; index; slot_kinds; content_ty }) ty
  | Package_addr_mut { pkg; index; slot_kinds; content_ty; ptr_ty } ->
    let name = package_slot_name slot_kinds index in
    let pkg, pkg_mode =
      Mode_rules.evaluate
        modes
        at
        ~loc
        ~why:(sprintf "%s is accessed" name)
        (fun pkg_at -> expr_type t scope ~at:pkg_at ~expr:pkg)
    in
    let ty =
      match Type.of_ptr ptr_ty with
      | Some (_, held) -> Type.ptr ~held content_ty
      | None -> Type.ptr content_ty
    in
    let _, _, access = package_slot_modalities pkg.ty index in
    Mode_rules.Package.addr_mut_of_mode
      modes
      at
      ~pkg_mode
      ~ptr_ty:ty
      ~access
      ~name
      ~loc;
    node (Package_addr_mut { pkg; index; slot_kinds; content_ty }) ty
  | Fresh_exn { name } -> node (Fresh_exn { name }) Type.exn_tag
  | Dynamic_exn_construct { source; modalities; args } ->
    let source : Typed.Expr.t Typed.Expr.Exn_source.t =
      match source with
      | Static cn -> Static cn
      | Local vr ->
        let vr_res, _ =
          Mode_rules.evaluate
            modes
            at
            ~loc
            ~why:"an exception is constructed"
            (fun sub_at -> var_ref_type t scope ~at:sub_at ~views:[] vr ~loc)
        in
        let vr =
          match vr_res with
          | Ok (_, vr') -> vr'
          | Error err ->
            ignore (Scope.report scope err : Error_sink.Reported.t);
            vr
        in
        Local vr
      | Package_slot { pkg; index; slot_kinds } ->
        let pkg, _ =
          Mode_rules.evaluate
            modes
            at
            ~loc
            ~why:"an exception is constructed"
            (fun pkg_at -> expr_type t scope ~at:pkg_at ~expr:pkg)
        in
        Package_slot { pkg; index; slot_kinds }
    in
    let parts = Mode_rules.Parts.create modes at in
    let args =
      List.mapi args ~f:(fun arg_idx expr ->
        let modality =
          List.nth modalities arg_idx
          |> Option.value ~default:Member_modality.Id
        in
        Mode_rules.Parts.part
          parts
          (Arg (Canonical_name.create (Module_path.program []) "exn", arg_idx))
          (Type_env.modality modality ~of_:Type.exn)
          (fun arg_at -> expr_type t scope ~at:arg_at ~expr))
    in
    Mode_rules.Parts.finish parts;
    node (Dynamic_exn_construct { source; modalities; args }) Type.exn

(* Syntax made from [scope]'s expression, whose implicits a functor's instance
   replays by their sites below its. *)
and synthesized_sites (scope : Scope.t) expr =
  match scope.functor_body_site with
  | None -> scope, expr
  | Some parent ->
    let expr, index = Implicit_specialize.index_sites ~parent expr in
    ( { scope with functor_body_sites = Some index; functor_body_site = None }
    , expr )

(* Only checked for its errors, as what it is part of did not check. *)
and discarded t scope expr =
  expr_type t scope ~at:(Mode_rules.Expected.fresh (Scope.modes scope)) ~expr

(* [f x] of a written [f] whose type is known not to be a function: a call of
   the callable [f] is [call (&f) x] ([Fn_mut]) where [f] is mutable,
   [call_read_only (&f) x] ([Fn]) where it is not, and [call f x] where [f] is a
   pointer to one. Of a function or a type not known yet, it is an ordinary
   application. *)
and callable_application t (scope : Scope.t) ~loc f x =
  match f, x with
  | Source.Expr.Syntax f_syntax, Syntax x ->
    let callee =
      callee_place
        t
        scope
        f_syntax
        ~default:`Arrow
        ~k:(fun (ty, mutable_, name) ->
          match Type.canonical_ty ty with
          | TArrow _ | TVar _ | TImplicit _ -> `Arrow
          | ty when Type.is_error ty -> `Arrow
          | TCon _ when Option.is_some (Type.of_ptr ty) -> `Call_pointer
          | TCon (con, _)
            when Option.is_some (Builtin_type.find_kind con)
                 || Canonical_name.equal con Prelude_name.box -> `Not_callable
          | TTuple _ | TRecord _ | TVariant _ | TCode _ -> `Not_callable
          | TCoroutine _ when not mutable_ -> `Not_mutable name
          | TCon _ | TCoroutine _ | TFrame _ | TPackage _ ->
            `Call_place mutable_)
    in
    let call ?(nontail = false) name args =
      let wrap e =
        if nontail then Located.create ~loc (Syntax.Expr.Nontail e) else e
      in
      `Call
        (wrap
         @@ List.fold
              args
              ~init:
                (Located.create
                   ~loc
                   (Syntax.Expr.Var
                      ( Syntax.Decl_path.Resolved
                          (Syntax.Decl_name.of_canonical name)
                      , Syntax.Annot.none )))
              ~f:(fun acc arg ->
                Located.create ~loc (Syntax.Expr.App (acc, arg))))
    in
    (* Of the error's type, as [f]'s own check finds it. *)
    let error kind =
      let checked = discarded t scope f in
      `Error (Typecheck_error.create ~loc:f_syntax.loc (kind checked.ty))
    in
    (match callee with
     | `Arrow -> `Arrow
     | `Call_pointer -> call Prelude_name.call [ f_syntax; x ]
     | `Not_callable -> error (fun ty -> Not_callable ty)
     | `Not_mutable name -> error (fun ty -> Callable_not_mutable { name; ty })
     | `Call_place mutable_ ->
       let addr =
         Located.create ~loc:f_syntax.loc (Syntax.Expr.Addr f_syntax)
       in
       call
         ~nontail:true
         (if mutable_ then Prelude_name.call else Prelude_name.call_read_only)
         [ addr; x ])
  | _ -> `Arrow

(* What [f] names, without checking it, if it is a place whose type its parts
   determine: a local, a value of a local module or a toplevel, a field of one,
   a dereference, an address, or a literal. [k] is given its type, whether the
   place is mutable, and its name; else the result is [default]. Its check, as
   part of the call, has the last word: looking into a field unifies its record
   with the place's type, so [k] runs in a probe that is rolled back, after what
   the place's root names is found, which may check it. *)
and callee_place
  : 'r.
  Fresh.t
  -> Scope.t
  -> Syntax.Expr.t
  -> default:'r
  -> k:(Type.ty * bool * string -> 'r)
  -> 'r
  =
  fun t scope f ~default ~k ->
  match f.txt with
  | Lit lit -> k (Syntax.Lit.ty lit, false, "")
  (* Its scheme is only looked at, not instantiated: instantiating would add its
     bounds to the variables they mention. *)
  | Var (path, _) ->
    Option.value_map (callee_path_type t scope path ~loc:f.loc) ~default ~f:k
  | Field (inner, field) ->
    callee_place t scope inner ~default ~k:(fun (inner_ty, mutable_, _) ->
      let probe () =
        let record =
          Option.map
            (Members.Known.unqualified_field (Source.Field.Path field))
            ~f:(fun _ -> inner_ty)
        in
        match
          Members.field_type t scope (Path field) ~record ~loc:field.loc
        with
        | Error (_ : Typecheck_error.t) -> default
        | Ok (_, record, field_ty) ->
          (match Unify.unify_ty t ~ty1:record ~ty2:inner_ty with
           | Ok () ->
             k (field_ty, mutable_, Syntax.Decl_path.to_string field.txt)
           | Error (_ : Unification_error.t) -> default)
      in
      match Unify.atomically (fun () -> Error (probe ())) with
      | Ok (_ : Nothing.t) -> .
      | Error result -> result)
  | Deref inner ->
    callee_place t scope inner ~default ~k:(fun (pointer_ty, _, name) ->
      match Type.of_ptr pointer_ty with
      | Some (pointee, _) -> k (pointee, true, name)
      | None -> default)
  | Addr inner ->
    callee_place t scope inner ~default ~k:(fun (ty, _, name) ->
      k (Type.ptr ty, false, name))
  | _ -> default

(* What [path] names, as an application's callee: its type (as
   [var_or_implicit_app_type] finds it), whether it is mutable, and its name. *)
and callee_path_type t (scope : Scope.t) (path : Syntax.Decl_path.t) ~loc =
  let name = Syntax.Decl_path.to_string path in
  let toplevel () =
    match Module_scope.find_value scope.module_ path ~loc with
    | Ok (Toplevel { name = cn; seals; views = _ })
      when not (Module_scope.in_cut_instance scope.module_ cn) ->
      seen_toplevel_entry
        t
        scope
        (Program_env.toplevel scope.program cn)
        ~seals
        ~loc
      |> Result.ok
      |> Option.map ~f:(fun (entry : Env.Entry.t) ->
        entry.scheme, Option.is_some entry.held, name)
    | Ok (Toplevel _ | Prim _ | Intrinsic _ | Unbound)
    | Error (_ : Typecheck_error.t) -> None
  in
  let local_imp_fun =
    match path with
    | Path [ Name name ] -> Scope.find_local_implicit_fun scope name
    | _ -> None
  in
  match local_imp_fun with
  | Some lif -> Some (lif.scheme, false, name)
  | None ->
    (match Pack_check.find_local_value scope path with
     | Some (Ok binding) ->
       let mut_ =
         match binding with
         | Local { mut_; _ } | Package_slot { mut_; _ } | Toplevel { mut_; _ }
           -> mut_
       in
       Option.map (value_binding_scheme t scope binding ~loc) ~f:(fun scheme ->
         scheme, mut_, name)
     | Some (Error (_ : Typecheck_error.t)) -> None
     | None ->
       (match path with
        | Path [ Name local ] ->
          (match Env.lookup scope.locals local ~level:scope.level with
           | Bound entry -> Some (entry.scheme, Option.is_some entry.held, name)
           | Forgotten -> None
           | Unbound -> toplevel ())
        | Path _ | Root _ | Resolved _ | Resolved_module _ -> toplevel ()))

(* The type of the value [binding] names, as its users see it: through the
   signatures that seal it. *)
and value_binding_scheme t scope (binding : Local_module.Value_binding.t) ~loc =
  match binding with
  | Local { entry; _ } -> Some entry.scheme
  | Package_slot { ty; _ } -> Some ty
  | Toplevel { toplevel; seals; sealed_ty; _ } ->
    (match sealed_ty with
     | Some ty -> Some ty
     | None ->
       seen_toplevel_entry t scope toplevel ~seals ~loc
       |> Result.ok
       |> Option.map ~f:(fun (e : Env.Entry.t) -> e.scheme))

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
  let result_matches_expected b =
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
  let f, x, allocation, b, res_mode =
    check_application
      t
      scope
      ~at
      ~loc
      ~curried
      ~callee:(fun at ty ->
        let (f : Typed.Expr.t) =
          check_expr ~applied:true t scope ~at ~expr:f ~ty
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
      ~arg:(fun x_at a b ->
        result_matches := result_matches_expected b;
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

and let_type_k
  ?k_row_implicit_fun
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
  ~k
  =
  let modes = Scope.modes scope in
  let node = expr_node ~loc in
  let chosen = Chosen_modules.create () in
  let inner =
    { scope with
      rank = scope.rank + 1
    ; uses = Local_uses.enter scope.uses
    ; pending_splices = Pending_splices.create ()
    ; pending_implicits = Pending_implicits.create ()
    ; chosen_into = chosen :: scope.chosen_into
    }
  in
  let is_function = not (List.is_empty args) in
  let name = Source.Binder.name binder in
  let frame = ref None in
  Var_layout.within
    (Type_env.layouts scope.program.type_env)
    ~first_id:(Fresh.next_id t)
  @@ fun layouts ->
  let raw_args = args in
  let raw_body = body in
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
  (* A value binding has no function body to specialise at its uses. Keep its
     escaping row obligations with the caller until those uses fix them. *)
  if not is_function
  then (
    let iter : Nothing.t Type.Iter.t =
      { ty = (fun ~guarded:_ _ -> Ok ())
      ; presence = (fun ~guarded:_ _ -> Ok ())
      ; mode = (fun _ -> Ok ())
      ; row =
          (fun ~guarded:_ var ->
            (match var.state with
             | Unbound _ when not (List.is_empty (Type.Var.row_implicits var))
               -> Type.Var.lower_rank var ~rank:scope.rank
             | _ -> ());
            Ok ())
      }
    in
    let (Ok () : (unit, Nothing.t) Result.t) = Type.iter_ty iter ty in
    ());
  (* Its splices' entries may make its mode one not generalized. *)
  Scope.settle_pending ~bubble_to:scope ~escaping_tys:[ ty ] inner;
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
         extend_frames t scope;
         Scheme.generalize t ~rank:scope.rank tys));
  if not generalized
  then (
    Unify.lower_ty ~rank:scope.rank ty;
    decided (Var_layout.decide layouts ~rank:scope.rank ~finality:Provisional))
  else if Type.has_generic_variable ty
  then (
    Typed.Ident.map_info
      ident
      ~owner:(Program_env.owner scope.program)
      ~f:(fun info -> { info with polymorphic = true });
    Hashtbl.set
      scope.program.polymorphic_locals
      ~key:ident
      ~data:
        { Polymorphic_local.reaches =
            Suspension_plan.definition_reaches ~ident ~args body
        ; definition = body
        ; chosen
        });
  (* Its scope is what [k] checks: past it, nothing refers to it. *)
  let in_scope f =
    Exn.protect ~f ~finally:(fun () ->
      Hashtbl.remove scope.program.polymorphic_locals ident)
  in
  match
    ( k_row_implicit_fun
    , Source.Binder.binding_name binder
    , generalized
      && is_function
      && ((not (List.is_empty (Scheme.row_implicit_vars ty)))
          || (Local_uses.uses_evidence inner.uses
              && Type.has_generic_variable ty)) )
  with
  | Some k_lif, Some bname, true ->
    Local_uses.discard inner.uses;
    let lif : Scope.Local_implicit_fun.t =
      { stamp = ident.stamp
      ; name = bname
      ; level = scope.level
      ; nonrec_
      ; implicit_params = []
      ; args = raw_args
      ; annot
      ; mode_annot
      ; whole_annot = false
      ; body = raw_body
      ; loc
      ; scheme = ty
      ; def_locals = Env.snapshot scope.locals
      ; def_local_modules = scope.local_modules
      ; def_local_modules_by_path = scope.local_modules_by_path
      ; def_local_implicits = scope.local_implicits
      ; def_row_args = scope.row_args
      ; def_local_implicit_funs = scope.local_implicit_funs
      ; def_module = scope.module_
      ; def_functor_body_binding = scope.functor_body_binding
      ; def_functor_body_sites = scope.functor_body_sites
      ; def_instance_params = scope.instance_params
      }
    in
    in_scope (fun () -> k_lif lif)
  | _ ->
    let entry_opt =
      Option.map (Source.Binder.binding_name binder) ~f:(fun name ->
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
                   ~var:(Scope.mode_var scope)) ))
    in
    let in_ =
      in_scope (fun () ->
        Env.with_bindings scope.locals (Option.to_list entry_opt) ~f:(fun () ->
          k (Option.map entry_opt ~f:snd)))
    in
    (* [let v = fun x -> e] is [let v x = e]: a value referring to itself only
       within its closure is that closure's function. *)
    let args, annots, body, made =
      match args, result_annot, mode_annot, body.desc with
      | [], None, None, Fun { args = fun_args; annots; body = fun_body } ->
        Nonempty_list.to_list fun_args, annots, fun_body, body.made
      | _ -> args, annots, body, made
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
         ; yielding = false
         })
      in_.ty

(* Helper types and functions for modular implicit calls, local implicit
   functions, anonymous implicit lambdas, and inline specialisation. *)
and resolve_explicit_implicit_arg
  t
  (scope : Scope.t)
  ~(param : Type.Implicit_sig.t)
  ~(targets : (string * Type.ty) list)
  (arg_path : Syntax.Decl_path.t Located.t)
  : ( [ `Resolved of Implicit_resolve.Resolved.t
      | `Explicit_functor of Implicit_entry.t * Implicit_resolve.Obligation.t
      ]
      , Typecheck_error.t )
      Result.t
  =
  let loc = arg_path.loc in
  let check_ground_sig
    ~(arg_name : string)
    ~(arg_lm : Local_module.t)
    ~has_named_sig
    : (unit, Typecheck_error.t) Result.t
    =
    let sig_ok =
      if has_named_sig
      then true
      else (
        let expected_compiled =
          match param.sig_name with
          | Some cn -> Program_env.find_compiled_module_type scope.program cn
          | None -> Option.map param.inline_sig ~f:Package_sig.to_compiled_sig
        in
        match expected_compiled with
        | None -> true
        | Some csig ->
          Pack_check.check_local_matches_sig
            (pack_callbacks ())
            t
            scope
            ~loc
            ~name:param.param
            ~source:arg_lm
            csig)
    in
    if not sig_ok
    then
      Error
        (Typecheck_error.already_reported
           (Error_sink.Reported.assume Signature_check))
    else
      List.fold_result targets ~init:() ~f:(fun () (tname, goal_ty) ->
        match Local_module.find_type arg_lm [ tname ] with
        | None ->
          Error
            (Typecheck_error.create
               ~loc
               (Implicit_arg_mismatch
                  { param = param.param
                  ; arg = arg_name
                  ; reason = sprintf "missing type member `%s`" tname
                  }))
        | Some cn ->
          let arg_ty = local_module_type t scope arg_lm cn [] in
          Unify.unify_ty t ~ty1:arg_ty ~ty2:goal_ty
          |> Result.map_error ~f:(Typecheck_error.unification_error ~loc))
  in
  let rec uses_local (dp : Syntax.Decl_path.t) =
    match dp with
    | Path segments ->
      let local name = Option.is_some (Scope.find_local_module scope name) in
      (match segments with
       | (Name name | Apply (name, _)) :: _ when local name -> true
       | _ ->
         List.exists segments ~f:(function
           | Name _ | Struct_arg _ -> false
           | Apply (_, args) -> List.exists args ~f:uses_local))
    | Root _ | Resolved _ | Resolved_module _ -> false
  in
  let rec resolve_arg_path (dp : Syntax.Decl_path.t) ~loc
    : ( [ `Local of
          string * Local_module.t * Compiled_sig.t option * Canonical_name.Set.t
        | `Static of Module_scope.t
        | `Apply_local of Module_path.t * Implicit_resolve.Resolved.t list
        ]
        , Typecheck_error.t )
        Result.t
    =
    match dp with
    | Path segs ->
      (match List.rev segs with
       | Apply (fname, fargs) :: rev_prefix ->
         if uses_local dp
         then (
           let functor_dp =
             Syntax.Decl_path.Path
               (List.rev (Syntax.Path.Segment.Name fname :: rev_prefix))
           in
           let%bind.Result functor_path =
             match%bind.Result resolve_arg_path functor_dp ~loc with
             | `Static fmod -> Ok (Module_scope.path fmod)
             | `Local (_, { Local_module.real_scope = Some m; _ }, _, _) ->
               Ok (Module_scope.path m)
             | `Local _ | `Apply_local _ ->
               Error (Typecheck_error.create ~loc (Unbound_module functor_dp))
           in
           let%map.Result resolved_args =
             List.map fargs ~f:(fun a ->
               match%map.Result resolve_arg_path a ~loc with
               | `Local (name, (lm : Local_module.t), csig_opt, named_sigs) ->
                 let sig_ =
                   Option.value
                     csig_opt
                     ~default:
                       (Compiled_sig.Sig
                          { self = lm.path
                          ; items = []
                          ; named_sigs
                          ; direct_sigs = named_sigs
                          ; sig_origin = None
                          ; dropped = Intact
                          ; witness = None
                          })
                 in
                 Implicit_resolve.Resolved.Local { name; lm; sig_ }
               | `Static m ->
                 Implicit_resolve.Resolved.Static (Module_scope.path m)
               | `Apply_local (fp, args) ->
                 Implicit_resolve.Resolved.Apply_implicit
                   { functor_path = fp; args })
             |> Result.all
           in
           `Apply_local (functor_path, resolved_args))
         else (
           let%map.Result m, _ =
             Module_scope.find_module_ordered
               ~functor_ok:true
               scope.module_
               dp
               ~loc
           in
           `Static m)
       | _ ->
         (match Syntax.Path.names segs with
          | Some (first :: rest) ->
            (match Scope.find_local_module scope first with
             | Some lm ->
               (match Local_module.find_submodule lm rest with
                | Some sub ->
                  let csig_opt, named_sigs =
                    if List.is_empty rest
                    then (
                      match Scope.find_local_implicit_by_name scope first with
                      | Some li -> Some li.sig_, li.named_sigs
                      | None -> None, Canonical_name.Set.empty)
                    else None, Canonical_name.Set.empty
                  in
                  Ok
                    (`Local
                      (Syntax.Decl_path.to_string dp, sub, csig_opt, named_sigs))
                | None ->
                  Error (Typecheck_error.create ~loc (Unbound_module dp)))
             | None ->
               let%map.Result m, _ =
                 Module_scope.find_module_ordered
                   ~functor_ok:true
                   scope.module_
                   dp
                   ~loc
               in
               `Static m)
          | Some [] | None ->
            let%map.Result m, _ =
              Module_scope.find_module_ordered
                ~functor_ok:true
                scope.module_
                dp
                ~loc
            in
            `Static m))
    | Root _ | Resolved _ | Resolved_module _ ->
      let%map.Result m, _ =
        Module_scope.find_module_ordered ~functor_ok:true scope.module_ dp ~loc
      in
      `Static m
  in
  let%bind.Result resolved_kind = resolve_arg_path arg_path.txt ~loc in
  match resolved_kind with
  | `Local (name, (lm : Local_module.t), csig_opt, named_sigs) ->
    let has_named_sig =
      match param.sig_name with
      | Some cn -> Set.mem named_sigs cn
      | None -> false
    in
    let%map.Result () =
      check_ground_sig ~arg_name:name ~arg_lm:lm ~has_named_sig
    in
    let sig_ =
      Option.value
        csig_opt
        ~default:
          (Compiled_sig.Sig
             { self = lm.path
             ; items = []
             ; named_sigs
             ; direct_sigs = named_sigs
             ; sig_origin = None
             ; dropped = Intact
             ; witness = None
             })
    in
    `Resolved (Implicit_resolve.Resolved.Local { name; lm; sig_ })
  | `Apply_local (functor_path, args) ->
    let resolved =
      Implicit_resolve.Resolved.Apply_implicit { functor_path; args }
    in
    let arg_name = Syntax.Decl_path.to_string arg_path.txt in
    let%bind.Result arg_lm =
      Implicit_application.check
        (pack_callbacks ())
        t
        scope
        ~loc
        ~param:param.param
        ~arg_name
        resolved
    in
    let%map.Result () =
      check_ground_sig ~arg_name ~arg_lm ~has_named_sig:false
    in
    `Resolved resolved
  | `Static m ->
    let mpath = Module_scope.path m in
    let entry_opt =
      Implicit_env.find_entry t scope.program ~viewpoint:scope.module_ mpath
    in
    (match entry_opt with
     | Some entry when not (List.is_empty entry.implicit_params) ->
       let ob : Implicit_resolve.Obligation.t =
         { param_name = param.param
         ; sig_name = param.sig_name
         ; named_sigs = param.named_sigs
         ; targets
         ; loc
         }
       in
       Ok (`Explicit_functor (entry, ob))
     | _ ->
       let has_named_sig =
         match param.sig_name, entry_opt with
         | Some cn, Some e -> Implicit_entry.matches_sig e cn
         | _ -> false
       in
       let arg_lm =
         Implicit_specialize.local_module_of_static
           t
           scope.program
           ~viewpoint:scope.module_
           ~rank:scope.rank
           mpath
       in
       let%map.Result () =
         check_ground_sig
           ~arg_name:(Syntax.Decl_path.to_string arg_path.txt)
           ~arg_lm
           ~has_named_sig
       in
       `Resolved (Implicit_resolve.Resolved.Static mpath))

(* The component being checked that finishes inferring a frame [resolved] is of,
   if any: the one whose code (or code within it) has the frame. Code outside
   toplevels (an expect test's, a splice's) has its frames as they are once
   checked: [None]. *)
and unfinished_frame_owner
  (scope : Scope.t)
  (resolved : Implicit_resolve.Resolved.t)
  =
  (* Code within other code has its frames finished with that code's. *)
  let rec finishing (scc : Scc_frame.t) =
    match scc.kind with
    | Code { within = Some within } -> finishing within
    | Code { within = None } -> None
    | Toplevel _ -> Some scc
  in
  let add_frames acc scc =
    match finishing scc with
    | None -> acc
    | Some owner ->
      List.fold (Scc_frame.frame_checks scc) ~init:acc ~f:(fun acc pending ->
        Map.set
          acc
          ~key:(Frame_recursion.Pending.coroutine_id pending)
          ~data:owner)
  in
  let rec add_code acc (scc : Scc_frame.t) =
    let acc = add_frames acc scc in
    match scc.kind with
    | Code { within = Some within } -> add_code acc within
    | Code { within = None } | Toplevel _ -> acc
  in
  let unfinished =
    Stack.fold
      scope.program.checking
      ~init:(add_code Coroutine_id.Map.empty scope.scc)
      ~f:add_frames
  in
  let rec go : Implicit_resolve.Resolved.t -> Scc_frame.t option = function
    | Static _ | Local _ -> None
    | Apply_implicit { args; _ } -> List.find_map args ~f:go
    | Synthesized { plan; target_ty; _ } ->
      let own =
        match plan, Type.canonical_ty target_ty with
        | Coroutine_frame _, TCoroutine { frame; _ } ->
          (match Type.canonical_ty frame with
           | TFrame { id = Literal id; _ } -> Map.find unfinished id
           | _ -> None)
        | _ -> None
      in
      (match own with
       | Some _ -> own
       | None ->
         List.find_map (Implicit_resolve.Resolved.synth_sub_resolved plan) ~f:go)
  in
  if Map.is_empty unfinished then None else go resolved

(* An application of the implicit module [owner], of type and mode parameters
   [params]: each instantiated afresh, as what its arguments are determines. *)
and implicit_instance
  t
  (scope : Scope.t)
  owner
  (params : Type_env.Implicit_param.t list)
  : Type_env.Implicit_instance.t
  =
  let args =
    Local_module.fresh_type_args
      t
      ~type_env:scope.program.type_env
      ~modes:scope.program.modes
      ~rank:scope.rank
      (List.map params ~f:(function
        | Type_env.Implicit_param.Ty (_, _, ty) -> Type.ATy ty
        | Mode (_, mv) -> AMode (Mode_arg.Var mv)))
  in
  List.fold2_exn
    params
    args
    ~init:
      { Type_env.Implicit_instance.owner
      ; tys = Canonical_name.Map.empty
      ; modes = Int.Map.empty
      }
    ~f:(fun acc param arg ->
      match param, arg with
      | Ty (_, cn, _), ATy ty ->
        { acc with tys = Map.set acc.tys ~key:cn ~data:ty }
      | Mode (_, mv), AMode (Var fresh) ->
        { acc with modes = Map.set acc.modes ~key:(Mode.Var.id mv) ~data:fresh }
      | (Ty _ | Mode _), _ ->
        raise_s [%message "implicit_instance: an argument of another kind"])

(* An implicit functor with type parameters, or applied to a module with them:
   each use instantiates them afresh, so the application is not one static
   instance. *)
and applies_type_parameterised
  t
  (scope : Scope.t)
  (resolved : Implicit_resolve.Resolved.t)
  =
  let has_type_params path =
    match
      Implicit_env.find_entry t scope.program ~viewpoint:scope.module_ path
    with
    | Some entry -> not (List.is_empty entry.type_params)
    | None -> false
  in
  match resolved with
  | Apply_implicit { functor_path; args } ->
    has_type_params functor_path
    || List.exists args ~f:(fun (arg : Implicit_resolve.Resolved.t) ->
      match arg with
      | Static path -> has_type_params path
      | Apply_implicit _ -> applies_type_parameterised t scope arg
      | Local _ | Synthesized _ -> false)
  | Static _ | Local _ | Synthesized _ -> false

(* The function of the instance of a sealed frame ([Sealed_frame] plan [synth])
   for [kind]: its [Frame_template] applied to the instances of what it is over,
   specialised inline for local ones. *)
and sealed_frame_instance t (scope : Scope.t) ~loc synth kind =
  let defer = defer_instance t scope.program ~viewpoint:scope.module_ ~loc in
  let args = Implicit_synth.frame_template_args synth in
  let fn_ty =
    match kind with
    | `Free -> Implicit_synth.free_ty synth.target_ty
    | `Copy -> Implicit_synth.copy_ty synth.target_ty
  in
  let template =
    match synth.plan with
    | Sealed_frame { frame; _ } ->
      Implicit_synth.frame_template
        scope.program
        ~viewpoint:scope.module_
        ~loc
        ~arity:(List.length args)
        frame
        kind
    | _ -> raise_s [%message "sealed_frame_instance: not a sealed frame"]
  in
  match template with
  | `Failed (_ : Error_sink.Reported.t) -> expr_node ~loc (Error []) fn_ty
  | `Interface declared ->
    (match toplevel_entry t scope declared ~loc with
     | Ok (_ : Env.Entry.t) ->
       expr_node ~loc (Var (Bound (Toplevel declared.ident), [])) fn_ty
     | Error error -> expr_fail scope ~loc error)
  | (`Not_ready | `Template _)
    when not (List.exists args ~f:Implicit_resolve.Resolved.contains_local) ->
    Implicit_synth.frame_instance
      scope.program
      ~viewpoint:scope.module_
      ~loc
      ~specialize:(fun program ~viewpoint ~loc ~template args ->
        Implicit_specialize.specialize_toplevel_static
          program
          ~viewpoint
          ~loc
          ~template
          args)
      ~resolve_toplevel:(fun callee ->
        ignore
          (toplevel_entry t scope callee ~loc
           : (Env.Entry.t, Typecheck_error.t) Result.t);
        callee.ident)
      ~defer
      synth
      kind
  | `Not_ready | `Template (_, false) ->
    (* In the recursive component that defines it, whose values its seal is
       matched against once inferred. *)
    defer ~fn_ty (fun () -> sealed_frame_instance t scope ~loc synth kind)
  | `Template (template, true) ->
    (* Of the implementation's frame ([$frame<N>]), which the sealed frame is by
       its seal: at the sealed frame's type, as its static use is
       ([Implicit_synth.frame_instance]). *)
    let spec =
      specialize_inline_expr
        t
        scope
        ~at:(Mode_rules.Expected.fresh (Scope.modes scope))
        ~loc
        ~memo_id:(Some (Typed.Toplevel_ident.stamp template.ident))
        ~name:(Typed.Toplevel_ident.name template.ident).name
        ~nonrec_:false
        ~def_module:template.module_
        ~def_locals:(Env.create ())
        ~def_local_modules:String.Map.empty
        ~def_local_modules_by_path:Module_path.Map.empty
        ~def_local_implicits:[]
        ~def_row_args:Int.Map.empty
        ~def_local_implicit_funs:String.Map.empty
        ~def_instance_params:[]
        ~functor_body_binding:""
        ~functor_body_sites:None
        ~implicit_choices:None
        ~implicit_params:template.implicit_params
        ~args:(List.map (Toplevel_binding.args template) ~f:Source.Expr.binding)
        ~annot:template.annot
        ~mode_annot:template.mode
        ~whole_annot:template.whole_annot
        ~body:(Source.Expr.Syntax template.expr)
        ~resolved_args:args
    in
    { spec with ty = fn_ty }

and materialize_resolved_as_local
  ?(self_entries = Int.Table.create ())
  ?(self_mods = Int.Table.create ())
  t
  (scope : Scope.t)
  ~at
  ~loc
  (resolved : Implicit_resolve.Resolved.t)
  ~(k :
      Scope.t
      -> Local_module.t
      -> Implicit_resolve.Local_implicit.source
      -> Typed.Expr.t)
  : Typed.Expr.t
  =
  match resolved with
  | Local { name; lm; sig_ = _ } ->
    let lm =
      match lm.real_scope with
      | Some mod_scope ->
        Implicit_specialize.local_module_of_static
          t
          scope.program
          ~viewpoint:scope.module_
          ~rank:scope.rank
          (Module_scope.path mod_scope)
      | None -> { lm with viewpoint = Some scope.module_ }
    in
    k scope lm (Local_struct { name; lm })
  | Static path ->
    let lm =
      Implicit_specialize.local_module_of_static
        t
        scope.program
        ~viewpoint:scope.module_
        ~rank:scope.rank
        path
    in
    let source : Implicit_resolve.Local_implicit.source =
      match Module_scope.find_module_at_path scope.module_ path with
      | Some _ -> Static_alias { name = Module_path.to_string path; path }
      | None -> Local_struct { name = Module_path.to_string path; lm }
    in
    k scope lm source
  | Apply_implicit { functor_path; args } ->
    if (not (Implicit_resolve.Resolved.contains_local resolved))
       && (not (applies_type_parameterised t scope resolved))
       && Hashtbl.is_empty self_entries
    then (
      match
        Implicit_specialize.materialize_static_module
          scope.program
          ~viewpoint:scope.module_
          ~loc
          resolved
      with
      | Error err -> expr_fail scope ~loc err
      | Ok (inst_path, _) ->
        let lm =
          Implicit_specialize.local_module_of_static
            t
            scope.program
            ~viewpoint:scope.module_
            ~rank:scope.rank
            inst_path
        in
        k
          scope
          lm
          (Static_alias
             { name = Module_path.to_string inst_path; path = inst_path }))
    else (
      let rec mat_args cur_scope acc = function
        | [] ->
          let arg_infos = List.rev acc in
          Program_env.import_module scope.program functor_path;
          (match
             Module_scope.find_module_at_path scope.module_ functor_path
           with
           | None ->
             expr_fail
               cur_scope
               ~loc
               (Typecheck_error.create
                  ~loc
                  (Unbound_module
                     (Syntax.Decl_path.Resolved_module functor_path)))
           | Some functor_scope ->
             let functor_scope = Module_scope.follow_aliases functor_scope in
             Program_env.import_module
               scope.program
               (Module_scope.path functor_scope);
             (match Module_scope.implicit_module_info functor_scope with
              | Some
                  { type_params
                  ; implicit_params
                  ; rhs = Some (Implicit_struct body_items)
                  ; decl_scope
                  ; _
                  } ->
                let f_module =
                  Module_scope.with_viewer_of
                    ~viewer:cur_scope.module_
                    decl_scope
                in
                let implicit_instance =
                  if List.is_empty type_params
                  then None
                  else
                    Some
                      (implicit_instance
                         t
                         cur_scope
                         (Module_scope.path functor_scope)
                         (Compiled_sig_elab.ensure_implicit_type_params
                            cur_scope.program
                            functor_scope))
                in
                let f_scope =
                  bind_specialised_implicits_into_scope
                    t
                    { cur_scope with
                      module_ = f_module
                    ; implicit_instance
                    ; annotation_vars =
                        Type_env.Annotation_vars.create
                          ?implicit_instance
                          cur_scope.program.type_env
                          ~module_:f_module
                          ~rank:cur_scope.rank
                    ; locals = Env.create ()
                    ; local_modules = String.Map.empty
                    ; local_implicits = []
                    ; row_args = Int.Map.empty
                    ; local_implicit_funs = String.Map.empty
                    }
                    implicit_params
                    arg_infos
                in
                let fname =
                  Module_path.to_string_hum ~kind:`Module functor_path
                in
                Pack_check.check_local_struct
                  (pack_callbacks ())
                  t
                  f_scope
                  ~at
                  ~name:fname
                  body_items
                  ~k:(fun after_scope result_lm ->
                    k
                      { cur_scope with uses = after_scope.uses }
                      result_lm
                      (Local_struct { name = fname; lm = result_lm }))
              | _ ->
                expr_fail
                  cur_scope
                  ~loc
                  (Typecheck_error.create
                     ~loc
                     (Local_module_unsupported
                        "Non-struct implicit functor applied to local module"))))
        | arg :: rest ->
          materialize_resolved_as_local
            ~self_entries
            ~self_mods
            t
            cur_scope
            ~at
            ~loc
            arg
            ~k:(fun next_scope lm src ->
              mat_args next_scope ((lm, src) :: acc) rest)
      in
      mat_args scope [] args)
  | Synthesized { plan = Recursive_self id; _ } ->
    (match Hashtbl.find self_mods id with
     | Some lm ->
       k scope lm (Local_struct { name = Module_path.to_string lm.path; lm })
     | None ->
       raise_s
         [%message
           "materialize_resolved_as_local: unbound Recursive_self" (id : int)])
  | Synthesized synth ->
    let is_copy =
      match synth.kind with
      | Copy -> true
      | Free -> false
    in
    if (not (Implicit_resolve.Resolved.contains_local resolved))
       && (not (Implicit_resolve.Resolved.contains_open_row resolved))
       && Option.is_none (unfinished_frame_owner scope resolved)
       && Hashtbl.is_empty self_entries
    then (
      match
        Implicit_specialize.materialize_static_module
          scope.program
          ~viewpoint:scope.module_
          ~loc
          resolved
      with
      | Error err -> expr_fail scope ~loc err
      | Ok (inst_path, _) ->
        let lm =
          Implicit_specialize.local_module_of_static
            t
            scope.program
            ~viewpoint:scope.module_
            ~rank:scope.rank
            inst_path
        in
        k
          scope
          lm
          (Static_alias
             { name = Module_path.to_string inst_path; path = inst_path }))
    else (
      let local_id = Program_env.fresh_synth_id scope.program in
      let mname = sprintf "$local_synth_%d" local_id in
      let lpath =
        Module_path.local ~id:local_id ~name:mname ~rank:scope.rank []
      in
      let t_cn = Canonical_name.create lpath "t" in
      Type_env.declare_local_type
        scope.program.type_env
        scope.module_
        t_cn
        { Signature.Type_decl.name = "t"
        ; params = []
        ; kind = Alias synth.target_ty
        };
      let free_t = Implicit_synth.free_ty synth.target_ty in
      let copy_t = Implicit_synth.copy_ty synth.target_ty in
      let mk_val_binding (cur_scope : Scope.t) ~mode name ty =
        let ident =
          Program_env.bind
            cur_scope.program
            (Source.Binder.Name (Located.create ~loc name))
            ty
            ~level:cur_scope.level
        in
        let entry =
          Scope.entry cur_scope ~defining:false ~ident ~scheme:ty ~mode
        in
        ( ident
        , entry
        , Local_module.Value_binding.Local
            { entry; mut_ = false; sealed_modality = None } )
      in
      if Implicit_resolve.Resolved.contains_open_row resolved
      then (
        let mk_placeholder name ty =
          let mode =
            Binding.of_mode
              (Mode.Var.create scope.program.modes ~rank:scope.rank)
          in
          let _, _, vb = mk_val_binding scope ~mode name ty in
          vb
        in
        let free_vb = mk_placeholder "free" free_t in
        let values = String.Map.singleton "free" free_vb in
        let values =
          if is_copy
          then Map.set values ~key:"copy" ~data:(mk_placeholder "copy" copy_t)
          else values
        in
        let lm =
          { (Local_module.empty ~path:lpath ~local_id ()) with
            types = String.Map.singleton "t" t_cn
          ; values
          }
        in
        k scope lm (Local_struct { name = mname; lm }))
      else (
        let all_subs =
          Implicit_resolve.Resolved.synth_sub_resolved synth.plan
          |> List.filter ~f:(function
            | Implicit_resolve.Resolved.Synthesized
                { plan = Recursive_self _; _ } -> false
            | _ -> true)
        in
        let rec_subs, non_rec_subs =
          List.partition_tf all_subs ~f:Implicit_synth.has_rec
        in
        let struct_id_opt =
          match synth.plan with
          | Record { struct_id; _ } | Variant { struct_id; _ } -> Some struct_id
          | _ -> None
        in
        materialize_all_resolved
          ~self_entries
          ~self_mods
          t
          scope
          ~at
          ~loc
          non_rec_subs
          ~k:(fun (next_scope : Scope.t) non_rec_infos ->
            let base_sub_map = Implicit_resolve.Resolved.Key.Table.create () in
            List.iter2_exn non_rec_subs non_rec_infos ~f:(fun r (lm, _) ->
              Hashtbl.set
                base_sub_map
                ~key:(Implicit_resolve.Resolved.key r)
                ~data:lm);
            let mk_arg_ident (cur_scope : Scope.t) fn_kind =
              let arg_mode =
                match fn_kind with
                | `Free -> { Arrow_modes.default_const with locality = Local }
                | `Copy -> Arrow_modes.default_const
              in
              let arg_mode_var =
                match
                  Mode.Var.of_const
                    cur_scope.program.modes
                    ~rank:cur_scope.rank
                    arg_mode
                with
                | Ok v -> v
                | Error err ->
                  raise_s [%message "synth arg mode" (err : Mode.Error.t)]
              in
              Typed.Ident.fresh
                ~owner:cur_scope.program.owner
                ~info:
                  { ty = synth.target_ty
                  ; level = cur_scope.level
                  ; mode = Some arg_mode_var
                  ; polymorphic = false
                  }
                cur_scope.program.stamps
                "$x"
            in
            let mk_res_mode (cur_scope : Scope.t) =
              match
                Mode.Var.of_const
                  cur_scope.program.modes
                  ~rank:cur_scope.rank
                  Arrow_modes.default_const
              with
              | Ok v -> v
              | Error err ->
                raise_s [%message "synth res mode" (err : Mode.Error.t)]
            in
            let build_synth_closure
              ?self_bind
              (cur_scope : Scope.t)
              ~sub_map
              ~fn_self_entries
              ~fn_kind
              ~at:fn_at
              =
              let modes = Scope.modes cur_scope in
              let res_ty =
                match fn_kind with
                | `Free -> Type.unit
                | `Copy -> synth.target_ty
              in
              let res_mode = mk_res_mode cur_scope in
              let arg_ident = mk_arg_ident cur_scope fn_kind in
              let (body, closure), made =
                Mode_rules.Alloc.closure modes fn_at ~loc (fun closure ->
                  let body_scope = Scope.enter_closure t cur_scope closure in
                  let body_modes = Scope.modes body_scope in
                  let body_self_entries =
                    match self_bind with
                    | None -> fn_self_entries
                    | Some (sid, make_self) ->
                      let entries = Hashtbl.copy fn_self_entries in
                      Hashtbl.set entries ~key:sid ~data:(make_self closure);
                      entries
                  in
                  let body =
                    Mode_rules.Function.body
                      body_modes
                      ~res_mode
                      ~ty:res_ty
                      (fun _body_at ->
                         let lookup_self : Implicit_synth.self_val_lookup =
                           fun id _r_ty sub_kind ->
                           match Hashtbl.find body_self_entries id with
                           | Some (free_entry, copy_entry_opt) ->
                             let vname, entry =
                               match sub_kind with
                               | `Free -> "free", free_entry
                               | `Copy ->
                                 "copy", Option.value_exn copy_entry_opt
                             in
                             let use_at =
                               Mode_rules.Expected.fresh body_modes
                             in
                             (match
                                Uses.resolution_type
                                  t
                                  body_scope
                                  ~at:use_at
                                  ~name:vname
                                  ~loc
                                  (Resolution.of_entry
                                     body_scope
                                     ~name:(Local vname)
                                     (Some entry))
                              with
                              | Ok (ty, var_ref) -> var_ref, ty
                              | Error err ->
                                ignore
                                  (Scope.report body_scope err
                                   : Error_sink.Reported.t);
                                Typed.Var_ref.Bound entry.binder, Type.error)
                           | None ->
                             raise_s
                               [%message
                                 "materialize_resolved_as_local: missing \
                                  Recursive_self entry"
                                   (id : int)]
                         in
                         let lookup_sub : Implicit_synth.sub_val_lookup =
                           fun r sub_kind ~arg_ty:_ ->
                           let sub_lm =
                             Hashtbl.find_exn
                               sub_map
                               (Implicit_resolve.Resolved.key r)
                           in
                           let vname =
                             match sub_kind with
                             | `Free -> "free"
                             | `Copy -> "copy"
                           in
                           let use_at = Mode_rules.Expected.fresh body_modes in
                           match
                             Local_module.find_value
                               body_scope.program
                               sub_lm
                               [ vname ]
                           with
                           | Some (Local { entry; _ }) ->
                             (match
                                Uses.resolution_type
                                  t
                                  body_scope
                                  ~at:use_at
                                  ~name:vname
                                  ~loc
                                  (Resolution.of_entry
                                     body_scope
                                     ~name:(Local vname)
                                     (Some entry))
                              with
                              | Ok (ty, var_ref) -> var_ref, ty
                              | Error err ->
                                ignore
                                  (Scope.report body_scope err
                                   : Error_sink.Reported.t);
                                Typed.Var_ref.Bound entry.binder, Type.error)
                           | Some (Toplevel { toplevel; seals; _ }) ->
                             (match
                                seen_toplevel_entry
                                  t
                                  body_scope
                                  toplevel
                                  ~seals
                                  ~loc
                              with
                              | Ok entry ->
                                (match
                                   Uses.resolution_type
                                     t
                                     body_scope
                                     ~at:use_at
                                     ~name:vname
                                     ~loc
                                     (Resolution.of_entry
                                        body_scope
                                        ~name:
                                          (Toplevel
                                             (Typed.Toplevel_ident.name
                                                toplevel.ident))
                                        (Some entry))
                                 with
                                 | Ok (ty, var_ref) -> var_ref, ty
                                 | Error err ->
                                   ignore
                                     (Scope.report body_scope err
                                      : Error_sink.Reported.t);
                                   ( Typed.Var_ref.Bound
                                       (Toplevel toplevel.ident)
                                   , Type.error ))
                              | Error err ->
                                ignore
                                  (Scope.report body_scope err
                                   : Error_sink.Reported.t);
                                ( Typed.Var_ref.Bound (Toplevel toplevel.ident)
                                , Type.error ))
                           | _ ->
                             raise_s
                               [%message
                                 "materialize_resolved_as_local: missing sub \
                                  value"
                                   (vname : string)]
                         in
                         Implicit_synth.build_body
                           body_scope.program
                           ~loc
                           ~level:body_scope.level
                           ~lookup_self
                           ~lookup_sub
                           ~frame_instance:
                             (sealed_frame_instance t body_scope ~loc)
                           ~kind:fn_kind
                           ~arg_ident
                           synth)
                  in
                  body, closure)
              in
              arg_ident, body, closure, made
            in
            let modes = Scope.modes next_scope in
            if List.is_empty rec_subs
            then (
              let free_ident =
                Program_env.bind
                  next_scope.program
                  (Source.Binder.Name (Located.create ~loc "free"))
                  free_t
                  ~level:next_scope.level
              in
              let copy_ident_opt =
                if is_copy
                then
                  Some
                    (Program_env.bind
                       next_scope.program
                       (Source.Binder.Name (Located.create ~loc "copy"))
                       copy_t
                       ~level:next_scope.level)
                else None
              in
              let build_direct fn_kind name fn_ident ~make_self =
                let self_bind =
                  Option.map struct_id_opt ~f:(fun sid -> sid, make_self)
                in
                let (arg_ident, body, closure, made), _ =
                  Mode_rules.evaluate
                    modes
                    at
                    ~loc
                    ~why:(sprintf "synthesized %s is bound" name)
                    (fun fn_at ->
                       build_synth_closure
                         ?self_bind
                         next_scope
                         ~sub_map:base_sub_map
                         ~fn_self_entries:self_entries
                         ~fn_kind
                         ~at:fn_at)
                in
                let entry =
                  Scope.entry
                    next_scope
                    ~defining:false
                    ~ident:fn_ident
                    ~scheme:
                      (match fn_kind with
                       | `Free -> free_t
                       | `Copy -> copy_t)
                    ~mode:(Mode_rules.Binding.closure closure)
                in
                let vb =
                  Local_module.Value_binding.Local
                    { entry; mut_ = false; sealed_modality = None }
                in
                entry, vb, arg_ident, body, made
              in
              let free_entry, free_vb, free_arg, free_body, free_made =
                build_direct `Free "free" free_ident ~make_self:(fun closure ->
                  ( Scope.entry
                      next_scope
                      ~defining:true
                      ~ident:free_ident
                      ~scheme:free_t
                      ~mode:(Mode_rules.Binding.closure closure)
                  , None ))
              in
              let copy_built =
                Option.map copy_ident_opt ~f:(fun copy_ident ->
                  ( copy_ident
                  , build_direct
                      `Copy
                      "copy"
                      copy_ident
                      ~make_self:(fun closure ->
                        ( free_entry
                        , Some
                            (Scope.entry
                               next_scope
                               ~defining:true
                               ~ident:copy_ident
                               ~scheme:copy_t
                               ~mode:(Mode_rules.Binding.closure closure)) )) ))
              in
              let values = String.Map.singleton "free" free_vb in
              let values =
                match copy_built with
                | Some (_, (_, copy_vb, _, _, _)) ->
                  Map.set values ~key:"copy" ~data:copy_vb
                | None -> values
              in
              let lm =
                { (Local_module.empty ~path:lpath ~local_id ()) with
                  types = String.Map.singleton "t" t_cn
                ; values
                }
              in
              let in_expr =
                k next_scope lm (Local_struct { name = mname; lm })
              in
              let with_copy =
                match copy_built with
                | Some (copy_ident, (_, _, copy_arg, copy_body, copy_made)) ->
                  expr_node
                    ~loc
                    ~made:{ Typed.Expr.Made.none with made = copy_made }
                    (Let
                       { ident = copy_ident
                       ; args = [ copy_arg ]
                       ; annots = [ copy_arg, { ty = None; mode = None } ]
                       ; result_annot = None
                       ; mode = None
                       ; generalized = false
                       ; yielding = false
                       ; body = copy_body
                       ; in_ = in_expr
                       })
                    in_expr.ty
                | None -> in_expr
              in
              expr_node
                ~loc
                ~made:{ Typed.Expr.Made.none with made = free_made }
                (Let
                   { ident = free_ident
                   ; args = [ free_arg ]
                   ; annots = [ free_arg, { ty = None; mode = None } ]
                   ; result_annot = None
                   ; mode = None
                   ; generalized = false
                   ; yielding = false
                   ; body = free_body
                   ; in_ = with_copy
                   })
                with_copy.ty)
            else (
              (* Cyclic local synthesis with recursive implicit functors in
                 [rec_subs]: tie the knot once through mutable function slots
                 and immutable dispatch wrappers so [rec_subs] module
                 initialisers execute once and both [free] and [copy] always
                 reach the real implementations. *)
              let mk_mut_slot name fn_kind fn_ty =
                let init_arg = mk_arg_ident next_scope fn_kind in
                let init_body =
                  match fn_kind with
                  | `Free -> expr_node ~loc (Lit Unit) Type.unit
                  | `Copy ->
                    expr_node
                      ~loc
                      (Var (Bound (Local init_arg), []))
                      synth.target_ty
                in
                let (init_expr, slot_ident), init_mode =
                  Mode_rules.evaluate
                    modes
                    at
                    ~loc
                    ~why:(sprintf "%s is bound" name)
                    (fun slot_at ->
                       let (), made =
                         Mode_rules.Alloc.closure
                           modes
                           slot_at
                           ~loc
                           (fun _closure -> ())
                       in
                       let init_expr =
                         expr_node
                           ~loc
                           ~made:{ Typed.Expr.Made.none with made }
                           (Fun
                              { args = Nonempty_list.singleton init_arg
                              ; annots =
                                  [ init_arg, { ty = None; mode = None } ]
                              ; body = init_body
                              })
                           fn_ty
                       in
                       let slot_ident =
                         Program_env.bind
                           next_scope.program
                           (Source.Binder.Name (Located.create ~loc name))
                           fn_ty
                           ~level:next_scope.level
                       in
                       init_expr, slot_ident)
                in
                Hash_set.add next_scope.program.mutable_idents slot_ident;
                let slot_mode, slot_held =
                  Mode_rules.Binding.mutable_
                    ~ty:fn_ty
                    modes
                    ~value:init_mode
                    None
                    ~var:(Scope.mode_var next_scope)
                    ~name
                    ~loc
                in
                let slot_made =
                  Mode_rules.Alloc.cell modes ~loc (slot_mode :> Mode.Var.t)
                in
                let slot_entry =
                  Scope.entry
                    next_scope
                    ~defining:false
                    ~ident:slot_ident
                    ~scheme:fn_ty
                    ~mode:slot_mode
                    ~held:slot_held
                in
                slot_ident, slot_entry, init_expr, slot_made
              in
              let mk_dispatch_fn name fn_kind fn_ty slot_ident slot_entry =
                let arg_ident = mk_arg_ident next_scope fn_kind in
                let res_ty =
                  match fn_kind with
                  | `Free -> Type.unit
                  | `Copy -> synth.target_ty
                in
                let res_mode = mk_res_mode next_scope in
                let (body, closure, made), _ =
                  Mode_rules.evaluate
                    modes
                    at
                    ~loc
                    ~why:(sprintf "synthesized %s is bound" name)
                    (fun fn_at ->
                       let (body, closure), made =
                         Mode_rules.Alloc.closure
                           modes
                           fn_at
                           ~loc
                           (fun closure ->
                              let body_scope =
                                Scope.enter_closure t next_scope closure
                              in
                              let body_modes = Scope.modes body_scope in
                              let body =
                                Mode_rules.Function.body
                                  body_modes
                                  ~res_mode
                                  ~ty:res_ty
                                  (fun _body_at ->
                                     let slot_name =
                                       Typed.Ident.to_string slot_ident
                                     in
                                     let slot_ref, slot_ty =
                                       match
                                         Uses.resolution_type
                                           t
                                           body_scope
                                           ~at:
                                             (Mode_rules.Expected.fresh
                                                body_modes)
                                           ~name:slot_name
                                           ~loc
                                           (Resolution.of_entry
                                              body_scope
                                              ~name:(Local slot_name)
                                              (Some slot_entry))
                                       with
                                       | Ok (ty, var_ref) -> var_ref, ty
                                       | Error err ->
                                         ignore
                                           (Scope.report body_scope err
                                            : Error_sink.Reported.t);
                                         ( Typed.Var_ref.Bound (Local slot_ident)
                                         , fn_ty )
                                     in
                                     expr_node
                                       ~loc
                                       (App
                                          ( expr_node
                                              ~loc
                                              (Var (slot_ref, []))
                                              slot_ty
                                          , expr_node
                                              ~loc
                                              (Var (Bound (Local arg_ident), []))
                                              synth.target_ty ))
                                       res_ty)
                              in
                              body, closure)
                       in
                       body, closure, made)
                in
                let ident, entry, vb =
                  mk_val_binding
                    next_scope
                    ~mode:(Mode_rules.Binding.closure closure)
                    name
                    fn_ty
                in
                ident, entry, vb, arg_ident, body, made
              in
              let ( free_slot_ident
                  , free_slot_entry
                  , free_slot_init
                  , free_slot_made )
                =
                mk_mut_slot "$free_slot" `Free free_t
              in
              let copy_slot_opt =
                if is_copy
                then Some (mk_mut_slot "$copy_slot" `Copy copy_t)
                else None
              in
              let ( free_ident
                  , free_entry
                  , free_vb
                  , free_arg
                  , free_dispatch_body
                  , free_made )
                =
                mk_dispatch_fn
                  "free"
                  `Free
                  free_t
                  free_slot_ident
                  free_slot_entry
              in
              let copy_dispatch_opt =
                Option.map
                  copy_slot_opt
                  ~f:(fun (copy_slot_ident, copy_slot_entry, _, _) ->
                    mk_dispatch_fn
                      "copy"
                      `Copy
                      copy_t
                      copy_slot_ident
                      copy_slot_entry)
              in
              let values = String.Map.singleton "free" free_vb in
              let values =
                match copy_dispatch_opt with
                | Some (_, _, copy_vb, _, _, _) ->
                  Map.set values ~key:"copy" ~data:copy_vb
                | None -> values
              in
              let lm =
                { (Local_module.empty ~path:lpath ~local_id ()) with
                  types = String.Map.singleton "t" t_cn
                ; values
                }
              in
              let fn_self_entries = Hashtbl.copy self_entries in
              let fn_self_mods = Hashtbl.copy self_mods in
              Option.iter struct_id_opt ~f:(fun sid ->
                let copy_entry_opt =
                  Option.map copy_dispatch_opt ~f:(fun (_, entry, _, _, _, _) ->
                    entry)
                in
                Hashtbl.set
                  fn_self_entries
                  ~key:sid
                  ~data:(free_entry, copy_entry_opt);
                Hashtbl.set fn_self_mods ~key:sid ~data:lm);
              let inner_after_wrappers =
                materialize_all_resolved
                  ~self_entries:fn_self_entries
                  ~self_mods:fn_self_mods
                  t
                  next_scope
                  ~at
                  ~loc
                  rec_subs
                  ~k:(fun after_rec_scope rec_infos ->
                    let sub_map = Hashtbl.copy base_sub_map in
                    List.iter2_exn rec_subs rec_infos ~f:(fun r (sub_lm, _) ->
                      Hashtbl.set
                        sub_map
                        ~key:(Implicit_resolve.Resolved.key r)
                        ~data:sub_lm);
                    let mk_assign_impl
                      fn_kind
                      fn_ty
                      slot_ident
                      (slot_entry : Env.Entry.t)
                      =
                      let impl_expr =
                        Mode_rules.assign
                          (Scope.modes after_rec_scope)
                          at
                          ~held:slot_entry.held
                          ~crossed:
                            (Env.Entry.crossed
                               slot_entry
                               ~locks:after_rec_scope.locks)
                          ~ty:fn_ty
                          ~name:(Typed.Ident.to_string slot_ident)
                          ~loc
                          (fun assign_at ->
                             let arg_ident, body, _closure, made =
                               build_synth_closure
                                 after_rec_scope
                                 ~sub_map
                                 ~fn_self_entries
                                 ~fn_kind
                                 ~at:assign_at
                             in
                             expr_node
                               ~loc
                               ~made:{ Typed.Expr.Made.none with made }
                               (Fun
                                  { args = Nonempty_list.singleton arg_ident
                                  ; annots =
                                      [ arg_ident, { ty = None; mode = None } ]
                                  ; body
                                  })
                               fn_ty)
                      in
                      expr_node
                        ~loc
                        (Assign (Bound (Local slot_ident), [], impl_expr))
                        Type.unit
                    in
                    let assign_free =
                      mk_assign_impl
                        `Free
                        free_t
                        free_slot_ident
                        free_slot_entry
                    in
                    let assign_copy_opt =
                      Option.map
                        copy_slot_opt
                        ~f:(fun (copy_slot_ident, copy_slot_entry, _, _) ->
                          mk_assign_impl
                            `Copy
                            copy_t
                            copy_slot_ident
                            copy_slot_entry)
                    in
                    let in_expr =
                      k after_rec_scope lm (Local_struct { name = mname; lm })
                    in
                    let with_copy_assign =
                      match assign_copy_opt with
                      | Some assign_copy ->
                        expr_node ~loc (Seq (assign_copy, in_expr)) in_expr.ty
                      | None -> in_expr
                    in
                    expr_node
                      ~loc
                      (Seq (assign_free, with_copy_assign))
                      with_copy_assign.ty)
              in
              let with_copy_dispatch =
                match copy_dispatch_opt with
                | Some (copy_ident, _, _, copy_arg, copy_body, copy_made) ->
                  expr_node
                    ~loc
                    ~made:{ Typed.Expr.Made.none with made = copy_made }
                    (Let
                       { ident = copy_ident
                       ; args = [ copy_arg ]
                       ; annots = [ copy_arg, { ty = None; mode = None } ]
                       ; result_annot = None
                       ; mode = None
                       ; generalized = false
                       ; yielding = false
                       ; body = copy_body
                       ; in_ = inner_after_wrappers
                       })
                    inner_after_wrappers.ty
                | None -> inner_after_wrappers
              in
              let with_free_dispatch =
                expr_node
                  ~loc
                  ~made:{ Typed.Expr.Made.none with made = free_made }
                  (Let
                     { ident = free_ident
                     ; args = [ free_arg ]
                     ; annots = [ free_arg, { ty = None; mode = None } ]
                     ; result_annot = None
                     ; mode = None
                     ; generalized = false
                     ; yielding = false
                     ; body = free_dispatch_body
                     ; in_ = with_copy_dispatch
                     })
                  with_copy_dispatch.ty
              in
              let with_copy_slot =
                match copy_slot_opt with
                | Some (copy_slot_ident, _, copy_slot_init, copy_slot_made) ->
                  expr_node
                    ~loc
                    ~made:{ Typed.Expr.Made.none with made = copy_slot_made }
                    (Let_mut
                       { ident = copy_slot_ident
                       ; annot = None
                       ; mode = None
                       ; body = copy_slot_init
                       ; in_ = with_free_dispatch
                       })
                    with_free_dispatch.ty
                | None -> with_free_dispatch
              in
              expr_node
                ~loc
                ~made:{ Typed.Expr.Made.none with made = free_slot_made }
                (Let_mut
                   { ident = free_slot_ident
                   ; annot = None
                   ; mode = None
                   ; body = free_slot_init
                   ; in_ = with_copy_slot
                   })
                with_copy_slot.ty))))

and materialize_all_resolved
  ?(self_entries = Int.Table.create ())
  ?(self_mods = Int.Table.create ())
  t
  (scope : Scope.t)
  ~at
  ~loc
  (resolved_args : Implicit_resolve.Resolved.t list)
  ~(k :
      Scope.t
      -> (Local_module.t * Implicit_resolve.Local_implicit.source) list
      -> Typed.Expr.t)
  : Typed.Expr.t
  =
  let rec go cur_scope acc = function
    | [] -> k cur_scope (List.rev acc)
    | r :: rest ->
      materialize_resolved_as_local
        ~self_entries
        ~self_mods
        t
        cur_scope
        ~at
        ~loc
        r
        ~k:(fun next_scope lm src -> go next_scope ((lm, src) :: acc) rest)
  in
  go scope [] resolved_args

and specialize_inline_expr
  ?(bind_applications = fun _ -> ())
  ?(row_keys = [])
  ?bound_row_scheme
  t
  (caller_scope : Scope.t)
  ~at
  ~loc
  ~(memo_id : int option)
  ~(name : string)
  ~(nonrec_ : bool)
  ~(def_module : Module_scope.t)
  ~(def_locals : Env.t)
  ~(def_local_modules : Local_module.t String.Map.t)
  ~(def_local_modules_by_path : Local_module.t Module_path.Map.t)
  ~(def_local_implicits : Implicit_resolve.Local_implicit.t list list)
  ~(def_row_args : (Canonical_name.t * Implicit_resolve.Resolved.t) Int.Map.t)
  ~(def_local_implicit_funs : Scope.Local_implicit_fun.t String.Map.t)
  ~(def_instance_params : Instance_param.t list)
  ~(functor_body_binding : string)
  ~(functor_body_sites : (Syntax.Expr.t -> int list option) option)
  ~(implicit_choices : Scope.Implicit_choices.t option)
  ~(implicit_params : Syntax.Implicit_param.t list)
  ~(args : (Source.Binder.t * Syntax.Annot.t) list)
  ~(annot : Syntax.Type_expr.t option)
  ~(mode_annot : Syntax.Mode_expr.t option)
  ~(whole_annot : bool)
  ~(body : Source.Expr.t)
  ~(resolved_args : Implicit_resolve.Resolved.t list)
  : Typed.Expr.t
  =
  let exact_key =
    Option.map memo_id ~f:(fun id ->
      { Scope.Local_spec_key.id
      ; args =
          List.map resolved_args ~f:(fun r ->
            `Exact (Implicit_resolve.Resolved.key r))
      ; row_keys
      ; row_args =
          (match bound_row_scheme with
           | None -> []
           | Some (scheme : _ Row_argument.t) ->
             Row_argument.canonical_fields scheme.fields
             |> List.map ~f:(fun field ->
               ( field.slot_index
               , field.label
               , field.signature
               , Implicit_resolve.Resolved.key field.value )))
      })
  in
  (* Only a recursive call with a new argument can require sharing code between
     distinct local instances. Prefer an existing exact binding. *)
  let evidence_args, memo_key =
    match exact_key with
    | Some key
      when (not nonrec_)
           && (not (List.is_empty args))
           && (not (Hashtbl.mem caller_scope.local_spec_memo key))
           && Hashtbl.existsi
                caller_scope.local_spec_memo
                ~f:(fun ~key:active ~data:_ -> Int.equal active.id key.id) ->
      let evidence = List.map resolved_args ~f:Inline_evidence.of_resolved in
      let args =
        List.map2_exn key.args evidence ~f:(fun arg member ->
          match member with
          | Some e -> `Evidence e.site
          | None -> arg)
      in
      evidence, Some { key with args }
    | _ -> List.map resolved_args ~f:(fun _ -> None), exact_key
  in
  let actuals =
    List.concat_map evidence_args ~f:(function
      | None -> []
      | Some evidence -> evidence.members)
  in
  let quantified =
    List.exists actuals ~f:(fun m -> Type.has_generic_variable m.entry.scheme)
  in
  let select =
    let actuals = Array.of_list actuals in
    fun { Scope.Inline_call.Slot.index; demand } ->
      let actual = actuals.(index) in
      match demand, actual.entry.evidence with
      | Some demand, Some request ->
        { actual with
          entry =
            request ~demand ~rank:caller_scope.rank ~retain:(fun () -> true)
        }
      | _ -> actual
  in
  let forward slot = ignore (select slot : Inline_evidence.Member.t) in
  let apply slots =
    Inline_evidence.apply t caller_scope ~at ~loc (List.map slots ~f:select)
  in
  match Option.bind memo_key ~f:(Hashtbl.find caller_scope.local_spec_memo) with
  | Some { modules; call; forward = observe } ->
    observe forward;
    bind_applications
      (List.map2_exn evidence_args modules ~f:(fun r lm ->
         match r with
         | Some evidence -> evidence.lm
         | None -> lm));
    call (fun slots entry ->
      apply slots (fun at ->
        Inline_evidence.use t caller_scope ~loc ~at name entry))
  | None ->
    Program_env.with_specialize_depth caller_scope.program ~f:(fun depth ->
      if depth > Implicit_specialize.max_specialize_depth
      then
        expr_fail
          caller_scope
          ~loc
          (Typecheck_error.create
             ~loc
             (Implicit_specialize_depth_exceeded
                { name = Module_scope.canonical_name def_module name
                ; limit = Implicit_specialize.max_specialize_depth
                }))
      else
        materialize_all_resolved
          t
          caller_scope
          ~at
          ~loc
          resolved_args
          ~k:(fun after_scope arg_infos ->
            let modules = List.map arg_infos ~f:fst in
            bind_applications modules;
            let spec_rank = caller_scope.rank + 1 in
            let in_functor_specialization =
              Module_scope.in_instance def_module
            in
            let implicit_choices =
              if in_functor_specialization
              then None
              else
                Option.map
                  implicit_choices
                  ~f:(fun (choices : Scope.Implicit_choices.t) ->
                    { choices with replay = true })
            in
            let functor_body_binding, functor_body_sites =
              if in_functor_specialization || Option.is_some implicit_choices
              then functor_body_binding, functor_body_sites
              else "", None
            in
            let spec_module =
              Module_scope.with_viewer_of ~viewer:after_scope.module_ def_module
              |> Module_scope.with_argument_view
                   { seen_from = after_scope.module_
                   ; args =
                       List.map arg_infos ~f:(fun ((lm : Local_module.t), _) ->
                         lm.path)
                   }
            in
            let spec_base =
              { after_scope with
                module_ = spec_module
              ; yield_target =
                  Scope.Yield_target.enter_function
                    after_scope.yield_target
                    ~loc:(Source.Expr.loc body)
              ; rank = spec_rank
              ; locals = def_locals
              ; local_modules = def_local_modules
              ; local_modules_by_path =
                  Map.merge_skewed
                    after_scope.local_modules_by_path
                    def_local_modules_by_path
                    ~combine:(fun ~key:_ _ v -> v)
              ; local_implicits = def_local_implicits
              ; row_args =
                  Map.merge_disjoint_exn
                    def_row_args
                    (Row_argument.environment bound_row_scheme ~f:Fn.id)
              ; local_implicit_funs = def_local_implicit_funs
              ; instance_params = def_instance_params
              ; annotation_vars =
                  Type_env.Annotation_vars.create
                    after_scope.program.type_env
                    ~module_:spec_module
                    ~rank:spec_rank
              ; pending_splices = Pending_splices.create ()
              ; pending_implicits = Pending_implicits.create ()
              ; in_generic_implicit_body = false
              ; in_functor_specialization
              ; functor_body_binding
              ; functor_body_sites
              ; functor_body_site = None
              ; implicit_choices
              }
            in
            (* As a toplevel's body is checked from its module. *)
            Type_env.with_viewpoint spec_base.program.type_env spec_module
            @@ fun () ->
            let component, owner =
              match caller_scope.evidence_component, quantified with
              | None, true -> Some (Scope.Inline_call.Component.create ()), true
              | existing, _ -> existing, false
            in
            let spec_base = { spec_base with evidence_component = component } in
            let allocation = ref None in
            let build closure =
              let entered = Option.is_some closure in
              let base =
                Option.value_map
                  closure
                  ~default:spec_base
                  ~f:(Scope.enter_closure t spec_base)
              in
              let params, observe, arg_infos =
                Inline_evidence.bind
                  ~component
                  ~forward
                  t
                  base
                  ~loc
                  evidence_args
                  arg_infos
              in
              let spec_scope =
                bind_specialised_implicits_into_scope
                  t
                  base
                  implicit_params
                  arg_infos
              in
              let fn_annot = if whole_annot then None else annot in
              let res_expr =
                match args with
                | [] ->
                  let body_expr =
                    match fn_annot with
                    | Some a ->
                      (match Scope.elaborate_resolved spec_scope a with
                       | Ok (ty, _) ->
                         check_expr t spec_scope ~at ~expr:body ~ty
                       | Error err ->
                         ignore
                           (Scope.report spec_scope err : Error_sink.Reported.t);
                         expr_type t spec_scope ~at ~expr:body)
                    | None -> expr_type t spec_scope ~at ~expr:body
                  in
                  Scope.settle_pending
                    ~bubble_to:caller_scope
                    ~escaping_tys:[ body_expr.ty ]
                    spec_scope;
                  body_expr
                | _ :: _ ->
                  let modes = Scope.modes spec_scope in
                  let fn =
                    Function_type.create
                      t
                      spec_scope
                      ~args
                      ~annot:fn_annot
                      ~res_mode:mode_annot
                      ~body
                      ~loc
                  in
                  let { Function_type.args = fn_args; annots; ty; _ } = fn in
                  Option.iter
                    bound_row_scheme
                    ~f:(fun { scheme = concrete_ty; _ } ->
                      ignore
                        (Scope.unifies
                           t
                           spec_scope
                           ~loc
                           ~ty1:fn.ty
                           ~ty2:concrete_ty
                         : bool));
                  if nonrec_ || Option.is_none memo_key
                  then (
                    let (checked_body, partials), made =
                      Mode_rules.Alloc.closure modes at ~loc (fun closure ->
                        check_body t spec_scope ~closure ~fn ~loc)
                    in
                    Scope.settle_pending
                      ~bubble_to:caller_scope
                      ~escaping_tys:[ ty ]
                      spec_scope;
                    expr_node
                      ~loc
                      ~made:{ Typed.Expr.Made.none with made; partials }
                      (Fun
                         { args =
                             Nonempty_list.of_list_exn (List.map fn_args ~f:fst)
                         ; annots
                         ; body = checked_body
                         })
                      ty)
                  else (
                    let key = Option.value_exn memo_key in
                    let check closure =
                      let define () =
                        let slots, params = params () in
                        let fn = Function_type.prepend spec_scope fn params in
                        let ident =
                          Program_env.bind
                            spec_scope.program
                            (Source.Binder.Name (Located.create ~loc name))
                            fn.ty
                            ~level:spec_scope.level
                        in
                        let entry =
                          Scope.entry
                            spec_base
                            ~defining:true
                            ~ident
                            ~scheme:fn.ty
                            ~mode:(Mode_rules.Binding.closure closure)
                        in
                        (fn, ident, slots), fun use -> use slots entry
                      in
                      let finish, call =
                        if quantified
                        then (
                          (* Each use of a quantified member requests a separate
                             parameter. A back edge can precede the last such
                             use. *)
                          let pending = Queue.create () in
                          let call use =
                            let hole =
                              Typed.Expr.Settled_splice.create
                                ~code:(expr_node ~loc (Error []) ty)
                            in
                            Queue.enqueue pending (fun supply ->
                              Typed.Expr.Settled_splice.settle hole (supply use));
                            expr_node ~loc (Settled_splice hole) ty
                          in
                          let finish () =
                            let binding, supply = define () in
                            Queue.iter pending ~f:(fun fill -> fill supply);
                            binding
                          in
                          finish, call)
                        else (
                          let binding, call = define () in
                          (fun () -> binding), call)
                      in
                      Hashtbl.set
                        spec_scope.local_spec_memo
                        ~key
                        ~data:{ modules; call; forward = observe };
                      Exn.protect
                        ~f:(fun () ->
                          let checked_body, partials =
                            check_body ~entered t spec_scope ~closure ~fn ~loc
                          in
                          Scope.settle_pending
                            ~bubble_to:caller_scope
                            ~escaping_tys:[ ty ]
                            spec_scope;
                          fun () ->
                            let fn, ident, slots = finish () in
                            let partials =
                              if entered
                              then
                                Mode_rules.Function.partial_applications
                                  modes
                                  ~closure
                                  ~arg_modes:fn.arg_modes
                                  ~partial_modes:fn.partial_modes
                                  ~loc
                              else partials
                            in
                            checked_body, partials, fn, ident, slots)
                        ~finally:(fun () ->
                          Hashtbl.remove spec_scope.local_spec_memo key)
                    in
                    let complete, made =
                      match closure with
                      | None -> Mode_rules.Alloc.closure modes at ~loc check
                      | Some closure -> check closure, None
                    in
                    let emit () =
                      let checked_body, partials, fn, ident, slots =
                        complete ()
                      in
                      let made = if quantified then !allocation else made in
                      let fn_args = fn.Function_type.args in
                      let var_expr =
                        apply slots (fun _ ->
                          expr_node ~loc (Var (Bound (Local ident), [])) fn.ty)
                      in
                      expr_node
                        ~loc
                        ~made:{ Typed.Expr.Made.none with made; partials }
                        (Let
                           { ident
                           ; args = List.map fn_args ~f:fst
                           ; annots
                           ; result_annot = fn.result_annot
                           ; mode = mode_annot
                           ; generalized = false
                           ; yielding = false
                           ; body = checked_body
                           ; in_ = var_expr
                           })
                        var_expr.ty
                    in
                    match component with
                    | Some c when quantified ->
                      let hole =
                        Typed.Expr.Settled_splice.create
                          ~code:(expr_node ~loc (Error []) ty)
                      in
                      Scope.Inline_call.Component.on_finish c (fun () ->
                        Typed.Expr.Settled_splice.settle hole (emit ()));
                      expr_node ~loc (Settled_splice hole) ty
                    | _ -> emit ())
              in
              res_expr
            in
            if List.is_empty actuals
            then build None
            else (
              let expr, made =
                Mode_rules.Alloc.closure
                  (Scope.modes caller_scope)
                  at
                  ~loc
                  (fun closure -> build (Some closure))
              in
              allocation := made;
              (match component with
               | Some c when owner -> Scope.Inline_call.Component.release c
               | _ -> ());
              if quantified
              then expr
              else { expr with made = { expr.made with made } })))

and instantiate_and_defer_implicit
  t
  (scope : Scope.t)
  ~at
  ~loc
  ~(callee :
      [ `Toplevel of
        Toplevel_binding.t
        * Module_scope.Seal.t list
        * Syntax.Decl_name.View.t list
        * string
      | `Local_fun of Scope.Local_implicit_fun.t
      | `Local_val of Local_module.Value_binding.t * string
      | `Anon_fun of
        Syntax.Implicit_param.t list
        * (Source.Binder.t * Syntax.Annot.t) list
        * Source.Expr.t
        * Loc.t
      ])
  ~(scheme : Type.ty)
  ~(explicit_args : Syntax.Decl_path.t Located.t list)
  : Typed.Expr.t
  =
  let node = expr_node ~loc in
  let inst_ty, row_slots =
    Scheme.instantiate_with_rows ~at:loc t ~rank:scope.rank scheme
  in
  (* Even after a template's body returns, its pending checks can still
     introduce parameter types through shared variables. Substitute those at the
     call once the template's checks have fixed its frames. *)
  let inst_ty, awaiting =
    match callee with
    | `Toplevel
        ( { state = In_progress { body; pending_implicits; index; _ }; _ }
        , _
        , _
        , _ )
      when match body with
           | None -> index < scope.scc.id
           | Some _ -> Pending_implicits.is_pending pending_implicits ->
      let delayed = Int.Table.create () in
      let inst_ty =
        Type.map_ty
          { ty =
              (fun v ->
                snd
                  (Hashtbl.find_or_add delayed v.id ~default:(fun () ->
                     ( Type.TVar v
                     , Type.TVar (Fresh.var t ~rank:Scc_frame.toplevel_rank) ))))
          ; row = (fun r -> RVar r)
          ; presence = (fun p -> PVar p)
          ; keeps = (fun _ -> false)
          ; id = (fun () -> Fresh.id t)
          ; mode = Fn.id
          }
          inst_ty
      in
      inst_ty, Some (pending_implicits, delayed)
    | _ -> inst_ty, None
  in
  let applications = Queue.create () in
  let substitute ?on_rewritten_link body ((param : Type.implicit_sig), targets) =
    let param_path = Module_path.self param.self [] in
    let cn_to_ty = Canonical_name.Table.create () in
    List.iter targets ~f:(fun (name, ty) ->
      Hashtbl.set cn_to_ty ~key:(Canonical_name.create param_path name) ~data:ty);
    if Hashtbl.is_empty cn_to_ty
    then body
    else
      Compiled_sig.rewrite_ty_cons
        ?on_rewritten_link
        t
        ~needs_rewrite:(Hashtbl.mem cn_to_ty)
        ~rewrite_con:(fun cn args ->
          match Hashtbl.find cn_to_ty cn, args with
          | Some repl, [] -> `Replace repl
          | _ -> `Unchanged)
        body
  in
  let abstract_applications
    ?on_rewritten_link
    (params : (Type.implicit_sig * _) list)
    ty
    =
    let slot (name : Canonical_name.t) =
      List.findi params ~f:(fun _ (param, _) ->
        Module_path.Root.equal name.module_.root (Self param.self))
    in
    (* Unlike nullary resolution targets, applications of abstract constructors
       can only be interpreted once the module is chosen. *)
    Compiled_sig.rewrite_ty_cons
      ?on_rewritten_link
      t
      ~needs_rewrite:(fun name -> Option.is_some (slot name))
      ~rewrite_con:(fun name args ->
        match args, slot name with
        | _ :: _, Some (i, (param, _)) ->
          let result = Scope.fresh_ty t scope in
          Queue.enqueue applications (i, param.param, name, args, result);
          `Replace result
        | _ -> `Unchanged)
      ty
  in
  (* Only an unfinished template can have an open extension shared between
     calls. Its abstract types must be visible when a call substitutes them. *)
  let expose_parameters ty =
    let rec collect ty params =
      match Type.canonical_ty ty with
      | TImplicit { param; body } -> collect body (param :: params)
      | _ -> ty, params
    in
    match callee with
    | `Toplevel ({ state = In_progress _; _ }, _, _, _) ->
      let ty, implicit_params = collect ty [] in
      let literals = Coroutine_id.Hash_set.create () in
      let (Ok () : (unit, Nothing.t) Result.t) =
        Type.iter_frames_ty ty ~f:(fun frame ->
          (match frame with
           | Literal id -> Hash_set.add literals id
           | Sealed _ -> ());
          Ok ())
      in
      if not (Hash_set.is_empty literals)
      then
        Stack.iter scope.program.checking ~f:(fun scc ->
          List.iter (Scc_frame.frame_checks scc) ~f:(fun pending ->
            if Hash_set.mem
                 literals
                 (Frame_recursion.Pending.coroutine_id pending)
            then
              Frame_recursion.expose_parameters
                t
                pending
                ~rank:Scc_frame.toplevel_rank
                ~implicit_params))
    | _ -> ()
  in
  (* A later parameter's abstract constructor may be applied to an earlier
     parameter's type. Expose both before substituting either. *)
  expose_parameters inst_ty;
  let rec peel ?on_rewritten_link ty acc =
    match Type.canonical_ty ty with
    | TImplicit { param; body } ->
      let targets =
        List.map param.sig_types ~f:(fun (name, rhs) ->
          ( name
          , Option.value_or_thunk rhs ~default:(fun () ->
              Scope.fresh_ty t scope) ))
      in
      let body = substitute ?on_rewritten_link body (param, targets) in
      peel ?on_rewritten_link body ((param, targets) :: acc)
    | _ ->
      let params = List.rev acc in
      params, abstract_applications ?on_rewritten_link params ty
  in
  let params_and_targets, call_ty = peel inst_ty [] in
  let expected_count = List.length params_and_targets in
  let explicit_count = List.length explicit_args in
  if expected_count = 0
     && List.is_empty row_slots
     &&
     match callee with
     | `Local_fun _ -> false
     | _ -> true
  then
    expr_fail scope ~loc (Typecheck_error.create ~loc Not_an_implicit_function)
  else if expected_count = 0 && explicit_count > 0
  then
    expr_fail scope ~loc (Typecheck_error.create ~loc Not_an_implicit_function)
  else if explicit_count > expected_count
  then
    expr_fail
      scope
      ~loc
      (Typecheck_error.create
         ~loc
         (Too_many_implicit_args
            { expected = expected_count; got = explicit_count }))
  else (
    let explicit_failed = ref false in
    let slot_plans =
      List.mapi params_and_targets ~f:(fun i (param, targets) ->
        match List.nth explicit_args i with
        | Some arg_path ->
          (match
             resolve_explicit_implicit_arg t scope ~param ~targets arg_path
           with
           | Ok (`Resolved r) -> `Resolved r
           | Ok (`Explicit_functor (entry, ob)) -> `Deferred (i, Some entry, ob)
           | Error err ->
             explicit_failed := true;
             ignore (Scope.report scope err : Error_sink.Reported.t);
             `Failed)
        | None ->
          let ob : Implicit_resolve.Obligation.t =
            { param_name = param.param
            ; sig_name = param.sig_name
            ; named_sigs = param.named_sigs
            ; targets
            ; loc
            }
          in
          `Deferred (i, None, ob))
    in
    if !explicit_failed
    then node (Error []) Type.error
    else (
      let settled =
        Typed.Expr.Settled_splice.create ~code:(node (Error []) call_ty)
      in
      let all_deferred_targets () =
        let slot_targets =
          List.concat_map slot_plans ~f:(function
            | `Deferred (_, _, ob) -> ob.targets
            | `Resolved _ | `Failed -> [])
        in
        let row_targets =
          List.map row_slots ~f:(fun (_, _, r_inst) ->
            "row", Type.TRecord { id = -1; row = RVar r_inst })
        in
        slot_targets
        @ row_targets
        @ List.map
            (Queue.to_list applications)
            ~f:(fun (_, _, name, _, result) -> name.name, result)
      in
      let settle ~escaping_tys =
        (* A delayed call can outlive its caller's Tarjan frame. Absorption
           transfers all outstanding work to the active component member. *)
        let scope =
          match
            Stack.find scope.program.checking ~f:(fun frame ->
              Component.same frame.component scope.scc.component)
          with
          | None -> scope
          | Some scc -> { scope with scc }
        in
        let escaping_ids =
          lazy
            (Option.map escaping_tys ~f:(fun tys ->
               Scheme.reachable_ids ~rank:0 tys))
        in
        let is_non_escaping_open_var (rv : (Type.row, Type.bound) Type.Var.t) =
          match rv.state with
          | Unbound 0 -> true
          | Unbound _ ->
            Option.exists (Lazy.force escaping_ids) ~f:(fun ids ->
              not (Hash_set.mem ids rv.id))
          | Generic | Link _ -> false
        in
        let close_non_escaping_variant (rv : (Type.row, Type.bound) Type.Var.t)
          : bool
          =
          is_non_escaping_open_var rv
          && Result.is_ok (Unify.unify_row t ~row1:(RVar rv) ~row2:REmpty)
        in
        let ctx : Implicit_resolve.Context.t =
          { fresh = t
          ; program = scope.program
          ; viewpoint = scope.module_
          ; local_implicits = scope.local_implicits
          ; find_local_module_by_path = Scope.find_local_module_by_path scope
          ; rank = scope.rank
          ; fallback =
              Implicit_synth.create_fallback
                ~row_args:scope.row_args
                ~close_non_escaping_variant
                ()
          }
        in
        let resolve_one = function
          | `Resolved r -> Ok r
          | `Failed ->
            Error
              (Typecheck_error.already_reported
                 (Error_sink.Reported.assume Error_type))
          | `Deferred (i, entry, ob) ->
            Implicit_specialize.resolve_at_site
              ?entry
              scope
              ~slot:(Parameter i)
              ~loc
              ctx
              ob
        in
        let check_row_slots () =
          let row_has_open = ref false in
          let row_uses_local = ref false in
          let closed_overrides = Queue.create () in
          let rec walk_row seen_labels seen_vars acc (r : Type.row) =
            match r with
            | REmpty -> List.rev acc, `Closed
            | RVar { id; state = Link target; _ } ->
              if Hash_set.strict_add seen_vars id
                 |> Hash_set.Ok_or_duplicate.is_ok
              then walk_row seen_labels seen_vars acc target
              else List.rev acc, `Closed
            | RVar rv -> List.rev acc, `Open rv
            | RExtend (label, presence, assigned, modes, entry_ty, rest) ->
              let extend ty rest =
                Type.RExtend (label, presence, assigned, modes, ty, rest)
              in
              let acc =
                if Hash_set.strict_add seen_labels label
                   |> Hash_set.Ok_or_duplicate.is_ok
                then (
                  match Type.canonical_presence presence with
                  | Absent -> (label, entry_ty, extend, false) :: acc
                  | Present | PVar _ -> (label, entry_ty, extend, true) :: acc)
                else acc
              in
              walk_row seen_labels seen_vars acc rest
          in
          let%map.Result () =
            List.fold_result
              (List.mapi row_slots ~f:(fun i slot -> i, slot))
              ~init:()
              ~f:(fun () (i, (generic_id, req_sigs, r_inst)) ->
                let entries, tail =
                  walk_row
                    (String.Hash_set.create ())
                    (Int.Hash_set.create ())
                    []
                    (RVar r_inst)
                in
                let tail =
                  match tail with
                  | `Open rv
                    when (not rv.in_record) && is_non_escaping_open_var rv ->
                    if Result.is_ok
                         (Unify.unify_row t ~row1:(RVar rv) ~row2:REmpty)
                    then `Closed
                    else `Open rv
                  | other -> other
                in
                let req_sig, req_named =
                  if List.mem
                       req_sigs
                       Prelude_name.copy
                       ~equal:Canonical_name.equal
                  then
                    ( Prelude_name.copy
                    , Canonical_name.Set.of_list
                        [ Prelude_name.copy; Prelude_name.free ] )
                  else if List.mem
                            req_sigs
                            Prelude_name.free
                            ~equal:Canonical_name.equal
                  then
                    ( Prelude_name.free
                    , Canonical_name.Set.singleton Prelude_name.free )
                  else (
                    let first = List.hd_exn req_sigs in
                    first, Canonical_name.Set.of_list req_sigs)
                in
                let%map.Result row, fields =
                  List.fold_result
                    (List.rev entries)
                    ~init:(Type.REmpty, [])
                    ~f:(fun (row, fields) (label, fty, extend, present) ->
                      if not present
                      then Ok (extend fty row, fields)
                      else (
                        let ob : Implicit_resolve.Obligation.t =
                          { param_name = "row"
                          ; sig_name = Some req_sig
                          ; named_sigs = req_named
                          ; targets = [ "t", fty ]
                          ; loc
                          }
                        in
                        let%map.Result r =
                          match
                            Row_argument.find
                              scope.row_args
                              ~signature:req_sig
                              fty
                          with
                          | Some r -> Ok r
                          | None ->
                            Implicit_specialize.resolve_at_site
                              scope
                              ~slot:(Row_field (i, label))
                              ~loc
                              ctx
                              ob
                        in
                        if Implicit_resolve.Resolved.contains_local r
                        then row_uses_local := true;
                        if Implicit_resolve.Resolved.contains_open_row r
                        then row_has_open := true;
                        let ty, field =
                          Row_argument.bind
                            t
                            ~slot_index:i
                            ~label
                            ~signature:req_sig
                            fty
                            r
                        in
                        extend ty row, field :: fields))
                in
                match tail with
                | `Open rv ->
                  List.iter req_sigs ~f:(Type.Var.add_row_implicit rv);
                  row_has_open := true
                | `Closed ->
                  Queue.enqueue closed_overrides ((generic_id, row), fields))
          in
          !row_has_open, !row_uses_local, Queue.to_list closed_overrides
        in
        let resolved_result =
          Type_env.with_viewpoint
            scope.program.type_env
            scope.module_
            (fun () ->
               let%bind.Result resolved_args =
                 List.map slot_plans ~f:resolve_one |> Result.all
               in
               let%map.Result row_has_open, row_uses_local, closed_overrides =
                 check_row_slots ()
               in
               resolved_args, row_has_open, row_uses_local, closed_overrides)
        in
        match resolved_result with
        | Error err ->
          ignore (Scope.report scope err : Error_sink.Reported.t);
          Typed.Expr.Settled_splice.settle settled (node (Error []) call_ty)
        | Ok (resolved_args, row_has_open, row_uses_local, closed_overrides) ->
          let has_open_row =
            row_has_open
            || List.exists
                 resolved_args
                 ~f:Implicit_resolve.Resolved.contains_open_row
          in
          let unfinished_owner =
            List.find_map resolved_args ~f:(unfinished_frame_owner scope)
          in
          let has_local =
            row_uses_local
            || List.exists resolved_args ~f:(fun resolved ->
              Implicit_resolve.Resolved.contains_local resolved
              || applies_type_parameterised t scope resolved)
          in
          let row_keys, bound_row_scheme =
            if List.is_empty closed_overrides
            then [], None
            else (
              let closed_overrides, fields = List.unzip closed_overrides in
              let row_overrides = Int.Map.of_alist_exn closed_overrides in
              let row_keys =
                List.map closed_overrides ~f:(fun (_, r) -> Type_key.of_row r)
              in
              let raw_inst, _ =
                Scheme.instantiate_with_rows
                  ~at:loc
                  ~row_overrides
                  t
                  ~rank:0
                  scheme
              in
              let remap = Int.Table.create () in
              let _, peeled =
                peel
                  ~on_rewritten_link:(fun ~old_id ~new_id ->
                    Hashtbl.set remap ~key:old_id ~data:new_id)
                  raw_inst
                  []
              in
              let rec final_id id =
                match Hashtbl.find remap id with
                | Some id' -> final_id id'
                | None -> id
              in
              let fields =
                List.concat fields
                |> List.map ~f:(fun (field : _ Row_argument.field) ->
                  { field with binder = final_id field.binder })
              in
              row_keys, Some { Row_argument.scheme = peeled; fields })
          in
          let bind_applications modules =
            Queue.iter
              applications
              ~f:(fun (i, param, (name : Canonical_name.t), args, result) ->
                let lm = List.nth_exn modules i in
                match
                  Local_module.find_type
                    lm
                    (List.map name.module_.segments ~f:Module_path.Segment.name
                     @ [ name.name ])
                with
                | None ->
                  ignore
                    (Scope.report
                       scope
                       (Typecheck_error.create
                          ~loc
                          (Implicit_arg_mismatch
                             { param
                             ; arg = Module_path.to_string lm.path
                             ; reason =
                                 sprintf "missing type member `%s`" name.name
                             }))
                     : Error_sink.Reported.t)
                | Some cn ->
                  let ty = local_module_type t scope lm cn args in
                  ignore (Scope.unifies t scope ~ty1:result ~ty2:ty ~loc : bool))
          in
          let with_applications k =
            if Queue.is_empty applications
            then k ()
            else
              materialize_all_resolved
                t
                scope
                ~at
                ~loc
                resolved_args
                ~k:(fun _ infos ->
                  bind_applications (List.map infos ~f:fst);
                  k ())
          in
          let specialise () =
            (* An inline function can bring outer captures into the frame, even
               when none of its arguments mention those captures. *)
            let needs_body =
              match scope.yield_target, callee with
              | ( (Coroutine _ | Behind_function _ | Behind_region _)
                , (`Local_fun _ | `Anon_fun _) ) -> true
              | _ -> false
            in
            if (scope.in_generic_implicit_body && not needs_body)
               || has_open_row
               (* Even a generic body executes its splices. Quoted references
                  must likewise identify the specialised binding, not the
                  unsaturated template, when code is rechecked. *)
               || (scope.level = 0
                   && Option.is_none scope.quote
                   && not (Module_scope.runs scope.module_))
            then
              with_applications (fun () ->
                match callee with
                | `Toplevel (toplevel, seals, views, _name) ->
                  (match seen_toplevel_entry t scope toplevel ~seals ~loc with
                   | Ok entry ->
                     ignore
                       (Uses.resolution_type
                          t
                          scope
                          ~at
                          ~name:(Toplevel_binding.shown_name toplevel)
                          ~loc
                          (Resolution.of_entry
                             scope
                             ~name:
                               (Toplevel
                                  (Typed.Toplevel_ident.name toplevel.ident))
                             (Some { entry with scheme = call_ty }))
                        : ( Type.ty * Typed.Var_ref.t
                            , Typecheck_error.t )
                            Result.t);
                     node (Var (Bound (Toplevel toplevel.ident), views)) call_ty
                   | Error err -> expr_fail scope ~loc err)
                | `Local_fun _ | `Local_val _ | `Anon_fun _ ->
                  node (Lit Unit) call_ty)
            else (
              let specialize_toplevel_call toplevel ~seals ~views ~name =
                (* Through a seal, the specialisation's type and the call's are
                   compared as the implementation sees them. *)
                let viewpoint =
                  Option.some_if
                    (not (List.is_empty seals))
                    (Module_scope.with_viewer_of
                       ~viewer:scope.module_
                       toplevel.Toplevel_binding.module_)
                in
                (* What the caller knows of its own sealed types holds there
                   too: the call's type and the specialisation's are compared
                   with both views' equations, the caller's first. A sealed
                   frame is compared as what it stands for: the specialisation's
                   frames are of its own coroutine literals. *)
                let open_at_caller ty =
                  match viewpoint with
                  | None -> ty
                  | Some _ ->
                    Type_env.open_type_for_viewpoint
                      t
                      scope.program.type_env
                      ~viewpoint:scope.module_
                      (see_through_sealed_frames t scope ty)
                in
                let open_at_viewpoint ty =
                  match viewpoint with
                  | None -> ty
                  | Some viewpoint ->
                    Type_env.open_type_for_viewpoint
                      t
                      scope.program.type_env
                      ~viewpoint
                      (open_at_caller ty)
                in
                let static_call () =
                  match
                    Implicit_specialize.specialize_toplevel_static
                      ~row_keys
                      ?bound_row_scheme
                      scope.program
                      ~viewpoint:scope.module_
                      ~loc
                      ~template:toplevel
                      resolved_args
                  with
                  | Error err -> expr_fail scope ~loc err
                  | Ok spec_tl ->
                    (match
                       seen_toplevel_entry t scope spec_tl ~seals:[] ~loc
                     with
                     | Error err -> expr_fail scope ~loc err
                     | Ok entry ->
                       (match
                          Uses.resolution_type
                            t
                            scope
                            ~at
                            ~name:(Toplevel_binding.shown_name spec_tl)
                            ~loc
                            (Resolution.of_entry
                               scope
                               ~name:
                                 (Toplevel
                                    (Typed.Toplevel_ident.name spec_tl.ident))
                               (Some entry))
                        with
                        | Error err -> expr_fail scope ~loc err
                        | Ok (spec_ty, var_ref) ->
                          (* The specialisation sees its arguments' types
                             through their own modules: the call's type is
                             compared as it does. *)
                          let at_spec ty =
                            Type_env.open_type_for_viewpoint
                              t
                              scope.program.type_env
                              ~viewpoint:spec_tl.module_
                              ty
                          in
                          let upper = at_spec (open_at_viewpoint call_ty) in
                          ignore
                            (subtypes_specialisation
                               ~template:toplevel
                               ?viewpoint
                               t
                               scope
                               ~lower:(at_spec (open_at_caller spec_ty))
                               ~upper
                               ~loc
                             : bool);
                          node (Var (var_ref, [])) call_ty))
                in
                if toplevel.Toplevel_binding.declared
                then
                  with_applications (fun () ->
                    match seen_toplevel_entry t scope toplevel ~seals ~loc with
                    | Error err -> expr_fail scope ~loc err
                    | Ok entry ->
                      (match
                         Uses.resolution_type
                           t
                           scope
                           ~at
                           ~name
                           ~loc
                           (Resolution.of_entry
                              scope
                              ~name:
                                (Toplevel
                                   (Typed.Toplevel_ident.name toplevel.ident))
                              (Some { entry with scheme = call_ty }))
                       with
                       | Error err -> expr_fail scope ~loc err
                       | Ok (_, var_ref) -> node (Var (var_ref, views)) call_ty))
                else if has_local
                then (
                  let ( body
                      , functor_body_binding
                      , functor_body_sites
                      , implicit_choices )
                    =
                    match code_sites toplevel with
                    | Some (expr, index, choices)
                      when Module_scope.in_instance toplevel.module_
                           || Option.is_some choices ->
                      ( Source.Expr.Syntax expr
                      , (Typed.Toplevel_ident.name toplevel.ident).name
                      , Some index
                      , choices )
                    | Some _ | None ->
                      Source.Expr.Syntax toplevel.expr, "", None, None
                  in
                  let spec_expr =
                    specialize_inline_expr
                      ~bind_applications
                      ~row_keys
                      ?bound_row_scheme
                      t
                      scope
                      ~at
                      ~loc
                      ~memo_id:
                        (Some (Typed.Toplevel_ident.stamp toplevel.ident))
                      ~name
                      ~nonrec_:false
                      ~def_module:toplevel.module_
                      ~def_locals:(Env.create ())
                      ~def_local_modules:String.Map.empty
                      ~def_local_modules_by_path:Module_path.Map.empty
                      ~def_local_implicits:[]
                      ~def_row_args:Int.Map.empty
                      ~def_local_implicit_funs:String.Map.empty
                      ~def_instance_params:[]
                      ~functor_body_binding
                      ~functor_body_sites
                      ~implicit_choices
                      ~implicit_params:toplevel.implicit_params
                      ~args:
                        (List.map
                           (Toplevel_binding.args toplevel)
                           ~f:Source.Expr.binding)
                      ~annot:toplevel.annot
                      ~mode_annot:toplevel.mode
                      ~whole_annot:toplevel.whole_annot
                      ~body
                      ~resolved_args
                  in
                  let upper = open_at_viewpoint call_ty in
                  ignore
                    (subtypes_specialisation
                       ?viewpoint
                       t
                       scope
                       ~lower:(open_at_caller spec_expr.ty)
                       ~upper
                       ~loc
                     : bool);
                  if List.is_empty seals
                  then spec_expr
                  else { spec_expr with ty = call_ty })
                else if Option.is_some awaiting
                        || Option.is_some unfinished_owner
                then
                  (* An instance of a frame still being inferred: static once
                     its component finishes, when the hole is filled. Inline,
                     the instance would be a local of the caller, which a
                     coroutine in the body would capture. *)
                  defer_instance
                    ?into:unfinished_owner
                    t
                    scope.program
                    ~viewpoint:scope.module_
                    ~loc
                    ~fn_ty:call_ty
                    (fun () -> with_applications static_call)
                else with_applications static_call
              in
              match callee with
              | `Toplevel (toplevel, seals, views, name) ->
                specialize_toplevel_call toplevel ~seals ~views ~name
              | `Local_fun lif ->
                let spec_expr =
                  specialize_inline_expr
                    ~bind_applications
                    ~row_keys
                    ?bound_row_scheme
                    t
                    scope
                    ~at
                    ~loc
                    ~memo_id:(Some lif.stamp)
                    ~name:lif.name
                    ~nonrec_:lif.nonrec_
                    ~def_module:lif.def_module
                    ~def_locals:lif.def_locals
                    ~def_local_modules:lif.def_local_modules
                    ~def_local_modules_by_path:lif.def_local_modules_by_path
                    ~def_local_implicits:lif.def_local_implicits
                    ~def_row_args:lif.def_row_args
                    ~def_local_implicit_funs:
                      (if lif.nonrec_
                       then lif.def_local_implicit_funs
                       else
                         Map.set
                           lif.def_local_implicit_funs
                           ~key:lif.name
                           ~data:lif)
                    ~def_instance_params:lif.def_instance_params
                    ~functor_body_binding:lif.def_functor_body_binding
                    ~functor_body_sites:lif.def_functor_body_sites
                    ~implicit_choices:scope.implicit_choices
                    ~implicit_params:lif.implicit_params
                    ~args:lif.args
                    ~annot:lif.annot
                    ~mode_annot:lif.mode_annot
                    ~whole_annot:lif.whole_annot
                    ~body:lif.body
                    ~resolved_args
                in
                ignore
                  (subtypes_specialisation
                     t
                     scope
                     ~lower:spec_expr.ty
                     ~upper:call_ty
                     ~loc
                   : bool);
                spec_expr
              | `Anon_fun (iparams, args, body, _fn_loc) ->
                let spec_expr =
                  specialize_inline_expr
                    ~bind_applications
                    ~row_keys
                    ?bound_row_scheme
                    t
                    scope
                    ~at
                    ~loc
                    ~memo_id:None
                    ~name:"<fun>"
                    ~nonrec_:true
                    ~def_module:scope.module_
                    ~def_locals:scope.locals
                    ~def_local_modules:scope.local_modules
                    ~def_local_modules_by_path:scope.local_modules_by_path
                    ~def_local_implicits:scope.local_implicits
                    ~def_row_args:scope.row_args
                    ~def_local_implicit_funs:scope.local_implicit_funs
                    ~def_instance_params:scope.instance_params
                    ~functor_body_binding:scope.functor_body_binding
                    ~functor_body_sites:scope.functor_body_sites
                    ~implicit_choices:scope.implicit_choices
                    ~implicit_params:iparams
                    ~args
                    ~annot:None
                    ~mode_annot:None
                    ~whole_annot:false
                    ~body
                    ~resolved_args
                in
                ignore
                  (subtypes_specialisation
                     t
                     scope
                     ~lower:spec_expr.ty
                     ~upper:call_ty
                     ~loc
                   : bool);
                spec_expr
              | `Local_val (binding, name) ->
                (match binding with
                 | Local_module.Value_binding.Toplevel { toplevel; seals; _ } ->
                   specialize_toplevel_call toplevel ~seals ~views:[] ~name
                 | Local _ | Package_slot _ ->
                   expr_fail
                     scope
                     ~loc
                     (Typecheck_error.create
                        ~loc
                        (Local_module_unsupported
                           "Implicit function values in local or first-class \
                            modules"))))
          in
          Typed.Expr.Settled_splice.settle settled (specialise ())
      in
      let settle =
        match scope.evidence_component with
        | None -> settle
        | Some component ->
          let run =
            Scope.Inline_call.Component.defer component (fun escaping_tys ->
              settle ~escaping_tys)
          in
          fun ~escaping_tys -> run escaping_tys
      in
      let settle ~escaping_tys =
        match awaiting with
        | None -> settle ~escaping_tys
        | Some (owner, delayed) ->
          Pending_implicits.await
            scope.pending_implicits
            ~owner
            ~settle:(fun () ->
              if not (Hashtbl.is_empty delayed) then expose_parameters scheme;
              Hashtbl.iter delayed ~f:(fun (original, target) ->
                let ty =
                  List.fold
                    params_and_targets
                    ~init:original
                    ~f:(fun ty param -> substitute ty param)
                  |> abstract_applications params_and_targets
                in
                ignore (Scope.unifies t scope ~ty1:ty ~ty2:target ~loc : bool));
              settle ~escaping_tys)
            ~resume:(fun pending_implicits ->
              Scope.settle_pending
                ?escaping_tys
                { scope with pending_implicits })
      in
      Scope.add_pending_implicit
        scope
        { defer_to_rank =
            (fun () ->
              match awaiting with
              | Some _ -> Some Scc_frame.toplevel_rank
              | None ->
                Implicit_resolve.min_unbound_rank (all_deferred_targets ()))
        ; targets = (fun () -> List.map (all_deferred_targets ()) ~f:snd)
        ; settle
        };
      node (Settled_splice settled) call_ty))

and var_or_implicit_app_type
  ?expected:_
  ~hint:_
  ~applied
  ~alias
  t
  (scope : Scope.t)
  ~at
  ~loc
  ~(path : Syntax.Decl_path.t)
  ~(annot : Syntax.Annot.t)
  ~(explicit_args : Syntax.Decl_path.t Located.t list)
  : Typed.Expr.t
  =
  let modes = Scope.modes scope in
  let node = expr_node ~loc in
  let fail ?(children = []) error = expr_fail scope ~loc ~children error in
  let is_implicit_scheme (ty : Type.ty) =
    match Type.canonical_ty ty with
    | TImplicit _ -> true
    | _ -> not (List.is_empty (Scheme.row_implicit_vars ty))
  in
  let local_imp_fun =
    match path with
    | Path [ Name name ] -> Scope.find_local_implicit_fun scope name
    | _ -> None
  in
  let expr_res =
    Mode_rules.annotated_use
      modes
      at
      ~annot:annot.mode
      ~var:(Scope.mode_var scope)
      ~loc
      (fun at ->
         match local_imp_fun with
         | Some lif ->
           Ok
             (instantiate_and_defer_implicit
                t
                scope
                ~at
                ~loc
                ~callee:(`Local_fun lif)
                ~scheme:lif.scheme
                ~explicit_args)
         | None ->
           (match Pack_check.find_local_value scope path with
            | Some (Ok binding) ->
              let scheme_opt =
                match binding with
                | Local _ | Toplevel _ ->
                  value_binding_scheme t scope binding ~loc
                | Package_slot _ -> None
              in
              (match scheme_opt with
               | Some scheme when is_implicit_scheme scheme ->
                 let callee =
                   match binding with
                   | Toplevel { toplevel; seals; _ } ->
                     `Toplevel
                       (toplevel, seals, [], Syntax.Decl_path.to_string path)
                   | Local _ | Package_slot _ ->
                     `Local_val (binding, Syntax.Decl_path.to_string path)
                 in
                 Ok
                   (instantiate_and_defer_implicit
                      t
                      scope
                      ~at
                      ~loc
                      ~callee
                      ~scheme
                      ~explicit_args)
               | _ ->
                 if not (List.is_empty explicit_args)
                 then
                   Error (Typecheck_error.create ~loc Not_an_implicit_function)
                 else
                   Pack_check.local_value_expr
                     (pack_callbacks ())
                     t
                     scope
                     ~at
                     ~loc
                     ~name:(Syntax.Decl_path.to_string path)
                     binding)
            | Some (Error err) -> Error err
            | None ->
              let try_toplevel_implicit () =
                match path with
                | Path [ Name name ] ->
                  (match Env.lookup scope.locals name ~level:scope.level with
                   | Bound _ | Forgotten -> None
                   | Unbound ->
                     (match Module_scope.find_value scope.module_ path ~loc with
                      | Ok (Toplevel { name = cn; seals; views })
                        when not (Module_scope.in_cut_instance scope.module_ cn)
                        ->
                        Some
                          (Ok
                             ( Program_env.toplevel scope.program cn
                             , seals
                             , views ))
                      | _ -> None))
                | Path _ | Root _ | Resolved_module _ ->
                  (match Module_scope.find_value scope.module_ path ~loc with
                   | Ok (Toplevel { name = cn; seals; views })
                     when not (Module_scope.in_cut_instance scope.module_ cn) ->
                     Some
                       (Ok (Program_env.toplevel scope.program cn, seals, views))
                   | _ -> None)
                | Resolved decl ->
                  (match
                     ( Prim.of_canonical_name decl.name
                     , Program_env.find_toplevel scope.program decl.name )
                   with
                   | Some _, _ | None, None -> None
                   | None, Some tl ->
                     if Toplevel_binding.is_specialization tl
                     then Some (Ok (tl, [], decl.views))
                     else (
                       match
                         Module_scope.resolved_seen
                           scope.module_
                           decl
                           Value
                           ~loc
                           ~unbound:(fun path -> Not_in_scope path)
                       with
                       | Error err -> Some (Error err)
                       | Ok (found, seals) ->
                         let tl =
                           Option.value
                             (Program_env.find_toplevel scope.program found)
                             ~default:tl
                         in
                         Some (Ok (tl, seals, decl.views))))
              in
              let implicit_tl =
                Option.bind (try_toplevel_implicit ()) ~f:(function
                  | Error err -> Some (Error err)
                  | Ok (tl, seals, views) ->
                    (match seen_toplevel_entry t scope tl ~seals ~loc with
                     | Ok entry when is_implicit_scheme entry.scheme ->
                       Some (Ok (tl, seals, views, entry.scheme))
                     | Error err when Toplevel_binding.has_implicit_params tl ->
                       Some (Error err)
                     | _ -> None))
              in
              (match implicit_tl with
               | Some (Error err) -> Error err
               | Some (Ok (toplevel, seals, views, scheme)) ->
                 Ok
                   (instantiate_and_defer_implicit
                      t
                      scope
                      ~at
                      ~loc
                      ~callee:
                        (`Toplevel
                          ( toplevel
                          , seals
                          , views
                          , Syntax.Decl_path.to_string path ))
                      ~scheme
                      ~explicit_args)
               | None ->
                 if not (List.is_empty explicit_args)
                 then
                   Error (Typecheck_error.create ~loc Not_an_implicit_function)
                 else (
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
                   node (Var (var_ref, views)) ty))))
  in
  match expr_res with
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
      ~loc

and check_local_implicit_let
  ?expected
  ~hint
  t
  (scope : Scope.t)
  ~at
  ~loc
  ~nonrec_
  ~binder
  ~implicit_params
  ~args
  ~annot
  ~mode_annot
  ~whole_annot
  ~body
  ~in_
  : Typed.Expr.t
  =
  let inner_rank = scope.rank + 1 in
  let stamp = Stamp_counter.next scope.program.stamps in
  let def_locals = Env.snapshot scope.locals in
  let base_inner =
    { scope with
      rank = inner_rank
    ; annotation_vars =
        Type_env.Annotation_vars.create
          scope.program.type_env
          ~module_:scope.module_
          ~rank:inner_rank
    ; uses = Local_uses.enter scope.uses
    ; pending_splices = Pending_splices.create ()
    ; pending_implicits = Pending_implicits.create ()
    ; in_generic_implicit_body = true
    ; yield_target = Scope.Yield_target.enter_function scope.yield_target ~loc
    }
  in
  let gen_scope, isigs =
    elaborate_implicit_params_into_scope t base_inner implicit_params
  in
  let fn_annot = if whole_annot then None else annot in
  let fn =
    Function_type.create
      t
      gen_scope
      ~args
      ~annot:fn_annot
      ~res_mode:(if not (List.is_empty args) then mode_annot else None)
      ~body
      ~loc
  in
  let full_ty = wrap_implicit_sigs isigs fn.ty in
  if whole_annot
  then
    Option.iter annot ~f:(fun wa ->
      match Scope.elaborate_resolved ~allow_implicit:true base_inner wa with
      | Error err -> ignore (Scope.report gen_scope err : Error_sink.Reported.t)
      | Ok (annot_ty, _) ->
        ignore
          (Scope.unifies t gen_scope ~ty1:full_ty ~ty2:annot_ty ~loc:wa.loc
           : bool));
  let lif_opt =
    Option.map (Source.Binder.binding_name binder) ~f:(fun name ->
      { Scope.Local_implicit_fun.stamp
      ; name
      ; level = scope.level
      ; nonrec_
      ; implicit_params
      ; args
      ; annot
      ; mode_annot
      ; whole_annot
      ; body
      ; loc
      ; scheme = full_ty
      ; def_locals
      ; def_local_modules = scope.local_modules
      ; def_local_modules_by_path = scope.local_modules_by_path
      ; def_local_implicits = scope.local_implicits
      ; def_row_args = scope.row_args
      ; def_local_implicit_funs = scope.local_implicit_funs
      ; def_module = scope.module_
      ; def_functor_body_binding = scope.functor_body_binding
      ; def_functor_body_sites = scope.functor_body_sites
      ; def_instance_params = scope.instance_params
      })
  in
  let body_check_scope =
    match lif_opt with
    | Some lif when not nonrec_ -> Scope.add_local_implicit_fun gen_scope lif
    | _ -> gen_scope
  in
  let _generic_body =
    let inner_at = Mode_rules.Expected.fresh (Scope.modes body_check_scope) in
    match fn.args with
    | [] -> check_expr t body_check_scope ~at:inner_at ~expr:body ~ty:fn.res_ty
    | _ :: _ ->
      let (b, _), _ =
        Mode_rules.Alloc.closure
          (Scope.modes body_check_scope)
          inner_at
          ~loc
          (fun closure -> check_body t body_check_scope ~closure ~fn ~loc)
      in
      b
  in
  Scope.settle_pending ~bubble_to:scope body_check_scope;
  extend_frames ~implicit_params:isigs t scope;
  Scheme.generalize t ~rank:scope.rank [ full_ty ];
  let in_scope =
    match lif_opt with
    | Some lif -> Scope.add_local_implicit_fun scope lif
    | None -> scope
  in
  expr_type
    t
    in_scope
    ~at:(Mode_rules.Expected.whole at)
    ~expr:in_
    ?expected
    ~hint

and check_anon_implicit_fun
  ?expected:_
  ~hint:_
  t
  (scope : Scope.t)
  ~at
  ~loc
  ~fn_loc
  ~implicit_params
  ~args
  ~body
  ~explicit_args
  : Typed.Expr.t
  =
  let inner_rank = scope.rank + 1 in
  let base_inner =
    { scope with
      rank = inner_rank
    ; annotation_vars =
        Type_env.Annotation_vars.create
          scope.program.type_env
          ~module_:scope.module_
          ~rank:inner_rank
    ; uses = Local_uses.enter scope.uses
    ; pending_splices = Pending_splices.create ()
    ; pending_implicits = Pending_implicits.create ()
    ; in_generic_implicit_body = true
    }
  in
  let gen_scope, isigs =
    elaborate_implicit_params_into_scope t base_inner implicit_params
  in
  let fn =
    Function_type.create
      t
      gen_scope
      ~args
      ~annot:None
      ~res_mode:None
      ~body
      ~loc:fn_loc
  in
  let full_ty = wrap_implicit_sigs isigs fn.ty in
  let _generic_body =
    let inner_at = Mode_rules.Expected.fresh (Scope.modes gen_scope) in
    match fn.args with
    | [] -> check_expr t gen_scope ~at:inner_at ~expr:body ~ty:fn.res_ty
    | _ :: _ ->
      let (b, _), _ =
        Mode_rules.Alloc.closure
          (Scope.modes gen_scope)
          inner_at
          ~loc:fn_loc
          (fun closure -> check_body t gen_scope ~closure ~fn ~loc:fn_loc)
      in
      b
  in
  Scope.settle_pending ~bubble_to:scope gen_scope;
  extend_frames ~implicit_params:isigs t scope;
  Scheme.generalize t ~rank:scope.rank [ full_ty ];
  instantiate_and_defer_implicit
    t
    scope
    ~at
    ~loc
    ~callee:(`Anon_fun (implicit_params, args, body, fn_loc))
    ~scheme:full_ty
    ~explicit_args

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
  let_type_k
    ~k_row_implicit_fun:(fun lif ->
      let in_scope = Scope.add_local_implicit_fun scope lif in
      expr_type
        t
        in_scope
        ~at:(Mode_rules.Expected.whole at)
        ~expr:in_
        ?expected
        ~hint)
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
    ~k:(fun _ ->
      expr_type
        t
        scope
        ~at:(Mode_rules.Expected.whole at)
        ~expr:in_
        ?expected
        ~hint)

and let_mut_type_k
  t
  (scope : Scope.t)
  ~(at : Mode_rules.Expected.t)
  ~loc
  ~binder
  ~annot
  ~held_annot
  ~body
  ~k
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
  let entry_opt =
    Option.map (Source.Binder.binding_name binder) ~f:(fun name ->
      name, Scope.entry scope ~ident ~scheme:ty ~mode ~held)
  in
  let in_ =
    Env.with_bindings scope.locals (Option.to_list entry_opt) ~f:(fun () ->
      k (Option.map entry_opt ~f:snd))
  in
  node
    ~made:{ Typed.Expr.Made.none with made }
    (Let_mut { ident; annot; mode = held_annot; body; in_ })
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
  let_mut_type_k t scope ~at ~loc ~binder ~annot ~held_annot ~body ~k:(fun _ ->
    expr_type
      t
      scope
      ~at:(Mode_rules.Expected.whole at)
      ~expr:in_
      ?expected
      ~hint)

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
    let res =
      let modality =
        Mode_rules.path_modality (Scope.modes scope) modality ~loc
      in
      expr_node ~loc (Offset path) (Type.offset ~modality whole path.ty)
    in
    if not scope.check_modes
    then res
    else (
      match Package_sig.require_sized_result t scope.program.type_env whole with
      | Ok () -> res
      | Error error ->
        ignore
          (Scope.report scope (Typecheck_error.unification_error ~loc error)
           : Error_sink.Reported.t);
        expr_node ~loc (Error [ res ]) Type.error)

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
    let check_pointee pointee ~held =
      let addr_expr = address (root_node (Deref pointer) pointee) ~held in
      if (not scope.check_modes) || List.is_empty fields
      then addr_expr
      else (
        match addr_expr.desc with
        | Error _ -> addr_expr
        | _ ->
          (match
             Package_sig.require_sized_result t scope.program.type_env pointee
           with
           | Ok () -> addr_expr
           | Error error ->
             ignore
               (Scope.report
                  scope
                  (Typecheck_error.unification_error ~loc error)
                : Error_sink.Reported.t);
             node (Error [ addr_expr ]) Type.error))
    in
    match pointer.desc, Type.of_box pointer.ty, Type.of_ptr pointer.ty with
    | Error _, _, _ -> node (Error [ pointer ]) Type.error
    | _, Some contents, _ -> check_pointee contents ~held:None
    | _, None, Some (pointee, held) -> check_pointee pointee ~held:(Some held)
    | _, None, None ->
      let held = Mode_rules.fresh_held modes in
      let pointee = Scope.fresh_ty t scope in
      if Scope.unifies
           t
           scope
           ~ty1:pointer.ty
           ~ty2:(Type.ptr ~held pointee)
           ~loc:pointer.loc
      then check_pointee pointee ~held:(Some held)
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
  | Var _ ->
    address_var t scope ~at ~loc ~root ~fields ~address ~not_addressable
  | _ ->
    not_addressable
      ~children:[ discarded t scope place ]
      "only a place's address can be taken: a local variable, a pointee \
       ([p.*]), an array element ([a.[i]]), or a field of one"

and address_var
  t
  (scope : Scope.t)
  ~at
  ~loc
  ~root
  ~fields
  ~address
  ~not_addressable
  =
  let local_pkg_slot =
    match Source.Expr.view root with
    | Var (Path (path, _)) ->
      (match Pack_check.find_local_value scope path with
       | Some res -> Some (Syntax.Decl_path.to_string path, res)
       | None -> None)
    | _ -> None
  in
  match local_pkg_slot with
  | Some (_, Error err) -> expr_fail scope ~loc err
  | Some (name, Ok binding) ->
    Pack_check.local_address
      t
      scope
      ~at
      ~loc
      ~root_loc:(Source.Expr.loc root)
      ~name
      ~fields:(not (List.is_empty fields))
      binding
      ~address
      ~not_addressable
  | None ->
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
    (match entry with
     | None ->
       not_addressable
         ~children:[ discarded t scope root ]
         "only a local variable's address can be taken, not a toplevel's"
     | Some (name, entry) ->
       Uses.address_local_entry
         t
         scope
         ~at
         ~loc
         ~root_loc:(Source.Expr.loc root)
         ~name
         entry
         ~address
         ~not_addressable)

and assign_type t (scope : Scope.t) ~(at : Mode_rules.Expected.t) ~loc var value
  =
  let modes = Scope.modes scope in
  let node = expr_node ~loc in
  let fail = expr_fail scope ~loc in
  let discarded = discarded t scope in
  let local_assign =
    match var with
    | Path (path, _) ->
      (match Pack_check.find_local_value scope path with
       | Some res -> Some (Syntax.Decl_path.to_string path, res)
       | None -> None)
    | Ref _ -> None
  in
  match local_assign with
  | Some (_, Error err) -> fail ~children:[ discarded value ] err
  | Some (name, Ok binding) ->
    Pack_check.local_assign
      (pack_callbacks ())
      t
      scope
      ~at
      ~loc
      ~name
      binding
      ~value
  | None ->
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
      | Ref (Prim prim, _) ->
        Canonical_name.to_string (Prim.canonical_name prim)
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
          | Toplevel _, Path (path, _) ->
            Splice_subst.sealed_immutable scope ~path ~loc
          | Toplevel ident, Ref (_, views) ->
            Splice_subst.sealed_immutable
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
    (match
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
         | Bound (Toplevel ident)
         | Persistent (Toplevel ident)
         | By_symbol ident ->
           ( Typed.Toplevel_ident.to_string ident
           , ( (let toplevel =
                  Program_env.toplevel_of_ident scope.program ident
                in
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
       node (Assign (var_ref, views, value)) Type.unit)

and pack_callbacks () : Pack_check.Callbacks.t =
  { expr_type =
      (fun ?expected t scope ~at ~expr -> expr_type ?expected t scope ~at ~expr)
  ; check_expr = (fun t scope ~at ~expr ~ty -> check_expr t scope ~at ~expr ~ty)
  ; let_type_k = (fun t scope -> let_type_k t scope)
  ; let_mut_type_k
  ; seen_toplevel_entry
  ; toplevel_entry
  }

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
      ; yield_target = Outside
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
  let inner_scope =
    { scope with
      module_ = inner_module
    ; annotation_vars =
        Type_env.Annotation_vars.create
          scope.program.type_env
          ~module_:inner_module
          ~rank:scope.rank
    }
  in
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
        ; yield_target = Outside
        ; locks = { id = Fresh.id t; kind = Splice } :: scope.locks
        ; pending_splices = scope.pending_splices
        ; pending_implicits = scope.pending_implicits
        }
      , fun check -> Mode_rules.Splice.code ~code:quote.mode check )
    | None ->
      (* Run once checked, so of a binding group of its own. *)
      ( Scope.compile_time_outside scope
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
          Splice_subst.substitute_in_quote
            ~seen_toplevel_entry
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
      Type_env.without_active_implicit_modes
        scope.program.type_env
        ~f:(fun () ->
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
          Scope.settle_pending outside;
          code)
    in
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
              Splice_subst.substitute_outside_quotes
                ~seen_toplevel_entry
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

(* What exhaustiveness checking knows of the types of [scope], and how it names
   their declarations: relative to the innermost enclosing module that has them. *)
and coverage_info t (scope : Scope.t) =
  let subst_decl ~params ~args ty =
    if Compiled_sig.same_param_kinds params args
    then Compiled_sig.substitute_params t ~params ~args ty
    else ty
  in
  let type_decl type_name =
    Type_env.viewed_type_decl
      scope.program.type_env
      ~viewpoint:scope.module_
      type_name
  in
  let type_info : Exhaustiveness.Type_info.t =
    { variant_constructors =
        (fun type_name args ->
          match type_decl type_name with
          | Some { params; kind = Variant constructors; _ } ->
            Some
              (List.mapi
                 constructors
                 ~f:(fun index (ctor : Signature.Constructor.t) ->
                   ( { Typed.Constructor_ref.type_name
                     ; name = Canonical_name.create type_name.module_ ctor.name
                     ; index
                     ; views = []
                     }
                   , List.map ctor.args ~f:(subst_decl ~params ~args) )))
          | Some { kind = Record _ | Alias _ | Abstract | Abstract_unsized; _ }
          | None -> None)
    ; record_fields =
        (fun type_name args ->
          match type_decl type_name with
          | Some { params; kind = Record fields; _ } ->
            Some
              (List.map fields ~f:(fun (field : Signature.Field.t) ->
                 subst_decl ~params ~args field.ty))
          | Some { kind = Variant _ | Alias _ | Abstract | Abstract_unsized; _ }
          | None -> None)
    ; expand_alias =
        (fun type_name args ->
          match type_decl type_name with
          | Some { params; kind = Alias body; _ } ->
            Some (subst_decl ~params ~args body)
          | Some
              { kind = Variant _ | Record _ | Abstract | Abstract_unsized; _ }
          | None -> None)
    }
  in
  let name (decl : Canonical_name.t) =
    match decl.module_.root with
    | Prelude | Self _ | Local _ -> Canonical_name.to_string_hum decl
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
  type_info, name

(* Matches in generated code were checked where they were written, in quotes. *)
and report_coverage t (scope : Scope.t) ~loc ~scrutinee ~cases ~exception_cases =
  let type_info, name = coverage_info t scope in
  let { Exhaustiveness.Result.missing; unused } =
    Exhaustiveness.check_match ~type_info ~name ~scrutinee cases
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
    (Exhaustiveness.check_exception_arms ~type_info exception_cases)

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
            Variant_match.pattern_type
              t
              scope
              ~at
              handled
              ~pattern
              ~scrutinee:ty)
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
           (Pattern_check.pattern_type t scope ~at ~pattern ~expected:Type.exn)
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
     let cases = List.map cases ~f:fst in
     let exception_cases = List.map exception_cases ~f:fst in
     Scope.add_pending_check scope (fun () ->
       report_coverage
         t
         scope
         ~loc
         ~scrutinee:scrutinee.ty
         ~cases
         ~exception_cases)
   | Syntax _ | Generated _ | Decoded _ | Within_viewpoint _ -> ());
  let match_ = node (Match { scrutinee; cases; exception_cases }) result in
  if !patterns_failed then node (Error [ match_ ]) result else match_

(* [fun p => body] ([fun p =>> body] if [unboxed_closure]): an unboxed value,
   its frame holding what [body] captures, of a frame type of its own. *)
and coroutine_type
  ?literal
  t
  (scope : Scope.t)
  ~(at : Mode_rules.Expected.t)
  ~loc
  ~(arg : Source.Pattern.t)
  ~(arg_annot : Syntax.Annot.t)
  ~ret_annot
  ~body
  ~unboxed_closure
  =
  let modes = Scope.modes scope in
  let mark = Program_env.mark scope.program in
  let id, of_checked_literal =
    match literal with
    | Some id -> id, true
    | None -> Fresh.coroutine_id t ~loc, false
  in
  Option.iter
    arg_annot.ty
    ~f:(Type_env.Annotation_vars.pre_register_unsized scope.annotation_vars);
  Option.iter
    ret_annot
    ~f:(Type_env.Annotation_vars.pre_register_unsized scope.annotation_vars);
  let annotated = function
    | None -> Scope.fresh_ty t scope, None
    | Some annot ->
      (match Scope.elaborate_resolved scope annot with
       | Ok (ty, resolved) -> ty, Some resolved
       | Error error ->
         ignore (Scope.report scope error : Error_sink.Reported.t);
         Scope.fresh_ty t scope, None)
  in
  let arg_ty, arg_annot_ty = annotated arg_annot.ty in
  let body_ty, ret_annot = annotated ret_annot in
  (match Type_env.Annotation_vars.verify_unsized scope.annotation_vars with
   | Ok () -> ()
   | Error err -> ignore (Scope.report scope err : Error_sink.Reported.t));
  let arg_mode =
    Mode_rules.annotated modes arg_annot.mode ~var:(Scope.mode_var scope)
  in
  Program_env.add_parameter_mode scope.program arg_mode;
  let yield_mode = Scope.arrow_mode scope in
  let ret_mode = Scope.arrow_mode scope in
  let yield_ty, ret_ty =
    if unboxed_closure
    then body_ty, Type.never
    else Scope.fresh_ty t scope, body_ty
  in
  let ctx : Scope.Coroutine_ctx.t =
    { id
    ; arg_ty
    ; arg_mode
    ; yield_ty
    ; yield_mode
    ; ret_ty
    ; ret_mode
    ; unboxed_closure
    }
  in
  (* The body's implicit obligations, settled before its captures are known
     where their types are, as what they resolve to may be captured (a local
     instance); the others are the enclosing definition's. *)
  let body_implicits = Pending_implicits.create () in
  let members_at = Implicit_specialize.frame_members_at scope ~loc in
  let chosen = Chosen_modules.create () in
  let held_members : Frame_members.t =
    match members_at with
    | Replayed members -> members
    | Unrecorded | Decided_at _ -> Frame_members.every scope.instance_params
  in
  let pattern_body =
    Mode_rules.Coroutine.frame modes at ~loc (fun frame ->
      let inner =
        { (Scope.enter_closure t scope frame) with
          yield_target = Coroutine ctx
        ; params = { Scope.Param.ty = arg_ty; mode = arg_mode } :: scope.params
        ; pending_implicits = body_implicits
        ; chosen_into = chosen :: scope.chosen_into
        }
      in
      let modes = Scope.modes inner in
      let pattern, bindings =
        Variant_match.pattern_type
          t
          inner
          ~at
          Variant_match.empty
          ~pattern:arg
          ~scrutinee:arg_ty
      in
      let mark = Program_env.mark scope.program in
      Duplicates.report
        scope
        (List.map bindings ~f:(fun (var : Pattern_var.t) ->
           { Located.txt = Typed.Ident.to_string var.ident; loc = var.loc }))
        ~error:(fun name -> Duplicate_pattern_variable name);
      let pattern =
        if Scope.unifies t scope ~ty1:arg_ty ~ty2:pattern.ty ~loc:pattern.loc
           && Option.is_none
                (Program_env.reported_since scope.program ~since:mark)
        then (
          (match
             Variant_match.close
               t
               scope
               ~scrutinee:arg_ty
               ~loc:pattern.loc
               [ pattern ]
           with
           | Error error ->
             ignore (Scope.report scope error : Error_sink.Reported.t)
           | Ok () ->
             if not (Type.contains_error arg_ty)
             then (
               let type_info, name = coverage_info t scope in
               let { Exhaustiveness.Result.missing; unused = _ } =
                 Exhaustiveness.check_match
                   ~type_info
                   ~name
                   ~scrutinee:arg_ty
                   [ pattern ]
               in
               Option.iter missing ~f:(fun missing ->
                 ignore
                   (Scope.report
                      scope
                      (Typecheck_error.create
                         ~loc:pattern.loc
                         (Coroutine_parameter_not_exhaustive
                            (Exhaustiveness.Counterexample.to_string missing)))
                    : Error_sink.Reported.t))));
          pattern)
        else Typed.Pattern.error [ pattern ] ~loc:pattern.loc
      in
      let param_mode =
        Mode_shape.opaque (Mode_rules.Coroutine.param modes ~arg_mode ~loc)
      in
      let body_mode = if unboxed_closure then yield_mode else ret_mode in
      let body =
        Mode_rules.Coroutine.body
          modes
          ~res_mode:body_mode
          ~ty:body_ty
          (fun at ->
             Env.with_bindings
               inner.locals
               (List.map bindings ~f:(fun (var : Pattern_var.t) ->
                  let mode, shape =
                    Mode_rules.Binding.component
                      modes
                      param_mode
                      var.paths
                      ~loc:var.loc
                  in
                  ( Typed.Ident.to_string var.ident
                  , Scope.entry
                      inner
                      ~ident:var.ident
                      ~scheme:var.ty
                      ?shape
                      ~mode )))
               ~f:(fun () -> check_expr t inner ~at ~expr:body ~ty:body_ty))
      in
      ( pattern
      , Yielding_lets.check body ~report:(fun error ->
          ignore (Scope.report scope error : Error_sink.Reported.t))
      , instance_uses t inner ~loc ~held:held_members ))
  in
  let pattern, body, instance_uses = pattern_body in
  settle_body_implicits scope body_implicits;
  let captures_of body =
    Captures.run_time_free_locals
      ~bound:(Typed.Ident.Set.of_list (Typed.Pattern.idents pattern))
      ~in_scope:(fun _ -> true)
      body
  in
  let body_captures = captures_of body in
  let slots = instance_slots scope instance_uses in
  Scope.add_pending_check scope (fun () ->
    let late =
      List.filter (captures_of body) ~f:(fun ident ->
        not
          (List.mem body_captures ident ~equal:Typed.Ident.equal
           || List.exists slots ~f:(fun (slot : _ Typed.Expr.Instance_slot.t) ->
             Typed.Ident.equal slot.ident ident)))
    in
    if not (List.is_empty late)
    then
      ignore
        (Scope.report
           scope
           (Typecheck_error.create
              ~loc
              (Coroutine_late_capture
                 { captures = List.map late ~f:Typed.Ident.to_string }))
         : Error_sink.Reported.t));
  let reaches =
    Suspension_plan.reached ~captures:body_captures ~reaches:(fun ident ->
      Option.map
        (Hashtbl.find scope.program.polymorphic_locals ident)
        ~f:(fun (local : Polymorphic_local.t) -> local.reaches))
  in
  (* The generalised locals in scope the body may reach, whose instances it
     makes: kept for its frame's members, decided once they are out of scope. *)
  let polymorphic =
    List.filter_map (body_captures @ reaches) ~f:(fun ident ->
      Option.some_if (Suspension_plan.is_polymorphic ident) ident
      |> Option.bind ~f:(fun ident ->
        Option.map
          (Hashtbl.find scope.program.polymorphic_locals ident)
          ~f:(fun local -> ident, local)))
    |> Typed.Ident.Map.of_alist_exn
  in
  let held =
    match members_at with
    | Replayed _ | Unrecorded -> Held_instances.decided held_members
    | Decided_at _ -> Held_instances.undecided ()
  in
  let plan_holding slots =
    Suspension_plan.create
      ~id
      ~arg:pattern
      ~body
      ~reached:reaches
      ~instances:
        (List.map slots ~f:(fun (slot : _ Typed.Expr.Instance_slot.t) ->
           slot.ident))
      ~unboxed_closure
      ~stamps:scope.program.stamps
      ~level:scope.level
  in
  (* Until it is decided what the frame holds, it may hold every candidate. *)
  let plan =
    if Option.is_none (Program_env.reported_since scope.program ~since:mark)
    then Some (plan_holding slots)
    else None
  in
  let instances =
    List.map slots ~f:(fun (slot : _ Typed.Expr.Instance_slot.t) -> slot.ident)
  in
  (* A generalized local's generic variables are its own, instantiated where it
     is used, not the frame's; a value of an implicit argument is held by
     reference, whatever its type. *)
  let frame_ty ident =
    if Suspension_plan.is_polymorphic ident
       || List.mem instances ident ~equal:Typed.Ident.equal
    then None
    else Option.map (Typed.Ident.find_info ident) ~f:(fun info -> info.ty)
  in
  let captured =
    match plan with
    | Some plan -> Suspension_plan.captures plan
    | None ->
      instances
      @ List.filter (body_captures @ reaches) ~f:(fun ident ->
        not (List.mem instances ident ~equal:Typed.Ident.equal))
  in
  let base_args =
    [ arg_ty; yield_ty; ret_ty ] @ List.filter_map captured ~f:frame_ty
  in
  let side mode = Arrow_modes.Side.Var mode in
  let coroutine_modes : Coroutine_modes.t =
    if unboxed_closure
    then
      Coroutine_modes.unboxed_closure
        ~arg:(side arg_mode)
        ~yield:(side yield_mode)
    else { arg = side arg_mode; yield = side yield_mode; ret = side ret_mode }
  in
  let extension = Scope.fresh_ty t scope in
  let frame_args = base_args @ [ extension ] in
  let ty =
    Type.TCoroutine
      { arg = arg_ty
      ; yield = yield_ty
      ; ret = ret_ty
      ; frame = TFrame { id = Literal id; args = frame_args }
      ; modes = coroutine_modes
      }
  in
  let literal =
    expr_node
      ~loc
      (Coroutine
         { id
         ; arg = pattern
         ; arg_annot = { arg_annot with ty = arg_annot_ty }
         ; ret_annot
         ; unboxed_closure
         ; body
         ; reached = reaches
         ; instances = slots
         ; held
         })
      ty
  in
  Option.iter plan ~f:(fun plan ->
    check_suspensions scope plan;
    (match members_at with
     | Unrecorded | Replayed _ ->
       record_frame_info scope plan ~frame_args ~copy:of_checked_literal ~loc
     | Decided_at key ->
       (* Until the body's implicit arguments are chosen, the frame may hold
          every candidate, as the body's own uses of it see it (a [Copy] of it,
          in this check, which is never run); then what it decides. *)
       if not of_checked_literal
       then
         record_frame_info scope plan ~frame_args ~copy:of_checked_literal ~loc;
       Scope.add_pending_check scope (fun () ->
         (* What the body captures once the literals nested in it have decided
            what they hold. *)
         let captures = captures_of body in
         let reached =
           Suspension_plan.reached ~captures ~reaches:(fun ident ->
             Option.map
               (Map.find polymorphic ident)
               ~f:(fun (local : Polymorphic_local.t) -> local.reaches))
         in
         let members =
           Frame_members.decide
             scope.program
             scope.instance_params
             ~body
             ~captures:(captures @ reached)
             ~chosen
             ~polymorphic:
               (List.filter_map (captures @ reached) ~f:(Map.find polymorphic))
         in
         Program_env.record_frame_members scope.program key members;
         Held_instances.decide held members;
         record_frame_info
           scope
           (plan_holding (Typed.Expr.Instance_slot.held_exn slots held))
           ~frame_args
           ~copy:of_checked_literal
           ~loc));
    Scc_frame.add_frame_check
      scope.scc
      (Frame_recursion.Pending.create
         plan
         ~loc
         ~ty
         ~args:base_args
         ~extension
         ~instances:
           (List.map
              scope.instance_params
              ~f:(fun (param : Instance_param.t) : Frame_recursion.Instance.t ->
                { argument = param.argument.path
                ; type_ =
                    (fun (ref : Frames.Instance_type.t) ->
                      Option.map
                        (Local_module.find_type
                           param.argument
                           (List.map ref.segments ~f:Module_path.Segment.name
                            @ [ ref.name ]))
                        ~f:(fun name ->
                          Type_env.expand_aliases_for_viewpoint
                            t
                            scope.program.type_env
                            ~viewpoint:scope.module_
                            (Type.TCon (name, ref.args))))
                }))
         ~arg:pattern
         ~body));
  literal

(* [lower], the type of a specialisation of code to implicit arguments, is a
   subtype of [upper], the code's type at the call. The frame of a coroutine
   literal of the specialisation is of the code's own literal's type where
   [upper] has that: the two are laid out alike ([Frame_decl.same_shape]), as
   the literal's frame holds the arguments' values alike in every check
   ([instance_uses]) and its values have the types the code's have there
   ([same_held]), and frames of both are resumed through the frame
   ([Frames.mark_resumed_through_frame]). *)
and subtypes_specialisation
  ?(template : Toplevel_binding.t option)
  ?viewpoint
  t
  (scope : Scope.t)
  ~lower
  ~upper
  ~loc
  =
  let literals = Queue.create () in
  let in_upper = Coroutine_id.Hash_set.create () in
  let seal_failed (value : Canonical_name.t) =
    Option.is_some (Program_env.failed_seal scope.program value.module_)
  in
  let (Ok () : (unit, Nothing.t) Result.t) =
    Type.iter_frames_ty upper ~f:(fun frame ->
      (match frame with
       | Literal id -> Hash_set.add in_upper id
       | Sealed _ -> ());
      Ok ())
  in
  (* A sealed frame whose seal failed (already reported) has no implementation
     to stand for: only that frame is not compared, the rest of the type is. *)
  let upper =
    Type.rewrite_frames
      upper
      ~id:(fun () -> Fresh.id t)
      ~needs_rewrite:(function
        | Literal _ -> false
        | Sealed { value; _ } -> seal_failed value)
      ~rewrite_frame:(fun _ _ -> Scope.fresh_ty t scope)
  in
  let lower =
    Type.rewrite_frames
      lower
      ~id:(fun () -> Fresh.id t)
      ~needs_rewrite:(function
        | Literal id -> not (Hash_set.mem in_upper id)
        | Sealed _ -> false)
      ~rewrite_frame:(fun id args ->
        match id with
        | Literal literal ->
          let var = Scope.fresh_ty t scope in
          Queue.enqueue literals (var, literal, args);
          var
        | Sealed _ -> TFrame { id; args })
  in
  let subtypes ~lower ~upper =
    Scope.subtypes ?viewpoint t scope ~lower ~upper ~loc
  in
  let result = subtypes ~lower ~upper in
  let check_literal pending (var, literal, args) =
    let own = Type.TFrame { id = Literal literal; args } in
    match Type.canonical_ty var with
    | TFrame { id = Literal code; args = code_args }
      when not (Coroutine_id.equal code literal) ->
      let frames = scope.program.frames in
      let share () =
        match
          Frames.find_literal frames code, Frames.find_literal frames literal
        with
        | Some code_decl, Some decl
          when Frame_decl.same_shape code_decl decl
               && same_held t scope code_decl ~code_args decl ~args ->
          Frames.mark_resumed_through_frame frames code;
          Frames.mark_resumed_through_frame frames literal
        | Some code_decl, Some decl ->
          ignore
            (Scope.report
               scope
               (Typecheck_error.create
                  ~loc
                  (Specialised_coroutine_layout
                     { literal_loc = code.loc
                     ; held_apart =
                         List.dedup_and_sort
                           ~compare:String.compare
                           (code_decl.held_apart @ decl.held_apart)
                     }))
             : Error_sink.Reported.t)
        | None, _ | _, None -> ()
      in
      (match
         ( Frames.find_literal frames code
         , Frames.find_literal frames literal
         , Frames.instance_types frames code )
       with
       | Some _, Some _, Some _ -> share ()
       | None, _, _ | _, None, _ | _, _, None ->
         Pending_implicits.add_check pending share)
    | _ -> ignore (subtypes ~lower:own ~upper:var : bool)
  in
  (* During recursion the specialisation may finish first. Let the generic body
     determine its own frame before relating the two literals. *)
  match template with
  | Some { state = In_progress { body = None; pending_implicits; _ }; _ } ->
    if not (Queue.is_empty literals)
    then (
      Pending_implicits.add_check pending_implicits (fun () ->
        Queue.iter literals ~f:(check_literal pending_implicits));
      Pending_implicits.depend_on
        scope.pending_implicits
        ~outer:pending_implicits);
    result
  | _ ->
    Queue.iter literals ~f:(check_literal scope.pending_implicits);
    result

(* Whether [code]'s frame at [code_args] holds values of the same types, alike,
   as [literal]'s, a specialisation's copy of it, at [args]. *)
and same_held
  t
  (scope : Scope.t)
  (code_decl : Frame_decl.t)
  ~code_args
  (decl : Frame_decl.t)
  ~args
  =
  (* A local implicit function can be specialised before its enclosing component
     closes the generic frame. Open its parameter types at the call's arguments
     just as for an already closed frame. *)
  let code_decl =
    Frame_decl.abstract_self_types code_decl ~id:(fun () -> Fresh.id t)
  in
  let held_at (decl : Frame_decl.t) args =
    match
      Scheme.instantiate
        t
        ~rank:scope.rank
        (TTuple
           (TTuple decl.args
            :: List.map decl.held ~f:(fun (held : Frame_decl.Held.t) -> held.ty)
           ))
    with
    | TTuple (TTuple decl_args :: held) ->
      (match
         List.for_all2 decl_args args ~f:(fun ty1 ty2 ->
           Result.is_ok (Unify.unify_ty t ~ty1 ~ty2))
       with
       | Ok true -> Some (Array.of_list held)
       | Ok false | Unequal_lengths -> None)
    | _ -> None
  in
  (* Unifies only if they are the same: otherwise nothing it unified stays. *)
  Unify.atomically (fun () ->
    match held_at code_decl code_args, held_at decl args with
    | Some code_held, Some held ->
      (match
         List.for_all2
           (Frame_decl.cases code_decl)
           (Frame_decl.cases decl)
           ~f:(fun (_, code_indices) (_, indices) ->
             match
               List.for_all2 code_indices indices ~f:(fun code_index index ->
                 Result.is_ok
                   (Unify.unify_ty
                      t
                      ~ty1:code_held.(code_index)
                      ~ty2:held.(index)))
             with
             | Ok same -> same
             | Unequal_lengths -> false)
       with
       | Ok true -> Ok ()
       | Ok false | Unequal_lengths -> Error ())
    | None, _ | _, None -> Error ())
  |> Result.is_ok

(* [Frame_decl.held_apart] of a literal that captures [captures]. *)
and held_apart (scope : Scope.t) ~captures =
  List.concat_map scope.instance_params ~f:(fun (param : Instance_param.t) ->
    List.filter_map param.apart ~f:(fun path ->
      match Local_module.find_value scope.program param.argument path with
      | Some (Local { entry = { binder = Local ident; _ }; _ })
        when List.mem captures ident ~equal:Typed.Ident.equal
             && Suspension_plan.is_polymorphic ident ->
        Some (String.concat ~sep:"." (param.name :: path))
      | Some (Local _ | Package_slot _ | Toplevel _) | None -> None))

(* A use, where a coroutine's body is checked, of each value of the implicit
   arguments of the functions around it that its frame holds
   ([Typed.Expr.Desc.Coroutine]'s [instances]), as its body's own uses are: a
   local it captures, or what to bind outside it for it to capture. *)
and instance_uses t (inner : Scope.t) ~loc ~(held : Frame_members.t) =
  List.concat_map inner.instance_params ~f:(fun (param : Instance_param.t) ->
    let key = Instance_param.key param in
    Held_members.find_exn held key
    |> List.filter_map ~f:(fun path ->
      let name = String.concat ~sep:"." (param.name :: path) in
      match Local_module.find_value inner.program param.argument path with
      | None -> None
      | Some binding ->
        (match
           Pack_check.local_value_expr
             (pack_callbacks ())
             t
             inner
             ~at:(Mode_rules.Expected.fresh (Scope.modes inner))
             ~loc
             ~name
             binding
         with
         | Ok expr -> Some ((key, path), name, expr)
         | Error error ->
           ignore (Scope.report inner error : Error_sink.Reported.t);
           None)))

(* The slots of a coroutine's frame for [instance_uses]: a local, or a fresh one
   the literal binds to the use. *)
and instance_slots (scope : Scope.t) uses =
  List.map
    uses
    ~f:
      (fun
        (member, name, (expr : Typed.Expr.t))
        : Typed.Expr.t Typed.Expr.Instance_slot.t
      ->
      match expr.desc with
      | Var (Bound (Local ident), []) -> { member; ident; value = None }
      | _ ->
        let ident =
          Program_env.bind
            scope.program
            (Source.Binder.Name (Located.create ~loc:expr.loc name))
            expr.ty
            ~level:scope.level
        in
        { member; ident; value = Some expr })

(* Settles the obligations of a coroutine's body whose types are known, before
   its frame is laid out; forwards the others to [scope]'s. *)
and settle_body_implicits (scope : Scope.t) body_implicits =
  let rec loop () =
    match Pending_implicits.dequeue body_implicits with
    | None -> ()
    | Some (item : Pending_implicits.Item.t) ->
      (match item.defer_to_rank () with
       | None -> item.settle ~escaping_tys:None
       | Some _ -> Pending_implicits.add scope.pending_implicits item);
      loop ()
  in
  loop ();
  Pending_implicits.forward body_implicits ~outer:scope.pending_implicits

and extend_frames ?(implicit_params = []) t (scope : Scope.t) =
  Frame_recursion.extend
    ~implicit_params
    t
    ~frames:scope.program.frames
    (Scc_frame.frame_checks scope.scc)
    ~rank:scope.rank

and record_frame_info (scope : Scope.t) plan ~frame_args ~copy ~loc =
  (* What a resume of the frame gives, which engines lay out with it. *)
  ignore
    (Type_env.check_decl_if_safe scope.program.type_env Prelude_name.step
     : Signature.Type_decl.t option);
  let captures = Suspension_plan.captures plan in
  let captured_cell ident =
    match
      Env.find_binder
        scope.locals
        (Local ident)
        ~name:(Typed.Ident.to_string ident)
    with
    | Some entry -> Option.is_some entry.held
    | None -> false
  in
  let ready = Typed.Ident.Table.create () in
  let unfinished = Typed.Ident.Table.create () in
  let dependent =
    Set.union_list
      (module Typed.Ident)
      (List.map (Suspension_plan.suspensions plan) ~f:(fun s -> s.dependent))
  in
  let held = Queue.create () in
  let slot ~captured ~pending ident =
    let index = if pending then unfinished else ready in
    Hashtbl.find_or_add index ident ~default:(fun () ->
      let ty =
        match Typed.Ident.find_info ident with
        | Some info -> info.ty
        | None ->
          raise_s
            [%message
              "record_frame_info: a held local without an info"
                (ident : Typed.Ident.t)]
      in
      let storage : Frame_decl.Held.Storage.t =
        if pending
        then Pending
        else if Suspension_plan.is_instance plan ident
        then Instance
        else if Suspension_plan.is_polymorphic ident
        then Static
        else if (captured && captured_cell ident)
                || Suspension_plan.is_shared_cell plan ident
        then Cell
        else Value
      in
      Queue.enqueue
        held
        { Frame_decl.Held.ty
        ; storage
        ; depends_on_pending = Set.mem dependent ident
        };
      Queue.length held - 1)
  in
  let layout =
    { Frame_decl.Layout.captures =
        List.map captures ~f:(slot ~captured:true ~pending:false)
    ; live =
        List.map (Suspension_plan.suspensions plan) ~f:(fun s ->
          List.map s.live ~f:(fun ident ->
            slot ~captured:false ~pending:(Set.mem s.pending ident) ident))
    }
  in
  let id = Suspension_plan.coroutine_id plan in
  let decl =
    { Frame_decl.args = frame_args
    ; held = Queue.to_list held
    ; layout
    ; held_apart = held_apart scope ~captures
    }
  in
  if not copy
  then Frames.record_literal scope.program.frames id decl
  else (
    match Frames.record_copy scope.program.frames id decl with
    | Ok () -> ()
    | Error mismatch ->
      let recorded =
        match mismatch with
        | Other_literal { recorded } -> Some recorded
        | Other_shape -> None
      in
      ignore
        (Scope.report
           scope
           (Typecheck_error.create
              ~loc
              (Coroutine_copy_mismatch { literal_loc = id.loc; recorded }))
         : Error_sink.Reported.t))

(* What is live across a suspension is kept in the frame, between two resumes:
   it may not be local to either. *)
and check_suspensions (scope : Scope.t) plan =
  let modes = Scope.modes scope in
  List.iter (Suspension_plan.suspensions plan) ~f:(fun suspension ->
    List.iter suspension.live ~f:(fun ident ->
      match Typed.Ident.find_info ident with
      | Some { mode = Some mode; ty; _ } ->
        Mode_rules.Coroutine.live_across
          modes
          ~mode
          ~ty
          ~name:(Typed.Ident.to_string ident)
          ~suspension:suspension.loc
      | Some { mode = None; _ } | None ->
        raise_s
          [%message
            "check_suspensions: a live local without a mode"
              (ident : Typed.Ident.t)]))

(* Where a [yield] or [yield_from] at [loc] goes, if anywhere. *)
and yield_ctx (scope : Scope.t) ~loc (what : Typecheck_error.Yield_kind.t) =
  let error kind = Error (Typecheck_error.create ~loc kind) in
  match scope.yield_target with
  | Outside -> error (Yield_outside_coroutine what)
  | Behind_function function_loc ->
    error (Yield_across_function { what; function_loc })
  | Behind_region (region, region_loc) ->
    error (Yield_in_region { what; region; region_loc })
  | Coroutine { unboxed_closure = true; _ } ->
    error (Yield_in_unboxed_closure what)
  | Coroutine ctx -> Ok ctx

and yield_type t (scope : Scope.t) ~(at : Mode_rules.Expected.t) ~loc value =
  match yield_ctx scope ~loc Yield with
  | Error error ->
    expr_fail scope ~loc ~children:[ discarded t scope value ] error
  | Ok ctx ->
    let modes = Scope.modes scope in
    let value =
      Mode_rules.Coroutine.yielded
        modes
        at
        ~yield_mode:ctx.yield_mode
        ~ty:ctx.yield_ty
        ~loc
        (fun at -> check_expr t scope ~at ~expr:value ~ty:ctx.yield_ty)
    in
    Mode_rules.Coroutine.resumed
      modes
      at
      ~arg_mode:ctx.arg_mode
      ~ty:ctx.arg_ty
      ~loc;
    expr_node ~loc (Yield value) ctx.arg_ty

(* [yield_from child arg]: [child] is a coroutine, or a pointer to one, that
   takes what the enclosing one is resumed with and yields what it yields. *)
(* [C.resume] of the child's [Coroutine] instance [C], resolved from its type
   [content], and whether [C] is made at run time (a local module, or a
   functor's local application), not a static module. *)
and coroutine_resume t (scope : Scope.t) ~loc ~content ~resume_ty =
  let ob : Implicit_resolve.Obligation.t =
    { param_name = "C"
    ; sig_name = Some Prelude_name.coroutine
    ; named_sigs = Canonical_name.Set.singleton Prelude_name.coroutine
    ; targets = [ "t", content ]
    ; loc
    }
  in
  let ctx : Implicit_resolve.Context.t =
    { fresh = t
    ; program = scope.program
    ; viewpoint = scope.module_
    ; local_implicits = scope.local_implicits
    ; find_local_module_by_path = Scope.find_local_module_by_path scope
    ; rank = scope.rank
    ; fallback = Implicit_synth.create_fallback ~row_args:scope.row_args ()
    }
  in
  match
    Implicit_specialize.resolve_at_site scope ~slot:(Parameter 0) ~loc ctx ob
  with
  | Error error -> expr_fail scope ~loc error, false
  | Ok resolved ->
    let at = Mode_rules.Expected.fresh (Scope.modes scope) in
    let resume =
      materialize_resolved_as_local
        t
        scope
        ~at
        ~loc
        resolved
        ~k:(fun scope lm _ ->
          let binding =
            match Local_module.find_value scope.program lm [ "resume" ] with
            | Some binding -> binding
            | None ->
              raise_s
                [%message "coroutine_resume: a [Coroutine] without [resume]"]
          in
          match
            Pack_check.local_value_expr
              (pack_callbacks ())
              t
              scope
              ~at:(Mode_rules.Expected.fresh (Scope.modes scope))
              ~loc
              ~name:"resume"
              binding
          with
          | Error error -> expr_fail scope ~loc error
          | Ok value ->
            ignore
              (Scope.subtypes t scope ~lower:value.ty ~upper:resume_ty ~loc
               : bool);
            { value with ty = resume_ty })
    in
    (* As [expr_type] marks what is checked in a coroutine's body. *)
    let resume =
      { resume with
        made = { resume.made with at = Some (Mode_rules.Expected.mode at) }
      }
    in
    let static =
      match (Typed.Expr.unwrap resume).desc with
      | Var ((Bound (Toplevel _) | Persistent (Toplevel _)), _) -> true
      | _ -> Type.is_error resume.ty
    in
    resume, not static

and yield_from_type
  t
  (scope : Scope.t)
  ~(at : Mode_rules.Expected.t)
  ~loc
  child
  arg
  =
  match yield_ctx scope ~loc Yield_from with
  | Error error ->
    expr_fail
      scope
      ~loc
      ~children:[ discarded t scope child; discarded t scope arg ]
      error
  | Ok ctx ->
    let modes = Scope.modes scope in
    let child, child_mode =
      Mode_rules.Coroutine.child modes at ~loc (fun at ->
        expr_type t scope ~at ~expr:child)
    in
    let content, child_is_ptr =
      match Type.of_ptr child.ty with
      | Some (content, _) -> content, true
      | None -> child.ty, false
    in
    let is_coroutine =
      match Type.canonical_ty content with
      | TCoroutine _ | TVar _ -> true
      | ty -> Type.is_error ty
    in
    let is_user_coroutine =
      match Type.canonical_ty content with
      | TCon (con, _) ->
        Option.is_none (Builtin_type.find_kind con)
        && not (Canonical_name.equal con Prelude_name.box)
      | TPackage _ -> true
      | _ -> false
    in
    if (not is_coroutine) && is_user_coroutine
    then (
      (* Any [{C : Coroutine}]: resumed through the prelude's [resume], whose
         implicit argument is resolved from the child's type. *)
      if child_is_ptr
      then Mode_rules.Coroutine.through_pointer modes child_mode ~loc:child.loc;
      let ret_ty = Scope.fresh_ty t scope in
      (* As a built-in child's, of the modes [resume] takes its argument and
         gives its step at: the step holds both what is yielded and what is
         returned. *)
      let child_arg = Scope.arrow_mode scope in
      let child_step = Scope.arrow_mode scope in
      let arrow
        ?(arg_mode = Scope.arrow_mode scope)
        ?(res_mode = Scope.arrow_mode scope)
        arg
        res
        : Type.ty
        =
        TArrow
          ( arg
          , res
          , { arg = Var arg_mode
            ; res = Var res_mode
            ; curry = Var (Scope.arrow_mode scope)
            } )
      in
      let resume_ty =
        arrow
          (Type.ptr content)
          (arrow
             ~arg_mode:child_arg
             ~res_mode:child_step
             ctx.arg_ty
             (Type.TCon (Prelude_name.step, [ ATy ctx.yield_ty; ATy ret_ty ])))
      in
      Mode_rules.Coroutine.forwards
        modes
        ~child_arg
        ~child_yield:child_step
        ~arg_mode:ctx.arg_mode
        ~yield_mode:ctx.yield_mode
        ~loc;
      let arg =
        Mode_rules.Coroutine.child_arg
          modes
          at
          ~arg_mode:child_arg
          ~ty:ctx.arg_ty
          ~loc
          (fun at -> check_expr t scope ~at ~expr:arg ~ty:ctx.arg_ty)
      in
      Mode_rules.Coroutine.returned
        modes
        at
        ~ret_mode:child_step
        ~ty:ret_ty
        ~loc;
      let resume, local_instance =
        coroutine_resume t scope ~loc ~content ~resume_ty
      in
      expr_node
        ~loc
        (Yield_from
           { child
           ; child_is_ptr
           ; arg
           ; resume
           ; local_instance
           ; yield_ty = ctx.yield_ty
           })
        ret_ty)
    else if not is_coroutine
    then
      expr_fail
        scope
        ~loc:child.loc
        ~children:[ child; discarded t scope arg ]
        (Typecheck_error.create
           ~loc:child.loc
           (Yield_from_not_coroutine child.ty))
    else (
      if child_is_ptr
      then Mode_rules.Coroutine.through_pointer modes child_mode ~loc:child.loc;
      let child_arg = Scope.arrow_mode scope in
      let child_yield = Scope.arrow_mode scope in
      let child_ret = Scope.arrow_mode scope in
      let ret_ty = Scope.fresh_ty t scope in
      let expected : Type.ty =
        TCoroutine
          { arg = ctx.arg_ty
          ; yield = ctx.yield_ty
          ; ret = ret_ty
          ; frame = Scope.fresh_ty t scope
          ; modes =
              { arg = Var child_arg
              ; yield = Var child_yield
              ; ret = Var child_ret
              }
          }
      in
      let matches =
        Scope.subtypes t scope ~lower:content ~upper:expected ~loc:child.loc
      in
      Mode_rules.Coroutine.forwards
        modes
        ~child_arg
        ~child_yield
        ~arg_mode:ctx.arg_mode
        ~yield_mode:ctx.yield_mode
        ~loc;
      let arg =
        Mode_rules.Coroutine.child_arg
          modes
          at
          ~arg_mode:child_arg
          ~ty:ctx.arg_ty
          ~loc
          (fun at -> check_expr t scope ~at ~expr:arg ~ty:ctx.arg_ty)
      in
      Mode_rules.Coroutine.returned modes at ~ret_mode:child_ret ~ty:ret_ty ~loc;
      let resume =
        expr_node
          ~loc
          (Var (Intrinsic Coroutine_resume, []))
          (Type.arrow
             (Type.ptr content)
             (Type.arrow
                ctx.arg_ty
                (Type.TCon (Prelude_name.step, [ ATy ctx.yield_ty; ATy ret_ty ]))))
      in
      let node =
        expr_node
          ~loc
          (Yield_from
             { child
             ; child_is_ptr
             ; arg
             ; local_instance = false
             ; resume
             ; yield_ty = ctx.yield_ty
             })
          ret_ty
      in
      if matches then node else expr_node ~loc (Error [ node ]) Type.error)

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
    Compile_time.ensure_body_splice_ok
      scope
      ~loc
      ~code_syntax
      ~ensure_body:(fun () -> ensure_body_toplevels t scope)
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
  let scope, generated =
    match scope.functor_body_site with
    | None -> scope, generated
    | Some parent ->
      let generated, index =
        Implicit_specialize.index_sites ~parent generated
      in
      ( { scope with functor_body_sites = Some index; functor_body_site = None }
      , generated )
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

and apply_macro_type
  ?expected
  ~hint
  t
  (scope : Scope.t)
  ~(at : Mode_rules.Expected.t)
  ~loc
  (macro : Syntax.Macro.t)
  (inner : Syntax.Expr.t)
  =
  let max_expr_macro_depth = 64 in
  let node = expr_node ~loc in
  let fail = expr_fail scope ~loc in
  if scope.macro_depth >= max_expr_macro_depth
  then
    fail
      (Typecheck_error.create
         ~loc
         (Malformed_syntax_splice
            (Error.of_string
               (sprintf
                  "Expression macro expansion exceeded maximum depth (%d)"
                  max_expr_macro_depth))))
      ~children:[]
  else (
    let program = scope.program in
    let macro_expr = Syntax.Macro.to_expr macro in
    let code_syntax = Some macro_expr in
    let step = if scope.macro_depth = 0 then [] else [ scope.macro_depth ] in
    let macro_ty =
      Type.arrow
        (Generated_syntax.ty Generated_syntax.Expr)
        (Generated_syntax.ty Generated_syntax.Expr)
    in
    let mark = Program_env.mark program in
    let macro_typed, outside_level =
      Type_env.without_active_implicit_modes program.type_env ~f:(fun () ->
        match scope.quote with
        | None ->
          let outside = Scope.compile_time_outside scope in
          let outside, macro_expr =
            match scope.functor_body_site with
            | None -> outside, macro_expr
            | Some parent ->
              let macro_expr, index =
                Implicit_specialize.index_sites
                  ~parent:(-1 :: parent)
                  macro_expr
              in
              ( { outside with
                  functor_body_sites = Some index
                ; functor_body_site = None
                }
              , macro_expr )
          in
          let checked =
            check_expr
              t
              outside
              ~at:(Mode_rules.Expected.fresh (Scope.modes outside))
              ~expr:(Source.Expr.Syntax macro_expr)
              ~ty:macro_ty
          in
          Scope.settle_pending outside;
          checked, outside.level
        | Some _ ->
          let outside =
            Code_scope.toplevel_scope
              t
              program
              scope.module_
              ~level:(-1)
              ~in_expect_test:false
          in
          let outside, macro_expr =
            if Module_scope.in_instance scope.module_
               || Module_scope.in_functor_body scope.module_
            then (
              let macro_expr, index =
                Implicit_specialize.index_sites macro_expr
              in
              ( { outside with
                  functor_body_binding = "$splice"
                ; functor_body_sites = Some index
                ; functor_body_site = None
                }
              , macro_expr ))
            else outside, macro_expr
          in
          let checked =
            Code_scope.checking_code t outside (fun () ->
              check_expr
                t
                outside
                ~at:(Mode_rules.Expected.fresh (Scope.modes outside))
                ~expr:(Source.Expr.Syntax macro_expr)
                ~ty:macro_ty)
          in
          Scc_finish.finish_code_frames t outside.program outside.scc;
          Scc_frame.hand_over outside.scc;
          checked, outside.level)
    in
    Var_layout.check_waiting (Type_env.layouts program.type_env);
    let failed =
      match Program_env.reported_since program ~since:mark with
      | Some _ as reported -> reported
      | None ->
        Option.some_if
          (Typed.Expr.has_error macro_typed)
          (Error_sink.Reported.assume Error_type)
    in
    match failed with
    | Some reported ->
      Program_env.record_splice_failure
        program
        ~viewpoint:scope.module_
        ~loc
        ~code:code_syntax
        ~step
        reported;
      node (Error [ macro_typed ]) Type.error
    | None ->
      let record_failure =
        Result.map_error ~f:(fun error ->
          let reported = Scope.report scope error in
          Program_env.record_splice_failure
            program
            ~viewpoint:scope.module_
            ~loc
            ~code:code_syntax
            ~step
            reported;
          Typecheck_error.already_reported reported)
      in
      let expanded =
        let%bind.Result () =
          Compile_time.ensure_body_splice_ok
            scope
            ~loc
            ~code_syntax
            ~step
            ~ensure_body:(fun () -> ensure_body_toplevels t scope)
        in
        Type_env.ensure_expr_types program.type_env macro_typed;
        let%bind.Result fn =
          Program_env.at_compile_time
            ~viewpoint:scope.module_
            ~loc
            program
            (fun ~reflect ->
              Interpreter.run
                program.interpreter
                ~viewpoint:(Module_scope.path scope.module_)
                macro_typed
                ~level:outside_level
                ~reflect)
            ~error:(fun error ->
              Typecheck_error.create
                ~loc
                (Splice_evaluation_failed { code = macro_typed; error }))
          |> record_failure
        in
        let%map.Result generated =
          Program_env.at_compile_time
            ~viewpoint:scope.module_
            ~loc
            program
            (fun ~reflect ->
              Interpreter.apply_syntax
                program.interpreter
                ~viewpoint:(Module_scope.path scope.module_)
                fn
                ~input_kind:Generated_syntax.Expr
                ~input:inner
                ~output_kind:Generated_syntax.Expr
                ~loc
                ~reflect)
            ~error:(fun error ->
              Typecheck_error.create
                ~loc
                (Splice_evaluation_failed { code = macro_typed; error }))
          |> record_failure
        in
        let generated = Relocate.preserve_expr ~origin:inner generated in
        let scope, generated =
          match scope.functor_body_site with
          | None -> scope, generated
          | Some parent ->
            let generated, index =
              Implicit_specialize.index_sites ~parent generated
            in
            ( { scope with
                functor_body_sites = Some index
              ; functor_body_site = None
              }
            , generated )
        in
        Program_env.record_splice
          program
          ~viewpoint:scope.module_
          ~loc
          ~code:code_syntax
          ~step
          (Expr generated);
        Hashtbl.set
          program.syntax_splices
          ~key:loc
          ~data:{ splice = loc; generated };
        let scope =
          { scope with
            syntax_splice = Some { splice = loc; generated }
          ; macro_depth = scope.macro_depth + 1
          }
        in
        let expr = Source.Expr.Syntax generated in
        match expected with
        | Some ty when Expectation.is_required hint ->
          check_expr t scope ~at ~expr ~ty
        | Some _ | None -> expr_type t scope ~at ~expr ?expected ~hint
      in
      (match expanded with
       | Error error -> fail error ~children:[ macro_typed ]
       | Ok expansion ->
         (match scope.quote with
          | None ->
            node
              (Toplevel_splice { code = macro_typed; expansion })
              expansion.ty
          | Some _ ->
            Queue.enqueue program.declaration_splices macro_typed;
            expansion)))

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
    Compile_time.ensure_body_splice_ok
      scope
      ~loc
      ~code_syntax
      ~ensure_body:(fun () -> ensure_body_toplevels t scope)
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
        let rank = Int.max scope.rank (max_local_rank_of_typed generated) in
        let scope =
          { scope with
            rank
          ; annotation_vars =
              Type_env.Annotation_vars.create
                scope.program.type_env
                ~module_:scope.module_
                ~rank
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
          ; yielding = false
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
      Splice_subst.may_be_assigned t scope binder ~views
    | Var (By_symbol ident, views) ->
      Splice_subst.may_be_assigned t scope (Toplevel ident) ~views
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
  let constrain_assigned = Splice_subst.constrain_assigned t scope in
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
;;

let compile_time_check_expr t scope ~at ~expr ~ty =
  check_expr t scope ~at ~expr ~ty
;;

module Path_key = struct
  type t = string list [@@deriving compare, sexp_of]

  include functor Comparable.Make_plain
end

module Checked = struct
  type sealed_implementations = Signature.t Path_key.Map.t

  type implicit_env =
    { fresh : Fresh.t
    ; program_env : Program_env.t
    ; root : Module_scope.t
    }

  type t =
    { signature : Signature.t
    ; sealed_implementations : sealed_implementations
    ; implicits : implicit_env
    ; program : Typed.Program.t
    ; expansions : Expansion.t list
    ; references : (Loc.t * Name_reference.t) list option
    ; crosses_access : Type.ty -> bool
    ; warnings : Typecheck_error.t list
    ; crosses : Type.ty -> bool
    ; frame_ability : Type.ty -> Frame_ability.t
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

  let scope_at_path { root; _ } path =
    let target =
      Module_path.append
        (Module_scope.path root)
        (List.map path ~f:(fun name -> Module_path.Segment.Name name))
    in
    Module_scope.at_path root target |> Option.value ~default:root
  ;;

  let lexical_implicits ?sig_name ~path t =
    let scope = scope_at_path t.implicits path in
    Implicit_env.lexical_implicits
      ?sig_name
      t.implicits.fresh
      t.implicits.program_env
      scope
  ;;

  let companion_implicits ?sig_name ~viewpoint t type_module =
    let viewpoint = scope_at_path t.implicits viewpoint in
    Implicit_env.companion_implicits
      ?sig_name
      t.implicits.fresh
      t.implicits.program_env
      ~viewpoint
      type_module
  ;;
end

module Failed = struct
  type t =
    { errors : Typecheck_error.t list
    ; partial : Checked.t
    }
end

let check_expect_test t program module_ ~name ~body ~loc ~generated =
  let scope =
    Code_scope.toplevel_scope
      ?generated
      t
      program
      module_
      ~level:0
      ~in_expect_test:true
  in
  let at = Mode_rules.Expected.fresh (Scope.modes scope) in
  let body =
    Code_scope.checking_code t scope (fun () ->
      check_expr t scope ~at ~expr:(Source.Expr.Syntax body) ~ty:Type.unit)
  in
  { Typed.Expect_test.name; body; loc; generated = Option.is_some generated }
;;

let check_bench t program module_ ~name ~param ~body ~loc ~generated =
  let scope =
    Code_scope.toplevel_scope
      ?generated
      t
      program
      module_
      ~level:0
      ~in_expect_test:false
  in
  let at = Mode_rules.Expected.fresh (Scope.modes scope) in
  Code_scope.checking_code t scope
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
  Type_env.without_active_implicit_modes program.type_env ~f:(fun () ->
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
            Package_sig.with_sized_ctx t program.type_env ~f:(fun () ->
              Splice_seal.Late.within program.late_splice_entries ~f:(fun () ->
                let scope =
                  Code_scope.toplevel_scope
                    t
                    program
                    module_
                    ~level
                    ~in_expect_test:false
                in
                let at = Mode_rules.Expected.fresh (Scope.modes scope) in
                let loc = Run_code.Expr.loc expr in
                Code_scope.checking_code t scope (fun () ->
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
                           let rank =
                             Int.max scope.rank (max_local_rank_of_typed expr)
                           in
                           let scope =
                             { scope with
                               rank
                             ; annotation_vars =
                                 Type_env.Annotation_vars.create
                                   scope.program.type_env
                                   ~module_:scope.module_
                                   ~rank
                             }
                           in
                           check_expr t scope ~at ~expr:(Generated expr) ~ty))
                  | Decoded { code; poly_captures } ->
                    let recorded = Source.Recorded.create code t in
                    let cap_array = Array.of_list code.captures in
                    let entries =
                      Array.create ~len:(Array.length cap_array) None
                    in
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
                            let ty, modes =
                              Map.find_exn poly_captures poly_id
                            in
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
                         let rank =
                           Array.fold
                             code.instances
                             ~init:scope.rank
                             ~f:(fun acc table ->
                               Int.max acc (max_local_rank_of_type_table table))
                         in
                         let scope =
                           { scope with
                             rank
                           ; annotation_vars =
                               Type_env.Annotation_vars.create
                                 scope.program.type_env
                                 ~module_:scope.module_
                                 ~rank
                           }
                         in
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
                           ~ty))))))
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
                       (Typecheck_error.message error)))))))
;;

let sig_match_callbacks : Sig_match.Callbacks.t =
  { toplevel_scope =
      (fun t program viewpoint ->
        Code_scope.toplevel_scope
          t
          program
          viewpoint
          ~level:0
          ~in_expect_test:false)
  ; checking_code = Code_scope.checking_code
  ; seen_toplevel_entry
  }
;;

let rec failed_seal_in_ancestors
  (program : Program_env.t)
  (path : Module_path.t)
  =
  match Program_env.failed_seal_witness program path with
  | Some _ as found -> found
  | None ->
    (match Module_path.split_last path with
     | Some (parent, _) -> failed_seal_in_ancestors program parent
     | None -> None)
;;

(* Checks the sealed module [name] of [module_] against its signature: a sealed
   module's body (or a functor's, its result) from within it, and a sealed
   alias's target as the alias's module sees it, through the target's own seals. *)
let match_seal t (program : Program_env.t) module_ ~name =
  let sealed = Module_scope.enter module_ name in
  if (not
        (Hash_set.strict_add program.matched_seals (Module_scope.path sealed)
         |> Hash_set.Ok_or_duplicate.is_ok))
     || Module_scope.is_declared sealed
     || Option.is_some
          (Program_env.failed_seal_witness program (Module_scope.path sealed))
  then ()
  else
    Program_env.matching_seal program (Module_scope.path sealed) ~f:(fun () ->
      Option.iter
        (Compiled_sig_elab.compile_seal t program sealed)
        ~f:(fun { uninstantiated; instantiated } ->
          match
            ( Module_scope.resolve_alias module_ name
            , Module_scope.alias_source module_ name )
          with
          | Ok None, _ ->
            let is_param_implicit =
              match Module_scope.implicit_module_info sealed with
              | Some { type_params = _ :: _; _ }
              | Some { implicit_params = _ :: _; _ } -> true
              | _ -> false
            in
            let path =
              (* No path names a functor's or parameterised implicit's members. *)
              match
                ( Module_scope.functor_params module_ (Name name)
                , Module_scope.in_functor_body module_
                , is_param_implicit )
              with
              | Some _, _, _ | _, true, _ | _, _, true -> None
              | None, false, false ->
                Module_scope.root_path sealed (Module_scope.path sealed)
            in
            Sig_match.match_sig
              ~frames_at:(Module_scope.path sealed)
              ~loc:(Module_scope.loc sealed)
              sig_match_callbacks
              t
              program
              ~viewpoint:sealed
              ~path
              sealed
              instantiated
          | Ok (Some _), Some _
            when Option.is_some
                   (Module_scope.functor_params module_ (Name name)) ->
            (* A view of a functor: its signature's functor type is matched with
               the seal declaring it. *)
            ()
          | Ok (Some target), Some (_, path)
            when Module_scope.in_cut target
                 && Compiled_sig.has_values instantiated ->
            (* Reported once, here: not its values the signature describes, nor
               their uses through it. Maybe in an instance, whose errors are
               muted. *)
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
                let target_sig =
                  Compiled_sig.instantiate_top_at
                    t
                    ~target:(Module_scope.path target)
                    ~frames_at:(Module_scope.path sealed)
                    uninstantiated
                in
                Sig_match.match_module
                  ~frames_at:(Module_scope.path sealed)
                  ~loc:(Module_scope.loc sealed)
                  sig_match_callbacks
                  t
                  program
                  ~viewpoint:from
                  ~path:(Some path)
                  target
                  target_sig)
          | Ok (Some _), None | Error _, _ -> ()))
;;

(* Matches the seal that seals [frame] ([Program_env.match_frame_seal]): of the
   module whose value it is a frame of, or, for a functor instance's value, of
   the instance by the functor's result signature, as its own code (with its own
   frames) implements it. *)
(* The signature the module at [path] is sealed by: its own, or, for a functor
   instance, its functor's result, or as an enclosing module's signature
   describes it. *)
let rec sealing_signature t (program : Program_env.t) ~viewpoint path =
  match
    Option.bind
      (Module_scope.at_path viewpoint path)
      ~f:(Compiled_sig_elab.compile_seal t program)
  with
  | Some { instantiated; _ } -> Some instantiated
  | None ->
    (match Module_path.split_last path with
     | Some (_, Apply _) -> instance_signature t program ~viewpoint path
     | Some (parent, segment) ->
       let%bind.Option sig_ = sealing_signature t program ~viewpoint parent in
       Compiled_sig.descend t sig_ [ segment ]
     | None -> None)

and instance_signature t program ~viewpoint path =
  match Module_path.split_last path with
  | Some (parent, Apply (functor_, args)) ->
    let functor_path = Module_path.child parent functor_ in
    let%bind.Option functor_sig =
      sealing_signature t program ~viewpoint functor_path
    in
    (match functor_sig with
     | Functor _ -> Compiled_sig.apply t functor_sig ~args ~at:path
     | Sig _ ->
       (* The functor's own seal, of its result: of its body's paths. *)
       Some
         (Compiled_sig.substitute_paths t [ functor_path, path ] functor_sig
          |> Compiled_sig.instantiate_top t ~target:path))
  | Some (_, (Name _ | Struct_arg _)) | None -> None
;;

let match_frame_seal t (program : Program_env.t) ~viewpoint (frame : Frame_id.t)
  =
  (* Whether the values of the sealed module [module_] are inferred, checking
     those not checked yet: a seal is matched against them generalised. The code
     being checked depends on those still being inferred (its use of the frame's
     instance waits for them): it is part of their component, whose finishing
     fills its deferred instances. *)
  let values_inferred module_ =
    Module_scope.values_inferred module_
    ||
    (List.iter
       (Program_env.module_values program (Module_scope.path module_))
       ~f:(fun toplevel ->
         let toplevel = force toplevel in
         match toplevel.state with
         | Unchecked ->
           let child = check_toplevel t program toplevel in
           Option.iter (Program_env.innermost_open_check program) ~f:(fun scc ->
             Scc_frame.absorb scc ~child)
         | In_progress { index; _ } ->
           Option.iter (Program_env.innermost_open_check program) ~f:(fun scc ->
             Scc_frame.depends_on scc ~lowlink:index)
         | Done _ -> ());
     Module_scope.values_inferred module_)
  in
  let match_instance path =
    if Hash_set.strict_add program.matched_seals path
       |> Hash_set.Ok_or_duplicate.is_ok
    then
      Option.iter (Module_scope.at_path viewpoint path) ~f:(fun instance ->
        Option.iter
          (instance_signature t program ~viewpoint path)
          ~f:(fun instantiated ->
            (* Its errors are the functor's, reported where it is checked; if
               not, muted, they fail the program ([check]). *)
            Program_env.matching_seal program path ~f:(fun () ->
              Program_env.with_muted program true ~f:(fun () ->
                Sig_match.match_sig
                  ~frames_at:path
                  ~loc:(Module_scope.loc instance)
                  sig_match_callbacks
                  t
                  program
                  ~viewpoint:instance
                  ~path:None
                  instance
                  instantiated))))
  in
  (* A functor instance's parameter: its frames are its argument's, as the
     parameter's signature seals them. *)
  let match_parameter path ~parent ~param =
    match Module_path.split_last parent with
    | Some (functor_parent, Apply (Name functor_name, args))
      when Hash_set.strict_add program.matched_seals path
           |> Hash_set.Ok_or_duplicate.is_ok ->
      Option.iter
        (let%bind.Option functor_parent =
           Module_scope.at_path viewpoint functor_parent
         in
         Module_scope.seen_functor ~viewer:viewpoint functor_parent functor_name)
        ~f:(fun (source, _) ->
          match
            Compiled_sig_elab.application_param_sigs
              t
              program
              ~source
              ~arg_paths:args
          with
          | Error _ -> ()
          | Ok param_sigs ->
            List.iter2_exn param_sigs args ~f:(fun (name, compiled_sig) arg ->
              if String.equal name param
              then
                Option.iter (Module_scope.at_path viewpoint arg) ~f:(fun arg ->
                  Sig_match.witness_parameter_frames
                    sig_match_callbacks
                    t
                    program
                    ~viewpoint
                    ~loc:(Module_scope.loc arg)
                    ~param_path:path
                    arg
                    compiled_sig)))
    | _ -> ()
  in
  (* The seal of the module or functor instance that [path] is in, outermost
     first: an enclosing module's signature may seal its submodules'. *)
  let rec match_within (path : Module_path.t) =
    let found () = Option.is_some (Frames.find_sealed program.frames frame) in
    let ready =
      match Module_path.split_last path with
      | Some (parent, _) -> match_within parent
      | None -> `Ready
    in
    match ready with
    | `Not_ready -> `Not_ready
    | `Ready when found () -> `Ready
    | `Ready ->
      (* A seal is matched against its module's generalised types, not those of
         a recursive component still being checked (which a use within it would
         see). *)
      let sealed =
        match Module_path.split_last path with
        | Some (parent, Name name) ->
          let%bind.Option parent = Module_scope.at_path viewpoint parent in
          Option.some_if
            (Module_scope.has_sealed_submodule parent name)
            (parent, name, Module_scope.enter parent name)
        | Some (_, (Apply _ | Struct_arg _)) | None -> None
      in
      (match sealed with
       | Some (parent, name, module_) ->
         if values_inferred module_
         then (
           match_seal t program parent ~name;
           `Ready)
         else `Not_ready
       | None ->
         (match Module_path.split_last path with
          | Some (_, Apply _) -> match_instance path
          | Some (parent, Name param) -> match_parameter path ~parent ~param
          | Some (_, Struct_arg _) | None -> ());
         `Ready)
  in
  match frame with
  | Literal _ -> `Ready
  | Sealed { value; _ } -> match_within value.module_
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
(* Registers a single [implicit module] declaration into
   [program.implicit_store] on demand (idempotent and cycle-guarded, enabling
   order-independent forward references and companion lookups). *)
let register_implicit_module
  t
  (program : Program_env.t)
  ~parent
  ~name
  ~loc
  (sub : Module_scope.t)
  =
  let sub_path = Module_scope.path sub in
  if (not (Hash_set.mem program.registered_implicit_modules sub_path))
     && not (Hash_set.mem program.registering_implicit_modules sub_path)
  then (
    Hash_set.add program.registering_implicit_modules sub_path;
    Exn.protect
      ~finally:(fun () ->
        Hash_set.remove program.registering_implicit_modules sub_path;
        Hash_set.add program.registered_implicit_modules sub_path)
      ~f:(fun () ->
        match Module_scope.implicit_module_info sub with
        | None -> ()
        | Some { compiled_item = Some im; _ } ->
          Implicit_entry.Store.register
            program.implicit_store
            ~parent:(Module_scope.path parent)
            (Implicit_entry.of_compiled_item
               ~parent:(Module_scope.path parent)
               im)
        | Some { type_params; implicit_params; mty; rhs; fallback; _ } ->
          let report error =
            Program_env.report program (Module_scope.within parent error)
          in
          let rigid_params =
            if List.is_empty type_params
            then []
            else Compiled_sig_elab.ensure_implicit_type_params program sub
          in
          let missing_struct_sig =
            match rhs, mty with
            | Some (Implicit_struct _), None ->
              ignore
                (report
                   (Typecheck_error.create
                      ~loc
                      (Implicit_module_missing_sig name))
                 : Error_sink.Reported.t);
              true
            | _ -> false
          in
          if not missing_struct_sig
          then (
            let rev_param_subs = ref [] in
            let compiled_params =
              List.filter_map implicit_params ~f:(fun (pname, pmty) ->
                let pmod = Module_scope.enter sub pname.txt in
                let ppath = Module_scope.path pmod in
                let%map.Option p_seal =
                  Compiled_sig_elab.report_seal_errors t program pmod ~report
                in
                let psig =
                  Compiled_sig.substitute_paths
                    t
                    (List.rev !rev_param_subs)
                    p_seal.instantiated
                in
                (match psig with
                 | Functor _ ->
                   ignore
                     (report
                        (Typecheck_error.create
                           ~loc:pmty.loc
                           Implicit_functor_sig)
                      : Error_sink.Reported.t)
                 | Sig _ -> ());
                let pid = Program_env.fresh_self_id program in
                let pself = Module_path.self pid [] in
                let psig =
                  Compiled_sig.substitute_paths t [ ppath, pself ] psig
                in
                rev_param_subs := (ppath, pself) :: !rev_param_subs;
                { Compiled_sig.Param.name = pname.txt
                ; self = pid
                ; sig_ = psig
                ; loc = pname.loc
                })
            in
            let param_subs = List.rev !rev_param_subs in
            let result_sig_opt =
              match mty with
              | Some mty_syn ->
                let%map.Option res_seal =
                  Compiled_sig_elab.report_seal_errors t program sub ~report
                in
                let rsig =
                  Compiled_sig.substitute_paths
                    t
                    param_subs
                    res_seal.instantiated
                in
                (match rsig with
                 | Functor _ ->
                   ignore
                     (report
                        (Typecheck_error.create
                           ~loc:mty_syn.loc
                           Implicit_functor_sig)
                      : Error_sink.Reported.t)
                 | Sig _ -> ());
                rsig, [], []
              | None ->
                (match Module_scope.resolve_alias parent name with
                 | Error _ | Ok None -> None
                 | Ok (Some target) ->
                   (match
                      Implicit_env.alias_target
                        t
                        program
                        ~viewpoint:parent
                        target
                    with
                    | Some (rsig, target_type_params, target_implicit_params) ->
                      if (not (List.is_empty compiled_params))
                         && not (List.is_empty target_implicit_params)
                      then (
                        ignore
                          (report
                             (Typecheck_error.create ~loc Implicit_functor_sig)
                           : Error_sink.Reported.t);
                        None)
                      else (
                        let target_implicit_params =
                          List.map target_implicit_params ~f:(fun p ->
                            { p with
                              sig_ =
                                Compiled_sig.substitute_paths
                                  t
                                  param_subs
                                  p.sig_
                            })
                        in
                        Some
                          ( Compiled_sig.substitute_paths t param_subs rsig
                          , target_type_params
                          , target_implicit_params ))
                    | None ->
                      ignore
                        (report
                           (Typecheck_error.create
                              ~loc
                              (Implicit_module_no_named_sig { name }))
                         : Error_sink.Reported.t);
                      None))
            in
            Option.iter
              result_sig_opt
              ~f:
                (fun
                  (raw_res_sig, target_type_params, target_implicit_params) ->
                (match raw_res_sig with
                 | Sig _
                   when (not (Compiled_sig.is_dropped raw_res_sig))
                        && Option.is_none (Compiled_sig.witness raw_res_sig)
                        && Set.is_empty (Compiled_sig.named_sigs raw_res_sig) ->
                   ignore
                     (report
                        (Typecheck_error.create
                           ~loc
                           (Implicit_module_no_named_sig { name }))
                      : Error_sink.Reported.t)
                 | Sig _ | Functor _ -> ());
                let compiled_params =
                  compiled_params @ target_implicit_params
                in
                let compiled_type_params, compiled_params, result_sig =
                  if List.is_empty rigid_params
                  then target_type_params, compiled_params, raw_res_sig
                  else (
                    let cn_to_var = Canonical_name.Table.create () in
                    let gen_params =
                      List.map rigid_params ~f:(function
                        | Type_env.Implicit_param.Ty (pname, cn, _ty) ->
                          let v =
                            Type.TVar (Type.Var.create (Fresh.id t) Generic)
                          in
                          Hashtbl.set cn_to_var ~key:cn ~data:v;
                          pname, Type.ATy v
                        | Mode (pname, mv) ->
                          pname, Type.AMode (Mode_arg.Var mv))
                    in
                    let replace_ty ty =
                      Compiled_sig.rewrite_ty_cons
                        t
                        ~needs_rewrite:(Hashtbl.mem cn_to_var)
                        ~rewrite_con:(fun cn args ->
                          match Hashtbl.find cn_to_var cn, args with
                          | Some v, [] -> `Replace v
                          | _ -> `Unchanged)
                        ty
                    in
                    let compiled_params =
                      List.map compiled_params ~f:(fun p ->
                        { p with
                          sig_ = Compiled_sig.map_types replace_ty p.sig_
                        })
                    in
                    let result_sig =
                      Compiled_sig.map_types replace_ty raw_res_sig
                    in
                    gen_params @ target_type_params, compiled_params, result_sig)
                in
                (match
                   Implicit_termination.check
                     ~name
                     ~loc
                     ~implicit_params:compiled_params
                     ~result_sig
                 with
                 | Ok () -> ()
                 | Error err -> ignore (report err : Error_sink.Reported.t));
                let entry : Implicit_entry.t =
                  { path = sub_path
                  ; fallback
                  ; name
                  ; type_params = compiled_type_params
                  ; implicit_params = compiled_params
                  ; sig_ = result_sig
                  ; named_sigs = Compiled_sig.named_sigs result_sig
                  ; direct_sigs = Compiled_sig.direct_sigs result_sig
                  ; loc
                  }
                in
                Implicit_entry.Store.register
                  program.implicit_store
                  ~parent:(Module_scope.path parent)
                  entry))))
;;

let ensure_module_implicits
  t
  (program : Program_env.t)
  (parent : Module_scope.t)
  =
  List.iter (Module_scope.implicit_modules parent) ~f:(fun (name, sub) ->
    register_implicit_module
      t
      program
      ~parent
      ~name
      ~loc:(Module_scope.loc sub)
      sub)
;;

let check_declaration t (program : Program_env.t) ~(pending : Pending.t) =
  let report_if_error = function
    | Ok _ -> ()
    | Error error ->
      ignore (Program_env.report program error : Error_sink.Reported.t)
  in
  let deferred = pending.deferred in
  let views = pending.views in
  (* Matched here once the module's declarations are, or before when a sealed
     frame's instance is wanted ([Program_env.match_frame_seal]). *)
  let enqueue_seal module_ name = Queue.enqueue pending.seals (module_, name) in
  fun module_ (toplevel : Syntax.Toplevel.t) ~generated_by ->
    let toplevel, (_ : Syntax.Attribute.t list) =
      Syntax.Toplevel.unattributed toplevel
    in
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
       | Variant _ | Record _ | Alias _ | Abstract | Abstract_unsized | Splice _
         -> ());
      let name = Module_scope.canonical_name module_ decl.name.txt in
      Type_env.check program.type_env name |> report_if_error;
      Type_env.ensure_decl program.type_env name
    | Malformed_exception _ -> Program_env.mark_syntax_errors program
    | Exception (name, _) ->
      Type_env.check_exception
        program.type_env
        (Module_scope.canonical_name module_ name.txt)
      |> report_if_error
    | Let (name, _, _, _, _)
    | Let_nonrec (name, _, _, _, _)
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
      let sealed = Module_scope.enter module_ name.txt in
      if not (Module_scope.is_declared sealed)
      then enqueue_seal module_ name.txt
      else if Option.is_none
                (failed_seal_in_ancestors program (Module_scope.path module_))
      then Module_scope.ensure_declared_populated sealed
    | Module_alias (name, mty, _) | Module_apply { name; mty; _ } ->
      (match Module_scope.resolve_alias module_ name.txt with
       | Error error ->
         ignore (Program_env.report program error : Error_sink.Reported.t)
       | Ok None -> ()
       | Ok (Some target) ->
         Program_env.use_seals program (Module (Module_scope.path target)));
      Module_scope.ensure_view_populated (Module_scope.enter module_ name.txt);
      if Option.is_some mty then enqueue_seal module_ name.txt;
      Queue.enqueue views (module_, name.txt)
    | Functor { name; result = Some _; _ } -> enqueue_seal module_ name.txt
    | Module_type (name, mty) ->
      let canon_name = Module_scope.canonical_name module_ name.txt in
      Program_env.with_muted
        program
        (Module_scope.in_instance module_)
        ~f:(fun () ->
          ignore
            (Compiled_sig_elab.compile_named
               t
               program
               ~name:canon_name
               ~name_loc:name.loc
               ~scope:(Module_scope.module_type_scope module_ name.txt)
               mty
             : Compiled_sig.t))
    | Implicit_module { name; type_params = _; implicit_params = _; mty; rhs }
      ->
      let sub = Module_scope.enter module_ name.txt in
      (match rhs, mty with
       | Implicit_struct _, None -> ()
       | _ ->
         (match rhs with
          | Implicit_alias _ | Implicit_apply _ ->
            (match Module_scope.resolve_alias module_ name.txt with
             | Error error ->
               ignore (Program_env.report program error : Error_sink.Reported.t)
             | Ok None -> ()
             | Ok (Some target) ->
               Program_env.use_seals program (Module (Module_scope.path target)));
            Module_scope.ensure_view_populated sub;
            Queue.enqueue views (module_, name.txt)
          | Implicit_struct _ -> ());
         if Option.is_some mty then enqueue_seal module_ name.txt);
      register_implicit_module
        t
        program
        ~parent:module_
        ~name:name.txt
        ~loc:toplevel.loc
        sub
    | Functor { result = None; _ }
    | Module _
    | Module_splice _
    | Include _
    | Attributed _
    | Attribute _
    | Apply _
    | Include_apply _
    | Default_apply _
    | Apply_rest _ -> ()
;;

let check_pending_applications
  ?(within_seal = fun _ ~f -> f ())
  t
  (program : Program_env.t)
  module_
  =
  let apps =
    Module_scope.check_applications_compiled
      module_
      ~f:(fun ~viewpoint ~applied ~loc ~cut_only ~functor_name ~source ~args ->
        within_seal (Seal_check.Module applied) ~f:(fun () ->
          let skip =
            Option.is_some (Module_scope.param_of viewpoint)
            && Option.is_some
                 (failed_seal_in_ancestors
                    program
                    (Module_scope.path viewpoint))
          in
          if not skip
          then (
            let arg_paths =
              List.map args ~f:(fun (arg, _) -> Module_scope.path arg)
            in
            let inapplicable kind =
              if not cut_only
              then
                ignore
                  (Program_env.report program (Typecheck_error.create ~loc kind)
                   : Error_sink.Reported.t)
            in
            match
              Compiled_sig_elab.application_param_sigs
                t
                program
                ~source
                ~arg_paths
            with
            | Error (Explained witness) ->
              Program_env.note_explained program ~loc witness
            | Error Not_a_functor -> inapplicable (Not_a_functor functor_name)
            | Error (Arity expected) ->
              inapplicable
                (Functor_arity
                   { functor_ = functor_name; expected; got = List.length args })
            | Ok param_sigs ->
              List.iter2_exn
                param_sigs
                args
                ~f:(fun (param, compiled_sig) (arg, path) ->
                  Sig_match.check_argument
                    sig_match_callbacks
                    t
                    program
                    ~viewpoint
                    ~path
                    ~loc
                    ~cut_only
                    ~param
                    ~functor_:functor_name
                    arg
                    compiled_sig))))
  in
  apps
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
   work ran and any deferred expect tests or benches found in new instances.
   With [within_seal], an instance's declarations are attributed to its module,
   so what they report is reported where it is used. *)
let drain_instances ?within_seal t (program : Program_env.t) module_ =
  let rec loop ran deferred =
    let pending = Pending.create () in
    let had_new =
      Module_scope.iter_new_instances
        ?within_instance:
          (Option.map within_seal ~f:(fun within_seal path ~f ->
             within_seal (Seal_check.Module path) ~f))
        module_
        ~f:(check_declaration t program ~pending)
    in
    let had_apps = check_pending_applications ?within_seal t program module_ in
    let had_specs =
      let ran_any = ref false in
      while not (Queue.is_empty program.pending_specializations) do
        let spec_tl = Queue.dequeue_exn program.pending_specializations in
        match spec_tl.state with
        | Unchecked ->
          ran_any := true;
          ignore (check_toplevel t program spec_tl : Scc_frame.t)
        | In_progress _ | Done _ -> ()
      done;
      !ran_any
    in
    if had_new || had_apps || had_specs
    then
      loop true (deferred @ check_pending ?within_seal t program module_ pending)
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

let items program_env root =
  let emitted = Canonical_name.Hash_set.create () in
  let rec emit_dep
    (program_env : Program_env.t)
    (dep : Program_env.Emission_dep.t)
    : Typed.Program.Item.t list
    =
    match dep with
    | Specialization name ->
      if Hash_set.strict_add emitted name |> Hash_set.Ok_or_duplicate.is_ok
      then (
        let dep_items =
          match Program_env.find_emission_deps program_env name with
          | None -> []
          | Some deps ->
            List.concat_map (Queue.to_list deps) ~f:(emit_dep program_env)
        in
        let self_items =
          match Program_env.find_toplevel program_env name with
          | Some tl -> [ Typed.Program.Item.Toplevel tl.ident ]
          | None -> []
        in
        dep_items @ self_items)
      else []
    | Instance instance ->
      if Module_scope.is_emittable_instance instance
         && Module_scope.first_emitted instance ~from:root
      then
        [ Typed.Program.Item.Module
            ( Module_path.to_string (Module_scope.path instance)
            , items program_env instance )
        ]
      else []
  and items (program_env : Program_env.t) module_ =
    List.concat_map (Module_scope.emission_order module_) ~f:(function
      | `Specialization name -> emit_dep program_env (Specialization name)
      | `Instance instance -> emit_dep program_env (Instance instance)
      | `Declaration toplevel ->
        (match (fst (Syntax.Toplevel.unattributed toplevel)).txt with
         | Let ({ txt = name; loc = _ }, _, _, _, _)
         | Let_nonrec ({ txt = name; loc = _ }, _, _, _, _)
         | Let_mut ({ txt = name; loc = _ }, _, _)
         | External { name = { txt = name; loc = _ }; _ } ->
           Program_env.find_toplevel
             program_env
             (Module_scope.canonical_name module_ name)
           |> Option.bind ~f:(fun (toplevel : Toplevel_binding.t) ->
             if Toplevel_binding.has_implicit_params toplevel
                || Toplevel_binding.has_row_implicits toplevel
             then None
             else Some (Typed.Program.Item.Toplevel toplevel.ident))
           |> Option.to_list
         | Module ({ txt = name; loc = _ }, _)
         | Sealed_module ({ txt = name; loc = _ }, _, _)
         | Module_splice ({ txt = name; loc = _ }, _, _) ->
           [ Module (name, items program_env (Module_scope.enter module_ name))
           ]
         | Implicit_module
             { name = { txt = name; loc = _ }
             ; implicit_params = []
             ; rhs = Implicit_struct _
             ; _
             } ->
           [ Module (name, items program_env (Module_scope.enter module_ name))
           ]
         | Implicit_module
             { name = { txt = name; loc = _ }
             ; implicit_params = []
             ; rhs = Implicit_apply { args; _ }
             ; _
             }
         | Module_apply { name = { txt = name; loc = _ }; args; _ } ->
           let args =
             List.concat_mapi args ~f:(fun i (arg : Syntax.Module_arg.t) ->
               match arg with
               | Arg_path _ -> []
               | Arg_struct _ ->
                 let arg : Module_path.segment = Struct_arg (name, i) in
                 [ Typed.Program.Item.Module
                     ( Module_path.Segment.to_string arg
                     , items
                         program_env
                         (Module_scope.enter_segment module_ arg) )
                 ])
           in
           let instance =
             match Module_scope.underlying module_ name with
             | Ok instance
               when Module_scope.first_emitted instance ~from:module_ ->
               [ Typed.Program.Item.Module (name, items program_env instance) ]
             | Ok _ | Error _ -> []
           in
           (match args @ instance with
            | [] -> []
            | [ item ] -> [ item ]
            | items -> [ Module (name, items) ])
         | Functor _ | Implicit_module _ -> []
         | Type _
         | Exception _
         | Malformed_exception _
         | Expect_test _
         | Bench _
         | Include _
         | Attributed _
         | Module_alias _
         | Attribute _
         | Module_type _
         | Apply _
         | Include_apply _
         | Default_apply _
         | Apply_rest _ -> []))
  in
  items program_env root
;;

let invalid_prelude error =
  raise_s [%message "The prelude is invalid" (error : Typecheck_error.t)]
;;

(* The prelude, outside the program's root module, sees the builtin types as the
   program does. *)
let add_prelude ?seal ?alias fresh (program : Program_env.t) toplevels ~warnings
  =
  let builtins =
    Module_scope.create_root
      ~types:(List.map Type_env.builtins ~f:(fun decl -> decl.name.txt))
      ~declare:(fun _ _ ~generated_by:_ () -> ())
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
      ~declare:
        (Toplevel_declare.declare
           ?seal
           ?alias
           ~defer_module_types:(Option.is_some seal)
           fresh
           program
           ~in_prelude:true)
      ~force:Prelude_units.no_splices
      ~report:(Program_env.report program)
      ~report_always:(Program_env.report_unmuted program)
      ~compiled:
        (Compiled_sig_elab.compiled_hooks fresh program ~in_prelude:true)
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
  let program =
    Program_env.create
      ~type_env:(fun program_env ->
        Type_env.create
          ?record_references
          t
          ~report:(fun error ->
            Program_env.report_declaration (force program_env) error)
          ~evaluate_splice:(fun module_ expr ~loc ->
            Compile_time.evaluate_type_splice
              ~check_expr:compile_time_check_expr
              t
              (force program_env)
              module_
              expr
              ~loc)
          ~on_type_decl:(fun ~name ~decl ->
            Interpreter.add_type_decl interpreter ~name ~decl))
      ~stamps
      ~modes
      ~const_toplevels
      ~compile_time_c_calls
      interpreter
  in
  Type_env.set_seal_lookup program.type_env (fun ~viewpoint seal ->
    Compiled_sig_elab.seal_compiled ~viewpoint t program seal);
  Type_env.set_attach_sized
    program.type_env
    ~ty:Package_sig.attach_sized_ty
    ~row:Package_sig.attach_sized_row
    ~require_sized:(Package_sig.require_sized_result t program.type_env);
  Type_env.set_package_elaborate
    program.type_env
    (fun ~module_ ~viewpoint ~enclosing ~local_lookup mty ~loc ->
       let errors = ref [] in
       let report err =
         errors := err :: !errors;
         Error_sink.Reported.assume Signature_check
       in
       let name =
         match mty.txt with
         | Path path ->
           (match local_lookup.find_module_type path with
            | Found _ | Shadowed -> None
            | Not_found ->
              (match Module_scope.find_module_type module_ path ~loc with
               | Ok (cn, _, _, _) -> Some cn
               | Error _ -> None))
         | _ -> None
       in
       let compiled =
         Compiled_sig_elab.elaborate
           ~viewpoint
           ~report
           ?enclosing
           ~local_lookup
           t
           program
           module_
           mty
       in
       match List.rev !errors with
       | first :: _ -> Error first
       | [] ->
         Package_sig.of_compiled_sig ?name t program.type_env ~loc compiled);
  Type_env.set_implicit_sig_elaborate
    program.type_env
    (Compiled_sig_elab.elaborate_implicit_sig t program);
  Program_env.set_ensure_module_implicits
    program
    (ensure_module_implicits t program);
  Program_env.set_match_frame_seal program (match_frame_seal t program);
  Program_env.set_evaluate_sig_splice program (fun module_ expr ~loc ->
    Compile_time.evaluate_sig_splice
      ~check_expr:compile_time_check_expr
      t
      program
      module_
      expr
      ~loc);
  Program_env.set_evaluate_sig_macro_fn program (fun module_ kind macro ~loc ->
    Compile_time.evaluate_sig_macro_fn
      ~check_expr:compile_time_check_expr
      t
      program
      module_
      kind
      macro
      ~loc);
  program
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
            Compile_time.evaluate_type_splice
              ~check_expr:compile_time_check_expr
              fresh
              (force program_env)
              module_
              expr
              ~loc)
          ~on_type_decl:(fun ~name ~decl ->
            on_type_decl ~name ~decl;
            Interpreter.add_type_decl interpreter ~name ~decl))
      ~stamps
      ~modes:(Fresh.modes fresh)
      ~const_toplevels:(Prelude_units.const_toplevels units)
      ~compile_time_c_calls:Compile_time_c_calls.none
      interpreter
  in
  Type_env.set_seal_lookup program_env.type_env (fun ~viewpoint seal ->
    Compiled_sig_elab.seal_compiled ~viewpoint fresh program_env seal);
  Type_env.set_attach_sized
    program_env.type_env
    ~ty:Package_sig.attach_sized_ty
    ~row:Package_sig.attach_sized_row
    ~require_sized:(Package_sig.require_sized_result fresh program_env.type_env);
  Type_env.set_package_elaborate
    program_env.type_env
    (fun ~module_ ~viewpoint ~enclosing ~local_lookup mty ~loc ->
       let errors = ref [] in
       let report err =
         errors := err :: !errors;
         Error_sink.Reported.assume Signature_check
       in
       let name =
         match mty.txt with
         | Path path ->
           (match local_lookup.find_module_type path with
            | Found _ | Shadowed -> None
            | Not_found ->
              (match Module_scope.find_module_type module_ path ~loc with
               | Ok (cn, _, _, _) -> Some cn
               | Error _ -> None))
         | _ -> None
       in
       let compiled =
         Compiled_sig_elab.elaborate
           ~viewpoint
           ~report
           ?enclosing
           ~local_lookup
           fresh
           program_env
           module_
           mty
       in
       match List.rev !errors with
       | first :: _ -> Error first
       | [] ->
         Package_sig.of_compiled_sig
           ?name
           fresh
           program_env.type_env
           ~loc
           compiled);
  Type_env.set_implicit_sig_elaborate
    program_env.type_env
    (Compiled_sig_elab.elaborate_implicit_sig fresh program_env);
  Program_env.set_ensure_module_implicits
    program_env
    (ensure_module_implicits fresh program_env);
  Program_env.set_match_frame_seal
    program_env
    (match_frame_seal fresh program_env);
  Program_env.set_evaluate_sig_splice program_env (fun module_ expr ~loc ->
    Compile_time.evaluate_sig_splice
      ~check_expr:compile_time_check_expr
      fresh
      program_env
      module_
      expr
      ~loc);
  Program_env.set_evaluate_sig_macro_fn
    program_env
    (fun module_ kind macro ~loc ->
       Compile_time.evaluate_sig_macro_fn
         ~check_expr:compile_time_check_expr
         fresh
         program_env
         module_
         kind
         macro
         ~loc);
  let within_seal name ~f = Imports.within program_env.imports (Seal name) ~f in
  let declare =
    Toplevel_declare.declare
      fresh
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
      ~compiled:
        (Compiled_sig_elab.compiled_hooks fresh program_env ~in_prelude:true)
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
  Package_sig.with_sized_ctx fresh program_env.type_env ~f:(fun () ->
    Splice_seal.Late.within program_env.late_splice_entries ~f:(fun () ->
      Prelude_units.prepare
        units
        program_env
        ~session
        ~own:name
        ~made
        ~check:check_unit
        ();
      List.map items ~f:(fun (module_, toplevel) ->
        declare module_ toplevel ~generated_by:None)
      |> List.iter ~f:(fun check -> check ());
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
        | Sealed_module (name, _, _)
        | Module_alias (name, _, _)
        | Module_apply { name; _ }
        | Implicit_module { name; _ } ->
          within_seal
            (Seal_check.submodule (Module_scope.path module_) name.txt)
            ~f:check
        | Module_type (name, _) ->
          within_seal
            (Seal_check.Module_type
               (Module_scope.canonical_name module_ name.txt))
            ~f:check
        | _ -> check ());
      let (_ : _ list) =
        check_pending ~within_seal fresh program_env root pending
      in
      let (_ : bool * _ list) =
        drain_instances ~within_seal fresh program_env root
      in
      ()));
  program_env, fresh
;;

(* The program's root module, within the prelude. *)
let root ?made t program_env ~enclosing ~warnings =
  Module_scope.create_root
    ?made
    ~enclosing
    ~warnings
    ~types:(List.map Type_env.builtins ~f:(fun decl -> decl.name.txt))
    ~declare:(Toplevel_declare.declare t program_env ~in_prelude:false)
    ~force:
      (Compile_time.generate ~check_expr:compile_time_check_expr t program_env)
    ~report:(Program_env.report program_env)
    ~report_always:(Program_env.report_unmuted program_env)
    ~import:(fun path ->
      ignore (Imports.import program_env.imports path : bool))
    ~compiled:(Compiled_sig_elab.compiled_hooks t program_env ~in_prelude:false)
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
      t.fresh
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
    Package_sig.with_sized_ctx fresh program_env.type_env ~f:(fun () ->
      Splice_seal.Late.within program_env.late_splice_entries ~f:(fun () ->
        check_declarations fresh program_env prelude))
  in
  match
    Program_env.errors program_env @ dangling_explanations program_env prelude
  with
  | [] -> Signature_output.signature t.fresh program_env prelude ~complete:true
  | error :: _ -> invalid_prelude error
;;

(* Checks [module_]'s declarations, then its expect tests and benches. *)
let check_module t (program_env : Program_env.t) module_
  : (Checked.t, Failed.t) Result.t
  =
  let checked =
    Package_sig.with_sized_ctx t program_env.type_env ~f:(fun () ->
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
        check_deferred [] deferred))
  in
  let expect_tests, benches = List.partition_map checked ~f:Fn.id in
  let program =
    { Typed.Program.sccs = Queue.to_list program_env.sccs |> List.map ~f:fst
    ; implicit_templates = Queue.to_list program_env.implicit_templates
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
        (path, Signature_output.signature t program_env child ~complete:false)
        :: collect_sealed_implementations child ~prefix:path
      | Module (name, _) | Module_splice (name, _, _) ->
        let child = Module_scope.enter module_ name.txt in
        let path = prefix @ [ name.txt ] in
        collect_sealed_implementations child ~prefix:path
      | _ -> [])
  in
  let checked =
    { Checked.signature =
        Signature_output.signature
          t
          program_env
          module_
          ~complete:(List.is_empty errors)
    ; sealed_implementations =
        Path_key.Map.of_alist_reduce
          (collect_sealed_implementations module_ ~prefix:[])
          ~f:(fun first _ -> first)
    ; implicits = { fresh = t; program_env; root = module_ }
    ; program
    ; expansions = Compile_time.expansions module_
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
    ; frame_ability =
        Frame_ability_check.ability t program_env ~viewpoint:module_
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

let typecheck ?units ({ fresh; stamps; interpreter; _ } as t) ~program =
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
  Timings.record Module_scope (fun () -> Module_scope.add ?units root program);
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
  let prelude = add_prelude fresh program_env (force prelude) ~warnings in
  check_module fresh program_env prelude
;;
