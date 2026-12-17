open! Import

module Callbacks = struct
  type t =
    { toplevel_scope : Fresh.t -> Program_env.t -> Module_scope.t -> Scope.t
    ; checking_code : 'a. Fresh.t -> Scope.t -> (unit -> 'a) -> 'a
    ; seen_toplevel_entry :
        Fresh.t
        -> Scope.t
        -> Toplevel_binding.t
        -> seals:Module_scope.Seal.t list
        -> loc:Loc.t
        -> (Env.Entry.t, Typecheck_error.t) Result.t
    }
end

let outermost_sig_val t program ~viewpoint seals =
  List.find_map seals ~f:(fun (seal : Module_scope.Seal.t) ->
    let%bind.Option compiled =
      Compiled_sig_elab.seal_compiled ~viewpoint t program seal
    in
    let%map.Option v = Compiled_sig.find_val compiled seal.name in
    seal, v)
;;

let with_modes ty =
  let printer =
    Type.Printer.create ~modes:true ~signature:true ~unsized:true ()
  in
  let printed = Type.Printer.ty printer ty in
  printed ^ Type.Printer.where printer
;;

(* The modules a compiled signature's paths can name that no scope has: the
   functor parameters of the signatures being matched (by their [Self], or the
   implementation's paths standing for them) and the results being matched, each
   with the compiled signature describing it. Their equations are those of the
   side being matched against the other ([got]): where both sides name a type of
   one of them, it is as that one declares it. *)
module Compiled_modules = struct
  type t = Compiled_sig.t Module_path.Map.t

  let empty : t = Module_path.Map.empty
  let add (t : t) path sig_ : t = Map.set t ~key:path ~data:sig_

  let add_params t (params : Compiled_sig.Param.t list) =
    List.fold params ~init:t ~f:(fun t (param : Compiled_sig.Param.t) ->
      add t (Module_path.self param.self []) param.sig_)
  ;;

  (* The module at [path] (an alias's target): from [t], else from [viewpoint]'s
     program. *)
  let resolve fresh ~viewpoint (t : t) path =
    Compiled_module.resolve
      fresh
      ~lookup:(fun path ->
        match Map.find t path with
        | Some sig_ ->
          Some
            (Compiled_module.Sig
               { path
               ; sig_ = Compiled_sig.instantiate_top fresh ~target:path sig_
               ; describes = None
               })
        | None ->
          if Module_path.mentions_self path
             || Map.existsi t ~f:(fun ~key ~data:_ ->
               Module_path.is_prefix path ~prefix:key)
          then None
          else
            Option.map (Module_scope.at_path viewpoint path) ~f:(fun real ->
              Compiled_module.Other real))
      ~member:(fun target name ->
        Option.map
          (Module_scope.submodule_in_module ~viewpoint ~target name)
          ~f:(fun real -> Compiled_module.Other real))
      path
  ;;

  (* [ty] with the aliases the modules of [t] declare expanded, as
     abbreviations. *)
  let expand fresh ~viewpoint (t : t) ty =
    if Map.is_empty t
    then ty
    else (
      let manifests = Canonical_name.Table.create () in
      let manifest (name : Canonical_name.t) =
        Hashtbl.find_or_add manifests name ~default:(fun () ->
          (* Only a module of [t] or within one resolves to a signature. *)
          if not
               (Map.existsi t ~f:(fun ~key ~data:_ ->
                  Module_path.is_prefix name.module_ ~prefix:key))
          then None
          else (
            match resolve fresh ~viewpoint t name.module_ with
            | Ok (Sig { sig_; _ }) ->
              (match Compiled_sig.find_type sig_ name.name with
               | Some { decl = { params; kind = Alias body; _ }; _ } ->
                 Some (params, body)
               | Some _ | None -> None)
            | Ok (Other _) | Error _ -> None))
      in
      let rec expand ~expanding ty =
        Compiled_sig.rewrite_ty_cons
          fresh
          ~needs_rewrite:(fun name ->
            (not (Set.mem expanding name)) && Option.is_some (manifest name))
          ~rewrite_con:(fun name args ->
            match manifest name with
            | Some (params, body)
              when (not (Set.mem expanding name))
                   && Compiled_sig.same_param_kinds params args ->
              let target =
                Compiled_sig.substitute_params fresh ~params ~args body
                |> expand ~expanding:(Set.add expanding name)
              in
              `Replace (Fresh.abbreviation fresh { name; args } ~target)
            | Some _ | None -> `Unchanged)
          ty
      in
      expand ~expanding:Canonical_name.Set.empty ty)
  ;;
end

(* [ty] with its aliases expanded: those of [known]'s modules, then the
   program's as [viewpoint] sees them. *)
let expand_ty fresh (program : Program_env.t) ~viewpoint ~known ty =
  Compiled_modules.expand fresh ~viewpoint known ty
  |> Type_env.expand_aliases_for_viewpoint fresh program.type_env ~viewpoint
;;

let matches_type_decl
  ~known
  t
  (program : Program_env.t)
  ~viewpoint
  ~rank
  (decl : Signature.Type_decl.t)
  (defined : Signature.Type_decl.t)
  =
  if not (Compiled_sig.same_param_kinds decl.params defined.params)
  then false
  else (
    let member_tys =
      match decl.kind, defined.kind with
      | Alias a, Alias b -> Some ([ a ], [ b ])
      | Variant cs, Variant ds when List.length cs = List.length ds ->
        if List.for_all2_exn
             cs
             ds
             ~f:
               (fun
                 (c : Signature.Constructor.t) (d : Signature.Constructor.t) ->
               String.equal c.name d.name
               && List.length c.args = List.length d.args
               && List.equal Member_modality.equal c.modalities d.modalities)
        then
          Some
            ( List.concat_map cs ~f:(fun c -> c.args)
            , List.concat_map ds ~f:(fun d -> d.args) )
        else None
      | Record fs, Record gs when List.length fs = List.length gs ->
        if List.for_all2_exn
             fs
             gs
             ~f:(fun (f : Signature.Field.t) (g : Signature.Field.t) ->
               String.equal f.name g.name
               && Member_modality.equal f.modality g.modality)
        then
          Some (List.map fs ~f:(fun f -> f.ty), List.map gs ~f:(fun g -> g.ty))
        else None
      | _ -> None
    in
    match member_tys with
    | None -> false
    | Some (a_tys, b_tys) ->
      Type_env.with_viewpoint program.type_env viewpoint
      @@ fun () ->
      let inst_side params tys =
        params
        @ List.map tys ~f:(fun ty ->
          Type.ATy (expand_ty t program ~viewpoint ~known ty))
        |> Scheme.instantiate_args t ~rank
      in
      (match
         Type_equivalence.equivalent t ~rank (fun () ->
           let a_inst = inst_side decl.params a_tys in
           let b_inst = inst_side defined.params b_tys in
           Ok (List.zip_exn a_inst b_inst))
       with
       | Ok matched -> matched
       | Error (_ : Nothing.t) -> .))
;;

let matches_exception
  t
  (program : Program_env.t)
  ~viewpoint
  ~known
  ~rank
  (a : Signature.Constructor.t)
  (b : Signature.Constructor.t)
  =
  List.length a.args = List.length b.args
  && List.equal Member_modality.equal a.modalities b.modalities
  && (Type_env.with_viewpoint program.type_env viewpoint
      @@ fun () ->
      let inst_args tys =
        List.map tys ~f:(fun ty ->
          Type.ATy (expand_ty t program ~viewpoint ~known ty))
        |> Scheme.instantiate_args t ~rank
      in
      match
        Type_equivalence.equivalent t ~rank (fun () ->
          Ok (List.zip_exn (inst_args a.args) (inst_args b.args)))
      with
      | Ok matched -> matched
      | Error (_ : Nothing.t) -> .)
;;

(* A value of type [got] used at [expected], a signature's type: by variance,
   its arguments taking at least what [expected]'s do and its results giving at
   most what they give, as OCaml's signature matching. On the arrows of the
   result spine, the axes their sides' types cross are ignored, and the curries
   are left to [Curry_bounds.relate]. Types are related by [Unify.sub_ty], then
   the signature's variables made equal to the implementation's they are related
   to ([Unify.fix_join]), so that what is attached to those (kinds, layouts)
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
    List.fold_result (Type.ty_vars expected) ~init:() ~f:(fun () var ->
      Unify.fix_join t var
      |> Result.map_error ~f:(fun (_ : Unification_error.t) -> ())))
;;

(* Paths of a compiled match, each with the path its errors show for it: the
   [Self] of a functor parameter as the parameter's name, the result's as the
   functor applied to its parameters. *)
module Shown = struct
  type t = (Module_path.t * Module_path.t) list

  let ty fresh (t : t) ty =
    if List.is_empty t then ty else Compiled_sig.substitute_paths_ty fresh t ty
  ;;

  let path (t : t) path = Module_path.substitute path t

  let params (params : Compiled_sig.Param.t list) : t =
    List.map params ~f:(fun (param : Compiled_sig.Param.t) ->
      Module_path.self param.self [], Module_path.program [ Name param.name ])
  ;;

  let applied (t : t) ~functor_path (params : Compiled_sig.Param.t list) =
    let args =
      List.map params ~f:(fun (param : Compiled_sig.Param.t) ->
        path t (Module_path.self param.self []))
    in
    match Module_path.split_last (path t functor_path) with
    | Some (parent, last) -> Module_path.child parent (Apply (last, args))
    | None -> functor_path
  ;;
end

(* The abstract types of [got]'s implicit parameters that the frames of
   [literals] hold by value. *)
let held_instance_types (program : Program_env.t) ~got literals =
  let rec params acc ty =
    match Type.canonical_ty ty with
    | TImplicit { param; body } -> params (param.param :: acc) body
    | _ -> List.rev acc
  in
  let params = params [] got in
  List.concat_map literals ~f:(fun id ->
    (match Frames.instance_types program.frames id with
     | Some (Held held) -> held
     | Some Constructors_held | None -> [])
    |> List.filter_map ~f:(fun (held : Frames.Instance_type.t) ->
      let%map.Option param = List.nth params held.param in
      { Typecheck_error.Instance_type_name.param
      ; segments = List.map held.segments ~f:Module_path.Segment.name
      ; name = held.name
      }))
  |> List.dedup_and_sort ~compare:Typecheck_error.Instance_type_name.compare
;;

(* A hint at the modality a signature needs to give a value of these modes. *)
let modality_suggestion ~stage ~provenance ~access =
  match Value_modality.atoms { stage; provenance; access } with
  | [] -> " (the value's mode needs no modality)"
  | atoms ->
    sprintf " (the value's mode needs `@@ %s`)" (String.concat ~sep:" " atoms)
;;

(* Whether a value of type [got] ([got_scheme] as it is seen, if known) is
   general enough for [compiled_val], reporting why not. [display] rewrites the
   types printed in the error. *)
(* A sealed frame written [_ : Copy] (or [Free]) is as its implementation's to
   users ([Implicit_synth]), which must then allow it whenever what the frame is
   over does. *)
let check_frame_ability
  t
  (scope : Scope.t)
  ~report
  ~name
  ~loc
  (id : Frame_id.t)
  witness
  =
  let check ~index ~ability kind =
    let frame =
      Frame_witness.instantiate
        witness
        ~id:(fun () -> Fresh.id t)
        (List.map (witness : Frame_witness.t).params ~f:(fun _ ->
           Type.TVar (Fresh.var t ~rank:scope.rank)))
    in
    match
      Frame_ability_check.holds
        t
        scope.program
        ~viewpoint:scope.module_
        ~rank:scope.rank
        ~loc
        frame
        kind
    with
    | Ok () -> ()
    | Error err when Typecheck_error.is_already_reported err -> ()
    | Error err ->
      report
        (Typecheck_error.create
           ~loc
           (Sealed_frame_ability_not_held
              { name
              ; index
              ; ability
              ; reason = Implicit_synth.failure_reason err
              }))
  in
  match id with
  | Literal _ | Sealed { ability = Opaque; _ } -> ()
  | Sealed { ability = Copy as ability; index; value = _ } ->
    check ~index ~ability `Copy
  | Sealed { ability = Free as ability; index; value = _ } ->
    check ~index ~ability `Free
;;

let check_value_type
  ~report
  ?(equiv_sig = fun _ _ -> false)
  ?(abstract_types = Frame_seal.Abstract_types.create ())
  ?(on_inferred = fun _ _ -> ())
  t
  (program : Program_env.t)
  ~viewpoint
  ~known
  ~(scope : Scope.t)
  ~display
  ~sig_self
  ~frames_at
  ~(owner : Scope.t Lazy.t)
  ~(compiled_val : Compiled_sig.Val.t)
  ~got
  ~got_scheme
  ~defined_at
  =
  let name = compiled_val.name in
  let loc = compiled_val.loc in
  let print_unsized ty =
    let printer = Type.Printer.create ~unsized:true () in
    let printed = Type.Printer.ty printer ty in
    printed ^ Type.Printer.where printer
  in
  let got_string =
    print_unsized (display (Option.value got_scheme ~default:got))
  in
  let got_moded = with_modes (display (Option.value got_scheme ~default:got)) in
  let got = Compiled_modules.expand t ~viewpoint known got in
  let expanded_scheme =
    expand_ty t program ~viewpoint ~known compiled_val.scheme
  in
  let expected = Scheme.instantiate t ~rank:scope.rank expanded_scheme in
  let find_named_sig (cn : Canonical_name.t) =
    match Program_env.find_compiled_module_type program cn with
    | Some compiled -> Some compiled
    | None ->
      let%bind.Option owner =
        Module_scope.find_module_at_path viewpoint cn.module_
      in
      List.find_map
        (Module_scope.declarations owner)
        ~f:(fun (declaration : Syntax.Toplevel.t) ->
          let declaration, _ = Syntax.Toplevel.unattributed declaration in
          match declaration.txt with
          | Syntax.Toplevel.Module_type (name', mty)
            when String.equal name'.txt cn.name ->
            Some
              (Compiled_sig_elab.compile_named
                 t
                 program
                 ~name:cn
                 ~name_loc:name'.loc
                 ~scope:(Module_scope.module_type_scope owner cn.name)
                 mty)
          | _ -> None)
  in
  (* Align equivalent named module type aliases on leading [TImplicit] binders
     (e.g. [module type S2 = S1]) before structural unification. *)
  let rec align_implicit (got_ty : Type.ty) (exp_ty : Type.ty) : Type.ty =
    match Type.canonical_ty got_ty, Type.canonical_ty exp_ty with
    | TImplicit { param = gp; body = gb }, TImplicit { param = ep; body = eb }
      ->
      let gp' =
        match gp.sig_name, ep.sig_name with
        | Some gcn, Some ecn
          when (not (Canonical_name.equal gcn ecn))
               && not (Set.is_empty (Set.inter gp.named_sigs ep.named_sigs)) ->
          (match find_named_sig gcn, find_named_sig ecn with
           | Some gsig, Some esig when equiv_sig gsig esig ->
             { gp with sig_name = ep.sig_name; named_sigs = ep.named_sigs }
           | _ -> gp)
        | _ -> gp
      in
      let gb' = align_implicit gb eb in
      if phys_equal gp' gp && phys_equal gb' gb
      then got_ty
      else TImplicit { param = gp'; body = gb' }
    | _ -> got_ty
  in
  let got = align_implicit got expected in
  let expected_printed ~print = print (display expanded_scheme) in
  let bounds = Seal_bounds.take t ~rank:scope.rank [ expected ] in
  let modes_general =
    Mode.Var.Generality.take
      (Scheme.general_modes ~rank:scope.rank [ expected ])
      ~rank:scope.rank
  in
  let layouts_general = Layout_generality.take [ expected ] in
  (* What the implementation gives for the frames the signature seals is found
     as any other type is: they are not variables the signature quantifies. *)
  let opened =
    Frame_seal.open_
      t
      ~rank:scope.rank
      ~value:(Canonical_name.create frames_at name)
      ~abstract_types
      expected
  in
  match
    compiled_val.mut_
    || (Curry_bounds.relate ~got ~expected
        && Result.is_ok (Mode.Var.Generality.check modes_general))
  with
  | false ->
    let suggested =
      expected_printed ~print:(fun ty ->
        let printer =
          Type.Printer.create ~unsized:true ~curried_moded:true ()
        in
        let printed = Type.Printer.ty printer ty in
        printed ^ Type.Printer.where printer)
    in
    report
      program
      (Typecheck_error.create
         ~loc
         (Signature_value_returns_function { name; suggested; defined_at }))
  | true ->
    (* A literal whose frame holds its implicit parameters' abstract types is
       laid out per argument, so it can't be the one frame a seal names: that
       is reported on its own, and the rest of [got] checked against the
       signature with those positions given as [got] has them. *)
    let holding =
      List.filter_map
        (Frame_seal.Opened.literals_at_sealed opened ~got)
        ~f:(fun (id, _) ->
          match held_instance_types program ~got [ id ] with
          | [] -> None
          | _ :: _ -> Some id)
    in
    let held_reported =
      match held_instance_types program ~got holding with
      | [] -> false
      | types ->
        report
          program
          (Typecheck_error.create
             ~loc
             (Sealed_frame_holds_instance_type { name; types }));
        true
    in
    let expected_ty =
      if held_reported
      then Frame_seal.Opened.ty_with_literals t opened ~got holding
      else Frame_seal.Opened.ty opened
    in
    let types_general =
      Result.is_ok
        (sub_value t scope ~exact:compiled_val.mut_ ~got ~expected:expected_ty)
      && Seal_bounds.implied bounds ~implementation:[ got ]
    in
    let modes_result =
      if types_general then Mode.Var.Generality.check modes_general else Ok ()
    in
    if held_reported && types_general && Result.is_ok modes_result
    then ()
    else if types_general && Result.is_ok modes_result && layouts_general ()
    then (
      match Frame_seal.witnesses t opened with
      | Ok { frames; abstract_types = inferred } ->
        List.iter frames ~f:(fun (id, witness) ->
          let owner = force owner in
          if Option.is_none (Frames.find_sealed program.frames id)
          then
            Frames.record_sealed
              program.frames
              id
              { witness; owner = Module_scope.path owner.module_ };
          check_frame_ability
            t
            owner
            ~report:(report program)
            ~name
            ~loc
            id
            witness);
        List.iter inferred ~f:(fun (type_name, witness) ->
          Frame_seal.Abstract_types.infer abstract_types type_name witness;
          on_inferred type_name witness)
      | Error (Frame index) ->
        report
          program
          (Typecheck_error.create
             ~loc
             (Sealed_frame_not_determined { name; index }))
      | Error (Abstract_type type_name) ->
        Frame_seal.Abstract_types.reported abstract_types type_name;
        report
          program
          (Typecheck_error.create
             ~loc
             (Abstract_type_not_inferred
                { type_name = type_name.name; value = name })))
    else (
      let outer_reasons =
        match modes_result with
        | Error lost -> Mode.Var.Generality.outer_reasons modes_general lost
        | Ok () -> None
      in
      let got, expected =
        if types_general
        then
          ( got_moded
          , expected_printed ~print:(fun ty ->
              let printer =
                Type.Printer.create
                  ~modes:true
                  ~signature:true
                  ~unsized:true
                  ~name_modes:true
                  ()
              in
              let printed = Type.Printer.ty printer ty in
              printed ^ Type.Printer.where printer) )
        else (
          let expected_string = expected_printed ~print:print_unsized in
          if String.equal got_string expected_string
          then got_moded, expected_printed ~print:with_modes
          else got_string, expected_string)
      in
      report
        program
        (Typecheck_error.create
           ~loc
           (Signature_value_mismatch
              { name; got; expected; outer_reasons; defined_at })))
;;

(* The value of [toplevel] as [viewpoint] sees it, checked against
   [compiled_val]. *)
let match_value
  ?frames_at
  ?(shown = [])
  ?abstract_types
  ?on_inferred
  ?(known = Compiled_modules.empty)
  ?(equiv_sig = fun _ _ -> false)
  ?(report =
    fun program error ->
      ignore (Program_env.report program error : Error_sink.Reported.t))
  (callbacks : Callbacks.t)
  t
  (program : Program_env.t)
  ~viewpoint
  ~sig_self
  ~(compiled_val : Compiled_sig.Val.t)
  ~(toplevel : Toplevel_binding.t)
  ~seals
  ~defined_at
  =
  Type_env.with_viewpoint program.type_env viewpoint
  @@ fun () ->
  let name = compiled_val.name in
  let loc = compiled_val.loc in
  let scope = callbacks.toplevel_scope t program viewpoint in
  let modes = Scope.modes scope in
  let at = Mode_rules.Expected.fresh modes in
  let seen = outermost_sig_val t program ~viewpoint seals in
  let suggestion =
    let modes =
      (* Through a nested seal, the value's mode is as that seal gives it. *)
      match seen with
      | Some (_, seen_val) ->
        Some (seen_val.stage, seen_val.provenance, seen_val.access)
      | None ->
        (match toplevel.state with
         | Done { entry = { mode; held; scheme; _ }; _ } ->
           let stage, provenance, access =
             Signature_output.value_mode ~mode ~held
           in
           (* What reads a [let mut] as a [val] gets may change. *)
           let stage : Mode.Stage.t =
             if Option.is_some held && not compiled_val.mut_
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
      modality_suggestion ~stage ~provenance ~access
    | None -> ""
  in
  let why mode =
    sprintf "the signature gives %s mode %s%s" name mode suggestion
  in
  let annotated () =
    Mode_rules.annotated_sig
      ~why
      modes
      ~stage:compiled_val.stage
      ~provenance:compiled_val.provenance
      ~access:compiled_val.access
      ~loc:compiled_val.mode_loc
  in
  let got =
    callbacks.checking_code t scope (fun () ->
      let entry = callbacks.seen_toplevel_entry t scope toplevel ~seals ~loc in
      let held =
        match entry with
        | Ok { held = Some held; _ } -> Some (held :> Mode.Var.t)
        | Ok { held = None; _ } | Error _ -> None
      in
      let sig_mode =
        Option.some_if
          (not (compiled_val.mut_ && Option.is_some held))
          ( compiled_val.stage
          , compiled_val.provenance
          , compiled_val.access
          , compiled_val.mode_loc )
      in
      let checked =
        match
          Mode_rules.annotated_sig_use ~why modes at ~sig_mode ~loc (fun at ->
            let%bind.Result entry in
            let%map.Result ty, var_ref =
              Uses.resolution_type
                t
                scope
                ~at
                ~name:(Toplevel_binding.shown_name toplevel)
                ~loc
                (Resolution.of_entry
                   scope
                   ~name:(Toplevel (Typed.Toplevel_ident.name toplevel.ident))
                   (Some entry))
            in
            let ty =
              Type_env.open_type_for_viewpoint
                t
                scope.program.type_env
                ~viewpoint:scope.module_
                ty
            in
            { Typed.Expr.desc = Var (var_ref, [])
            ; ty
            ; loc
            ; made = Typed.Expr.Made.none
            })
        with
        | Ok checked -> checked
        | Error error ->
          ignore (Scope.report scope error : Error_sink.Reported.t);
          { Typed.Expr.desc = Error []
          ; ty = Type.error
          ; loc
          ; made = Typed.Expr.Made.none
          }
      in
      let got = checked.ty in
      let assignable ~value ~held ~why =
        Mode_rules.initializes ~ty:got ~why modes ~value ~held ~name ~loc
      in
      Option.iter held ~f:(fun held ->
        assignable
          ~value:held
          ~held:(annotated ())
          ~why:(sprintf "the values %s holds are read at the signature's mode");
        if compiled_val.mut_
        then
          assignable
            ~value:(annotated ())
            ~held
            ~why:
              (sprintf "the signature lets %s be assigned values of its mode"));
      got)
  in
  (* As the value is seen: through a seal, the seal's scheme, which may hide
     what its types are. *)
  let got_scheme =
    match seen with
    | Some (_, seen_val) -> Some seen_val.scheme
    | None ->
      (match toplevel.state with
       | Done { entry; _ } -> Some entry.scheme
       | In_progress _ | Unchecked -> None)
  in
  check_value_type
    ~report
    ~equiv_sig
    t
    program
    ~viewpoint
    ~known
    ~scope
    ~display:(Shown.ty t shown)
    ~sig_self
    ~frames_at:(Option.value frames_at ~default:sig_self)
    ~owner:(lazy (callbacks.toplevel_scope t program toplevel.module_))
    ?abstract_types
    ?on_inferred
    ~compiled_val
    ~got
    ~got_scheme
    ~defined_at
;;

module Seen = struct
  let declaration_loc module_ ~f =
    List.find_map
      (Module_scope.declarations module_)
      ~f:(fun (declaration : Syntax.Toplevel.t) ->
        let declaration, _ = Syntax.Toplevel.unattributed declaration in
        Option.some_if (f declaration.txt) declaration.loc)
  ;;

  let value t (program : Program_env.t) (view : Module_scope.View.t) name =
    match view with
    | Hidden -> None
    | Members module_ ->
      (match
         declaration_loc module_ ~f:(function
           | Syntax.Toplevel.Let (name', _, _, _, _)
           | Let_nonrec (name', _, _, _, _)
           | Let_mut (name', _, _)
           | External { name = name'; _ } -> String.equal name'.txt name
           | _ -> false)
       with
       | Some loc -> Some loc
       | None ->
         let cn = Module_scope.canonical_name module_ name in
         Option.map (Program_env.find_toplevel program cn) ~f:(fun tl -> tl.loc))
    | Signature seal ->
      let%bind.Option compiled =
        Compiled_sig_elab.seal_compiled t program seal
      in
      let%map.Option v = Compiled_sig.find_val compiled name in
      v.loc
  ;;

  let type_ t (program : Program_env.t) (view : Module_scope.View.t) name =
    match view with
    | Hidden -> `Missing
    | Members module_ ->
      let cn = Module_scope.canonical_name module_ name in
      if not (Type_env.has_type program.type_env cn)
      then `Missing
      else (
        let loc =
          declaration_loc module_ ~f:(function
            | Syntax.Toplevel.Type decl -> String.equal decl.name.txt name
            | _ -> false)
          |> Option.value ~default:(Module_scope.loc module_)
        in
        match Type_env.check program.type_env cn with
        | Ok decl -> `Found (decl, loc)
        | Error _ -> `Failed)
    | Signature seal ->
      (match Compiled_sig_elab.seal_compiled t program seal with
       | None -> `Missing
       | Some compiled ->
         (match Compiled_sig.find_type compiled name with
          | None -> `Missing
          | Some { decl; reflected = _; loc; name_loc = _ } -> `Found (decl, loc)))
  ;;

  let exception_ t (program : Program_env.t) (view : Module_scope.View.t) name =
    match view with
    | Hidden -> `Missing
    | Members module_ ->
      let cn = Module_scope.canonical_name module_ name in
      if not (Type_env.has_exception program.type_env cn)
      then `Missing
      else (
        let loc =
          declaration_loc module_ ~f:(function
            | Syntax.Toplevel.Exception (name', _)
            | Malformed_exception (name', _) -> String.equal name'.txt name
            | _ -> false)
          |> Option.value ~default:(Module_scope.loc module_)
        in
        match Type_env.check_exception program.type_env cn with
        | Ok { args; modalities; _ } ->
          `Found ({ Signature.Constructor.name; args; modalities }, loc)
        | Error _ -> `Failed)
    | Signature seal ->
      (match Compiled_sig_elab.seal_compiled t program seal with
       | None -> `Missing
       | Some compiled ->
         (match Compiled_sig.find_exception compiled name with
          | None -> `Missing
          | Some { ctor; loc; name_loc = _ } -> `Found (ctor, loc)))
  ;;

  let module_ t (program : Program_env.t) (view : Module_scope.View.t) name =
    match view with
    | Hidden -> None
    | Members module_ ->
      if Module_scope.is_param module_ name
      then None
      else Option.some_if (Module_scope.has_submodule module_ name) ()
    | Signature seal ->
      let%bind.Option compiled =
        Compiled_sig_elab.seal_compiled t program seal
      in
      if Option.is_some (Compiled_sig.find_module compiled name)
         || Option.is_some (Compiled_sig.find_module_alias compiled name)
         || List.exists (Compiled_sig.implicit_modules compiled) ~f:(fun im ->
           String.equal im.name name)
      then Some ()
      else None
  ;;

  let module_type t (program : Program_env.t) (view : Module_scope.View.t) name =
    match view with
    | Hidden -> None
    | Members module_ ->
      let cn = Module_scope.canonical_name module_ name in
      let loc =
        declaration_loc module_ ~f:(function
          | Syntax.Toplevel.Module_type (name', _) ->
            String.equal name'.txt name
          | _ -> false)
      in
      (match Program_env.find_compiled_module_type program cn with
       | Some compiled ->
         Some (compiled, Option.value loc ~default:(Module_scope.loc module_))
       | None ->
         List.find_map
           (Module_scope.declarations module_)
           ~f:(fun (declaration : Syntax.Toplevel.t) ->
             let declaration, _ = Syntax.Toplevel.unattributed declaration in
             match declaration.txt with
             | Syntax.Toplevel.Module_type (name', mty)
               when String.equal name'.txt name ->
               let compiled =
                 Compiled_sig_elab.compile_named
                   t
                   program
                   ~name:cn
                   ~name_loc:name'.loc
                   ~scope:(Module_scope.module_type_scope module_ name)
                   mty
               in
               Some (compiled, declaration.loc)
             | _ -> None))
    | Signature seal ->
      let%bind.Option compiled =
        Compiled_sig_elab.seal_compiled t program seal
      in
      let%map.Option sub_sig = Compiled_sig.find_module_type compiled name in
      let loc =
        match compiled with
        | Sig { items; _ } ->
          List.find_map items ~f:(function
            | Compiled_sig.Item.Module_type { name = n; loc; _ }
              when String.equal n name -> Some loc
            | _ -> None)
          |> Option.value ~default:Loc.none
        | Functor _ -> Loc.none
      in
      sub_sig, loc
  ;;
end

(* Semantic equivalence of compiled module types: binds matching [Self] roots
   and functor parameters to shared fresh [Self] binders and compares all items
   semantically under [Type_env] and [Type_equivalence]. *)
let rec equivalent_module_types
  t
  (program : Program_env.t)
  ~viewpoint
  ~rank
  (a : Compiled_sig.t)
  (b : Compiled_sig.t)
  =
  if Compiled_sig.is_dropped a
     || Compiled_sig.is_dropped b
     || Option.is_some (Compiled_sig.witness a)
     || Option.is_some (Compiled_sig.witness b)
  then true
  else
    Type_env.with_viewpoint program.type_env viewpoint
    @@ fun () ->
    let inst_open ty =
      let expanded =
        Type_env.expand_aliases_for_viewpoint t program.type_env ~viewpoint ty
      in
      Scheme.instantiate t ~rank expanded
    in
    let bind_to_shared shared_path sig_ self_path =
      match self_path with
      | { Module_path.root = Self id; segments = [] } ->
        Compiled_sig.substitute_root t ~self:id ~target:shared_path sig_
      | _ -> Compiled_sig.substitute_paths t [ self_path, shared_path ] sig_
    in
    match a, b with
    | ( Sig { self = self_a; items = items_a; _ }
      , Sig { self = self_b; items = items_b; _ } ) ->
      if List.length items_a <> List.length items_b
      then false
      else (
        let items_a, items_b =
          if Module_path.equal self_a self_b
          then items_a, items_b
          else (
            let shared_id = Program_env.fresh_self_id program in
            let shared_path = Module_path.self shared_id [] in
            let a' = bind_to_shared shared_path a self_a in
            let b' = bind_to_shared shared_path b self_b in
            match a', b' with
            | Sig { items = ia; _ }, Sig { items = ib; _ } -> ia, ib
            | _ -> assert false)
        in
        List.for_all2_exn items_a items_b ~f:(fun ia ib ->
          match ia, ib with
          | Compiled_sig.Item.Type ta, Compiled_sig.Item.Type tb ->
            String.equal ta.decl.name tb.decl.name
            &&
              (match ta.decl.kind, tb.decl.kind with
              | Abstract, Abstract | Abstract_unsized, Abstract_unsized ->
                Compiled_sig.same_param_kinds ta.decl.params tb.decl.params
              | (Abstract | Abstract_unsized), _
              | _, (Abstract | Abstract_unsized) -> false
              | _ ->
                matches_type_decl
                  ~known:Compiled_modules.empty
                  t
                  program
                  ~viewpoint
                  ~rank
                  ta.decl
                  tb.decl)
          | Val va, Val vb ->
            String.equal va.name vb.name
            && Bool.equal va.mut_ vb.mut_
            && Mode.Stage.equal va.stage vb.stage
            && Mode.Provenance.equal va.provenance vb.provenance
            && Mode.Access.equal va.access vb.access
            &&
              (match
                 Type_equivalence.equivalent t ~rank (fun () ->
                   Ok
                     [ ( Type.ATy (inst_open va.scheme)
                       , Type.ATy (inst_open vb.scheme) )
                     ])
               with
              | Ok matched -> matched
              | Error (_ : Nothing.t) -> .)
          | Exception ea, Exception eb ->
            String.equal ea.ctor.name eb.ctor.name
            && matches_exception
                 t
                 program
                 ~viewpoint
                 ~known:Compiled_modules.empty
                 ~rank
                 ea.ctor
                 eb.ctor
          | Module ma, Module mb ->
            String.equal ma.name mb.name
            && equivalent_module_types
                 t
                 program
                 ~viewpoint
                 ~rank
                 ma.sig_
                 mb.sig_
          | Module_type ma, Module_type mb ->
            String.equal ma.name mb.name
            && equivalent_module_types
                 t
                 program
                 ~viewpoint
                 ~rank
                 ma.sig_
                 mb.sig_
          | Module_alias ma, Module_alias mb ->
            String.equal ma.name mb.name
            && (Module_path.equal ma.target mb.target
                ||
                match
                  ( Module_scope.transparent_path viewpoint ma.target
                  , Module_scope.transparent_path viewpoint mb.target )
                with
                | Some pa, Some pb -> Module_path.equal pa pb
                | _ -> false)
          | Implicit_module ima, Implicit_module imb ->
            String.equal ima.name imb.name
            && equivalent_implicit_modules t program ~viewpoint ~rank ima imb
          | _ -> false))
    | ( Functor { params = params_a; result = res_a; _ }
      , Functor { params = params_b; result = res_b; _ } ) ->
      if List.length params_a <> List.length params_b
      then false
      else (
        let rec check_params pa pb ra rb =
          match pa, pb with
          | [], [] -> equivalent_module_types t program ~viewpoint ~rank ra rb
          | ( (a : Compiled_sig.Param.t) :: rest_a
            , (b : Compiled_sig.Param.t) :: rest_b ) ->
            if not
                 (equivalent_module_types
                    t
                    program
                    ~viewpoint
                    ~rank
                    a.sig_
                    b.sig_)
            then false
            else (
              let shared_id = Program_env.fresh_self_id program in
              let shared_path = Module_path.self shared_id [] in
              let sub_params self ps =
                List.map ps ~f:(fun (p : Compiled_sig.Param.t) ->
                  { p with
                    sig_ =
                      Compiled_sig.substitute_root
                        t
                        ~self
                        ~target:shared_path
                        p.sig_
                  })
              in
              let rest_a = sub_params a.self rest_a in
              let rest_b = sub_params b.self rest_b in
              let ra =
                Compiled_sig.substitute_root
                  t
                  ~self:a.self
                  ~target:shared_path
                  ra
              in
              let rb =
                Compiled_sig.substitute_root
                  t
                  ~self:b.self
                  ~target:shared_path
                  rb
              in
              check_params rest_a rest_b ra rb)
          | _ -> false
        in
        check_params params_a params_b res_a res_b)
    | Sig _, Functor _ | Functor _, Sig _ -> false

and instantiate_shared_type_params
  t
  (program : Program_env.t)
  ~viewpoint
  (params_a : (string * Type.arg) list)
  (params_b : (string * Type.arg) list)
  =
  if List.length params_a <> List.length params_b
     || not
          (Compiled_sig.same_param_kinds
             (List.map params_a ~f:snd)
             (List.map params_b ~f:snd))
  then None
  else if List.is_empty params_a
  then Some (Fn.id, Fn.id)
  else (
    let tp_self = Module_path.self (Program_env.fresh_self_id program) [] in
    let map_a = Int.Table.create () in
    let map_b = Int.Table.create () in
    let mode_a = Int.Table.create () in
    let mode_b = Int.Table.create () in
    List.iter2_exn params_a params_b ~f:(fun (pname, pa) (_, pb) ->
      match pa, pb with
      | Type.ATy (TVar va), Type.ATy (TVar vb) ->
        let cn = Canonical_name.create tp_self pname in
        Type_env.declare_compiled
          program.type_env
          viewpoint
          cn
          { Signature.Type_decl.name = pname; params = []; kind = Abstract };
        let rigid = Type.TCon (cn, []) in
        Hashtbl.set map_a ~key:va.id ~data:rigid;
        Hashtbl.set map_b ~key:vb.id ~data:rigid
      | Type.AMode (Mode_arg.Var va), Type.AMode (Mode_arg.Var vb) ->
        let shared = Mode.Var.create_generic program.modes in
        Hashtbl.set mode_a ~key:(Mode.Var.id va) ~data:shared;
        Hashtbl.set mode_b ~key:(Mode.Var.id vb) ~data:shared
      | _ -> ());
    let make_subst tbl mode_tbl =
      let mapper : Type.Mapper.t =
        { ty =
            (fun v ->
              Hashtbl.find tbl v.id |> Option.value ~default:(Type.TVar v))
        ; row = (fun v -> Type.RVar v)
        ; presence = (fun v -> Type.PVar v)
        ; keeps =
            (fun (type a b) (v : (a, b) Type.Var.t) ->
              not (Hashtbl.mem tbl v.id))
        ; id = (fun () -> Fresh.id t)
        ; mode =
            (fun v ->
              Hashtbl.find mode_tbl (Mode.Var.id v) |> Option.value ~default:v)
        }
      in
      fun (sig_ : Compiled_sig.t) ->
        Compiled_sig.map_types (Type.map_ty mapper) sig_
    in
    Some (make_subst map_a mode_a, make_subst map_b mode_b))

and equivalent_implicit_modules
  t
  (program : Program_env.t)
  ~viewpoint
  ~rank
  (ima : Compiled_sig.Implicit_module.t)
  (imb : Compiled_sig.Implicit_module.t)
  =
  Bool.equal ima.fallback imb.fallback
  &&
  match
    instantiate_shared_type_params
      t
      program
      ~viewpoint
      ima.type_params
      imb.type_params
  with
  | None -> false
  | Some (subst_a, subst_b) ->
    let pa =
      List.map ima.implicit_params ~f:(fun p ->
        { p with sig_ = subst_a p.sig_ })
    in
    let pb =
      List.map imb.implicit_params ~f:(fun p ->
        { p with sig_ = subst_b p.sig_ })
    in
    let ra = subst_a ima.sig_ in
    let rb = subst_b imb.sig_ in
    if List.length pa <> List.length pb
    then false
    else (
      let rec check_params pa pb ra rb =
        match pa, pb with
        | [], [] ->
          Canonical_name.Set.equal
            (Compiled_sig.named_sigs ra)
            (Compiled_sig.named_sigs rb)
          && equivalent_module_types t program ~viewpoint ~rank ra rb
        | ( (p1 : Compiled_sig.Param.t) :: rest1
          , (p2 : Compiled_sig.Param.t) :: rest2 ) ->
          equivalent_module_types t program ~viewpoint ~rank p1.sig_ p2.sig_
          &&
          let shared_id = Program_env.fresh_self_id program in
          let shared_path = Module_path.self shared_id [] in
          let sub_p id ps =
            List.map ps ~f:(fun (p : Compiled_sig.Param.t) ->
              { p with
                sig_ =
                  Compiled_sig.substitute_root
                    t
                    ~self:id
                    ~target:shared_path
                    p.sig_
              })
          in
          let rest1 = sub_p p1.self rest1 in
          let rest2 = sub_p p2.self rest2 in
          let ra =
            Compiled_sig.substitute_root t ~self:p1.self ~target:shared_path ra
          in
          let rb =
            Compiled_sig.substitute_root t ~self:p2.self ~target:shared_path rb
          in
          check_params rest1 rest2 ra rb
        | _ -> false
      in
      check_params pa pb ra rb)
;;

(* [t], describing the module at its [self], as describing the module at
   [target] instead: an alias of it. *)
let rebase fresh ~target (t : Compiled_sig.t) =
  match t with
  | Sig { self = { root = Self _; segments = [] }; _ } ->
    Compiled_sig.instantiate_top fresh ~target t
  | Sig { self; _ } when not (Module_path.equal self target) ->
    Compiled_sig.substitute_paths fresh [ self, target ] t
  | Sig _ | Functor _ -> t
;;

(* A value [got_val] of a signature describing the module at [got_path], checked
   against [compiled_val]: its modes then its type. *)
let match_compiled_value
  ~report
  ~known
  (callbacks : Callbacks.t)
  t
  (program : Program_env.t)
  ~viewpoint
  ~shown
  ~got_path
  ~sig_self
  ~(got_val : Compiled_sig.Val.t)
  ~(compiled_val : Compiled_sig.Val.t)
  =
  if compiled_val.mut_ && not got_val.mut_
  then
    report
      program
      (Typecheck_error.create
         ~loc:compiled_val.loc
         (Signature_not_mutable
            { name = compiled_val.name; defined_at = got_val.loc }))
  else (
    let scope = callbacks.toplevel_scope t program viewpoint in
    let modes = Scope.modes scope in
    let got =
      expand_ty t program ~viewpoint ~known got_val.scheme
      |> Scheme.instantiate t ~rank:scope.rank
    in
    let mode_of ?(suggestion = "") (value : Compiled_sig.Val.t) ~shown_name =
      Mode_rules.annotated_sig
        ~why:(fun mode ->
          sprintf "the signature gives %s mode %s%s" shown_name mode suggestion)
        modes
        ~stage:value.stage
        ~provenance:value.provenance
        ~access:value.access
        ~loc:value.mode_loc
    in
    let got_shown_name =
      Canonical_name.to_string_hum
        (Canonical_name.create (Shown.path shown got_path) got_val.name)
    in
    let suggestion =
      modality_suggestion
        ~stage:got_val.stage
        ~provenance:got_val.provenance
        ~access:got_val.access
    in
    Mode_rules.initializes
      ~ty:got
      ~why:(sprintf "%s is given the signature's mode")
      modes
      ~value:(mode_of got_val ~shown_name:got_shown_name)
      ~held:(mode_of compiled_val ~shown_name:compiled_val.name ~suggestion)
      ~name:got_shown_name
      ~loc:compiled_val.loc;
    check_value_type
      ~equiv_sig:(equivalent_module_types t program ~viewpoint ~rank:scope.rank)
      ~report
      t
      program
      ~viewpoint
      ~known
      ~scope
      ~display:(Shown.ty t shown)
      ~sig_self
      ~frames_at:sig_self
      ~owner:(Lazy.from_val scope)
      ~compiled_val
      ~got
      ~got_scheme:(Some got_val.scheme)
      ~defined_at:got_val.loc)
;;

(* Reports [error], found matching a part of the functor [name], at [loc] as
   [kind] of it, unless an earlier report explains it. *)
let report_nested ~report (program : Program_env.t) ~loc ~kind error =
  match Typecheck_error.reported error with
  | Some reported -> Program_env.note_explained program ~loc reported
  | None ->
    report
      program
      (Typecheck_error.create ~loc (kind error.Typecheck_error.kind))
;;

(* Whether each of a signature's functor parameters [params] matches the
   implementation's of its position, [impl_params] (named, and their signatures
   with each parameter's [Self] that of [params]'s of its position): the
   implementation must accept every module the signature's parameter does.
   Reports each mismatch. *)
let rec match_functor_params
  callbacks
  t
  (program : Program_env.t)
  ~viewpoint
  ~report
  ~known
  ~loc
  ~name
  ~shown
  ~(params : Compiled_sig.Param.t list)
  ~impl_params
  =
  let shown = Shown.params params @ shown in
  List.fold
    (List.zip_exn params impl_params)
    ~init:true
    ~f:(fun ok ((param : Compiled_sig.Param.t), (impl_param, impl_sig)) ->
      let reported = Queue.create () in
      let (), errors =
        Program_env.isolated program ~f:(fun () ->
          match_compiled_modules
            ~report:(fun _ error -> Queue.enqueue reported error)
            ~known
            callbacks
            t
            program
            ~viewpoint
            ~shown
            ~loc:param.loc
            ~name:param.name
            ~got_path:(Module_path.self param.self [])
            ~got:param.sig_
            impl_sig)
      in
      match Queue.to_list reported @ errors with
      | [] -> ok
      | errors ->
        List.iter
          errors
          ~f:
            (report_nested ~report program ~loc ~kind:(fun error ->
               Functor_signature_param_mismatch
                 { name; param = param.name; impl_param; error }));
        false)

(* The compiled result [impl_result] of an implementation's functor [name] (its
   parameters' [Self]s those of [params]) checked against the signature's
   [result]. [applied] is the path of the implementation's application to the
   parameters, if it has one. *)
and match_functor_result
  ?applied
  callbacks
  t
  (program : Program_env.t)
  ~viewpoint
  ~report
  ~known
  ~loc
  ~name
  ~functor_path
  ~shown
  ~(params : Compiled_sig.Param.t list)
  ~(impl_result : Compiled_sig.t)
  ~(result : Compiled_sig.t)
  =
  (* The application's types are its abstract types: the result named by the
     application's path is strengthened by it. *)
  let result_path =
    match applied with
    | Some applied -> applied
    | None -> Module_path.self (Program_env.fresh_self_id program) []
  in
  let got = Compiled_sig.instantiate_top t ~target:result_path impl_result in
  let known = Compiled_modules.add known result_path got in
  let shown =
    let shown = Shown.params params @ shown in
    match applied with
    | Some _ -> shown
    | None -> (result_path, Shown.applied shown ~functor_path params) :: shown
  in
  let report program error =
    report_nested ~report program ~loc error ~kind:(fun error ->
      Functor_signature_result_mismatch { name; error })
  in
  match got, result with
  | Sig _, Sig _ ->
    match_compiled_sigs
      ~report
      ~known
      callbacks
      t
      program
      ~viewpoint
      ~shown
      ~got_path:result_path
      ~got
      result
  | ( Functor { params = impl_params; result = impl_result; witness = _ }
    , Functor { params; result; witness = _ } ) ->
    match_compiled_functors
      ~shown
      callbacks
      t
      program
      ~viewpoint
      ~report
      ~known
      ~loc
      ~name
      ~functor_path:result_path
      ~impl_params
      ~impl_result
      ~params
      ~result
  | Sig _, Functor _ ->
    report
      program
      (Typecheck_error.create
         ~loc
         (Functor_signature_mismatch
            { name; reason = "its result is not a functor" }))
  | Functor _, Sig _ ->
    report
      program
      (Typecheck_error.create
         ~loc
         (Functor_signature_mismatch
            { name; reason = "its result is a functor" }))

(* Compiled functor signatures: [params] contravariantly, each implementation's
   parameter bound to the [Self] of the signature's of its position, then the
   results covariantly. *)
and match_compiled_functors
  callbacks
  t
  program
  ~viewpoint
  ~report
  ~known
  ~loc
  ~name
  ~functor_path
  ~shown
  ~(impl_params : Compiled_sig.Param.t list)
  ~impl_result
  ~(params : Compiled_sig.Param.t list)
  ~result
  =
  if List.length impl_params <> List.length params
  then
    report
      program
      (Typecheck_error.create
         ~loc
         (Functor_signature_mismatch
            { name
            ; reason =
                sprintf
                  "it takes %d arguments, not %d"
                  (List.length impl_params)
                  (List.length params)
            }))
  else (
    let bound sig_ =
      List.fold2_exn impl_params params ~init:sig_ ~f:(fun acc impl param ->
        Compiled_sig.substitute_root
          t
          ~self:impl.self
          ~target:(Module_path.self param.self [])
          acc)
    in
    let known = Compiled_modules.add_params known params in
    if match_functor_params
         ~shown
         callbacks
         t
         program
         ~viewpoint
         ~report
         ~known
         ~loc
         ~name
         ~params
         ~impl_params:
           (List.map impl_params ~f:(fun (impl : Compiled_sig.Param.t) ->
              impl.name, bound impl.sig_))
    then
      match_functor_result
        ~shown
        callbacks
        t
        program
        ~viewpoint
        ~report
        ~known
        ~loc
        ~name
        ~functor_path
        ~params
        ~impl_result:(bound impl_result)
        ~result)

(* The compiled signature [got] of the module [name] at [got_path], a signature
   or a functor's, checked against [expected]. *)
and match_compiled_modules
  ~report
  ~known
  callbacks
  t
  program
  ~viewpoint
  ~shown
  ~loc
  ~name
  ~got_path
  ~(got : Compiled_sig.t)
  (expected : Compiled_sig.t)
  =
  let mismatch kind = report program (Typecheck_error.create ~loc kind) in
  let explained (sig_ : Compiled_sig.t) =
    Compiled_sig.is_dropped sig_ || Option.is_some (Compiled_sig.witness sig_)
  in
  match got, expected with
  | _ when explained got || explained expected -> ()
  | Sig _, Sig _ ->
    match_compiled_sigs
      ~report
      ~known
      callbacks
      t
      program
      ~viewpoint
      ~shown
      ~got_path
      ~got
      expected
  | ( Functor { params = impl_params; result = impl_result; witness = _ }
    , Functor { params; result; witness = _ } ) ->
    match_compiled_functors
      ~shown
      callbacks
      t
      program
      ~viewpoint
      ~report
      ~known
      ~loc
      ~name
      ~functor_path:got_path
      ~impl_params
      ~impl_result
      ~params
      ~result
  | Functor _, Sig _ ->
    mismatch (Invalid_constraint "A functor type is not a signature")
  | Sig _, Functor _ ->
    mismatch
      (Functor_signature_mismatch { name; reason = "it is not a functor" })

(* The signature [got] of the module at [got_path] checked against [expected],
   as [match_sig_with_mismatched] checks a module's members. Both are [Sig]s:
   [match_compiled_modules] matches functors. *)
and match_compiled_sigs
  ~report
  ~known
  (callbacks : Callbacks.t)
  t
  (program : Program_env.t)
  ~viewpoint
  ~shown
  ~got_path
  ~(got : Compiled_sig.t)
  (expected : Compiled_sig.t)
  =
  if Compiled_sig.is_dropped got
     || Compiled_sig.is_dropped expected
     || Option.is_some (Compiled_sig.witness got)
     || Option.is_some (Compiled_sig.witness expected)
  then ()
  else (
    match got, Compiled_sig.instantiate_top t ~target:got_path expected with
    | Functor _, _ | _, Functor _ ->
      raise_s
        [%message
          "Sig_match.match_compiled_sigs: a functor" (got_path : Module_path.t)]
    | Sig { items = got_items; _ }, Sig { self = expected_self; items; _ } ->
      Type_env.with_viewpoint program.type_env viewpoint
      @@ fun () ->
      let find ~f = List.find_map got_items ~f in
      let mismatch ~loc kind =
        report program (Typecheck_error.create ~loc kind)
      in
      let missing ~kind ~loc name =
        mismatch ~loc (Signature_missing { kind; name })
      in
      let rank () = (callbacks.toplevel_scope t program viewpoint).rank in
      let mismatched_types = Canonical_name.Hash_set.create () in
      List.iter items ~f:(function
        | Compiled_sig.Item.Type { decl; reflected = _; loc; name_loc } ->
          (match
             find ~f:(function
               | Compiled_sig.Item.Type { decl = defined; loc; _ }
                 when String.equal defined.name decl.name -> Some (defined, loc)
               | _ -> None)
           with
           | None -> missing ~kind:"type" ~loc:name_loc decl.name
           | Some (defined, defined_at) ->
             let got_name = Canonical_name.create got_path decl.name in
             let matches =
               match decl.kind, defined.kind with
               | Abstract_unsized, _ ->
                 Compiled_sig.same_param_kinds decl.params defined.params
               | Abstract, Abstract_unsized -> false
               | Abstract, _ ->
                 Compiled_sig.same_param_kinds decl.params defined.params
                 && Package_sig.is_type_decl_sized
                      t
                      program.type_env
                      ~name:got_name
                      defined
               | (Alias _ | Variant _ | Record _), (Abstract | Abstract_unsized)
                 ->
                 matches_type_decl
                   ~known
                   t
                   program
                   ~viewpoint
                   ~rank:(rank ())
                   decl
                   { defined with
                     kind = Alias (Type.TCon (got_name, defined.params))
                   }
               | (Alias _ | Variant _ | Record _), _ ->
                 matches_type_decl
                   ~known
                   t
                   program
                   ~viewpoint
                   ~rank:(rank ())
                   decl
                   defined
             in
             if not matches
             then (
               Hash_set.add
                 mismatched_types
                 (Canonical_name.create expected_self decl.name);
               Hash_set.add mismatched_types got_name;
               mismatch
                 ~loc
                 (Signature_type_mismatch { name = decl.name; defined_at })))
        | _ -> ());
      let unexpand_ty ty =
        if Hash_set.is_empty mismatched_types
        then ty
        else
          Compiled_sig.unexpand_abbreviations
            t
            (Hash_set.mem mismatched_types)
            ty
      in
      let find_module name =
        find ~f:(function
          | Compiled_sig.Item.Module { name = name'; sig_; _ }
            when String.equal name' name -> Some (`Sig sig_)
          | Module_alias { name = name'; target; _ }
            when String.equal name' name -> Some (`Alias target)
          | _ -> None)
      in
      List.iter items ~f:(fun (item : Compiled_sig.Item.t) ->
        match item with
        | Type _ -> ()
        | Val compiled_val ->
          (match
             find ~f:(function
               | Compiled_sig.Item.Val got_val
                 when String.equal got_val.name compiled_val.name ->
                 Some got_val
               | _ -> None)
           with
           | None ->
             missing ~kind:"value" ~loc:compiled_val.name_loc compiled_val.name
           | Some got_val ->
             match_compiled_value
               ~report
               ~known
               callbacks
               t
               program
               ~viewpoint
               ~shown
               ~got_path
               ~sig_self:expected_self
               ~got_val:{ got_val with scheme = unexpand_ty got_val.scheme }
               ~compiled_val:
                 { compiled_val with scheme = unexpand_ty compiled_val.scheme })
        | Exception { ctor; loc; name_loc } ->
          (match
             find ~f:(function
               | Compiled_sig.Item.Exception got
                 when String.equal got.ctor.name ctor.name -> Some got
               | _ -> None)
           with
           | None -> missing ~kind:"exception" ~loc:name_loc ctor.name
           | Some got ->
             let ctor =
               { ctor with args = List.map ctor.args ~f:unexpand_ty }
             in
             if not
                  (matches_exception
                     t
                     program
                     ~viewpoint
                     ~known
                     ~rank:(rank ())
                     ctor
                     { got.ctor with
                       args = List.map got.ctor.args ~f:unexpand_ty
                     })
             then
               mismatch
                 ~loc
                 (Signature_exception_mismatch
                    { name = ctor.name; defined_at = got.loc }))
        | Module { name; sig_ = expected_sub; loc; name_loc } ->
          let match_compiled ~got_path ~got =
            match_compiled_modules
              ~report
              ~known
              callbacks
              t
              program
              ~viewpoint
              ~shown
              ~loc
              ~name
              ~got_path
              ~got
              (rebase t ~target:got_path expected_sub)
          in
          (match find_module name with
           | None -> missing ~kind:"module" ~loc:name_loc name
           | Some (`Sig got) ->
             match_compiled
               ~got_path:(Module_path.child got_path (Name name))
               ~got
           | Some (`Alias target) ->
             (match Compiled_modules.resolve t ~viewpoint known target with
              | Ok (Sig { path; sig_ = got; describes = _ }) ->
                match_compiled ~got_path:path ~got
              | Ok (Other real) ->
                match_real_module
                  ~report
                  ~known
                  ~shown
                  ~mismatched_types
                  callbacks
                  t
                  program
                  ~viewpoint
                  ~loc
                  ~name
                  real
                  (rebase t ~target:(Module_scope.path real) expected_sub)
              | Error (unresolved : Compiled_module.Unresolved.t) ->
                (* Elaborating the signature resolved the alias (or dropped it,
                   with a witness), and a substitution only names modules
                   [known] or the program has. *)
                raise_s
                  [%message
                    "Sig_match: an unresolved alias"
                      name
                      (target : Module_path.t)
                      (unresolved : Compiled_module.Unresolved.t)]))
        | Implicit_module exp_im ->
          (match
             find ~f:(function
               | Compiled_sig.Item.Implicit_module act_im
                 when String.equal act_im.name exp_im.name ->
                 Some (`Implicit act_im)
               | Module { name = n; loc = mloc; _ }
                 when String.equal n exp_im.name -> Some (`Plain mloc)
               | _ -> None)
           with
           | None ->
             missing ~kind:"implicit module" ~loc:exp_im.name_loc exp_im.name
           | Some (`Plain defined_at) ->
             mismatch
               ~loc:exp_im.loc
               (Signature_not_implicit { name = exp_im.name; defined_at })
           | Some (`Implicit act_im) ->
             (match
                instantiate_shared_type_params
                  t
                  program
                  ~viewpoint
                  exp_im.type_params
                  act_im.type_params
              with
              | None ->
                mismatch
                  ~loc:exp_im.loc
                  (Signature_implicit_mismatch
                     { name = exp_im.name
                     ; reason = "type parameters do not match"
                     })
              | Some (subst_exp, subst_act) ->
                let exp_ps =
                  List.map exp_im.implicit_params ~f:(fun p ->
                    { p with sig_ = subst_exp p.sig_ })
                in
                let act_ps =
                  List.map act_im.implicit_params ~f:(fun p ->
                    { p with sig_ = subst_act p.sig_ })
                in
                let exp_res = subst_exp exp_im.sig_ in
                let act_res = subst_act act_im.sig_ in
                if List.length exp_ps <> List.length act_ps
                then
                  mismatch
                    ~loc:exp_im.loc
                    (Signature_implicit_mismatch
                       { name = exp_im.name
                       ; reason =
                           sprintf
                             "expected %d implicit parameters, got %d"
                             (List.length exp_ps)
                             (List.length act_ps)
                       })
                else (
                  let rec check_ps ep ap er ar =
                    match ep, ap with
                    | [], [] ->
                      match_compiled_sigs
                        ~report
                        ~known
                        callbacks
                        t
                        program
                        ~viewpoint
                        ~shown
                        ~got_path:
                          (Module_path.child got_path (Name exp_im.name))
                        ~got:ar
                        er
                    | ( (p1 : Compiled_sig.Param.t) :: r1
                      , (p2 : Compiled_sig.Param.t) :: r2 ) ->
                      if not
                           (equivalent_module_types
                              t
                              program
                              ~viewpoint
                              ~rank:(rank ())
                              p1.sig_
                              p2.sig_)
                      then
                        mismatch
                          ~loc:exp_im.loc
                          (Signature_implicit_mismatch
                             { name = exp_im.name
                             ; reason =
                                 sprintf
                                   "implicit parameter `%s` signature does not \
                                    match"
                                   p1.name
                             })
                      else (
                        let shared_id = Program_env.fresh_self_id program in
                        let shared_path = Module_path.self shared_id [] in
                        let sub_p id ps =
                          List.map ps ~f:(fun (p : Compiled_sig.Param.t) ->
                            { p with
                              sig_ =
                                Compiled_sig.substitute_root
                                  t
                                  ~self:id
                                  ~target:shared_path
                                  p.sig_
                            })
                        in
                        let er =
                          Compiled_sig.substitute_root
                            t
                            ~self:p1.self
                            ~target:shared_path
                            er
                        in
                        let ar =
                          Compiled_sig.substitute_root
                            t
                            ~self:p2.self
                            ~target:shared_path
                            ar
                        in
                        check_ps (sub_p p1.self r1) (sub_p p2.self r2) er ar)
                    | _ -> ()
                  in
                  check_ps exp_ps act_ps exp_res act_res)))
        | Module_type { name; sig_ = expected_sig; loc; name_loc } ->
          (match
             find ~f:(function
               | Compiled_sig.Item.Module_type { name = name'; sig_; loc; _ }
                 when String.equal name' name -> Some (sig_, loc)
               | _ -> None)
           with
           | None -> missing ~kind:"module type" ~loc:name_loc name
           | Some (defined_sig, defined_at) ->
             if not
                  (equivalent_module_types
                     t
                     program
                     ~viewpoint
                     ~rank:(rank ())
                     expected_sig
                     defined_sig)
             then
               mismatch
                 ~loc
                 (Signature_module_type_mismatch { name; defined_at }))
        | Module_alias
            { name; target = expected_path; views = _; loc; name_loc } ->
          let module_of target =
            match Compiled_modules.resolve t ~viewpoint known target with
            | Ok (Sig { path; _ }) -> Some path
            | Ok (Other _) | Error _ ->
              Module_scope.transparent_path viewpoint target
          in
          let same target =
            Module_path.equal target expected_path
            ||
            match module_of target, module_of expected_path with
            | Some a, Some b -> Module_path.equal a b
            | _ -> false
          in
          (match find_module name with
           | None -> missing ~kind:"module" ~loc:name_loc name
           | Some (`Alias target) when same target -> ()
           | Some (`Alias _ | `Sig _) ->
             mismatch
               ~loc
               (Signature_module_alias_mismatch
                  { name
                  ; expected = Resolved_module (Shown.path shown expected_path)
                  }))))

(* Matches the functor [source] against a signature's functor item: each of the
   item's parameters must match the implementation's, bound to the same [Self],
   and the implementation's result the item's. A functor with a body has no
   compiled result: its module, of its body checked with its parameters
   abstract, is matched instead, the item's parameters standing for the
   implementation's. *)
and match_functor_item
  callbacks
  t
  (program : Program_env.t)
  ~viewpoint
  ~report
  ~known
  ~loc
  ~name
  ~functor_path
  ~shown
  ~(source : Module_scope.Application_functor.t)
  ~impl_param_names
  ~(params : Compiled_sig.Param.t list)
  ~result
  =
  let arg_paths =
    List.map params ~f:(fun (param : Compiled_sig.Param.t) ->
      Module_path.self param.self [])
  in
  let outer_known = known in
  let known = Compiled_modules.add_params known params in
  (* The implementation's signature failed to compile: explained by the error
     that left it out, if any. *)
  let uncompiled () =
    let explained =
      match Compiled_sig_elab.compiled_functor_of_source t program source with
      | Ok compiled ->
        Compiled_sig.is_dropped compiled
        || Option.is_some (Compiled_sig.witness compiled)
      | Error witness -> Option.is_some witness
    in
    if not explained
    then
      report
        program
        (Typecheck_error.create
           ~loc
           (Functor_signature_mismatch
              { name; reason = "its signature failed to compile" }))
  in
  let mismatch reason =
    report
      program
      (Typecheck_error.create
         ~loc
         (Functor_signature_mismatch { name; reason }))
  in
  match
    Compiled_sig_elab.application_param_sigs t program ~source ~arg_paths
  with
  | Error (Explained witness) -> Program_env.note_explained program ~loc witness
  | Error Not_a_functor -> mismatch "it is not a functor"
  | Error (Arity arity) ->
    mismatch
      (sprintf "it takes %d arguments, not %d" arity (List.length params))
  | Ok impl_param_sigs ->
    if match_functor_params
         ~shown
         callbacks
         t
         program
         ~viewpoint
         ~report
         ~known
         ~loc
         ~name
         ~params
         ~impl_params:
           (List.map2_exn
              impl_param_names
              impl_param_sigs
              ~f:(fun impl_param (_, sig_) -> impl_param, sig_))
    then (
      match
        Compiled_sig_elab.application_result_sig t program ~source ~arg_paths
      with
      | Some impl_result ->
        let real_functor_path =
          match source with
          | Functor functor_ | View functor_ -> Module_scope.path functor_
          | Sealed (seal, sealed_name) ->
            Module_path.child (Module_scope.path seal.sealed) (Name sealed_name)
        in
        match_functor_result
          ~shown
          ?applied:
            (let%map.Option parent, last =
               Module_path.split_last real_functor_path
             in
             Module_path.child parent (Apply (last, arg_paths)))
          callbacks
          t
          program
          ~viewpoint
          ~report
          ~known
          ~loc
          ~name
          ~functor_path
          ~params
          ~impl_result
          ~result
      | None ->
        (match source, result with
         | Functor _, Functor { witness = Some witness; _ } ->
           Program_env.note_explained program ~loc witness
         | Functor _, Functor { witness = None; _ } ->
           (* A functor's body is a structure. *)
           mismatch "its result is not a functor"
         | Functor functor_, Sig _ ->
           let body_path = Module_scope.path functor_ in
           let impl_paths =
             List.map impl_param_names ~f:(fun impl_param ->
               Module_path.child body_path (Name impl_param))
           in
           let at_impl_paths sig_ =
             List.fold2_exn
               params
               impl_paths
               ~init:sig_
               ~f:(fun acc param impl_path ->
                 Compiled_sig.substitute_root
                   t
                   ~self:param.self
                   ~target:impl_path
                   acc)
           in
           let known =
             List.fold2_exn
               params
               impl_paths
               ~init:outer_known
               ~f:(fun known param impl_path ->
                 Compiled_modules.add known impl_path (at_impl_paths param.sig_))
           in
           let result =
             at_impl_paths result
             |> Compiled_sig.instantiate_top t ~target:body_path
           in
           let applied =
             Shown.applied (Shown.params params @ shown) ~functor_path params
           in
           match_sig_with_mismatched
             ~known
             ~shown:
               (List.map2_exn
                  impl_paths
                  params
                  ~f:(fun impl_path (param : Compiled_sig.Param.t) ->
                    impl_path, Module_path.program [ Name param.name ])
                @ ((body_path, applied) :: shown))
             ~report:(fun program error ->
               report_nested ~report program ~loc error ~kind:(fun error ->
                 Functor_signature_result_mismatch { name; error }))
             ~mismatched_types:(Canonical_name.Hash_set.create ())
             callbacks
             t
             program
             ~viewpoint
             ~path:None
             functor_
             result
         | (View _ | Sealed _), _ -> uncompiled ()))

(* The member functor [member] of [parent], as the module [name] of a signature,
   checked against the signature's functor [params] -> [result]. *)
and match_functor_member
  ~report
  ~known
  ~shown
  callbacks
  t
  program
  ~viewpoint
  ~loc
  ~name
  ~parent
  ~member
  ~params
  ~result
  =
  let mismatch reason =
    report
      program
      (Typecheck_error.create
         ~loc
         (Functor_signature_mismatch { name; reason }))
  in
  match Module_scope.resolve_alias parent member with
  | Error _ -> ()
  | Ok _ ->
    let expected = List.length params in
    (match
       ( Module_scope.functor_params parent (Name member)
       , Module_scope.seen_functor ~viewer:viewpoint parent member )
     with
     | Some ps, _ when List.length ps <> expected ->
       mismatch
         (sprintf "it takes %d arguments, not %d" (List.length ps) expected)
     | None, _ | _, None -> mismatch "it is not a functor"
     | Some _, Some (source, impl_param_names) ->
       match_functor_item
         ~shown
         callbacks
         t
         program
         ~viewpoint
         ~report
         ~known
         ~loc
         ~name
         ~functor_path:
           (Module_path.child (Module_scope.path parent) (Name member))
         ~source
         ~impl_param_names
         ~params
         ~result)

(* The module [real], the target of the alias [name] of a signature, checked
   against the signature's [expected]. *)
and match_real_module
  ~report
  ~known
  ~shown
  ~mismatched_types
  callbacks
  t
  program
  ~viewpoint
  ~loc
  ~name
  real
  (expected : Compiled_sig.t)
  =
  match expected with
  | Sig _ ->
    match_sig_with_mismatched
      ~shown
      ~known
      ~report
      ~mismatched_types
      callbacks
      t
      program
      ~viewpoint
      ~path:None
      real
      expected
  | Functor { params; result; witness = _ } ->
    (match
       ( List.nth (Module_scope.scopes_out real) 1
       , List.last (Module_scope.path real).segments )
     with
     | Some parent, Some (Name member) ->
       match_functor_member
         ~report
         ~known
         ~shown
         callbacks
         t
         program
         ~viewpoint
         ~loc
         ~name
         ~parent
         ~member
         ~params
         ~result
     | None, _ | _, (None | Some (Apply _ | Struct_arg _)) ->
       (* A root, or an application's result: a structure. *)
       report
         program
         (Typecheck_error.create
            ~loc
            (Functor_signature_mismatch { name; reason = "it is not a functor" })))

and match_sig_with_mismatched
  ?frames_at
  ?(shown = [])
  ?(known = Compiled_modules.empty)
  ?(report =
    fun program error ->
      ignore (Program_env.report program error : Error_sink.Reported.t))
  ~mismatched_types
  (callbacks : Callbacks.t)
  t
  (program : Program_env.t)
  ~viewpoint
  ~path:target_path
  target
  (compiled : Compiled_sig.t)
  =
  Type_env.with_viewpoint program.type_env viewpoint
  @@ fun () ->
  match compiled with
  | Functor _ ->
    (* Its callers match a functor type against a structure as a mismatch, and
       against a functor with [match_functor_member]. *)
    raise_s
      [%message
        "Sig_match.match_sig_with_mismatched: a functor type"
          ~target:(Module_scope.path target : Module_path.t)]
  | Sig { self = sig_self; items; _ } ->
    (* The path the signature's sealed frames are of, as users see them:
       [sig_self] but for a seal of an alias, whose [sig_self] is the alias's
       target ([Compiled_sig.instantiate_top_at]). *)
    let frames_at = Option.value frames_at ~default:sig_self in
    let view = Module_scope.view viewpoint (Module_scope.path target) in
    let missing ?namespace ~kind ~loc item_name =
      let error : Typecheck_error.Kind.t =
        Signature_missing { kind; name = item_name }
      in
      let error : Typecheck_error.Kind.t =
        (* Missing as a seal within dropped it: that seal's check reports why. *)
        match
          Option.bind namespace ~f:(fun namespace ->
            Module_scope.hiding_seal
              viewpoint
              (Module_scope.canonical_name target item_name)
              namespace)
        with
        | Some (module_, true) ->
          Hidden_by_signature { error; module_; erroneous = true }
        | Some (_, false) | None -> error
      in
      report program (Typecheck_error.create ~loc error)
    in
    let mismatch ~loc kind =
      report program (Typecheck_error.create ~loc kind)
    in
    let rank () = (callbacks.toplevel_scope t program viewpoint).rank in
    (* An abstract type the implementation does not define is inferred from the
       first value mentioning it, then declared in the implementation. *)
    let abstract_types = Frame_seal.Abstract_types.create () in
    let inferable = Canonical_name.Table.create () in
    let on_inferred name witness =
      let decl, loc, _ = Hashtbl.find_exn inferable name in
      let params =
        List.map decl.Signature.Type_decl.params ~f:(function
          | Type.ATy ty -> ty
          | ARow _ | AMode _ ->
            raise_s [%message "Sig_match: an inferred type has type parameters"])
      in
      let defined =
        { decl with
          kind =
            Alias
              (Frame_witness.instantiate
                 witness
                 ~id:(fun () -> Fresh.id t)
                 params)
        }
      in
      let name = Module_scope.canonical_name target decl.name in
      Type_env.declare_compiled_type program.type_env target ~loc defined;
      (* Declared once what mentions it is checked: checked now, so that what
         runs the program has its definition. *)
      Type_env.ensure_decl program.type_env name;
      match decl.kind with
      | Abstract
        when not
               (Package_sig.is_type_decl_sized t program.type_env ~name defined)
        ->
        mismatch
          ~loc
          (Signature_type_mismatch { name = decl.name; defined_at = loc })
      | Abstract | Abstract_unsized | Alias _ | Variant _ | Record _ -> ()
    in
    (* Check [Type] items first so any mismatched type equations can be
       un-expanded before matching [Val]/[Exception] items that mention them. *)
    List.iter items ~f:(function
      | Compiled_sig.Item.Type { decl; reflected = _; loc; name_loc } ->
        (match Seen.type_ t program view decl.name with
         | `Missing ->
           (match decl.kind with
            | Abstract | Abstract_unsized ->
              let name = Canonical_name.create sig_self decl.name in
              Frame_seal.Abstract_types.add abstract_types name;
              Hashtbl.set inferable ~key:name ~data:(decl, loc, name_loc)
            | Alias _ | Variant _ | Record _ ->
              missing ~namespace:Type ~kind:"type" ~loc:name_loc decl.name)
         | `Failed -> ()
         | `Found (defined, defined_at) ->
           let target_cn = Module_scope.canonical_name target decl.name in
           let defined =
             match defined.kind, decl.kind with
             | (Abstract | Abstract_unsized), (Alias _ | Variant _ | Record _)
               ->
               { defined with
                 kind = Alias (Type.TCon (target_cn, defined.params))
               }
             | _ -> defined
           in
           let matches =
             match decl.kind with
             | Abstract_unsized ->
               Compiled_sig.same_param_kinds decl.params defined.params
             | Abstract ->
               Compiled_sig.same_param_kinds decl.params defined.params
               && Package_sig.is_type_decl_sized
                    t
                    program.type_env
                    ~name:target_cn
                    defined
             | Alias _ | Variant _ | Record _ ->
               matches_type_decl
                 ~known
                 t
                 program
                 ~viewpoint
                 ~rank:(rank ())
                 decl
                 defined
           in
           if not matches
           then (
             Hash_set.add
               mismatched_types
               (Canonical_name.create sig_self decl.name);
             Hash_set.add
               mismatched_types
               (Module_scope.canonical_name target decl.name);
             mismatch
               ~loc
               (Signature_type_mismatch { name = decl.name; defined_at })))
      | _ -> ());
    let unexpand_ty ty =
      if Hash_set.is_empty mismatched_types
      then ty
      else
        Compiled_sig.unexpand_abbreviations t (Hash_set.mem mismatched_types) ty
    in
    List.iter items ~f:(fun (item : Compiled_sig.Item.t) ->
      match item with
      | Type _ -> ()
      | Val compiled_val ->
        let item_name = compiled_val.name in
        let found =
          match target_path with
          | None ->
            let resolved_target =
              Option.value
                (Module_scope.followed_path
                   viewpoint
                   (Module_scope.path target))
                ~default:(Module_scope.path target)
            in
            let canonical = Canonical_name.create resolved_target item_name in
            Some
              (canonical, Module_scope.member_seals viewpoint target item_name)
          | Some path ->
            (match
               Module_scope.find_value
                 viewpoint
                 (Module_scope.member_path path item_name)
                 ~loc:compiled_val.loc
             with
             | Ok (Toplevel { name; seals; views = _ }) -> Some (name, seals)
             | Ok (Prim _ | Intrinsic _ | Unbound) | Error _ -> None)
        in
        (match
           ( Seen.value t program view item_name
           , Option.bind found ~f:(fun (canonical, seals) ->
               Option.map
                 (Program_env.find_toplevel program canonical)
                 ~f:(fun toplevel -> toplevel, seals)) )
         with
         | Some defined_at, Some (toplevel, seals) ->
           let mutable_ =
             Program_env.is_mutable program (Toplevel toplevel.ident)
             && List.for_all seals ~f:(fun seal ->
               match
                 Option.bind
                   (Compiled_sig_elab.seal_compiled t program seal)
                   ~f:(fun c -> Compiled_sig.find_val c seal.name)
               with
               | Some v -> v.mut_
               | None -> true)
           in
           if compiled_val.mut_ && not mutable_
           then
             mismatch
               ~loc:compiled_val.loc
               (Signature_not_mutable { name = item_name; defined_at })
           else (
             let compiled_val =
               { compiled_val with scheme = unexpand_ty compiled_val.scheme }
             in
             match_value
               ~frames_at
               ~shown
               ~known
               ~equiv_sig:(equivalent_module_types t program ~viewpoint ~rank:0)
               ~report
               callbacks
               t
               program
               ~viewpoint
               ~sig_self
               ~abstract_types
               ~on_inferred
               ~compiled_val
               ~toplevel
               ~seals
               ~defined_at)
         | _ ->
           missing
             ~namespace:Value
             ~kind:"value"
             ~loc:compiled_val.name_loc
             item_name)
      | Exception { ctor; loc; name_loc } ->
        (match Seen.exception_ t program view ctor.name with
         | `Missing ->
           missing
             ~namespace:Constructor
             ~kind:"exception"
             ~loc:name_loc
             ctor.name
         | `Failed -> ()
         | `Found (defined, defined_at) ->
           let ctor = { ctor with args = List.map ctor.args ~f:unexpand_ty } in
           if not
                (matches_exception
                   t
                   program
                   ~viewpoint
                   ~known
                   ~rank:(rank ())
                   ctor
                   defined)
           then
             mismatch
               ~loc
               (Signature_exception_mismatch { name = ctor.name; defined_at }))
      | Module
          { name = module_name
          ; sig_ = Functor { params; result; witness }
          ; loc
          ; name_loc
          } ->
        if Option.is_some witness
        then ()
        else (
          match Seen.module_ t program view module_name with
          | None -> missing ~kind:"module" ~loc:name_loc module_name
          | Some () ->
            match_functor_member
              ~report
              ~known
              ~shown
              callbacks
              t
              program
              ~viewpoint
              ~loc
              ~name:module_name
              ~parent:target
              ~member:module_name
              ~params
              ~result)
      | Module
          { name = module_name; sig_ = Sig _ as sub_sig; loc = _; name_loc } ->
        (match Seen.module_ t program view module_name with
         | None -> missing ~kind:"module" ~loc:name_loc module_name
         | Some () ->
           let match_ sub_target =
             let sub_sig =
               let sub_self =
                 match sub_sig with
                 | Sig { self; _ } -> self
                 | Functor _ ->
                   raise_s [%message "Sig_match: matched as a [Sig] above"]
               in
               if Module_path.equal sub_self (Module_scope.path sub_target)
               then sub_sig
               else
                 Compiled_sig.substitute_paths
                   ~frame_substitution:
                     [ sub_self, Module_path.child frames_at (Name module_name)
                     ]
                   t
                   [ sub_self, Module_scope.path sub_target ]
                   sub_sig
             in
             match_sig_with_mismatched
               ~frames_at:(Module_path.child frames_at (Name module_name))
               ~shown
               ~known
               ~report
               ~mismatched_types
               callbacks
               t
               program
               ~viewpoint
               ~path:
                 (Option.map target_path ~f:(fun path ->
                    Module_scope.member_path path module_name))
               sub_target
               sub_sig
           in
           let sub = Module_scope.enter target module_name in
           (match Module_scope.resolve_alias target module_name with
            | Ok (Some aliased)
              when (not (Module_scope.is_view target module_name))
                   || Module_scope.checked_as_target
                        target
                        module_name
                        ~viewpoint -> match_ aliased
            | Ok _ -> match_ sub
            | Error _ -> ()))
      | Implicit_module exp_im ->
        (match Seen.module_ t program view exp_im.name with
         | None ->
           missing ~kind:"implicit module" ~loc:exp_im.name_loc exp_im.name
         | Some () ->
           let sub = Module_scope.enter target exp_im.name in
           if not (Module_scope.is_implicit_module sub)
           then
             mismatch
               ~loc:exp_im.loc
               (Signature_not_implicit
                  { name = exp_im.name; defined_at = Module_scope.loc sub })
           else (
             let sub_path = Module_scope.path sub in
             let entry_opt =
               Implicit_env.find_entry t program ~viewpoint sub_path
             in
             match entry_opt with
             | None ->
               mismatch
                 ~loc:exp_im.loc
                 (Signature_implicit_mismatch
                    { name = exp_im.name
                    ; reason = "not exported as an implicit module"
                    })
             | Some entry ->
               (match
                  instantiate_shared_type_params
                    t
                    program
                    ~viewpoint
                    exp_im.type_params
                    entry.type_params
                with
                | None ->
                  mismatch
                    ~loc:exp_im.loc
                    (Signature_implicit_mismatch
                       { name = exp_im.name
                       ; reason = "type parameters do not match"
                       })
                | Some (subst_exp, subst_act) ->
                  let exp_ps =
                    List.map exp_im.implicit_params ~f:(fun p ->
                      { p with sig_ = subst_exp p.sig_ })
                  in
                  let act_ps =
                    List.map entry.implicit_params ~f:(fun p ->
                      { p with sig_ = subst_act p.sig_ })
                  in
                  let exp_res = subst_exp exp_im.sig_ in
                  let act_res = subst_act entry.sig_ in
                  if List.length exp_ps <> List.length act_ps
                  then
                    mismatch
                      ~loc:exp_im.loc
                      (Signature_implicit_mismatch
                         { name = exp_im.name
                         ; reason =
                             sprintf
                               "expected %d implicit parameters, got %d"
                               (List.length exp_ps)
                               (List.length act_ps)
                         })
                  else if List.is_empty exp_im.type_params
                          && List.is_empty exp_ps
                  then
                    match_sig_with_mismatched
                      ~report
                      ~known
                      ~shown
                      ~mismatched_types
                      callbacks
                      t
                      program
                      ~viewpoint
                      ~path:None
                      sub
                      exp_res
                  else (
                    let rec check_ps ep ap er ar =
                      match ep, ap with
                      | [], [] ->
                        match_compiled_sigs
                          ~report
                          ~known
                          callbacks
                          t
                          program
                          ~viewpoint
                          ~shown
                          ~got_path:sub_path
                          ~got:ar
                          er
                      | ( (p1 : Compiled_sig.Param.t) :: r1
                        , (p2 : Compiled_sig.Param.t) :: r2 ) ->
                        if not
                             (equivalent_module_types
                                t
                                program
                                ~viewpoint
                                ~rank:(rank ())
                                p1.sig_
                                p2.sig_)
                        then
                          mismatch
                            ~loc:exp_im.loc
                            (Signature_implicit_mismatch
                               { name = exp_im.name
                               ; reason =
                                   sprintf
                                     "implicit parameter `%s` signature does \
                                      not match"
                                     p1.name
                               })
                        else (
                          let shared_id = Program_env.fresh_self_id program in
                          let shared_path = Module_path.self shared_id [] in
                          let sub_p id ps =
                            List.map ps ~f:(fun (p : Compiled_sig.Param.t) ->
                              { p with
                                sig_ =
                                  Compiled_sig.substitute_root
                                    t
                                    ~self:id
                                    ~target:shared_path
                                    p.sig_
                              })
                          in
                          let er =
                            Compiled_sig.substitute_root
                              t
                              ~self:p1.self
                              ~target:shared_path
                              er
                          in
                          let ar =
                            Compiled_sig.substitute_root
                              t
                              ~self:p2.self
                              ~target:shared_path
                              ar
                          in
                          check_ps (sub_p p1.self r1) (sub_p p2.self r2) er ar)
                      | _ -> ()
                    in
                    check_ps exp_ps act_ps exp_res act_res))))
      | Module_type { name = mty_name; sig_ = expected_sig; loc; name_loc } ->
        (match Seen.module_type t program view mty_name with
         | None ->
           missing
             ~namespace:Module_type
             ~kind:"module type"
             ~loc:name_loc
             mty_name
         | Some (defined_sig, defined_at) ->
           if (not (Compiled_sig.is_dropped expected_sig))
              && (not (Compiled_sig.is_dropped defined_sig))
              && Option.is_none (Compiled_sig.witness expected_sig)
              && Option.is_none (Compiled_sig.witness defined_sig)
              && not
                   (equivalent_module_types
                      t
                      program
                      ~viewpoint
                      ~rank:(rank ())
                      expected_sig
                      defined_sig)
           then
             mismatch
               ~loc
               (Signature_module_type_mismatch { name = mty_name; defined_at }))
      | Module_alias
          { name = alias_name
          ; target = expected_path
          ; views = _
          ; loc
          ; name_loc
          } ->
        let mismatch ~loc kind =
          ignore
            (Program_env.report
               program
               (Module_scope.within
                  viewpoint
                  (Typecheck_error.create ~loc kind))
             : Error_sink.Reported.t)
        in
        let expected_resolved =
          Module_scope.transparent_path viewpoint expected_path
        in
        (match Seen.module_ t program view alias_name with
         | None -> missing ~kind:"module" ~loc:name_loc alias_name
         | Some () ->
           (match
              Module_scope.transparent_alias ~viewpoint target alias_name
            with
            | Error _ -> ()
            | Ok (Some sub)
              when [%equal: Module_path.t option]
                     (Some (Module_scope.instance_arg_path sub))
                     expected_resolved -> ()
            | Ok _ ->
              mismatch
                ~loc
                (Signature_module_alias_mismatch
                   { name = alias_name
                   ; expected = Resolved_module (Shown.path shown expected_path)
                   }))));
    List.iter
      (Frame_seal.Abstract_types.undetermined abstract_types)
      ~f:(fun name ->
        let (_ : Signature.Type_decl.t), _, name_loc =
          Hashtbl.find_exn inferable name
        in
        missing ~namespace:Type ~kind:"type" ~loc:name_loc name.name)
;;

let match_implicits
  ~report
  callbacks
  t
  program
  ~viewpoint
  got_path
  actual
  expected
  =
  let got =
    Compiled_sig.Sig
      { self = got_path
      ; items =
          List.map actual ~f:(fun im -> Compiled_sig.Item.Implicit_module im)
      ; named_sigs = Canonical_name.Set.empty
      ; direct_sigs = Canonical_name.Set.empty
      ; sig_origin = None
      ; dropped = Intact
      ; witness = None
      }
  in
  match_compiled_sigs
    ~report
    ~known:Compiled_modules.empty
    callbacks
    t
    program
    ~viewpoint
    ~shown:[]
    ~got_path
    ~got
    expected
;;

let match_sig
  ?frames_at
  ?(report =
    fun program error ->
      ignore (Program_env.report program error : Error_sink.Reported.t))
  ~loc
  callbacks
  t
  program
  ~viewpoint
  ~path
  target
  (compiled : Compiled_sig.t)
  =
  match compiled with
  | Functor { witness = Some witness; _ } ->
    Program_env.note_explained program ~loc witness
  | Functor { witness = None; _ } ->
    report
      program
      (Typecheck_error.create
         ~loc
         (Invalid_constraint "A structure is not a functor"))
  | Sig _ ->
    match_sig_with_mismatched
      ?frames_at
      ~report
      ~mismatched_types:(Canonical_name.Hash_set.create ())
      callbacks
      t
      program
      ~viewpoint
      ~path
      target
      compiled
;;

let match_module
  ?frames_at
  ?(report =
    fun program error ->
      ignore (Program_env.report program error : Error_sink.Reported.t))
  ~loc
  callbacks
  t
  program
  ~viewpoint
  ~path
  target
  (compiled : Compiled_sig.t)
  =
  match compiled with
  | Sig _ ->
    match_sig
      ?frames_at
      ~report
      ~loc
      callbacks
      t
      program
      ~viewpoint
      ~path
      target
      compiled
  | Functor { witness = Some witness; _ } ->
    Program_env.note_explained program ~loc witness
  | Functor { witness = None; _ } ->
    match_real_module
      ~report
      ~known:Compiled_modules.empty
      ~shown:[]
      ~mismatched_types:(Canonical_name.Hash_set.create ())
      callbacks
      t
      program
      ~viewpoint
      ~loc
      ~name:
        (Option.value_map
           (List.last (Module_scope.path target).segments)
           ~default:(Module_path.to_string (Module_scope.path target))
           ~f:Module_path.Segment.name)
      target
      compiled
;;

let check_argument
  callbacks
  t
  program
  ~viewpoint
  ~path
  ~loc
  ~cut_only
  ~param
  ~functor_
  arg
  compiled
  =
  if Module_scope.in_cut arg && Compiled_sig.has_values compiled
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
    match_module
      ~loc
      callbacks
      t
      program
      ~viewpoint
      ~path:(Some path)
      arg
      compiled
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

let witness_parameter_frames
  callbacks
  t
  program
  ~viewpoint
  ~loc
  ~param_path
  arg
  compiled
  =
  match_module
    ~loc
    callbacks
    t
    program
    ~viewpoint
    ~path:None
    arg
    (rebase t ~target:param_path compiled)
    ~report:(fun _ _ -> ())
;;
