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

let with_modes ty =
  let printer = Type.Printer.create ~modes:true ~signature:true () in
  let printed = Type.Printer.ty printer ty in
  printed ^ Type.Printer.where printer
;;

let expand_arg fresh (program : Program_env.t) ~viewpoint : Type.arg -> Type.arg
  = function
  | ATy ty ->
    ATy
      (Type_env.expand_aliases_for_viewpoint
         fresh
         program.type_env
         ~viewpoint
         ty)
  | (ARow _ | AMode _) as arg -> arg
;;

let matches_type_decl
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
        let args = params @ List.map tys ~f:(fun ty -> Type.ATy ty) in
        let expanded = List.map args ~f:(expand_arg t program ~viewpoint) in
        Scheme.instantiate_args t ~rank expanded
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
          Type.ATy
            (Type_env.expand_aliases_for_viewpoint
               t
               program.type_env
               ~viewpoint
               ty))
        |> Scheme.instantiate_args t ~rank
      in
      match
        Type_equivalence.equivalent t ~rank (fun () ->
          Ok (List.zip_exn (inst_args a.args) (inst_args b.args)))
      with
      | Ok matched -> matched
      | Error (_ : Nothing.t) -> .)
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

(* The value of [toplevel] as [viewpoint] sees it, checked against
   [compiled_val]. *)
let match_value
  ?(report =
    fun program error ->
      ignore (Program_env.report program error : Error_sink.Reported.t))
  (callbacks : Callbacks.t)
  t
  (program : Program_env.t)
  ~viewpoint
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
  let got_string = Type.to_string_hum (Option.value got_scheme ~default:got) in
  let got_moded = with_modes (Option.value got_scheme ~default:got) in
  let expanded_scheme =
    Type_env.expand_aliases_for_viewpoint
      t
      program.type_env
      ~viewpoint
      compiled_val.scheme
  in
  let expected = Scheme.instantiate t ~rank:scope.rank expanded_scheme in
  let expected_printed ~print = print expanded_scheme in
  match compiled_val.mut_ || curries_relate ~got ~expected with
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
      Result.is_ok (sub_value t scope ~exact:compiled_val.mut_ ~got ~expected)
      && Seal_bounds.implied bounds ~implementation:[ got ]
    in
    let modes_result =
      if types_general then Mode.Var.Generality.check modes_general else Ok ()
    in
    if not (types_general && Result.is_ok modes_result && layouts_general ())
    then (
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
                  ~name_modes:true
                  ()
              in
              let printed = Type.Printer.ty printer ty in
              printed ^ Type.Printer.where printer) )
        else (
          let expected_string = expected_printed ~print:Type.to_string_hum in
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
           | Syntax.Toplevel.Let (name', _, _, _)
           | Let_nonrec (name', _, _, _)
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
              | Abstract, Abstract ->
                Compiled_sig.same_param_kinds ta.decl.params tb.decl.params
              | Abstract, _ | _, Abstract -> false
              | _ ->
                matches_type_decl t program ~viewpoint ~rank ta.decl tb.decl)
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
            && matches_exception t program ~viewpoint ~rank ea.ctor eb.ctor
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
;;

let instantiate_top fresh ~target = function
  | Compiled_sig.Sig { self = { root = Self id; segments = [] }; _ } as s ->
    Compiled_sig.substitute_root fresh ~self:id ~target s
  | (Sig _ | Functor _) as s -> s
;;

let rec match_sig_with_mismatched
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
  | Functor _ -> ()
  | Sig { self = sig_self; items; _ } ->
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
    (* Check [Type] items first so any mismatched type equations can be
       un-expanded before matching [Val]/[Exception] items that mention them. *)
    List.iter items ~f:(function
      | Compiled_sig.Item.Type { decl; reflected = _; loc; name_loc } ->
        (match Seen.type_ t program view decl.name with
         | `Missing ->
           missing ~namespace:Type ~kind:"type" ~loc:name_loc decl.name
         | `Failed -> ()
         | `Found (defined, defined_at) ->
           let defined =
             match defined.kind, decl.kind with
             | Abstract, (Alias _ | Variant _ | Record _) ->
               let cn = Module_scope.canonical_name target decl.name in
               { defined with kind = Alias (Type.TCon (cn, defined.params)) }
             | _ -> defined
           in
           let matches =
             match decl.kind with
             | Abstract ->
               Compiled_sig.same_param_kinds decl.params defined.params
             | Alias _ | Variant _ | Record _ ->
               matches_type_decl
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
               ~report
               callbacks
               t
               program
               ~viewpoint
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
            (match Module_scope.resolve_alias target module_name with
             | Error _ -> ()
             | Ok _ ->
               let expected = List.length params in
               let reason =
                 match
                   Module_scope.functor_params target (Name module_name)
                 with
                 | Some ps when List.length ps = expected -> None
                 | Some ps ->
                   Some
                     (sprintf
                        "it takes %d arguments, not %d"
                        (List.length ps)
                        expected)
                 | None -> Some "it is not a functor"
               in
               (match reason with
                | Some reason ->
                  mismatch
                    ~loc
                    (Functor_signature_mismatch { name = module_name; reason })
                | None ->
                  Option.iter
                    (Module_scope.functor_match_compiled
                       ~viewer:viewpoint
                       target
                       module_name
                       ~params)
                    ~f:
                      (fun
                        { stub_params; impl_source; impl_param_names; instance }
                      ->
                      let arg_paths =
                        List.map stub_params ~f:(fun (_, m) ->
                          Module_scope.path m)
                      in
                      let impl_param_sigs =
                        Compiled_sig_elab.application_param_sigs
                          t
                          program
                          ~source:impl_source
                          ~arg_paths
                      in
                      if List.length impl_param_sigs = List.length stub_params
                      then (
                        let failed = ref false in
                        let nested ~kind _ (error : Typecheck_error.t) =
                          failed := true;
                          match Typecheck_error.reported error with
                          | Some reported ->
                            Program_env.note_explained program ~loc reported
                          | None -> mismatch ~loc (kind error.kind)
                        in
                        List.iter2_exn
                          (List.zip_exn stub_params impl_param_names)
                          impl_param_sigs
                          ~f:
                            (fun
                              ((param, module_), impl_param)
                              (_, impl_param_sig)
                            ->
                            let reported = Queue.create () in
                            let (), errors =
                              Program_env.isolated program ~f:(fun () ->
                                match_sig_with_mismatched
                                  ~report:(fun _ error ->
                                    Queue.enqueue reported error)
                                  ~mismatched_types:
                                    (Canonical_name.Hash_set.create ())
                                  callbacks
                                  t
                                  program
                                  ~viewpoint
                                  ~path:None
                                  module_
                                  impl_param_sig)
                            in
                            List.iter
                              (Queue.to_list reported @ errors)
                              ~f:
                                (nested program ~kind:(fun error ->
                                   Functor_signature_param_mismatch
                                     { name = module_name
                                     ; param
                                     ; impl_param
                                     ; error
                                     })));
                        if not !failed
                        then (
                          let result_inst =
                            List.fold2_exn
                              params
                              arg_paths
                              ~init:result
                              ~f:(fun acc p arg_path ->
                                Compiled_sig.substitute_root
                                  t
                                  ~self:p.self
                                  ~target:arg_path
                                  acc)
                          in
                          let result_inst =
                            instantiate_top
                              t
                              ~target:(Module_scope.path instance)
                              result_inst
                          in
                          match_sig_with_mismatched
                            ~report:
                              (nested ~kind:(fun error ->
                                 Functor_signature_result_mismatch
                                   { name = module_name; error }))
                            ~mismatched_types:
                              (Canonical_name.Hash_set.create ())
                            callbacks
                            t
                            program
                            ~viewpoint
                            ~path:None
                            instance
                            result_inst))))))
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
                 | Functor _ -> assert false
               in
               if Module_path.equal sub_self (Module_scope.path sub_target)
               then sub_sig
               else
                 Compiled_sig.substitute_paths
                   t
                   [ sub_self, Module_scope.path sub_target ]
                   sub_sig
             in
             match_sig_with_mismatched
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
        let expected : Syntax.Decl_path.t = Resolved_module expected_path in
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
                (Signature_module_alias_mismatch { name = alias_name; expected }))))
;;

let match_sig ?report callbacks t program ~viewpoint ~path target compiled =
  match_sig_with_mismatched
    ?report
    ~mismatched_types:(Canonical_name.Hash_set.create ())
    callbacks
    t
    program
    ~viewpoint
    ~path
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
    match_sig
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
