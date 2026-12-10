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

let outermost_sig_val seals =
  List.find_map seals ~f:(fun seal ->
    Option.map (Module_scope.sig_val seal) ~f:(fun sig_val -> seal, sig_val))
;;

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

module Speculation = struct
  type t =
    | Report
    | Trial
  (* Only whether they match is asked: an error is not reported, and is taken as
     their not matching, not as explained. *)
end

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

(* The value of [toplevel] as [viewpoint] sees it, checked against [sig_val], of
   [sig_module]'s signature. *)
let match_value
  ?(report =
    fun program error ->
      ignore (Program_env.report program error : Error_sink.Reported.t))
  (callbacks : Callbacks.t)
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
  let scope = callbacks.toplevel_scope t program viewpoint in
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
           let stage, provenance, access =
             Signature_output.value_mode ~mode ~held
           in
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
    callbacks.checking_code t scope (fun () ->
      let entry = callbacks.seen_toplevel_entry t scope toplevel ~seals ~loc in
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

let rec match_items
  ?(report =
    fun program error ->
      ignore (Program_env.report program error : Error_sink.Reported.t))
  ?self
  (callbacks : Callbacks.t)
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
  let rank () = (callbacks.toplevel_scope t program viewpoint).rank in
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
             callbacks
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
                             callbacks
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
                       callbacks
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
             callbacks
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
      callbacks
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
