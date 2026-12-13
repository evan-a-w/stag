open! Import

type sub_val_lookup =
  Implicit_resolve.Resolved.t -> [ `Free | `Copy ] -> Typed.Var_ref.t * Type.ty

let local_const : Mode.Const.t =
  { Arrow_modes.default_const with locality = Local }
;;

let free_ty (target_ty : Type.ty) : Type.ty =
  Type.TArrow
    ( target_ty
    , Type.unit
    , { arg = Fixed local_const
      ; res = Fixed Arrow_modes.default_const
      ; curry = Arrow_modes.default_curry
      } )
;;

let copy_ty (target_ty : Type.ty) : Type.ty =
  Type.TArrow
    ( target_ty
    , target_ty
    , { arg = Fixed Arrow_modes.default_const
      ; res = Fixed Arrow_modes.default_const
      ; curry = Arrow_modes.default_curry
      } )
;;

let is_trivial ~viewpoint (type_env : Type_env.t) ~kind (ty : Type.ty) : bool =
  match (kind : Implicit_resolve.Synth_kind.t) with
  | Free -> Type_env.crosses_access ~viewpoint type_env ty
  | Copy -> Type_env.crosses_copy_trivial ~viewpoint type_env ty
;;

let is_unit_ty (ty : Type.ty) : bool =
  match Type.canonical_ty ty with
  | TCon (cn, []) ->
    (match Builtin_type.find_kind cn with
     | Some Unit -> true
     | _ -> false)
  | _ -> false
;;

let sig_name_of_kind : Implicit_resolve.Synth_kind.t -> Canonical_name.t
  = function
  | Free -> Prelude_name.free
  | Copy -> Prelude_name.copy
;;

let target_synth_kind (ob : Implicit_resolve.Obligation.t)
  : (Implicit_resolve.Synth_kind.t * Type.ty) option
  =
  let kind_opt : Implicit_resolve.Synth_kind.t option =
    match ob.sig_name with
    | Some cn when Canonical_name.equal cn Prelude_name.free -> Some Free
    | Some cn when Canonical_name.equal cn Prelude_name.copy -> Some Copy
    | Some _ -> None
    | None ->
      if Set.mem ob.named_sigs Prelude_name.copy
      then Some Copy
      else if Set.mem ob.named_sigs Prelude_name.free
      then Some Free
      else None
  in
  let allowed_sigs = function
    | Implicit_resolve.Synth_kind.Free ->
      Canonical_name.Set.singleton Prelude_name.free
    | Copy ->
      Canonical_name.Set.of_list [ Prelude_name.copy; Prelude_name.free ]
  in
  match kind_opt, ob.targets with
  | Some kind, [ ("t", target_ty) ]
    when Set.is_subset ob.named_sigs ~of_:(allowed_sigs kind) ->
    Some (kind, target_ty)
  | _ -> None
;;

let format_sub_err ~where (err : Typecheck_error.t) : string =
  match err.kind with
  | No_implicit_found { trace = first :: _; _ } ->
    sprintf "in %s: %s" where first
  | No_implicit_found { sig_name; target_types; trace = []; _ } ->
    let t =
      if String.is_empty target_types
      then ""
      else sprintf " for %s" target_types
    in
    sprintf "in %s: missing %s%s" where sig_name t
  | Ambiguous_implicit { sig_name; target_types; candidates } ->
    let t =
      if String.is_empty target_types
      then ""
      else sprintf " for %s" target_types
    in
    sprintf
      "in %s: ambiguous %s%s (%s)"
      where
      sig_name
      t
      (String.concat ~sep:", " candidates)
  | _ -> sprintf "in %s: %s" where (Typecheck_error.message err)
;;

(* Walks a row collecting distinct non-Absent entries in order (skipping
   shadowed duplicate labels) and classifying the tail as closed or open. *)
let collect_row (row : Type.row)
  : (string * Type.ty) list
    * [ `Closed | `Open of (Type.row, Type.bound) Type.Var.t ]
  =
  let seen_labels = String.Hash_set.create () in
  let seen_vars = Int.Hash_set.create () in
  let acc = Queue.create () in
  let rec walk (r : Type.row) =
    match r with
    | REmpty -> `Closed
    | RVar { id; state = Link target; _ } ->
      if Hash_set.strict_add seen_vars id |> Hash_set.Ok_or_duplicate.is_ok
      then walk target
      else `Closed
    | RVar rv -> `Open rv
    | RExtend (label, presence, _, _, entry_ty, rest) ->
      if Hash_set.strict_add seen_labels label |> Hash_set.Ok_or_duplicate.is_ok
      then (
        match Type.canonical_presence presence with
        | Absent -> ()
        | Present | PVar _ -> Queue.enqueue acc (label, entry_ty));
      walk rest
  in
  let tail = walk row in
  Queue.to_list acc, tail
;;

let create_fallback () : Implicit_resolve.Fallback.t =
  let active = Hash_set.Poly.create () in
  fun ~depth
    ~resolve
    _fresh
    (program : Program_env.t)
    ~viewpoint
    ob
    : Implicit_resolve.Fallback.outcome ->
    let mk_synth kind target_ty plan : Implicit_resolve.Fallback.outcome =
      `Synthesized
        { Implicit_resolve.Synthesized.sig_name = sig_name_of_kind kind
        ; kind
        ; target_ty
        ; plan
        }
    in
    match target_synth_kind ob with
    | None -> `Not_applicable
    | Some (kind, target_ty) ->
      let sig_name = sig_name_of_kind kind in
      let canon = Type.canonical_ty target_ty in
      (match canon with
       | TVar { state = Unbound _ | Generic; _ } -> `Not_applicable
       | TCon (cn, _) when Canonical_name.equal cn (Builtin_type.name Error) ->
         `Not_applicable
       | _ ->
         let sub_ob ~loc (ty : Type.ty) : Implicit_resolve.Obligation.t =
           { param_name = ob.param_name
           ; sig_name = Some sig_name
           ; named_sigs =
               (match kind with
                | Free -> Canonical_name.Set.singleton Prelude_name.free
                | Copy ->
                  Canonical_name.Set.of_list
                    [ Prelude_name.copy; Prelude_name.free ])
           ; targets = [ "t", ty ]
           ; loc
           }
         in
         let resolve_elem ~where (elem_ty : Type.ty) =
           match resolve ~depth:(depth + 1) (sub_ob ~loc:ob.loc elem_ty) with
           | Ok (Implicit_resolve.Resolved.Synthesized { plan = Trivial; _ }) ->
             Ok None
           | Ok r -> Ok (Some r)
           | Error err -> Error (format_sub_err ~where err)
         in
         (match canon with
          | TArrow _ | TCode _ | TImplicit _ ->
            (match kind with
             | Free -> mk_synth kind target_ty Trivial
             | Copy ->
               `Refused
                 "closures and code values have automatic `Free` but not \
                  automatic `Copy`")
          | TCon (cn, _)
            when Option.equal
                   Builtin_type.Kind.equal
                   (Builtin_type.find_kind cn)
                   (Some Ptr) ->
            let hint =
              match kind with
              | Copy ->
                "raw `ptr[...]` has no automatic `Copy` (use `Shared.t`, \
                 `Owned.t`, `{Ptr.Shallow.Copy}`, or `{Ptr.Deep.Copy}`)"
              | Free ->
                "raw `ptr[...]` has no automatic `Free` (use `Shared.t`, \
                 `Owned.t`, or `{Ptr.Deep.Free}`)"
            in
            `Refused hint
          | TCon (cn, [ ATy elem_ty ])
            when Canonical_name.equal cn Prelude_name.box ->
            (match kind with
             | Free -> mk_synth kind target_ty Trivial
             | Copy ->
               (match resolve_elem ~where:"`box` contents" elem_ty with
                | Ok None -> mk_synth kind target_ty Trivial
                | Ok (Some elem_resolved) ->
                  mk_synth kind target_ty (Box_copy { elem_ty; elem_resolved })
                | Error msg -> `Refused msg))
          | TTuple elem_tys ->
            let rec loop i acc = function
              | [] ->
                let elems = List.rev acc in
                if List.for_all elems ~f:(fun (_, r) -> Option.is_none r)
                then mk_synth kind target_ty Trivial
                else mk_synth kind target_ty (Tuple { elems })
              | elem_ty :: rest ->
                let where = sprintf "tuple element %d" (i + 1) in
                (match resolve_elem ~where elem_ty with
                 | Ok r_opt -> loop (i + 1) ((elem_ty, r_opt) :: acc) rest
                 | Error msg -> `Refused msg)
            in
            loop 0 [] elem_tys
          | TRecord { id; row } ->
            let key = kind, id in
            if Hash_set.mem active key
            then mk_synth kind target_ty (Recursive_self id)
            else (
              Hash_set.add active key;
              Exn.protect
                ~finally:(fun () -> Hash_set.remove active key)
                ~f:(fun () ->
                  let entries, tail = collect_row row in
                  let rec loop acc = function
                    | [] -> Ok (List.rev acc)
                    | (label, field_ty) :: rest ->
                      let where = sprintf "record field `%s`" label in
                      (match resolve_elem ~where field_ty with
                       | Ok r_opt -> loop ((label, field_ty, r_opt) :: acc) rest
                       | Error msg -> Error msg)
                  in
                  match loop [] entries with
                  | Error msg -> `Refused msg
                  | Ok fields ->
                    (match tail with
                     | `Closed ->
                       if List.for_all fields ~f:(fun (_, _, r) ->
                            Option.is_none r)
                       then mk_synth kind target_ty Trivial
                       else
                         mk_synth
                           kind
                           target_ty
                           (Record { struct_id = id; fields })
                     | `Open tail_var ->
                       Type.Var.add_row_implicit tail_var sig_name;
                       mk_synth
                         kind
                         target_ty
                         (Open_row
                            { is_variant = false; struct_id = id; tail_var }))))
          | TVariant { id; row } ->
            let key = kind, id in
            if Hash_set.mem active key
            then mk_synth kind target_ty (Recursive_self id)
            else (
              Hash_set.add active key;
              Exn.protect
                ~finally:(fun () -> Hash_set.remove active key)
                ~f:(fun () ->
                  let entries, tail = collect_row row in
                  let rec loop acc = function
                    | [] -> Ok (List.rev acc)
                    | (tag, payload_ty) :: rest ->
                      let where = sprintf "variant tag `%s`" tag in
                      (match resolve_elem ~where payload_ty with
                       | Ok r_opt -> loop ((tag, payload_ty, r_opt) :: acc) rest
                       | Error msg -> Error msg)
                  in
                  match loop [] entries with
                  | Error msg -> `Refused msg
                  | Ok tags ->
                    (match tail with
                     | `Closed ->
                       if List.for_all tags ~f:(fun (_, _, r) ->
                            Option.is_none r)
                       then mk_synth kind target_ty Trivial
                       else
                         mk_synth
                           kind
                           target_ty
                           (Variant { struct_id = id; tags })
                     | `Open tail_var ->
                       Type.Var.add_row_implicit tail_var sig_name;
                       mk_synth
                         kind
                         target_ty
                         (Open_row
                            { is_variant = true; struct_id = id; tail_var }))))
          | TCon _ | TPackage _ | TVar _ ->
            if is_trivial ~viewpoint program.type_env ~kind target_ty
            then mk_synth kind target_ty Trivial
            else (
              match kind with
              | Copy
                when Type_env.crosses_access
                       ~viewpoint
                       program.type_env
                       target_ty ->
                `Refused
                  "closures and code values have automatic `Free` but not \
                   automatic `Copy`"
              | Free | Copy -> `Not_applicable)))
;;

let mk_expr ~loc ty desc : Typed.Expr.t =
  { desc; ty; loc; made = Typed.Expr.Made.none }
;;

let mk_pat ~loc ty desc : Typed.Pattern.t = { desc; ty; loc }

let mk_local_ident (program : Program_env.t) ~level ~name ~ty ~mode_const
  : Typed.Ident.t
  =
  let mode =
    match Mode.Var.of_const program.modes ~rank:0 mode_const with
    | Ok v -> v
    | Error err ->
      raise_s [%message "Implicit_synth.mk_local_ident" (err : Mode.Error.t)]
  in
  let info : Typed.Ident_info.t = { ty; level; mode = Some mode } in
  Typed.Ident.fresh ~owner:program.owner ~info program.stamps name
;;

let seq_unit ~loc (exprs : Typed.Expr.t list) : Typed.Expr.t =
  let unit_lit = mk_expr ~loc Type.unit (Lit Unit) in
  List.fold_right exprs ~init:unit_lit ~f:(fun e acc ->
    mk_expr ~loc Type.unit (Seq (e, acc)))
;;

let build_body
  ?(on_toplevel_ref = ignore)
  (program : Program_env.t)
  ~loc
  ~level
  ~self_refs
  ~(lookup_sub : sub_val_lookup)
  ~(kind : [ `Free | `Copy ])
  ~(arg_ident : Typed.Ident.t)
  (synth : Implicit_resolve.Synthesized.t)
  : Typed.Expr.t
  =
  let target_ty = synth.target_ty in
  let arg_var = mk_expr ~loc target_ty (Var (Bound (Local arg_ident), [])) in
  let call_sub
    (r : Implicit_resolve.Resolved.t)
    sub_kind
    (arg_expr : Typed.Expr.t)
    : Typed.Expr.t
    =
    let fn_ref, fn_ty =
      match r with
      | Synthesized { plan = Recursive_self id; target_ty = r_ty; _ } ->
        (match Hashtbl.find self_refs id with
         | Some (free_ref, copy_ref_opt) ->
           let var_ref, fn_ty =
             match sub_kind with
             | `Free -> free_ref, free_ty r_ty
             | `Copy -> Option.value_exn copy_ref_opt, copy_ty r_ty
           in
           (match var_ref with
            | Typed.Var_ref.Bound (Toplevel ident) -> on_toplevel_ref ident
            | _ -> ());
           var_ref, fn_ty
         | None ->
           raise_s
             [%message
               "Implicit_synth.build_body: missing Recursive_self entry"
                 (id : int)])
      | _ -> lookup_sub r sub_kind
    in
    let res_ty =
      match sub_kind with
      | `Free -> Type.unit
      | `Copy -> arg_expr.ty
    in
    mk_expr ~loc res_ty (App (mk_expr ~loc fn_ty (Var (fn_ref, [])), arg_expr))
  in
  let binding_mode =
    match kind with
    | `Free -> local_const
    | `Copy -> Arrow_modes.default_const
  in
  match synth.plan, kind with
  | Trivial, `Free -> mk_expr ~loc Type.unit (Lit Unit)
  | Trivial, `Copy -> arg_var
  | Box_copy _, `Free -> mk_expr ~loc Type.unit (Lit Unit)
  | Box_copy { elem_ty; elem_resolved }, `Copy ->
    let deref = mk_expr ~loc elem_ty (Deref arg_var) in
    let copied = call_sub elem_resolved `Copy deref in
    let box_make_ty = Type.arrow elem_ty target_ty in
    let box_make = mk_expr ~loc box_make_ty (Var (Intrinsic Box_make, [])) in
    mk_expr ~loc target_ty (App (box_make, copied))
  | Tuple { elems }, `Free ->
    let elem_idents =
      List.mapi elems ~f:(fun i (elem_ty, _) ->
        mk_local_ident
          program
          ~level
          ~name:(sprintf "$e%d" i)
          ~ty:elem_ty
          ~mode_const:binding_mode)
    in
    let pat =
      mk_pat
        ~loc
        target_ty
        (Tuple
           (List.map2_exn elems elem_idents ~f:(fun (elem_ty, _) id ->
              mk_pat ~loc elem_ty (Var id))))
    in
    let calls =
      List.map2_exn elems elem_idents ~f:(fun (elem_ty, r_opt) id ->
        Option.map r_opt ~f:(fun r ->
          call_sub r `Free (mk_expr ~loc elem_ty (Var (Bound (Local id), [])))))
      |> List.filter_opt
    in
    mk_expr
      ~loc
      Type.unit
      (Match
         { scrutinee = arg_var
         ; cases = [ pat, seq_unit ~loc calls ]
         ; exception_cases = []
         })
  | Tuple { elems }, `Copy ->
    let elem_idents =
      List.mapi elems ~f:(fun i (elem_ty, _) ->
        mk_local_ident
          program
          ~level
          ~name:(sprintf "$e%d" i)
          ~ty:elem_ty
          ~mode_const:binding_mode)
    in
    let pat =
      mk_pat
        ~loc
        target_ty
        (Tuple
           (List.map2_exn elems elem_idents ~f:(fun (elem_ty, _) id ->
              mk_pat ~loc elem_ty (Var id))))
    in
    let rebuilt =
      List.map2_exn elems elem_idents ~f:(fun (elem_ty, r_opt) id ->
        let v = mk_expr ~loc elem_ty (Var (Bound (Local id), [])) in
        match r_opt with
        | None -> v
        | Some r -> call_sub r `Copy v)
    in
    mk_expr
      ~loc
      target_ty
      (Match
         { scrutinee = arg_var
         ; cases = [ pat, mk_expr ~loc target_ty (Tuple rebuilt) ]
         ; exception_cases = []
         })
  | Record { struct_id = _; fields }, `Free ->
    let calls =
      List.filter_map fields ~f:(fun (label, field_ty, r_opt) ->
        Option.map r_opt ~f:(fun r ->
          let proj = mk_expr ~loc field_ty (Poly_field (arg_var, label)) in
          call_sub r `Free proj))
    in
    seq_unit ~loc calls
  | Record { struct_id = _; fields }, `Copy ->
    let rebuilt =
      List.map fields ~f:(fun (label, field_ty, r_opt) ->
        let proj = mk_expr ~loc field_ty (Poly_field (arg_var, label)) in
        let e =
          match r_opt with
          | None -> proj
          | Some r -> call_sub r `Copy proj
        in
        label, e)
    in
    mk_expr ~loc target_ty (Poly_record rebuilt)
  | Variant { struct_id = _; tags }, `Free ->
    let cases =
      List.map tags ~f:(fun (tag, payload_ty, r_opt) ->
        match r_opt with
        | None ->
          ( mk_pat ~loc target_ty (Poly_variant (tag, None))
          , mk_expr ~loc Type.unit (Lit Unit) )
        | Some r ->
          let id =
            mk_local_ident
              program
              ~level
              ~name:("$v_" ^ tag)
              ~ty:payload_ty
              ~mode_const:binding_mode
          in
          let pat =
            mk_pat
              ~loc
              target_ty
              (Poly_variant (tag, Some (mk_pat ~loc payload_ty (Var id))))
          in
          let body =
            call_sub
              r
              `Free
              (mk_expr ~loc payload_ty (Var (Bound (Local id), [])))
          in
          pat, body)
    in
    mk_expr
      ~loc
      Type.unit
      (Match { scrutinee = arg_var; cases; exception_cases = [] })
  | Variant { struct_id = _; tags }, `Copy ->
    let cases =
      List.map tags ~f:(fun (tag, payload_ty, r_opt) ->
        match r_opt with
        | None when is_unit_ty payload_ty ->
          ( mk_pat ~loc target_ty (Poly_variant (tag, None))
          , mk_expr ~loc target_ty (Poly_variant (tag, None)) )
        | _ ->
          let id =
            mk_local_ident
              program
              ~level
              ~name:("$v_" ^ tag)
              ~ty:payload_ty
              ~mode_const:binding_mode
          in
          let pat =
            mk_pat
              ~loc
              target_ty
              (Poly_variant (tag, Some (mk_pat ~loc payload_ty (Var id))))
          in
          let v = mk_expr ~loc payload_ty (Var (Bound (Local id), [])) in
          let payload_expr =
            match r_opt with
            | None -> v
            | Some r -> call_sub r `Copy v
          in
          pat, mk_expr ~loc target_ty (Poly_variant (tag, Some payload_expr)))
    in
    mk_expr
      ~loc
      target_ty
      (Match { scrutinee = arg_var; cases; exception_cases = [] })
  | Recursive_self id, _ ->
    (match Hashtbl.find self_refs id with
     | Some (free_ref, copy_ref_opt) ->
       let fn_ref, fn_ty, res_ty =
         match kind with
         | `Free -> free_ref, free_ty target_ty, Type.unit
         | `Copy -> Option.value_exn copy_ref_opt, copy_ty target_ty, target_ty
       in
       mk_expr
         ~loc
         res_ty
         (App (mk_expr ~loc fn_ty (Var (fn_ref, [])), arg_var))
     | None ->
       raise_s
         [%message
           "Implicit_synth.build_body: unexpected top-level Recursive_self"
             (id : int)])
  | Open_row _, _ ->
    raise_s
      [%message
        "Implicit_synth.build_body: Open_row cannot be emitted directly"]
;;

let find_static_val_toplevel
  (program : Program_env.t)
  ~viewpoint
  (mod_scope : Module_scope.t)
  (name : string)
  : Toplevel_binding.t
  =
  let lm = Local_module.of_static_module ~viewpoint mod_scope in
  match Local_module.find_value program lm [ name ] with
  | Some (Toplevel { toplevel; _ }) -> toplevel
  | _ ->
    let cn = Module_scope.canonical_name mod_scope name in
    Program_env.toplevel program cn
;;

let sub_resolved_of_plan (plan : Implicit_resolve.Synthesized.plan)
  : Implicit_resolve.Resolved.t list
  =
  match plan with
  | Trivial | Open_row _ | Recursive_self _ -> []
  | Box_copy { elem_resolved; _ } -> [ elem_resolved ]
  | Tuple { elems } -> List.filter_map elems ~f:snd
  | Record { fields; _ } -> List.filter_map fields ~f:(fun (_, _, r) -> r)
  | Variant { tags; _ } -> List.filter_map tags ~f:(fun (_, _, r) -> r)
;;

let rec has_rec (r : Implicit_resolve.Resolved.t) =
  match r with
  | Synthesized { plan = Recursive_self _; _ } -> true
  | Synthesized { plan; _ } ->
    List.exists (sub_resolved_of_plan plan) ~f:has_rec
  | Apply_implicit { args; _ } -> List.exists args ~f:has_rec
  | Static _ | Local _ -> false
;;

let rec materialize_static_in
  (program : Program_env.t)
  ~viewpoint
  ~loc
  ~self_refs
  ~self_mods
  ~materialize_sub
  (synth : Implicit_resolve.Synthesized.t)
  : (Module_path.t * Module_scope.t, Typecheck_error.t) Result.t
  =
  let is_copy =
    match synth.kind with
    | Copy -> true
    | Free -> false
  in
  let non_self_subs =
    sub_resolved_of_plan synth.plan
    |> List.filter ~f:(function
      | Implicit_resolve.Resolved.Synthesized { plan = Recursive_self _; _ } ->
        false
      | _ -> true)
  in
  let rec materialize_child (r : Implicit_resolve.Resolved.t) =
    match r with
    | Synthesized { plan = Recursive_self id; _ } ->
      (match Hashtbl.find self_mods id with
       | Some res -> Ok res
       | None ->
         raise_s
           [%message
             "Implicit_synth.materialize_static: unbound Recursive_self"
               (id : int)])
    | Synthesized child_synth ->
      materialize_static_in
        program
        ~viewpoint
        ~loc
        ~self_refs
        ~self_mods
        ~materialize_sub
        child_synth
    | Apply_implicit { functor_path; args } when List.exists args ~f:has_rec ->
      Program_env.import_module program functor_path;
      let%bind.Result arg_mods =
        List.map args ~f:(fun arg ->
          let%map.Result _, m = materialize_child arg in
          m)
        |> Result.all
      in
      (match Module_scope.find_module_at_path viewpoint functor_path with
       | None ->
         Error
           (Typecheck_error.create
              ~loc
              (Unbound_module (Syntax.Decl_path.Resolved_module functor_path)))
       | Some functor_scope ->
         let inst =
           Module_scope.instantiate_implicit
             ~within:viewpoint
             ~loc
             functor_scope
             arg_mods
         in
         Ok (Module_scope.path inst, inst))
    | _ -> materialize_sub r
  in
  (* For cyclic structural types, we reserve the synthetic module's idents
     before materialising sub-plans that may reference [Recursive_self]. *)
  let struct_id_opt =
    match synth.plan with
    | Record { struct_id; _ } | Variant { struct_id; _ } -> Some struct_id
    | _ -> None
  in
  let has_recursive_ref =
    List.exists (sub_resolved_of_plan synth.plan) ~f:has_rec
  in
  if not has_recursive_ref
  then (
    let%bind.Result sub_mat_list =
      List.map non_self_subs ~f:(fun r ->
        let%map.Result path, scope = materialize_child r in
        r, (path, scope))
      |> Result.all
    in
    let sub_paths = List.map sub_mat_list ~f:(fun (_, (p, _)) -> p) in
    let key : Program_env.Synth_key.t =
      { is_copy; target = Type_key.of_ty synth.target_ty; sub_paths }
    in
    match
      if Hashtbl.is_empty self_refs
      then Hashtbl.find program.synth_modules key
      else None
    with
    | Some existing -> Ok existing
    | None ->
      let sub_by_key = Implicit_resolve.Resolved.Key.Table.create () in
      List.iter sub_mat_list ~f:(fun (r, ps) ->
        Hashtbl.set sub_by_key ~key:(Implicit_resolve.Resolved.key r) ~data:ps);
      let res =
        create_synth_module_and_toplevels
          program
          ~viewpoint
          ~loc
          ~self_refs
          ~sub_by_key
          ~is_copy
          synth
      in
      if Hashtbl.is_empty self_refs
      then Hashtbl.set program.synth_modules ~key ~data:res;
      Ok res)
  else (
    (* Cyclic structural type: allocate the module and its toplevel idents first
       so [Recursive_self] inside children resolves directly to them. *)
    let synth_id = Program_env.fresh_synth_id program in
    let mod_name =
      sprintf "$synth_%s_%d" (if is_copy then "copy" else "free") synth_id
    in
    let values = if is_copy then [ "free"; "copy" ] else [ "free" ] in
    let synth_scope =
      Module_scope.create_synth_module
        ~within:viewpoint
        ~name:mod_name
        ~types:[ "t" ]
        ~values
    in
    Type_env.declare_compiled_type
      program.type_env
      synth_scope
      ~loc
      { Signature.Type_decl.name = "t"
      ; params = []
      ; kind = Alias synth.target_ty
      };
    let synth_path = Module_scope.path synth_scope in
    let free_cn = Canonical_name.create synth_path "free" in
    let free_ident = Program_env.fresh_toplevel_ident program free_cn in
    let copy_ident_opt =
      if is_copy
      then (
        let copy_cn = Canonical_name.create synth_path "copy" in
        Some (Program_env.fresh_toplevel_ident program copy_cn))
      else None
    in
    Option.iter struct_id_opt ~f:(fun sid ->
      Hashtbl.set self_mods ~key:sid ~data:(synth_path, synth_scope);
      Hashtbl.set
        self_refs
        ~key:sid
        ~data:
          ( Typed.Var_ref.Bound (Toplevel free_ident)
          , Option.map copy_ident_opt ~f:(fun id ->
              Typed.Var_ref.Bound (Toplevel id)) ));
    let%map.Result sub_mat_list =
      Exn.protect
        ~finally:(fun () ->
          Option.iter struct_id_opt ~f:(fun sid ->
            Hashtbl.remove self_refs sid;
            Hashtbl.remove self_mods sid))
        ~f:(fun () ->
          List.map non_self_subs ~f:(fun r ->
            let%map.Result path, scope = materialize_child r in
            r, (path, scope))
          |> Result.all)
    in
    let sub_by_key = Implicit_resolve.Resolved.Key.Table.create () in
    List.iter sub_mat_list ~f:(fun (r, ps) ->
      Hashtbl.set sub_by_key ~key:(Implicit_resolve.Resolved.key r) ~data:ps);
    Option.iter struct_id_opt ~f:(fun sid ->
      Hashtbl.set
        self_refs
        ~key:sid
        ~data:
          ( Typed.Var_ref.Bound (Toplevel free_ident)
          , Option.map copy_ident_opt ~f:(fun id ->
              Typed.Var_ref.Bound (Toplevel id)) ));
    Exn.protect
      ~finally:(fun () ->
        Option.iter struct_id_opt ~f:(Hashtbl.remove self_refs))
      ~f:(fun () ->
        populate_synth_module
          program
          ~type_already_declared:true
          ~viewpoint
          ~loc
          ~self_refs
          ~sub_by_key
          ~synth_scope
          ~free_ident
          ~copy_ident_opt
          synth);
    let res = synth_path, synth_scope in
    if Hashtbl.is_empty self_refs
    then (
      let sub_paths = List.map sub_mat_list ~f:(fun (_, (p, _)) -> p) in
      let key : Program_env.Synth_key.t =
        { is_copy; target = Type_key.of_ty synth.target_ty; sub_paths }
      in
      Hashtbl.set program.synth_modules ~key ~data:res);
    res)

and create_synth_module_and_toplevels
  (program : Program_env.t)
  ~viewpoint
  ~loc
  ~self_refs
  ~sub_by_key
  ~is_copy
  (synth : Implicit_resolve.Synthesized.t)
  =
  let synth_id = Program_env.fresh_synth_id program in
  let mod_name =
    sprintf "$synth_%s_%d" (if is_copy then "copy" else "free") synth_id
  in
  let values = if is_copy then [ "free"; "copy" ] else [ "free" ] in
  let synth_scope =
    Module_scope.create_synth_module
      ~within:viewpoint
      ~name:mod_name
      ~types:[ "t" ]
      ~values
  in
  let synth_path = Module_scope.path synth_scope in
  let free_cn = Canonical_name.create synth_path "free" in
  let free_ident = Program_env.fresh_toplevel_ident program free_cn in
  let copy_ident_opt =
    if is_copy
    then (
      let copy_cn = Canonical_name.create synth_path "copy" in
      Some (Program_env.fresh_toplevel_ident program copy_cn))
    else None
  in
  populate_synth_module
    program
    ~viewpoint
    ~loc
    ~self_refs
    ~sub_by_key
    ~synth_scope
    ~free_ident
    ~copy_ident_opt
    synth;
  synth_path, synth_scope

and populate_synth_module
  ?(type_already_declared = false)
  (program : Program_env.t)
  ~viewpoint
  ~loc
  ~self_refs
  ~sub_by_key
  ~synth_scope
  ~free_ident
  ~copy_ident_opt
  (synth : Implicit_resolve.Synthesized.t)
  =
  if not type_already_declared
  then
    Type_env.declare_compiled_type
      program.type_env
      synth_scope
      ~loc
      { Signature.Type_decl.name = "t"
      ; params = []
      ; kind = Alias synth.target_ty
      };
  let placeholder_expr : Syntax.Expr.t =
    Located.create ~loc (Syntax.Expr.Lit Unit)
  in
  let arg_binding : Syntax.Binding.t =
    Syntax.Binder.Name (Located.create ~loc "$x"), { ty = None; mode = None }
  in
  let make_lookup ~resolve_toplevel : sub_val_lookup =
    fun r sub_kind ->
    let key = Implicit_resolve.Resolved.key r in
    let _, sub_scope = Hashtbl.find_exn sub_by_key key in
    let val_name =
      match sub_kind with
      | `Free -> "free"
      | `Copy -> "copy"
    in
    let callee_tl =
      find_static_val_toplevel program ~viewpoint sub_scope val_name
    in
    let ident = resolve_toplevel callee_tl in
    let r_ty =
      match callee_tl.state with
      | Done { entry; _ } -> entry.scheme
      | In_progress { ty; _ } -> ty
      | Unchecked ->
        raise_s
          [%message
            "Implicit_synth: sub toplevel still unchecked after resolve"]
    in
    Typed.Var_ref.Bound (Toplevel ident), r_ty
  in
  let register_fn ident ~(fn_kind : [ `Free | `Copy ]) =
    let fn_ty =
      match fn_kind with
      | `Free -> free_ty synth.target_ty
      | `Copy -> copy_ty synth.target_ty
    in
    let arg_mode =
      match fn_kind with
      | `Free -> local_const
      | `Copy -> Arrow_modes.default_const
    in
    let arg_ident =
      mk_local_ident
        program
        ~level:0
        ~name:"$x"
        ~ty:synth.target_ty
        ~mode_const:arg_mode
    in
    let self_refs_snapshot = Hashtbl.copy self_refs in
    let tl =
      Toplevel_binding.create
        ~ident
        ~module_:synth_scope
        ~kind:(Function (Nonempty_list.singleton arg_binding))
        ~annot:None
        ~mode:None
        ~declared:false
        ~loc
        ~name_loc:loc
        ~expr:placeholder_expr
        ~export:None
        ~generated:None
        ()
    in
    let builder : Program_env.Synth_builder.t =
      { ty = fn_ty
      ; arg = arg_ident
      ; build =
          (fun ~resolve_toplevel ->
            let lookup_sub = make_lookup ~resolve_toplevel in
            let on_toplevel_ref ident =
              Option.iter
                (Program_env.find_toplevel
                   program
                   (Typed.Toplevel_ident.name ident))
                ~f:(fun tl ->
                  ignore (resolve_toplevel tl : Typed.Toplevel_ident.t))
            in
            build_body
              ~on_toplevel_ref
              program
              ~loc
              ~level:0
              ~self_refs:self_refs_snapshot
              ~lookup_sub
              ~kind:fn_kind
              ~arg_ident
              synth)
      }
    in
    Program_env.add_synth_toplevel program tl builder
  in
  register_fn free_ident ~fn_kind:`Free;
  Option.iter copy_ident_opt ~f:(fun copy_ident ->
    register_fn copy_ident ~fn_kind:`Copy)
;;

let materialize_static program ~viewpoint ~loc ~materialize_sub synth =
  let self_refs = Int.Table.create () in
  let self_mods = Int.Table.create () in
  materialize_static_in
    program
    ~viewpoint
    ~loc
    ~self_refs
    ~self_mods
    ~materialize_sub
    synth
;;
