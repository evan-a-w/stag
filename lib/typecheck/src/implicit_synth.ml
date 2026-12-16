open! Import

type sub_val_lookup =
  Implicit_resolve.Resolved.t
  -> [ `Free | `Copy ]
  -> arg_ty:Type.ty
  -> Typed.Var_ref.t * Type.ty

type self_val_lookup =
  int -> Type.ty -> [ `Free | `Copy ] -> Typed.Var_ref.t * Type.ty

type frame_instance_lookup =
  Implicit_resolve.Synthesized.t
  -> [ `Free | `Copy ]
  -> Typed.Var_ref.t * Type.ty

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

let failure_reason (err : Typecheck_error.t) : string =
  match err.kind with
  | No_implicit_found { trace = first :: _; _ } -> first
  | No_implicit_found { sig_name; target_types; trace = []; _ } ->
    let t =
      if String.is_empty target_types
      then ""
      else sprintf " for %s" target_types
    in
    sprintf "missing %s%s" sig_name t
  | Ambiguous_implicit { sig_name; target_types; candidates } ->
    let t =
      if String.is_empty target_types
      then ""
      else sprintf " for %s" target_types
    in
    sprintf
      "ambiguous %s%s (%s)"
      sig_name
      t
      (String.concat ~sep:", " candidates)
  | _ -> Typecheck_error.message err
;;

let format_sub_err ~where err = sprintf "in %s: %s" where (failure_reason err)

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

module Active_key = struct
  module T = struct
    type t = Implicit_resolve.Synth_kind.t * int
    [@@deriving compare, equal, hash, sexp_of]
  end

  include T
  include Hashable.Make_plain (T)
end

let create_fallback
  ?(row_args = Int.Map.empty)
  ?(close_non_escaping_variant = Fn.const false)
  ?(assumed = Int.Map.empty)
  ()
  : Implicit_resolve.Fallback.t
  =
  let active = Active_key.Table.create () in
  fun ~depth
    ~resolve
    fresh
    (program : Program_env.t)
    ~viewpoint
    ob
    : Implicit_resolve.Fallback.outcome ->
    let mk_synth
      ?(shape = Implicit_evidence.Leaf)
      ?(children = [])
      kind
      target_ty
      plan
      : Implicit_resolve.Fallback.outcome
      =
      `Synthesized
        ( { Implicit_resolve.Synthesized.sig_name = sig_name_of_kind kind
          ; kind
          ; target_ty
          ; plan
          }
        , shape
        , children )
    in
    match target_synth_kind ob with
    | None -> `Not_applicable
    | Some (kind, target_ty) ->
      let sig_name = sig_name_of_kind kind in
      let canon = Type.canonical_ty target_ty in
      (match canon with
       | TVar ({ state = Unbound _ | Generic; _ } as var) ->
         (match Map.find assumed var.id with
          | Some index -> mk_synth kind target_ty (Frame_arg index)
          | None -> `Not_applicable)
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
         (* Capture the complete derivation before erasing trivial operations or
            collapsing an open row to its tail constraint. *)
         let derive ?(fields = false) shape items ~build =
           let supplied =
             List.map items ~f:(fun (label, where, ty) ->
               match
                 if fields
                 then Row_argument.find row_args ~signature:sig_name ty
                 else None
               with
               | Some value -> First value
               | None ->
                 Second
                   { Implicit_resolve.Fallback.Sub.label
                   ; where
                   ; ob = sub_ob ~loc:ob.loc ty
                   })
           in
           let subs =
             List.filter_map supplied ~f:(function
               | First _ -> None
               | Second sub -> Some sub)
           in
           match resolve ~depth:(depth + 1) ~shape subs with
           | Error (`Failed (where, err)) ->
             `Refused (format_sub_err ~where err)
           | Error `Invalid -> `Refused "inconsistent synthesis evidence"
           | Ok solutions ->
             let selected, children = List.unzip solutions in
             let values =
               List.folding_map
                 supplied
                 ~init:selected
                 ~f:(fun remaining -> function
                 | First value -> remaining, value
                 | Second _ -> List.tl_exn remaining, List.hd_exn remaining)
             in
             let ops =
               List.map values ~f:(function
                 | Implicit_resolve.Resolved.Synthesized { plan = Trivial; _ }
                   -> None
                 | r -> Some r)
             in
             mk_synth ~shape ~children kind target_ty (build ops)
         in
         (* A sealed frame is abstract to its users. If its signature says it
            allows [kind], its instance is its implementation's, given those of
            what it is over: never resolved from here. *)
         let of_frame frame =
           match Type.canonical_ty frame with
           | TFrame
               { id = Sealed { ability; value = _; index = _ } as id; args } ->
             if Frame_ability.allows
                  ability
                  (match kind with
                   | Free -> `Free
                   | Copy -> `Copy)
             then (
               match
                 derive
                   Tuple
                   (List.mapi args ~f:(fun i ty ->
                      None, sprintf "what the frame is over (%d)" (i + 1), ty))
                   ~build:(fun ops ->
                     Sealed_frame { frame = id; args = List.zip_exn args ops })
               with
               | `Synthesized ({ plan = Sealed_frame { args; _ }; _ }, _, _)
                 when List.exists args ~f:(fun (_, r) ->
                        Option.exists
                          r
                          ~f:Implicit_resolve.Resolved.contains_local) ->
                 `Refused
                   "the coroutine's frame is sealed, and its instance is made \
                    for instances of what it is over known statically, not for \
                    an implicit parameter's"
               | outcome -> outcome)
             else
               `Refused
                 (let kind =
                    match kind with
                    | Free -> "Free"
                    | Copy -> "Copy"
                  in
                  sprintf
                    "the coroutine's frame is sealed by a signature, which \
                     does not say it allows `%s` (as `[_ : %s]` would)"
                    kind
                    kind)
           | TFrame { id = Literal id; args } ->
             (match Frames.find_literal program.frames id with
              | None -> `Refused "the coroutine's frame is not known yet"
              | Some info ->
                (match kind, Coroutine_frame_info.captures_cell info with
                 | Copy, true ->
                   `Refused
                     "the coroutine captures a `let mut` from outside, whose \
                      cell a copy would share"
                 | _ ->
                   (match Coroutine_frame_info.held_at info fresh ~args with
                    | None -> `Refused "the coroutine's frame does not fit"
                    | Some held ->
                      derive
                        Tuple
                        (List.mapi held ~f:(fun i ty ->
                           None, sprintf "what the frame holds (%d)" (i + 1), ty))
                        ~build:(fun ops ->
                          Coroutine_frame
                            { layout = info.layout
                            ; held = List.zip_exn held ops
                            }))))
           | _ -> `Refused "the coroutine's frame is not known here"
         in
         (match canon with
          | TCoroutine { frame; _ } -> of_frame frame
          | TFrame _ -> of_frame canon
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
            derive
              Box
              [ None, "`box` contents", elem_ty ]
              ~build:(function
                | [ None ] -> Trivial
                | [ Some elem_resolved ] ->
                  (match kind with
                   | Free -> Box_free { elem_ty; elem_resolved }
                   | Copy -> Box_copy { elem_ty; elem_resolved })
                | _ -> assert false)
          | TTuple elem_tys ->
            derive
              Tuple
              (List.mapi elem_tys ~f:(fun i ty ->
                 None, sprintf "tuple element %d" (i + 1), ty))
              ~build:(fun ops ->
                if List.for_all ops ~f:Option.is_none
                then Trivial
                else Tuple { elems = List.zip_exn elem_tys ops })
          | (TRecord { id; row } | TVariant { id; row }) as ty ->
            let is_variant =
              match ty with
              | TVariant _ -> true
              | _ -> false
            in
            let key = kind, id in
            (match Hashtbl.find active key with
             | Some ancestor ->
               mk_synth
                 ~shape:(Recursive_self (depth - ancestor))
                 kind
                 target_ty
                 (Recursive_self id)
             | None ->
               Hashtbl.add_exn active ~key ~data:depth;
               Exn.protect
                 ~finally:(fun () -> Hashtbl.remove active key)
                 ~f:(fun () ->
                   let entries, tail = collect_row row in
                   let tail =
                     match tail with
                     | `Open tail_var
                       when is_variant && close_non_escaping_variant tail_var ->
                       `Closed
                     | other -> other
                   in
                   let labels = List.map entries ~f:fst in
                   let is_open =
                     match tail with
                     | `Open _ -> true
                     | `Closed -> false
                   in
                   let shape : Implicit_evidence.shape =
                     if is_variant
                     then Variant (labels, is_open)
                     else Record (labels, is_open)
                   in
                   let desc =
                     if is_variant then "variant tag" else "record field"
                   in
                   derive
                     ~fields:true
                     shape
                     (List.map entries ~f:(fun (label, ty) ->
                        Some label, sprintf "%s `%s`" desc label, ty))
                     ~build:(fun ops ->
                       match tail with
                       | `Closed ->
                         if List.for_all ops ~f:Option.is_none
                         then Trivial
                         else (
                           let fields =
                             List.map2_exn entries ops ~f:(fun (l, t) r ->
                               l, t, r)
                           in
                           if is_variant
                           then Variant { struct_id = id; tags = fields }
                           else Record { struct_id = id; fields })
                       | `Open tail_var ->
                         Type.Var.add_row_implicit tail_var sig_name;
                         Open_row { is_variant; tail_var })))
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
  let info : Typed.Ident_info.t =
    { ty; level; mode = Some mode; polymorphic = false }
  in
  Typed.Ident.fresh ~owner:program.owner ~info program.stamps name
;;

let seq_unit ~loc (exprs : Typed.Expr.t list) : Typed.Expr.t =
  let unit_lit = mk_expr ~loc Type.unit (Lit Unit) in
  List.fold_right exprs ~init:unit_lit ~f:(fun e acc ->
    mk_expr ~loc Type.unit (Seq (e, acc)))
;;

let build_body
  (program : Program_env.t)
  ~loc
  ~level
  ~(lookup_self : self_val_lookup)
  ~(lookup_sub : sub_val_lookup)
  ~(frame_instance : frame_instance_lookup)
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
        lookup_self id r_ty sub_kind
      | _ -> lookup_sub r sub_kind ~arg_ty:arg_expr.ty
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
  | ( (Box_free { elem_ty; elem_resolved } | Box_copy { elem_ty; elem_resolved })
    , `Free ) ->
    let deref = mk_expr ~loc elem_ty (Deref arg_var) in
    call_sub elem_resolved `Free deref
  | Box_free _, `Copy ->
    raise_s [%message "Implicit_synth.build_body: Box_free cannot emit copy"]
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
    let fn_ref, fn_ty = lookup_self id target_ty kind in
    let res_ty =
      match kind with
      | `Free -> Type.unit
      | `Copy -> target_ty
    in
    mk_expr ~loc res_ty (App (mk_expr ~loc fn_ty (Var (fn_ref, [])), arg_var))
  | Coroutine_frame { layout; held }, _ ->
    let instances =
      List.mapi held ~f:(fun i (ty, r_opt) ->
        Option.map r_opt ~f:(fun r ->
          let x =
            mk_local_ident
              program
              ~level
              ~name:(sprintf "$h%d" i)
              ~ty
              ~mode_const:binding_mode
          in
          let applied =
            call_sub r kind (mk_expr ~loc ty (Var (Bound (Local x), [])))
          in
          mk_expr
            ~loc
            (Type.arrow ty applied.ty)
            (Fun { args = [ x ]; annots = []; body = applied })))
      |> Array.of_list
    in
    let slots = List.map ~f:(fun index -> instances.(index)) in
    let op : Typed.Frame_op.t =
      match kind with
      | `Free -> Free
      | `Copy -> Copy
    in
    mk_expr
      ~loc
      (match kind with
       | `Free -> Type.unit
       | `Copy -> target_ty)
      (Coroutine_frame
         { op
         ; frame = arg_var
         ; captures = slots layout.captures
         ; live = List.map layout.live ~f:slots
         })
  | Sealed_frame _, _ ->
    let fn_ref, fn_ty = frame_instance synth kind in
    mk_expr
      ~loc
      (match kind with
       | `Free -> Type.unit
       | `Copy -> target_ty)
      (App (mk_expr ~loc fn_ty (Var (fn_ref, [])), arg_var))
  | Frame_arg _, _ ->
    raise_s
      [%message
        "Implicit_synth.build_body: a sealed frame's argument outside its \
         instance"]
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

let sub_resolved_of_plan = Implicit_resolve.Resolved.synth_sub_resolved

let rec has_rec (r : Implicit_resolve.Resolved.t) =
  match r with
  | Synthesized { plan = Recursive_self _; _ } -> true
  | Synthesized { plan; _ } ->
    List.exists (sub_resolved_of_plan plan) ~f:has_rec
  | Apply_implicit { args; _ } -> List.exists args ~f:has_rec
  | Static _ | Local _ -> false
;;

let rec synth_key_of_plan ~ancestors (plan : Implicit_resolve.Synthesized.plan)
  : Program_env.Synth_key.Slot.plan
  =
  let keyed_entries ~ancestors entries =
    List.map entries ~f:(fun (label, _, r_opt) ->
      label, Option.map r_opt ~f:(synth_key_of_resolved ~ancestors))
    |> List.sort ~compare:(fun (a, _) (b, _) -> String.compare a b)
  in
  match plan with
  | Trivial -> Trivial
  | Box_free { elem_resolved; _ } ->
    Box_free (synth_key_of_resolved ~ancestors elem_resolved)
  | Box_copy { elem_resolved; _ } ->
    Box_copy (synth_key_of_resolved ~ancestors elem_resolved)
  | Tuple { elems } ->
    Tuple
      (List.map elems ~f:(fun (_, r_opt) ->
         Option.map r_opt ~f:(synth_key_of_resolved ~ancestors)))
  | Record { struct_id; fields } ->
    Record (keyed_entries ~ancestors:(struct_id :: ancestors) fields)
  | Variant { struct_id; tags } ->
    Variant (keyed_entries ~ancestors:(struct_id :: ancestors) tags)
  | Coroutine_frame { held; _ } ->
    Coroutine_frame
      (List.map held ~f:(fun (_, r_opt) ->
         Option.map r_opt ~f:(synth_key_of_resolved ~ancestors)))
  | Sealed_frame { frame; args } ->
    Sealed_frame
      ( frame
      , List.map args ~f:(fun (_, r_opt) ->
          Option.map r_opt ~f:(synth_key_of_resolved ~ancestors)) )
  | Open_row _ | Recursive_self _ | Frame_arg _ ->
    raise_s [%message "Implicit_synth: unexpected plan in static synth_key"]

and synth_key_of_resolved ~ancestors (r : Implicit_resolve.Resolved.t)
  : Program_env.Synth_key.Slot.t
  =
  match r with
  | Static path -> Static path
  | Apply_implicit { functor_path; args } ->
    Apply_implicit
      (functor_path, List.map args ~f:(synth_key_of_resolved ~ancestors))
  | Synthesized { plan = Recursive_self id; _ } ->
    let depth =
      List.findi ancestors ~f:(fun _ aid -> Int.equal aid id)
      |> Option.value_map ~default:(-1) ~f:fst
    in
    Self depth
  | Synthesized { kind; target_ty; plan; _ } ->
    let is_copy =
      match kind with
      | Copy -> true
      | Free -> false
    in
    Synth (is_copy, Type_key.of_ty target_ty, synth_key_of_plan ~ancestors plan)
  | Local { name; _ } ->
    raise_s
      [%message
        "Implicit_synth: unexpected Local in static synth_key" (name : string)]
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
  let cache_key_opt =
    if Hashtbl.is_empty self_refs
    then
      Some
        { Program_env.Synth_key.is_copy
        ; target = Type_key.of_ty synth.target_ty
        ; plan = synth_key_of_plan ~ancestors:[] synth.plan
        }
    else None
  in
  match Option.bind cache_key_opt ~f:(Hashtbl.find program.synth_modules) with
  | Some { path; scope; emission_deps } ->
    List.iter
      emission_deps
      ~f:(Program_env.demand_emission_dep program ~viewpoint);
    Ok (path, scope)
  | None ->
    let with_cache_deps f =
      match cache_key_opt with
      | None -> f ()
      | Some key ->
        let res, emission_deps = Program_env.collect_emission_deps program ~f in
        (match res with
         | Ok (path, scope) ->
           Hashtbl.set
             program.synth_modules
             ~key
             ~data:{ Program_env.Synth_entry.path; scope; emission_deps }
         | Error _ -> ());
        res
    in
    with_cache_deps (fun () ->
      let non_self_subs =
        sub_resolved_of_plan synth.plan
        |> List.filter ~f:(function
          | Implicit_resolve.Resolved.Synthesized { plan = Recursive_self _; _ }
            -> false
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
        | Apply_implicit { functor_path; args } when List.exists args ~f:has_rec
          ->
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
                  (Unbound_module
                     (Syntax.Decl_path.Resolved_module functor_path)))
           | Some functor_scope ->
             let inst =
               Module_scope.instantiate_implicit
                 ~within:viewpoint
                 ~loc
                 functor_scope
                 arg_mods
             in
             Program_env.demand_emission_dep program ~viewpoint (Instance inst);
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
        let%map.Result sub_mat_list =
          List.map non_self_subs ~f:(fun r ->
            let%map.Result path, scope = materialize_child r in
            r, (path, scope))
          |> Result.all
        in
        let sub_by_key = Implicit_resolve.Resolved.Key.Table.create () in
        List.iter sub_mat_list ~f:(fun (r, ps) ->
          Hashtbl.set sub_by_key ~key:(Implicit_resolve.Resolved.key r) ~data:ps);
        let res =
          create_synth_module_and_toplevels
            program
            ~materialize_sub
            ~viewpoint
            ~loc
            ~self_refs
            ~sub_by_key
            ~is_copy
            synth
        in
        res)
      else (
        (* Cyclic structural type: allocate the module and its toplevel idents
           first so [Recursive_self] inside children resolves directly to them. *)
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
              ~materialize_sub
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
        res))

and create_synth_module_and_toplevels
  (program : Program_env.t)
  ~materialize_sub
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
    ~materialize_sub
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
  ~materialize_sub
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
    fun r sub_kind ~arg_ty ->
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
      match sub_kind with
      | `Free -> free_ty arg_ty
      | `Copy -> copy_ty arg_ty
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
            let lookup_self : self_val_lookup =
              fun id r_ty sub_kind ->
              match Hashtbl.find self_refs_snapshot id with
              | Some (free_ref, copy_ref_opt) ->
                let var_ref, fn_ty =
                  match sub_kind with
                  | `Free -> free_ref, free_ty r_ty
                  | `Copy -> Option.value_exn copy_ref_opt, copy_ty r_ty
                in
                (match var_ref with
                 | Typed.Var_ref.Bound (Toplevel ident) ->
                   Option.iter
                     (Program_env.find_toplevel
                        program
                        (Typed.Toplevel_ident.name ident))
                     ~f:(fun tl ->
                       ignore (resolve_toplevel tl : Typed.Toplevel_ident.t))
                 | _ -> ());
                var_ref, fn_ty
              | None ->
                raise_s
                  [%message
                    "Implicit_synth.build_body: missing Recursive_self entry"
                      (id : int)]
            in
            build_body
              program
              ~loc
              ~level:0
              ~lookup_self
              ~lookup_sub
              ~frame_instance:
                (frame_instance program ~viewpoint ~loc ~materialize_sub)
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

and frame_instance
  (program : Program_env.t)
  ~viewpoint
  ~loc
  ~materialize_sub
  (synth : Implicit_resolve.Synthesized.t)
  fn_kind
  =
  let fn_ty, arg_mode =
    match fn_kind with
    | `Free -> free_ty synth.target_ty, local_const
    | `Copy -> copy_ty synth.target_ty, Arrow_modes.default_const
  in
  let key : Program_env.Synth_key.t =
    { is_copy =
        (match fn_kind with
         | `Copy -> true
         | `Free -> false)
    ; target = Type_key.of_ty synth.target_ty
    ; plan = synth_key_of_plan ~ancestors:[] synth.plan
    }
  in
  let ident =
    Program_env.frame_instance program key ~create:(fun () ->
      let scope =
        Module_scope.create_synth_module
          ~within:viewpoint
          ~name:(sprintf "$frame_%d" (Program_env.fresh_synth_id program))
          ~types:[]
          ~values:[ "instance" ]
      in
      let ident =
        Program_env.fresh_toplevel_ident
          program
          (Canonical_name.create (Module_scope.path scope) "instance")
      in
      let arg_ident =
        mk_local_ident
          program
          ~level:0
          ~name:"$x"
          ~ty:synth.target_ty
          ~mode_const:arg_mode
      in
      let tl =
        Toplevel_binding.create
          ~ident
          ~module_:scope
          ~kind:
            (Function
               (Nonempty_list.singleton
                  (( Syntax.Binder.Name (Located.create ~loc "$x")
                   , { ty = None; mode = None } )
                   : Syntax.Binding.t)))
          ~annot:None
          ~mode:None
          ~declared:false
          ~loc
          ~name_loc:loc
          ~expr:(Located.create ~loc (Syntax.Expr.Lit Unit))
          ~export:None
          ~generated:None
          ()
      in
      (* Set by the build run once every seal is matched, before [tl] is
         checked. *)
      let implementation = ref None in
      Program_env.add_synth_toplevel
        program
        tl
        { ty = fn_ty
        ; arg = arg_ident
        ; build =
            (fun ~resolve_toplevel ->
              let implementation_fn =
                match !implementation with
                | Some implementation_fn -> implementation_fn
                | None ->
                  raise_s
                    [%message
                      "Implicit_synth: a sealed frame's instance checked \
                       before its implementation is known"]
              in
              let callee = resolve_toplevel implementation_fn in
              let callee_ty =
                match implementation_fn.state with
                | Done { entry; _ } -> entry.scheme
                | In_progress { ty; _ } -> ty
                | Unchecked ->
                  raise_s
                    [%message
                      "Implicit_synth: a sealed frame's implementation \
                       unchecked"]
              in
              mk_expr
                ~loc
                (match fn_kind with
                 | `Free -> Type.unit
                 | `Copy -> synth.target_ty)
                (App
                   ( mk_expr ~loc callee_ty (Var (Bound (Toplevel callee), []))
                   , mk_expr
                       ~loc
                       synth.target_ty
                       (Var (Bound (Local arg_ident), [])) )))
        };
      ( ident
      , fun fresh ->
          match tl.state with
          | In_progress _ | Done _ -> None
          | Unchecked ->
            let%map.Option implementation_fn =
              implementation_instance
                program
                fresh
                ~viewpoint
                ~loc
                ~materialize_sub
                ~fn_kind
                synth
            in
            implementation := Some implementation_fn;
            tl ))
  in
  Program_env.demand_emission_dep
    program
    ~viewpoint
    (Specialization (Typed.Toplevel_ident.name ident));
  Typed.Var_ref.Bound (Toplevel ident), fn_ty

(* The function of the instance the implementation of the sealed frame of
   [synth] has, resolved within the sealed module, given those of what the frame
   is over: [None] when the implementation is not known (by its interface only,
   or its seal did not match), where the program is not run. *)
and implementation_instance
  (program : Program_env.t)
  fresh
  ~viewpoint
  ~loc
  ~materialize_sub
  ~fn_kind
  (synth : Implicit_resolve.Synthesized.t)
  =
  match synth.plan with
  | Sealed_frame { frame; args } ->
    let%bind.Option { witness; owner } =
      Frames.find_sealed program.frames frame
    in
    let%bind.Option owner = Module_scope.at_path viewpoint owner in
    let vars = List.map witness.params ~f:(fun _ -> Fresh.var fresh ~rank:1) in
    let implementation =
      Frame_witness.instantiate
        witness
        ~id:(fun () -> Fresh.id fresh)
        (List.map vars ~f:(fun var -> Type.TVar var))
    in
    let sig_name, named_sigs =
      match synth.kind with
      | Copy ->
        ( Prelude_name.copy
        , Canonical_name.Set.of_list [ Prelude_name.copy; Prelude_name.free ] )
      | Free ->
        Prelude_name.free, Canonical_name.Set.singleton Prelude_name.free
    in
    let ctx : Implicit_resolve.Context.t =
      { fresh
      ; program
      ; viewpoint = owner
      ; local_implicits = []
      ; find_local_module_by_path = (fun _ -> None)
      ; rank = 1
      ; fallback =
          create_fallback
            ~assumed:
              (Int.Map.of_alist_exn
                 (List.mapi
                    vars
                    ~f:(fun index (var : (Type.ty, _) Type.Var.t) ->
                      var.id, index)))
            ()
      }
    in
    let%bind.Option resolved =
      Implicit_resolve.resolve
        ctx
        { param_name = "frame"
        ; sig_name = Some sig_name
        ; named_sigs
        ; targets =
            [ ( "t"
              , match Type.canonical_ty synth.target_ty with
                | TCoroutine coroutine ->
                  Type.TCoroutine { coroutine with frame = implementation }
                | _ -> implementation )
            ]
        ; loc
        }
      |> Result.ok
    in
    List.iter2_exn vars args ~f:(fun var (ty, _) ->
      match Unify.unify_ty fresh ~ty1:(Type.TVar var) ~ty2:ty with
      | Ok () -> ()
      | Error error ->
        raise_s
          [%message
            "Implicit_synth: a sealed frame's argument"
              (error : Unification_error.t)]);
    let resolved =
      Implicit_resolve.Resolved.subst_frame_args
        resolved
        ~args:(List.map args ~f:snd)
    in
    let%map.Option _, implementation_scope =
      (match resolved with
       | Synthesized synth ->
         materialize_static_in
           program
           ~viewpoint:owner
           ~loc
           ~self_refs:(Int.Table.create ())
           ~self_mods:(Int.Table.create ())
           ~materialize_sub
           synth
       | Static _ | Apply_implicit _ | Local _ -> materialize_sub resolved)
      |> Result.ok
    in
    find_static_val_toplevel
      program
      ~viewpoint:owner
      implementation_scope
      (match fn_kind with
       | `Free -> "free"
       | `Copy -> "copy")
  | _ -> None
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
