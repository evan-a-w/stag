open! Import

let max_depth = 64

module Local_implicit = struct
  type source =
    | Param of
        { name : string
        ; self : int
        ; lm : Local_module.t
        }
    | Local_struct of
        { name : string
        ; lm : Local_module.t
        }
    | Static_alias of
        { name : string
        ; path : Module_path.t
        ; scope : Module_scope.t
        }

  type t =
    { name : string
    ; source : source
    ; sig_ : Compiled_sig.t
    ; named_sigs : Canonical_name.Set.t
    ; direct_sigs : Canonical_name.Set.t
    ; type_params : (string * Type.arg) list
    ; implicit_params : Compiled_sig.Param.t list
    ; loc : Loc.t
    }
end

module Synth_kind = struct
  type t =
    | Free
    | Copy
  [@@deriving compare, equal, hash, sexp_of]
end

module Synthesized = struct
  type t =
    { sig_name : Canonical_name.t
    ; kind : Synth_kind.t
    ; target_ty : Type.ty
    ; plan : plan
    }

  and plan =
    | Trivial
    | Box_copy of
        { elem_ty : Type.ty
        ; elem_resolved : resolved
        }
    | Tuple of { elems : (Type.ty * resolved option) list }
    | Record of
        { struct_id : int
        ; fields : (string * Type.ty * resolved option) list
        }
    | Variant of
        { struct_id : int
        ; tags : (string * Type.ty * resolved option) list
        }
    | Open_row of
        { is_variant : bool
        ; struct_id : int
        ; tail_var : (Type.row, Type.bound) Type.Var.t
        }
    | Recursive_self of int

  and resolved =
    | Static of Module_path.t
    | Apply_implicit of
        { functor_path : Module_path.t
        ; args : resolved list
        }
    | Local of
        { name : string
        ; lm : (Local_module.t[@sexp.opaque])
        ; sig_ : Compiled_sig.t
        }
    | Synthesized of t
  [@@deriving sexp_of]
end

module Resolved = struct
  type t = Synthesized.resolved =
    | Static of Module_path.t
    | Apply_implicit of
        { functor_path : Module_path.t
        ; args : t list
        }
    | Local of
        { name : string
        ; lm : Local_module.t
        ; sig_ : Compiled_sig.t
        }
    | Synthesized of Synthesized.t

  module Key = struct
    module T = struct
      type t =
        | Static of Module_path.t
        | Apply_implicit of Module_path.t * t list
        | Local of Module_path.t
        | Synthesized of Synth_kind.t * Type_key.t * t list
      [@@deriving compare, equal, hash, sexp_of]
    end

    include T
    include Hashable.Make_plain (T)
  end

  let rec synth_sub_resolved (plan : Synthesized.plan) : t list =
    match plan with
    | Trivial | Open_row _ | Recursive_self _ -> []
    | Box_copy { elem_resolved; _ } -> [ elem_resolved ]
    | Tuple { elems } -> List.filter_map elems ~f:snd
    | Record { fields; _ } -> List.filter_map fields ~f:(fun (_, _, r) -> r)
    | Variant { tags; _ } -> List.filter_map tags ~f:(fun (_, _, r) -> r)

  and key = function
    | Static path -> Key.Static path
    | Apply_implicit { functor_path; args } ->
      Key.Apply_implicit (functor_path, List.map args ~f:key)
    | Local { lm; _ } -> Key.Local lm.path
    | Synthesized { kind; target_ty; plan; _ } ->
      Key.Synthesized
        ( kind
        , Type_key.of_ty target_ty
        , List.map (synth_sub_resolved plan) ~f:key )
  ;;

  let rec contains_local = function
    | Static _ -> false
    | Local _ -> true
    | Apply_implicit { args; _ } -> List.exists args ~f:contains_local
    | Synthesized { plan; _ } ->
      List.exists (synth_sub_resolved plan) ~f:contains_local
  ;;

  let rec contains_open_row = function
    | Static _ | Local _ -> false
    | Apply_implicit { args; _ } -> List.exists args ~f:contains_open_row
    | Synthesized { plan = Open_row _; _ } -> true
    | Synthesized { plan; _ } ->
      List.exists (synth_sub_resolved plan) ~f:contains_open_row
  ;;

  let rec to_string_hum = function
    | Static path -> Module_path.to_string_hum ~kind:`Module path
    | Local { name; _ } -> name
    | Synthesized { sig_name; target_ty; _ } ->
      sprintf
        "<synthesized %s for %s>"
        (Canonical_name.to_string_hum sig_name)
        (Type.to_string_hum target_ty)
    | Apply_implicit { functor_path; args } ->
      let head = Module_path.to_string_hum ~kind:`Module functor_path in
      let args =
        List.map args ~f:(fun a -> "(" ^ to_string_hum a ^ ")") |> String.concat
      in
      head ^ args
  ;;

  let rec to_functor_body_val = function
    | Static path -> Some (Program_env.Functor_body_implicit_val.Static path)
    | Local { name; _ } ->
      Some (Program_env.Functor_body_implicit_val.Local_name name)
    | Apply_implicit { functor_path; args } ->
      let%map.Option args =
        List.map args ~f:to_functor_body_val |> Option.all
      in
      Program_env.Functor_body_implicit_val.Apply_implicit
        { functor_path; args }
    | Synthesized _ -> None
  ;;
end

module Obligation = struct
  type t =
    { param_name : string
    ; sig_name : Canonical_name.t option
    ; named_sigs : Canonical_name.Set.t
    ; targets : (string * Type.ty) list
    ; loc : Loc.t
    }
end

module Fallback = struct
  type outcome =
    [ `Synthesized of Synthesized.t
    | `Refused of string
    | `Not_applicable
    ]

  type t =
    depth:int
    -> resolve:
         (depth:int -> Obligation.t -> (Resolved.t, Typecheck_error.t) Result.t)
    -> Fresh.t
    -> Program_env.t
    -> viewpoint:Module_scope.t
    -> Obligation.t
    -> outcome

  let none ~depth:_ ~resolve:_ _ _ ~viewpoint:_ _ = `Not_applicable
end

module Context = struct
  type t =
    { fresh : Fresh.t
    ; program : Program_env.t
    ; viewpoint : Module_scope.t
    ; local_implicits : Local_implicit.t list list
    ; find_local_module_by_path : Module_path.t -> Local_module.t option
    ; rank : Type.Rank.t
    ; fallback : Fallback.t
    }
end

let display_sig_name (ob : Obligation.t) =
  match ob.sig_name with
  | Some cn -> Canonical_name.to_string_hum cn
  | None ->
    (match Set.min_elt ob.named_sigs with
     | Some cn -> Canonical_name.to_string_hum cn
     | None -> ob.param_name)
;;

let display_targets (targets : (string * Type.ty) list) =
  let printer = Type.Printer.create () in
  match targets with
  | [] -> ""
  | [ (_, ty) ] -> Type.Printer.ty printer ty
  | _ ->
    List.map targets ~f:(fun (name, ty) ->
      sprintf "%s = %s" name (Type.Printer.ty printer ty))
    |> String.concat ~sep:", "
;;

let is_bare_unbound_var (ty : Type.ty) =
  match Type.canonical_ty ty with
  | TVar { state = Unbound _; _ } -> true
  | _ -> false
;;

let is_error_ty (ty : Type.ty) =
  match Type.canonical_ty ty with
  | TCon (cn, _) -> Canonical_name.equal cn (Builtin_type.name Error)
  | _ -> false
;;

(* Collects free [Unbound] type, row, and presence variables reachable from
   [tys], cycle-safely. *)
module Protected_vars = struct
  type t =
    { tys : (Type.ty, Nothing.t) Type.Var.t list
    ; rows : (Type.row, Type.bound) Type.Var.t list
    ; presences : (Type.presence, Type.presence_bound) Type.Var.t list
    }

  let collect (tys : Type.ty list) : t =
    let seen_ty_vars = Int.Hash_set.create () in
    let seen_row_vars = Int.Hash_set.create () in
    let seen_pres_vars = Int.Hash_set.create () in
    let seen_nodes = Int.Hash_set.create () in
    let ty_vars = ref [] in
    let row_vars = ref [] in
    let pres_vars = ref [] in
    let rec walk_ty (ty : Type.ty) =
      match Type.canonical_ty ty with
      | TVar ({ id; state = Unbound _; _ } as v) ->
        if Hash_set.strict_add seen_ty_vars id |> Hash_set.Ok_or_duplicate.is_ok
        then ty_vars := v :: !ty_vars
      | TVar _ -> ()
      | TCon (_, args) ->
        List.iter args ~f:(function
          | Type.ATy a -> walk_ty a
          | ARow r -> walk_row r
          | AMode _ -> ())
      | TArrow (a, b, _) ->
        walk_ty a;
        walk_ty b
      | TTuple ts -> List.iter ts ~f:walk_ty
      | TCode { inner; context; _ } ->
        walk_ty inner;
        walk_row context
      | TRecord { id; row } | TVariant { id; row } ->
        if Hash_set.strict_add seen_nodes id |> Hash_set.Ok_or_duplicate.is_ok
        then walk_row row
      | TPackage _ | TImplicit _ -> ()
    and walk_row (row : Type.row) =
      match Type.canonical_row row with
      | REmpty -> ()
      | RVar ({ id; state = Unbound _; _ } as v) ->
        if Hash_set.strict_add seen_row_vars id
           |> Hash_set.Ok_or_duplicate.is_ok
        then row_vars := v :: !row_vars
      | RVar _ -> ()
      | RExtend (_, pres, _, _, entry_ty, rest) ->
        walk_pres pres;
        walk_ty entry_ty;
        walk_row rest
    and walk_pres (p : Type.presence) =
      match Type.canonical_presence p with
      | Present | Absent -> ()
      | PVar ({ id; state = Unbound _; _ } as v) ->
        if Hash_set.strict_add seen_pres_vars id
           |> Hash_set.Ok_or_duplicate.is_ok
        then pres_vars := v :: !pres_vars
      | PVar _ -> ()
    in
    List.iter tys ~f:walk_ty;
    { tys = !ty_vars; rows = !row_vars; presences = !pres_vars }
  ;;

  (* Verifies that every protected goal variable is STILL canonical-Unbound and
     that no two distinct protected goal variables were unified together. *)
  let preserved (t : t) : bool =
    let check_distinct_tys () =
      let seen = Int.Hash_set.create () in
      List.for_all t.tys ~f:(fun v ->
        match Type.canonical_ty (TVar v) with
        | TVar { id; state = Unbound _; _ } ->
          Hash_set.strict_add seen id |> Hash_set.Ok_or_duplicate.is_ok
        | _ -> false)
    in
    let check_distinct_rows () =
      let seen = Int.Hash_set.create () in
      List.for_all t.rows ~f:(fun v ->
        match Type.canonical_row (RVar v) with
        | RVar { id; state = Unbound _; _ } ->
          Hash_set.strict_add seen id |> Hash_set.Ok_or_duplicate.is_ok
        | _ -> false)
    in
    let check_distinct_presences () =
      let seen = Int.Hash_set.create () in
      List.for_all t.presences ~f:(fun v ->
        match Type.canonical_presence (PVar v) with
        | PVar { id; state = Unbound _; _ } ->
          Hash_set.strict_add seen id |> Hash_set.Ok_or_duplicate.is_ok
        | _ -> false)
    in
    check_distinct_tys ()
    && check_distinct_rows ()
    && check_distinct_presences ()
  ;;
end

let min_unbound_rank (targets : (string * Type.ty) list) : Type.Rank.t option =
  let pv = Protected_vars.collect (List.map targets ~f:snd) in
  let min_rank acc rank =
    match acc with
    | None -> Some rank
    | Some prev -> Some (Int.min prev rank)
  in
  let acc =
    List.fold pv.tys ~init:None ~f:(fun acc v ->
      min_rank acc (Type.Var.rank_exn v))
  in
  let acc =
    List.fold pv.rows ~init:acc ~f:(fun acc v ->
      min_rank acc (Type.Var.rank_exn v))
  in
  List.fold pv.presences ~init:acc ~f:(fun acc v ->
    min_rank acc (Type.Var.rank_exn v))
;;

let sig_target_types ~mod_path (sig_ : Compiled_sig.t) : (string * Type.ty) list
  =
  match sig_ with
  | Functor _ -> []
  | Sig { items; _ } ->
    List.filter_map items ~f:(function
      | Compiled_sig.Item.Type { decl = { name; params = []; kind }; _ } ->
        (match kind with
         | Alias rhs -> Some (name, rhs)
         | Abstract | Abstract_unsized | Variant _ | Record _ ->
           Some (name, Type.TCon (Canonical_name.create mod_path name, [])))
      | _ -> None)
;;

(* Extracts companion module paths from a target type: follows transparent
   abbreviations (recording each abbreviation's defining module) and the final
   canonical [TCon]'s defining module (plus capitalized prelude companion
   modules for builtin/prelude-root types such as [array] -> [prelude.Array]). *)
let prelude_result_cn = Canonical_name.prelude [] "result"

let builtin_prelude_companion (cn : Canonical_name.t) : Module_path.t option =
  match Builtin_type.find_kind cn with
  | Some Array -> Some (Module_path.prelude [ Name "Array" ])
  | Some Box -> Some (Module_path.prelude [ Name "Box" ])
  | Some Ptr -> Some (Module_path.prelude [ Name "Ptr" ])
  | Some Int -> Some (Module_path.prelude [ Name "Int" ])
  | Some Bool -> Some (Module_path.prelude [ Name "Bool" ])
  | Some Char -> Some (Module_path.prelude [ Name "Char" ])
  | Some String -> Some (Module_path.prelude [ Name "String" ])
  | Some Unit -> Some (Module_path.prelude [ Name "Unit" ])
  | Some (Exn | Exn_tag | Error | Offset | Raw_ptr) -> None
  | None ->
    if Canonical_name.equal cn Prelude_name.list
    then Some (Module_path.prelude [ Name "List" ])
    else if Canonical_name.equal cn Prelude_name.option
    then Some (Module_path.prelude [ Name "Option" ])
    else if Canonical_name.equal cn prelude_result_cn
    then Some (Module_path.prelude [ Name "Result" ])
    else None
;;

let companion_modules_of_ty (ty : Type.ty) : Module_path.t list =
  let seen_links = Int.Hash_set.create () in
  let acc = ref [] in
  let add path =
    if not (List.mem !acc path ~equal:Module_path.equal)
    then acc := path :: !acc
  in
  let rec walk (ty : Type.ty) =
    match ty with
    | TVar { id; state = Link target; abbreviation; _ } ->
      Option.iter abbreviation ~f:(fun ({ name = cn; _ } : Type.abbreviation) ->
        add cn.Canonical_name.module_);
      if Hash_set.strict_add seen_links id |> Hash_set.Ok_or_duplicate.is_ok
      then walk target
    | TCon (cn, _) ->
      add cn.module_;
      Option.iter (builtin_prelude_companion cn) ~f:add
    | TVar _
    | TArrow _
    | TTuple _
    | TCode _
    | TRecord _
    | TVariant _
    | TPackage _
    | TImplicit _ -> ()
  in
  walk ty;
  List.rev !acc
;;

module Candidate = struct
  type kind =
    | Static_entry of Implicit_entry.t
    | Local_entry of Local_implicit.t

  let display_name = function
    | Static_entry e -> Module_path.to_string_hum ~kind:`Module e.path
    | Local_entry l -> l.name
  ;;

  let named_sigs = function
    | Static_entry e -> e.named_sigs
    | Local_entry l -> l.named_sigs
  ;;

  let direct_sigs = function
    | Static_entry e -> e.direct_sigs
    | Local_entry l -> l.direct_sigs
  ;;

  let type_params = function
    | Static_entry e -> e.type_params
    | Local_entry l -> l.type_params
  ;;

  let implicit_params = function
    | Static_entry e -> e.implicit_params
    | Local_entry l -> l.implicit_params
  ;;

  let sig_ = function
    | Static_entry e -> e.sig_
    | Local_entry l -> l.sig_
  ;;

  let mod_path = function
    | Static_entry e -> e.path
    | Local_entry l ->
      (match l.source with
       | Param { self; _ } -> Module_path.self self []
       | Local_struct { lm; _ } -> lm.path
       | Static_alias { path; _ } -> path)
  ;;

  let make_resolved kind sub_args : Resolved.t =
    match kind, sub_args with
    | Static_entry e, [] -> Static e.path
    | Static_entry e, _ :: _ ->
      Apply_implicit { functor_path = e.path; args = sub_args }
    | Local_entry { source = Static_alias { path; _ }; _ }, [] -> Static path
    | Local_entry { source = Static_alias { path; _ }; _ }, _ :: _ ->
      Apply_implicit { functor_path = path; args = sub_args }
    | ( Local_entry
          { name; source = Param { lm; _ } | Local_struct { lm; _ }; sig_; _ }
      , [] ) -> Local { name; lm; sig_ }
    | Local_entry { name; _ }, _ :: _ ->
      raise_s
        [%message
          "Implicit_resolve: local struct cannot have implicit parameters"
            (name : string)]
  ;;
end

let matches_obligation_sig (ob : Obligation.t) (cand : Candidate.kind) =
  let cand_sigs = Candidate.named_sigs cand in
  match ob.sig_name with
  | Some cn -> Set.mem cand_sigs cn
  | None ->
    if not (Set.is_empty ob.named_sigs)
    then Set.is_subset ob.named_sigs ~of_:cand_sigs
    else (
      match cand with
      | Local_entry _ -> true
      | Static_entry _ -> false)
;;

let matches_obligation_direct (ob : Obligation.t) (cand : Candidate.kind) =
  let cand_direct = Candidate.direct_sigs cand in
  match ob.sig_name with
  | Some cn -> Set.mem cand_direct cn
  | None ->
    if not (Set.is_empty ob.named_sigs)
    then Set.is_subset ob.named_sigs ~of_:cand_direct
    else false
;;

type match_outcome =
  | Matched of Resolved.t
  | Head_mismatch
  | Head_matched_sub_failed of string

let format_sub_failure ~cand_name (err : Typecheck_error.t) =
  match err.kind with
  | No_implicit_found { sig_name; target_types; trace = []; _ } ->
    let t =
      if String.is_empty target_types
      then ""
      else sprintf " for %s" target_types
    in
    sprintf "via %s, missing %s%s" cand_name sig_name t
  | No_implicit_found { trace = first :: _; _ } ->
    sprintf "via %s, %s" cand_name first
  | Ambiguous_implicit { sig_name; target_types; candidates } ->
    let t =
      if String.is_empty target_types
      then ""
      else sprintf " for %s" target_types
    in
    sprintf
      "via %s, ambiguous %s%s (%s)"
      cand_name
      sig_name
      t
      (String.concat ~sep:", " candidates)
  | Implicit_resolution_depth_exceeded { sig_name; target_types; limit } ->
    let t =
      if String.is_empty target_types
      then ""
      else sprintf " for %s" target_types
    in
    sprintf
      "via %s, depth limit (%d) exceeded for %s%s"
      cand_name
      limit
      sig_name
      t
  | _ -> sprintf "via %s, %s" cand_name (Typecheck_error.message err)
;;

(* Instantiates [type_params] and [implicit_params] of [cand] to fresh [Unbound]
   variables at [ctx.rank], returning the instantiated result signature and the
   list of sub-obligations for [implicit_params]. *)
let instantiate_candidate (ctx : Context.t) ~loc (cand : Candidate.kind)
  : Compiled_sig.t * Obligation.t list
  =
  let fresh = ctx.fresh in
  let rank = ctx.rank in
  let tparams = Candidate.type_params cand in
  let iparams = Candidate.implicit_params cand in
  let sig_ = Candidate.sig_ cand in
  let iparams, sig_ =
    if List.is_empty tparams
    then iparams, sig_
    else (
      let params = List.map tparams ~f:snd in
      let fresh_args =
        List.map params ~f:(function
          | Type.ATy _ -> Type.ATy (Type.TVar (Fresh.var fresh ~rank))
          | Type.ARow _ -> Type.ARow (Type.RVar (Fresh.var fresh ~rank))
          | Type.AMode _ ->
            Type.AMode (Mode_arg.Var (Mode.Var.create ctx.program.modes ~rank)))
      in
      let subst_ty ty =
        Compiled_sig.substitute_params fresh ~params ~args:fresh_args ty
      in
      ( List.map iparams ~f:(fun p ->
          { p with sig_ = Compiled_sig.map_types subst_ty p.sig_ })
      , Compiled_sig.map_types subst_ty sig_ ))
  in
  let rec inst_iparams
    (remaining : Compiled_sig.Param.t list)
    (cur_sig : Compiled_sig.t)
    acc_obs
    =
    match remaining with
    | [] -> cur_sig, List.rev acc_obs
    | param :: rest ->
      let param_path = Module_path.self param.self [] in
      let cn_to_var = Canonical_name.Table.create () in
      let targets =
        match param.sig_ with
        | Functor _ -> []
        | Sig { items; _ } ->
          List.filter_map items ~f:(function
            | Compiled_sig.Item.Type { decl = { name; params = []; kind }; _ }
              ->
              let cn = Canonical_name.create param_path name in
              (match kind with
               | Abstract | Abstract_unsized ->
                 let v = Type.TVar (Fresh.var fresh ~rank) in
                 Hashtbl.set cn_to_var ~key:cn ~data:v;
                 Some (name, v)
               | Alias rhs ->
                 Hashtbl.set cn_to_var ~key:cn ~data:rhs;
                 Some (name, rhs)
               | Variant _ | Record _ -> None)
            | _ -> None)
      in
      let replace_ty ty =
        if Hashtbl.is_empty cn_to_var
        then ty
        else
          Compiled_sig.rewrite_ty_cons
            fresh
            ~needs_rewrite:(Hashtbl.mem cn_to_var)
            ~rewrite_con:(fun cn args ->
              match Hashtbl.find cn_to_var cn, args with
              | Some repl, [] -> `Replace repl
              | _ -> `Unchanged)
            ty
      in
      let rest =
        List.map rest ~f:(fun p ->
          { p with sig_ = Compiled_sig.map_types replace_ty p.sig_ })
      in
      let cur_sig = Compiled_sig.map_types replace_ty cur_sig in
      let sub_sig_name =
        match Compiled_sig.sig_origin param.sig_ with
        | Some (Named { name; _ }) -> Some name
        | Some (Include_bundle ((name, _) :: _)) -> Some name
        | Some (Include_bundle []) | None ->
          Set.min_elt (Compiled_sig.named_sigs param.sig_)
      in
      let sub_ob : Obligation.t =
        { param_name = param.name
        ; sig_name = sub_sig_name
        ; named_sigs = Compiled_sig.named_sigs param.sig_
        ; targets
        ; loc
        }
      in
      inst_iparams rest cur_sig (sub_ob :: acc_obs)
  in
  inst_iparams iparams sig_ []
;;

let rec match_candidate
  ~(depth : int)
  (ctx : Context.t)
  (ob : Obligation.t)
  (cand : Candidate.kind)
  : match_outcome
  =
  if not (matches_obligation_sig ob cand)
  then Head_mismatch
  else (
    let pre_inst_cand_tys =
      sig_target_types ~mod_path:(Candidate.mod_path cand) (Candidate.sig_ cand)
      |> List.map ~f:snd
    in
    let inst_sig, sub_obligations =
      instantiate_candidate ctx ~loc:ob.loc cand
    in
    let cand_targets =
      sig_target_types ~mod_path:(Candidate.mod_path cand) inst_sig
    in
    let all_bare_vars =
      (not (List.is_empty ob.targets))
      && List.for_all ob.targets ~f:(fun (_, g) -> is_bare_unbound_var g)
    in
    let protected_goal_tys =
      if all_bare_vars
      then List.map ob.targets ~f:snd
      else
        List.filter_map ob.targets ~f:(fun (_, g) ->
          if is_bare_unbound_var g then None else Some g)
    in
    let protected =
      Protected_vars.collect (protected_goal_tys @ pre_inst_cand_tys)
    in
    let unify_heads () =
      List.fold_result ob.targets ~init:() ~f:(fun () (tname, goal_ty) ->
        match List.Assoc.find cand_targets tname ~equal:String.equal with
        | None -> Error ()
        | Some cand_ty ->
          (match Unify.unify_ty ctx.fresh ~ty1:cand_ty ~ty2:goal_ty with
           | Ok () -> Ok ()
           | Error _ -> Error ()))
    in
    match unify_heads () with
    | Error () -> Head_mismatch
    | Ok () ->
      if not (Protected_vars.preserved protected)
      then Head_mismatch
      else (
        let cand_name = Candidate.display_name cand in
        let rec solve_subs acc = function
          | [] -> Matched (Candidate.make_resolved cand (List.rev acc))
          | sub_ob :: rest ->
            (match resolve_at ~depth:(depth + 1) ctx sub_ob with
             | Ok r -> solve_subs (r :: acc) rest
             | Error err ->
               Head_matched_sub_failed (format_sub_failure ~cand_name err))
        in
        solve_subs [] sub_obligations))

and try_level
  ~(depth : int)
  (ctx : Context.t)
  (ob : Obligation.t)
  (candidates : Candidate.kind list)
  : [ `Found of Resolved.t
    | `No_match of string list
    | `Error of Typecheck_error.t
    ]
  =
  if List.is_empty candidates
  then `No_match []
  else (
    let matches = ref [] in
    let sub_failures = ref [] in
    List.iter candidates ~f:(fun cand ->
      let outcome =
        match
          Unify.atomically (fun () ->
            Error (match_candidate ~depth ctx ob cand))
        with
        | Ok _ -> assert false
        | Error outcome -> outcome
      in
      match outcome with
      | Matched _ -> matches := cand :: !matches
      | Head_mismatch -> ()
      | Head_matched_sub_failed msg -> sub_failures := msg :: !sub_failures);
    let winners =
      match List.rev !matches with
      | _ :: _ :: _ as all ->
        let direct = List.filter all ~f:(matches_obligation_direct ob) in
        if List.is_empty direct then all else direct
      | other -> other
    in
    match winners with
    | [] -> `No_match (List.rev !sub_failures)
    | [ winner ] ->
      (* Commit the unique winning candidate's unifications. *)
      (match match_candidate ~depth ctx ob winner with
       | Matched resolved -> `Found resolved
       | Head_mismatch | Head_matched_sub_failed _ ->
         `No_match (List.rev !sub_failures))
    | _ :: _ :: _ as winners ->
      `Error
        (Typecheck_error.create
           ~loc:ob.loc
           (Ambiguous_implicit
              { sig_name = display_sig_name ob
              ; target_types = display_targets ob.targets
              ; candidates = List.map winners ~f:Candidate.display_name
              })))

and resolve_at ~(depth : int) (ctx : Context.t) (ob : Obligation.t)
  : (Resolved.t, Typecheck_error.t) Result.t
  =
  if List.exists ob.targets ~f:(fun (_, ty) -> is_error_ty ty)
  then
    Error
      (Typecheck_error.already_reported (Error_sink.Reported.assume Error_type))
  else if depth > max_depth
  then
    Error
      (Typecheck_error.create
         ~loc:ob.loc
         (Implicit_resolution_depth_exceeded
            { sig_name = display_sig_name ob
            ; target_types = display_targets ob.targets
            ; limit = max_depth
            }))
  else (
    let traces = ref [] in
    let add_traces ts = traces := !traces @ ts in
    (* Level 1: enclosing [{X : S}] params and let implicit modules (innermost
       scope first). *)
    let rec try_local_scopes = function
      | [] -> None
      | scope_entries :: outer ->
        let cands =
          List.map scope_entries ~f:(fun l -> Candidate.Local_entry l)
        in
        (match try_level ~depth ctx ob cands with
         | `Found r -> Some (Ok r)
         | `Error err -> Some (Error err)
         | `No_match ts ->
           add_traces ts;
           try_local_scopes outer)
    in
    match try_local_scopes ctx.local_implicits with
    | Some result -> result
    | None ->
      (* Level 2: lexical module implicits (current module -> enclosing ->
         prelude, innermost first). *)
      let sig_name = ob.sig_name in
      let lexical_levels =
        match sig_name with
        | Some _ ->
          Implicit_env.lexical_implicits
            ?sig_name
            ctx.fresh
            ctx.program
            ctx.viewpoint
        | None when not (Set.is_empty ob.named_sigs) ->
          Implicit_env.lexical_implicits ctx.fresh ctx.program ctx.viewpoint
        | None -> []
      in
      let rec try_lexical = function
        | [] -> None
        | entries :: outer ->
          let cands = List.map entries ~f:(fun e -> Candidate.Static_entry e) in
          (match try_level ~depth ctx ob cands with
           | `Found r -> Some (Ok r)
           | `Error err -> Some (Error err)
           | `No_match ts ->
             add_traces ts;
             try_lexical outer)
      in
      (match try_lexical lexical_levels with
       | Some result -> result
       | None ->
         (* Level 3: companion implicits on nominal head types' defining modules
            and the target signature's defining module, deduplicated by
            canonical path. *)
         let companion_cands =
           let seen = Module_path.Hash_set.create () in
           let seen_mods = Module_path.Hash_set.create () in
           let acc = ref [] in
           let add_entry (e : Implicit_entry.t) =
             if Hash_set.strict_add seen e.path
                |> Hash_set.Ok_or_duplicate.is_ok
             then acc := Candidate.Static_entry e :: !acc
           in
           let add_local_entry (lm : Local_module.t) (e : Implicit_entry.t) =
             if Hash_set.strict_add seen e.path
                |> Hash_set.Ok_or_duplicate.is_ok
             then (
               match Local_module.find_submodule lm [ e.name ] with
               | Some sub_lm ->
                 acc
                 := Candidate.Local_entry
                      { name = e.name
                      ; source = Local_struct { name = e.name; lm = sub_lm }
                      ; sig_ = e.sig_
                      ; named_sigs = e.named_sigs
                      ; direct_sigs = e.direct_sigs
                      ; type_params = e.type_params
                      ; implicit_params = e.implicit_params
                      ; loc = e.loc
                      }
                    :: !acc
               | None -> acc := Candidate.Static_entry e :: !acc)
           in
           let search_companion_module mod_path =
             if Hash_set.strict_add seen_mods mod_path
                |> Hash_set.Ok_or_duplicate.is_ok
             then
               if Module_path.is_self mod_path || Module_path.is_local mod_path
               then
                 Option.iter
                   (ctx.find_local_module_by_path mod_path)
                   ~f:(fun lm ->
                     List.iter lm.implicit_modules ~f:(fun e ->
                       match sig_name with
                       | Some cn when not (Implicit_entry.matches_sig e cn) ->
                         ()
                       | _ -> add_local_entry lm e))
               else (
                 let entries =
                   Implicit_env.companion_implicits
                     ?sig_name
                     ctx.fresh
                     ctx.program
                     ~viewpoint:ctx.viewpoint
                     mod_path
                 in
                 List.iter entries ~f:add_entry)
           in
           List.iter ob.targets ~f:(fun (_, goal_ty) ->
             List.iter
               (companion_modules_of_ty goal_ty)
               ~f:search_companion_module);
           let sig_companions =
             match ob.sig_name with
             | Some cn -> [ cn.module_ ]
             | None ->
               Set.to_list ob.named_sigs
               |> List.map ~f:(fun (cn : Canonical_name.t) -> cn.module_)
           in
           List.iter sig_companions ~f:search_companion_module;
           List.rev !acc
         in
         (match try_level ~depth ctx ob companion_cands with
          | `Found r -> Ok r
          | `Error err -> Error err
          | `No_match ts ->
            add_traces ts;
            (* Level 4: compiler-synthesised [Free]/[Copy] fallback hook. *)
            (match
               ctx.fallback
                 ~depth
                 ~resolve:(fun ~depth sub_ob -> resolve_at ~depth ctx sub_ob)
                 ctx.fresh
                 ctx.program
                 ~viewpoint:ctx.viewpoint
                 ob
             with
             | `Synthesized synth -> Ok (Resolved.Synthesized synth)
             | `Refused msg ->
               add_traces [ msg ];
               Error
                 (Typecheck_error.create
                    ~loc:ob.loc
                    (No_implicit_found
                       { sig_name = display_sig_name ob
                       ; target_types = display_targets ob.targets
                       ; unconstrained_var = false
                       ; trace =
                           List.stable_dedup !traces ~compare:String.compare
                       }))
             | `Not_applicable ->
               let unconstrained_var =
                 (not (List.is_empty ob.targets))
                 && List.for_all ob.targets ~f:(fun (_, g) ->
                   is_bare_unbound_var g)
                 && List.is_empty !traces
               in
               Error
                 (Typecheck_error.create
                    ~loc:ob.loc
                    (No_implicit_found
                       { sig_name = display_sig_name ob
                       ; target_types = display_targets ob.targets
                       ; unconstrained_var
                       ; trace =
                           List.stable_dedup !traces ~compare:String.compare
                       }))))))
;;

let resolve ?(depth = 0) ctx ob = resolve_at ~depth ctx ob

let resolve_explicit_implicit_entry
  ?(depth = 0)
  (ctx : Context.t)
  ~(entry : Implicit_entry.t)
  (ob : Obligation.t)
  : (Resolved.t, Typecheck_error.t) Result.t
  =
  let cand = Candidate.Static_entry entry in
  match match_candidate ~depth ctx ob cand with
  | Matched resolved -> Ok resolved
  | Head_matched_sub_failed msg ->
    Error
      (Typecheck_error.create
         ~loc:ob.loc
         (No_implicit_found
            { sig_name = display_sig_name ob
            ; target_types = display_targets ob.targets
            ; unconstrained_var = false
            ; trace = [ msg ]
            }))
  | Head_mismatch ->
    let arg_name = Module_path.to_string_hum ~kind:`Module entry.path in
    Error
      (Typecheck_error.create
         ~loc:ob.loc
         (Implicit_arg_mismatch
            { param = ob.param_name
            ; arg = arg_name
            ; reason =
                sprintf
                  "does not match `%s` for %s"
                  (display_sig_name ob)
                  (display_targets ob.targets)
            }))
;;
