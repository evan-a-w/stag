open! Import

(* Follows ALL [Link]s (including transparent alias abbreviations) so that a
   trivial identity alias [type id['a] = 'a] cannot disguise [id[E.t]] as a
   structural constructor wrapping [E.t]. *)
let rec expand_links (ty : Type.ty) =
  match ty with
  | TVar { state = Link target; _ } -> expand_links target
  | _ -> ty
;;

(* Collects manifest [Alias] type members of a compiled signature. *)
let manifest_types (sig_ : Compiled_sig.t) : (string * Type.ty) list =
  match sig_ with
  | Functor _ -> []
  | Sig { items; _ } ->
    List.filter_map items ~f:(function
      | Compiled_sig.Item.Type { decl = { name; kind = Alias rhs; _ }; _ } ->
        Some (name, rhs)
      | _ -> None)
;;

(* Collects target types for an implicit parameter [{Ei : Si}]:
   - [`Abstract] for an abstract type member [type t], whose target type is
     [TCon (Ei.t, [])].
   - [`Manifest] for a manifest type member [type t = rhs] (e.g.
     [{S : Show with type t = E.t}]), whose target type is [rhs]. *)
let param_target_types (param : Compiled_sig.Param.t)
  : (string * [ `Abstract | `Manifest ] * Type.ty) list
  =
  let param_path = Module_path.self param.self [] in
  match param.sig_ with
  | Functor _ -> []
  | Sig { items; _ } ->
    List.filter_map items ~f:(function
      | Compiled_sig.Item.Type { decl = { name; params = []; kind }; _ } ->
        (match kind with
         | Abstract | Abstract_unsized ->
           Some
             ( name
             , `Abstract
             , Type.TCon (Canonical_name.create param_path name, []) )
         | Alias rhs -> Some (name, `Manifest, rhs)
         | Variant _ | Record _ -> None)
      | _ -> None)
;;

(* Whether [needle] occurs as a structural subterm of [haystack] at depth
   [>= min_depth] (ignoring transparent alias [Link]s). *)
let is_subterm ~min_depth ~(needle : Type.ty) ~(haystack : Type.ty) : bool =
  let needle = expand_links needle in
  let seen_links = Int.Hash_set.create () in
  let seen_nodes = Int.Hash_set.create () in
  let rec walk ~depth (ty : Type.ty) : bool =
    match ty with
    | TVar { id; state = Link target; _ } ->
      if Hash_set.mem seen_links id
      then false
      else (
        Hash_set.add seen_links id;
        walk ~depth target)
    | _ ->
      if depth >= min_depth && Type.same_ty needle ty
      then true
      else (
        match ty with
        | TCon (_, args) ->
          List.exists args ~f:(function
            | Type.ATy a -> walk ~depth:(depth + 1) a
            | ARow r -> walk_row ~depth:(depth + 1) r
            | AMode _ -> false)
        | TArrow (a, b, _) ->
          walk ~depth:(depth + 1) a || walk ~depth:(depth + 1) b
        | TTuple tys -> List.exists tys ~f:(walk ~depth:(depth + 1))
        | TCode { inner; context; mode = _ } ->
          walk ~depth:(depth + 1) inner || walk_row ~depth:(depth + 1) context
        | TRecord { id; row } | TVariant { id; row } ->
          if Hash_set.mem seen_nodes id
          then false
          else (
            Hash_set.add seen_nodes id;
            walk_row ~depth:(depth + 1) row)
        | TCoroutine { arg; yield; ret; frame; modes = _ } ->
          List.exists [ arg; yield; ret; frame ] ~f:(walk ~depth:(depth + 1))
        | TFrame { id = _; args } ->
          List.exists args ~f:(walk ~depth:(depth + 1))
        | TPackage _ | TImplicit _ | TVar _ -> false)
  and walk_row ~depth (row : Type.row) : bool =
    match row with
    | REmpty | RVar { state = Unbound _ | Generic; _ } -> false
    | RVar { id; state = Link target; _ } ->
      if Hash_set.mem seen_links id
      then false
      else (
        Hash_set.add seen_links id;
        walk_row ~depth target)
    | RExtend (_, presence, _, _, entry_ty, rest) ->
      (match Type.canonical_presence presence with
       | Absent -> walk_row ~depth rest
       | Present | PVar _ -> walk ~depth entry_ty || walk_row ~depth rest)
  in
  walk ~depth:0 haystack
;;

let is_strict_subterm ~needle ~haystack =
  is_subterm ~min_depth:1 ~needle ~haystack
;;

(* Whether [ty] mentions a type/row variable or a type member of any implicit
   parameter in [param_selfs] (so it actually threads a type from the goal
   rather than being a closed ground constant like [never] or [int]). *)
let mentions_param_or_var ~(param_selfs : Int.Set.t) (ty : Type.ty) : bool =
  let seen = Int.Hash_set.create () in
  let rec walk ty =
    match expand_links ty with
    | TVar _ -> true
    | TCon (name, args) ->
      (match name.module_.root with
       | Self id when Set.mem param_selfs id -> true
       | _ ->
         List.exists args ~f:(function
           | Type.ATy a -> walk a
           | ARow r -> walk_row r
           | AMode _ -> false))
    | TArrow (a, b, _) -> walk a || walk b
    | TTuple tys -> List.exists tys ~f:walk
    | TCode { inner; context; mode = _ } -> walk inner || walk_row context
    | TRecord { id; row } | TVariant { id; row } ->
      if Hash_set.mem seen id
      then false
      else (
        Hash_set.add seen id;
        walk_row row)
    | TCoroutine { arg; yield; ret; frame; modes = _ } ->
      List.exists [ arg; yield; ret; frame ] ~f:walk
    | TFrame { id = _; args } -> List.exists args ~f:walk
    | TPackage _ | TImplicit _ -> false
  and walk_row row =
    match Type.canonical_row row with
    | REmpty -> false
    | RVar _ -> true
    | RExtend (_, presence, _, _, entry_ty, rest) ->
      (match Type.canonical_presence presence with
       | Absent -> walk_row rest
       | Present | PVar _ -> walk entry_ty || walk_row rest)
  in
  walk ty
;;

let check ~name ~loc ~implicit_params ~result_sig =
  if List.is_empty implicit_params
  then Ok ()
  else if Compiled_sig.is_dropped result_sig
          || Option.is_some (Compiled_sig.witness result_sig)
  then Ok ()
  else (
    let result_types = manifest_types result_sig in
    let result_sigs = Compiled_sig.named_sigs result_sig in
    let param_selfs =
      List.map implicit_params ~f:(fun (p : Compiled_sig.Param.t) -> p.self)
      |> Int.Set.of_list
    in
    List.fold_result
      implicit_params
      ~init:()
      ~f:(fun () (param : Compiled_sig.Param.t) ->
        if Compiled_sig.is_dropped param.sig_
           || Option.is_some (Compiled_sig.witness param.sig_)
        then Ok ()
        else (
          let targets = param_target_types param in
          match result_types, targets with
          | [], _ ->
            Error
              (Typecheck_error.create
                 ~loc
                 (Implicit_non_decreasing
                    { name
                    ; param = param.name
                    ; reason =
                        "the result signature has no manifest type member \
                         (e.g. `with type t = ...`)"
                    }))
          | _, [] ->
            Error
              (Typecheck_error.create
                 ~loc:param.loc
                 (Implicit_non_decreasing
                    { name
                    ; param = param.name
                    ; reason =
                        "the implicit parameter signature has no target type \
                         member"
                    }))
          | _, _ ->
            let param_sigs = Compiled_sig.named_sigs param.sig_ in
            let sig_overlaps =
              Set.is_empty param_sigs
              || Set.is_empty result_sigs
              || not (Set.is_empty (Set.inter param_sigs result_sigs))
            in
            let witness_matches ~min_depth (tname, _kind, needle) =
              let matches_result haystack =
                is_subterm ~min_depth ~needle ~haystack
              in
              (min_depth > 0 || mentions_param_or_var ~param_selfs needle)
              &&
              match List.Assoc.find result_types tname ~equal:String.equal with
              | Some haystack -> matches_result haystack
              | None ->
                List.exists result_types ~f:(fun (_, haystack) ->
                  matches_result haystack)
            in
            let reason =
              if sig_overlaps
              then (
                (* For overlapping signatures, every shared manifest type member
                   must be bounded by (a non-strict subterm of) the result's
                   same-named member (unconstrained abstract members such as
                   [A.ret] in [Fuse_co] remain free), and at least one member
                   must strictly decrease. *)
                let has_strict_decrease =
                  List.exists targets ~f:(witness_matches ~min_depth:1)
                in
                let shared_non_expanding =
                  List.for_all targets ~f:(fun (tname, kind, needle) ->
                    match
                      ( kind
                      , List.Assoc.find result_types tname ~equal:String.equal )
                    with
                    | `Abstract, _ | _, None -> true
                    | `Manifest, Some haystack ->
                      is_subterm ~min_depth:0 ~needle ~haystack)
                in
                if not has_strict_decrease
                then
                  Some
                    "its target type is not a strict structural subterm of the \
                     result signature's target type"
                else if not shared_non_expanding
                then
                  Some
                    "a constrained type member is not a structural subterm of \
                     the result signature's corresponding type member"
                else None)
              else (
                let no_expansion =
                  List.for_all targets ~f:(fun (tname, _kind, needle) ->
                    match
                      List.Assoc.find result_types tname ~equal:String.equal
                    with
                    | Some haystack ->
                      not (is_strict_subterm ~needle:haystack ~haystack:needle)
                    | None -> true)
                in
                let has_threaded_witness =
                  List.exists targets ~f:(witness_matches ~min_depth:0)
                in
                if not no_expansion
                then
                  Some
                    "its target type strictly expands the result signature's \
                     target type"
                else if not has_threaded_witness
                then
                  Some
                    "the cross-signature adapter does not thread any parameter \
                     or variable type from the result signature"
                else None)
            in
            (match reason with
             | None -> Ok ()
             | Some reason ->
               Error
                 (Typecheck_error.create
                    ~loc:param.loc
                    (Implicit_non_decreasing
                       { name; param = param.name; reason }))))))
;;
