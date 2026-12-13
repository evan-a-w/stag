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
   - For an abstract type member [type t], its target type is [TCon (Ei.t, [])].
   - For a manifest type member [type t = rhs] (e.g.
     [{S : Show with type t = E.t}]), its target type is [rhs]. *)
let param_target_types (param : Compiled_sig.Param.t) : (string * Type.ty) list =
  let param_path = Module_path.self param.self [] in
  match param.sig_ with
  | Functor _ -> []
  | Sig { items; _ } ->
    List.filter_map items ~f:(function
      | Compiled_sig.Item.Type { decl = { name; params = []; kind }; _ } ->
        (match kind with
         | Abstract | Abstract_unsized ->
           Some (name, Type.TCon (Canonical_name.create param_path name, []))
         | Alias rhs -> Some (name, rhs)
         | Variant _ | Record _ -> None)
      | _ -> None)
;;

(* Whether [needle] occurs as a STRICT structural subterm of [haystack] (i.e. at
   constructor/tuple/arrow/record/variant/code depth >= 1, ignoring transparent
   alias [Link]s). *)
let is_strict_subterm ~(needle : Type.ty) ~(haystack : Type.ty) : bool =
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
      if depth > 0 && Type.same_ty needle ty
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

let check ~name ~loc ~implicit_params ~result_sig =
  if List.is_empty implicit_params
  then Ok ()
  else if Compiled_sig.is_dropped result_sig
          || Option.is_some (Compiled_sig.witness result_sig)
  then Ok ()
  else (
    let result_types = manifest_types result_sig in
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
            let strictly_decreases =
              List.for_all targets ~f:(fun (tname, needle) ->
                (* Prefer the same-named manifest type member if present; also
                   allow any manifest type member of the result signature to
                   contain [needle] strictly (e.g. multi-type signatures). *)
                let matching_result =
                  List.Assoc.find result_types tname ~equal:String.equal
                in
                match matching_result with
                | Some haystack -> is_strict_subterm ~needle ~haystack
                | None ->
                  List.exists result_types ~f:(fun (_, haystack) ->
                    is_strict_subterm ~needle ~haystack))
            in
            if strictly_decreases
            then Ok ()
            else
              Error
                (Typecheck_error.create
                   ~loc:param.loc
                   (Implicit_non_decreasing
                      { name
                      ; param = param.name
                      ; reason =
                          "its target type is not a strict structural subterm \
                           of the result signature's target type"
                      })))))
;;
