open! Import

let enclosing_seals (root : Module_scope.t) (path : Module_path.t)
  : Module_path.t list
  =
  match path.root with
  | Prelude | Self _ -> []
  | Program ->
    let rec walk rev_prefix acc = function
      | [] -> List.rev acc
      | seg :: rest ->
        let rev_prefix = seg :: rev_prefix in
        let prefix = Module_path.program (List.rev rev_prefix) in
        let acc =
          match Module_scope.at_path root prefix with
          | Some m when Option.is_some (Module_scope.sealed_items m) ->
            prefix :: acc
          | Some _ | None -> acc
        in
        walk rev_prefix acc rest
    in
    walk [] [] path.segments
;;

let normalize_for_viewpoint
  fresh
  type_env
  ~(viewpoint : Module_scope.t)
  (ty : Type.ty)
  =
  let can_expand name =
    Option.is_none (Builtin_type.find_kind name)
    && Module_scope.Type_visibility.equal
         (Module_scope.type_visibility viewpoint name)
         Transparent
  in
  Type.rewrite_cons
    ty
    ~id:(fun () -> Fresh.id fresh)
    ~needs_rewrite:can_expand
    ~rewrite_con:(fun ~expanding name args' ->
      if (not (can_expand name)) || Set.mem expanding name
      then `Unchanged
      else (
        let expanded = Type_env.con type_env ~viewpoint name args' in
        match expanded with
        | TCon (name', _) when Canonical_name.equal name' name -> `Unchanged
        | _ -> `Expand (name, expanded)))
;;

let normalize_sealed_ty fresh type_env (root : Module_scope.t) ~caller_vp ty =
  let caller_mod =
    Option.bind caller_vp ~f:(Module_scope.at_path root)
    |> Option.value ~default:root
  in
  normalize_for_viewpoint fresh type_env ~viewpoint:caller_mod ty
;;

let opens_type fresh type_env (root : Module_scope.t) ~code_vp ~caller_vp ty =
  match Module_scope.at_path root code_vp with
  | None -> false
  | Some code_mod ->
    let caller_mod =
      Option.bind caller_vp ~f:(Module_scope.at_path root)
      |> Option.value ~default:root
    in
    let normalized =
      normalize_for_viewpoint fresh type_env ~viewpoint:caller_mod ty
    in
    let opened_at_caller =
      Type_env.open_type_for_viewpoint
        fresh
        type_env
        ~viewpoint:caller_mod
        normalized
    in
    let opened_at_code =
      Type_env.open_type_for_viewpoint
        fresh
        type_env
        ~viewpoint:code_mod
        opened_at_caller
    in
    not (phys_equal opened_at_code opened_at_caller)
;;

let create fresh type_env root : Viewpoint_seal.t =
  { enclosing_seals = enclosing_seals root
  ; normalize_sealed_ty = normalize_sealed_ty fresh type_env root
  ; opens_type = opens_type fresh type_env root
  }
;;
