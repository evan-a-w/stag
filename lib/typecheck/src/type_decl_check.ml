open! Import
open Syntax

let member_modality
  ~(params : Type_decl.Param.t Located.t list)
  (mode : Mode_expr.t)
  =
  let error kind = Error (Typecheck_error.create ~loc:mode.loc kind) in
  match mode.txt with
  | Atoms atoms ->
    (match Mode_atoms.modality_error atoms with
     | Some kind -> error kind
     | None ->
       Mode_atoms.declared ~default:Mode.Const.max atoms ~loc:mode.loc
       |> Result.map ~f:Member_modality.of_atoms)
  | Var_at _ ->
    error
      (Invalid_mode
         "a modality is a mode parameter or modes, not a locality with a mode \
          parameter")
  | Meet_vars _ ->
    error (Invalid_mode "a modality of a declaration is not a `meet(...)`")
  | Exclave _ | Bounded _ -> error (Invalid_mode Mode_expr.inline_not_here)
  | Var_bounded _ ->
    error (Invalid_mode "a modality of a declaration cannot have inline bounds")
  | Var Anonymous -> error (Mode_variable_in_declaration Anonymous)
  | Var (Named name) ->
    (match
       List.findi params ~f:(fun _ param ->
         String.equal (Type_decl.Param.name param.txt) name)
     with
     | Some (index, { txt = Mode _; _ }) -> Ok (Member_modality.Param index)
     | Some (_, { txt = Ty _ | Unsized_ty _ | Row _; _ }) ->
       error (Type_variable_kind_mismatch name)
     | None -> error (Mode_variable_in_declaration (Named name)))
;;

let duplicate_param ~type_name (decl : Type_decl.t) =
  List.fold_until
    decl.params
    ~init:String.Set.empty
    ~f:(fun seen { txt = param; loc } ->
      let param = Type_decl.Param.name param in
      if Set.mem seen param
      then
        Stop
          (Some
             (Typecheck_error.create
                ~loc
                (Duplicate_type_parameter { type_name; param })))
      else Continue (Set.add seen param))
    ~finish:(fun _ -> None)
;;

let unsized_param ~type_name (decl : Type_decl.t) =
  List.find_map decl.params ~f:(fun { txt = param; loc } ->
    match param with
    | Unsized_ty param ->
      Some
        (Typecheck_error.create
           ~loc
           (Unsized_type_parameter { type_name; param }))
    | Ty _ | Row _ | Mode _ -> None)
;;

let param_error ~type_name decl =
  Option.first_some
    (duplicate_param ~type_name decl)
    (unsized_param ~type_name decl)
;;

let abstract_unsized ~type_name (decl : Type_decl.t) =
  let rec is_abstract_unsized : Type_decl.Kind.t -> bool = function
    | Abstract_unsized -> true
    | Malformed k -> is_abstract_unsized k
    | Variant _ | Record _ | Alias _ | Abstract | Splice _ -> false
  in
  if is_abstract_unsized decl.kind
  then
    Some
      (Typecheck_error.create
         ~loc:decl.name.loc
         (Abstract_unsized_in_struct type_name))
  else None
;;

let error ?(allow_unsized = false) ~type_name (decl : Type_decl.t) =
  let rec members : Type_decl.Kind.t -> Type_expr.t list = function
    | Record fields -> List.map fields ~f:snd
    | Variant constructors -> List.concat_map constructors ~f:snd
    | Malformed kind -> members kind
    | Alias _ | Abstract | Abstract_unsized | Splice _ -> []
  in
  let rec body_exprs : Type_decl.Kind.t -> Type_expr.t list = function
    | Alias ty -> [ ty ]
    | Record fields -> List.map fields ~f:snd
    | Variant constructors -> List.concat_map constructors ~f:snd
    | Malformed kind -> body_exprs kind
    | Abstract | Abstract_unsized | Splice _ -> []
  in
  let param_kinds =
    List.fold
      decl.params
      ~init:String.Map.empty
      ~f:(fun acc { txt = param; _ } ->
        match param with
        | Ty name | Unsized_ty name -> Map.set acc ~key:name ~data:`Ty
        | Row name -> Map.set acc ~key:name ~data:`Row
        | Mode name -> Map.set acc ~key:name ~data:`Mode)
  in
  let check_mode_var ~loc (name : Mode_expr.Var_name.t) =
    match name with
    | Anonymous ->
      Some
        (Typecheck_error.create ~loc (Mode_variable_in_declaration Anonymous))
    | Named name ->
      (match Map.find param_kinds name with
       | Some `Mode -> None
       | Some (`Ty | `Row) ->
         Some (Typecheck_error.create ~loc (Type_variable_kind_mismatch name))
       | None ->
         Some
           (Typecheck_error.create
              ~loc
              (Mode_variable_in_declaration (Named name))))
  in
  let rec check_mode ({ txt; loc } : Mode_expr.t) =
    match txt with
    | Atoms _ -> None
    | Var name | Var_at (_, name) -> check_mode_var ~loc name
    | Var_bounded _ ->
      Some
        (Typecheck_error.create
           ~loc
           (Invalid_mode "a type declaration's mode cannot have inline bounds"))
    | Meet_vars (a, b) ->
      Option.first_some (check_mode_var ~loc a) (check_mode_var ~loc b)
    | Exclave inner -> check_mode inner
    | Bounded (base, _) -> Option.bind base ~f:check_mode
  in
  let check_ty_var ~allow_mode ~loc name =
    match Map.find param_kinds name with
    | Some `Ty -> None
    | Some `Mode when allow_mode -> None
    | Some (`Row | `Mode) ->
      Some (Typecheck_error.create ~loc (Type_variable_kind_mismatch name))
    | None -> Some (Typecheck_error.create ~loc (Unbound_type_variable name))
  in
  let check_row_var ({ txt = name; loc } : Name.t) =
    match Map.find param_kinds name with
    | Some `Row -> None
    | Some (`Ty | `Mode) ->
      Some (Typecheck_error.create ~loc (Type_variable_kind_mismatch name))
    | None -> Some (Typecheck_error.create ~loc (Unbound_type_variable name))
  in
  let check_presence_var ({ txt = name; loc } : Name.t) =
    match Map.find param_kinds name with
    | Some (`Ty | `Row | `Mode) ->
      Some (Typecheck_error.create ~loc (Type_variable_kind_mismatch name))
    | None -> Some (Typecheck_error.create ~loc (Unbound_type_variable name))
  in
  let rec check_term (term : Mode_expr.Term.t) =
    match term with
    | Mode mode | Axis (_, mode) -> check_mode mode
    | Axis_join (_, modes) -> List.find_map modes ~f:check_mode
    | Meet (t, _) | Release t | Static_if_const t | Const_if_static t ->
      check_term t
    | Meet_terms (a, b) -> Option.first_some (check_term a) (check_term b)
  in
  let check_locks locks =
    List.find_map locks ~f:(fun (lock : Type_expr.Bound.Lock.t Located.t) ->
      match lock.txt with
      | Closure (Some mode) -> check_mode mode
      | Closure None | Region | Exclave -> None)
  in
  let rec check_ty (ty : Type_expr.t) =
    match ty.txt with
    | Var name -> check_ty_var ~allow_mode:false ~loc:ty.loc name
    | Wildcard ->
      Some (Typecheck_error.create ~loc:ty.loc Type_wildcard_outside_annotation)
    | Con (_, args) -> List.find_map args ~f:check_arg
    | Arrow (a, b) -> Option.first_some (check_ty a) (check_ty b)
    | Curried_arrow (a, m, b) ->
      Option.first_some
        (check_ty a)
        (Option.first_some (check_mode m) (check_ty b))
    | Implicit_arrow (_, mty, b) ->
      Option.first_some (check_mty mty) (check_ty b)
    | Tuple tys -> List.find_map tys ~f:check_ty
    | Code { inner; context } ->
      Option.first_some (check_ty inner) (check_row context)
    | Record row | Variant row -> check_row row
    | Mut inner | Immut inner -> check_ty inner
    | Maybe_mut (name, inner) | Maybe_present (name, inner) ->
      Option.first_some (check_presence_var name) (check_ty inner)
    | Splice _ -> None
    | Moded (inner, mode) | Write_mode (inner, mode) ->
      Option.first_some (check_ty inner) (check_mode mode)
    | Modality (inner, mode) ->
      Option.first_some (check_ty inner) (check_mode mode)
    | Recursive (inner, name) ->
      Option.first_some
        (check_ty_var ~allow_mode:false ~loc:name.loc name.txt)
        (check_ty inner)
    | Constrained (inner, constraints) ->
      Option.first_some
        (check_ty inner)
        (List.find_map constraints ~f:(function
          | Mode_expr.Constraint.Submode { lower; upper } ->
            Option.first_some (check_term lower) (check_term upper)
          | Pointer_free (Row name) | Unsized (Row name) ->
            check_row_var (Located.create ~loc:ty.loc name)
          | Row_implicit { row; sig_path = _ } ->
            check_row_var (Located.create ~loc:ty.loc row)
          | Pointer_free (Ty name) | Unsized (Ty name) ->
            check_ty_var ~allow_mode:false ~loc:ty.loc name))
    | Bounded (inner, bounds) ->
      Option.first_some
        (check_ty inner)
        (List.find_map bounds ~f:(fun (bound : Type_expr.Bound.t) ->
           match bound.txt with
           | Row_bound { lower; upper; except = _; locks } ->
             Option.first_some
               (check_row lower)
               (Option.first_some (check_row upper) (check_locks locks))
           | Presence_bound { lower; upper } ->
             Option.first_some
               (check_presence_var lower)
               (check_presence_var upper)
           | Equal { guard; left; right } ->
             Option.first_some
               (Option.bind guard ~f:check_presence_var)
               (Option.first_some (check_ty left) (check_ty right))
           | Assign { guard; name = _; ty; inner; outer; locks } ->
             Option.first_some
               (Option.bind guard ~f:check_presence_var)
               (Option.first_some
                  (check_ty ty)
                  (Option.first_some
                     (check_mode inner)
                     (Option.first_some (check_mode outer) (check_locks locks))))))
    | Package mty -> check_mty mty
    | Coroutine { arg; yield; ret; frame } ->
      Option.first_some
        (check_ty arg)
        (Option.first_some
           (check_ty yield)
           (Option.first_some
              (check_ty ret)
              (Option.bind frame ~f:(function
                | Wildcard _ -> None
                | Type ty -> check_ty ty))))
    | Unboxed_arrow { arg; ret; frame } ->
      Option.first_some
        (check_ty arg)
        (Option.first_some
           (check_ty ret)
           (Option.bind frame ~f:(function
             | Wildcard _ -> None
             | Type ty -> check_ty ty)))
  and check_mty (mty : Syntax.Module_type.t) =
    match mty.txt with
    | Path _ -> None
    | Sig items ->
      List.find_map items ~f:(fun (item : Syntax.Module_type.Item.t) ->
        match item.txt with
        | Val { name = _; mut_ = _; ty } -> check_ty ty
        | Exception (_, tys) -> List.find_map tys ~f:check_ty
        | Module (_, sub) | Module_type (_, sub) | Include sub -> check_mty sub
        | Implicit_module { implicit_params; mty; _ } ->
          Option.first_some
            (List.find_map implicit_params ~f:(fun (_, p) -> check_mty p))
            (check_mty mty)
        | Type _
        | Module_alias _
        | Include_splice _
        | Apply _
        | Include_apply _
        | Default_apply _
        | Apply_rest _ -> None)
    | With (inner, With_type (_, decl)) ->
      let inner_err = check_mty inner in
      Option.first_some inner_err (check_with_type_decl decl)
    | With (inner, With_module _) -> check_mty inner
    | Functor ((_, param_mty), result) ->
      Option.first_some (check_mty param_mty) (check_mty result)
  and check_with_type_decl (with_decl : Syntax.Type_decl.t) =
    (* Only check variables not bound by [with_decl]'s own parameters. *)
    if List.is_empty with_decl.params
    then (
      match with_decl.kind with
      | Alias ty -> check_ty ty
      | _ -> None)
    else None
  and check_arg (arg : Type_expr.arg) =
    match arg with
    | Ty { txt = Var name; loc } -> check_ty_var ~allow_mode:true ~loc name
    | Ty ty -> check_ty ty
    | Row row -> check_row row
    | Mode mode -> check_mode mode
  and check_row (row : Type_expr.row) =
    match row.txt with
    | Empty -> None
    | Var name -> check_row_var name
    | Extend (_, ty, rest) -> Option.first_some (check_ty ty) (check_row rest)
    | Absent (_, rest) -> check_row rest
  in
  let unsized_err =
    if allow_unsized then None else abstract_unsized ~type_name decl
  in
  match unsized_err with
  | Some _ as err -> err
  | None ->
    (match param_error ~type_name decl with
     | Some error -> Some error
     | None ->
       let modality_error =
         List.find_map (members decl.kind) ~f:(fun member ->
           match member.txt with
           | Modality (_, mode) ->
             member_modality ~params:decl.params mode |> Result.error
           | _ -> None)
       in
       (match modality_error with
        | Some _ as err -> err
        | None -> List.find_map (body_exprs decl.kind) ~f:check_ty))
;;
