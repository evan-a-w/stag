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
  | Var Anonymous -> error (Mode_variable_in_declaration Anonymous)
  | Var (Named name) ->
    (match
       List.findi params ~f:(fun _ param ->
         String.equal (Type_decl.Param.name param.txt) name)
     with
     | Some (index, { txt = Mode _; _ }) -> Ok (Member_modality.Param index)
     | Some (_, { txt = Ty _ | Row _; _ }) ->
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

let error ~type_name (decl : Type_decl.t) =
  let rec members : Type_decl.Kind.t -> Type_expr.t list = function
    | Record fields -> List.map fields ~f:snd
    | Variant constructors -> List.concat_map constructors ~f:snd
    | Malformed kind -> members kind
    | Alias _ | Abstract | Splice _ -> []
  in
  match duplicate_param ~type_name decl with
  | Some error -> Some error
  | None ->
    List.find_map (members decl.kind) ~f:(fun member ->
      match member.txt with
      | Modality (_, mode) ->
        member_modality ~params:decl.params mode |> Result.error
      | _ -> None)
;;
