open! Import

type t =
  { mut_ : bool
  ; ty : Syntax.Type_expr.t
  ; modality : Value_modality.t
  ; modality_loc : Loc.t
  }

let modality ({ txt; loc } : Syntax.Mode_expr.t) =
  let invalid why = Error (Typecheck_error.create ~loc (Invalid_mode why)) in
  match txt with
  | Atoms atoms ->
    let%map.Result const =
      Mode_atoms.declared ~default:Arrow_modes.default_const atoms ~loc
    in
    { Value_modality.stage = const.stage
    ; provenance = const.provenance
    ; access = const.access
    }
  | Var _ | Var_bounded _ | Var_at _ | Meet_vars _ ->
    invalid "a signature item's modality can't be a variable"
  | Exclave _ | Bounded _ -> invalid Syntax.Mode_expr.inline_not_here
;;

let create ~mut_ (ty : Syntax.Type_expr.t) =
  match ty.txt with
  | Modality (ty, mode) ->
    let%map.Result modality = modality mode in
    { mut_; ty; modality; modality_loc = mode.loc }
  | _ ->
    Ok { mut_; ty; modality = Value_modality.default; modality_loc = ty.loc }
;;
