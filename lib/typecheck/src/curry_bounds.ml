open! Import

let relate ~(got : Type.ty) ~(expected : Type.ty) =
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
