open! Import

type t =
  { enclosing_seals : Module_path.t -> Module_path.t list
  ; normalize_sealed_ty : caller_vp:Module_path.t option -> Type.ty -> Type.ty
  ; opens_type :
      code_vp:Module_path.t -> caller_vp:Module_path.t option -> Type.ty -> bool
  ; type_has_sealed_view : caller_vp:Module_path.t option -> Type.ty -> bool
  }

let has_crossed_seal t ~code_vp ~caller_vp =
  let seals = t.enclosing_seals code_vp in
  match caller_vp with
  | None -> not (List.is_empty seals)
  | Some caller_vp ->
    List.exists seals ~f:(fun seal ->
      not (Module_path.is_prefix caller_vp ~prefix:seal))
;;

let should_seal t ~code_vp ~caller_vp ~sealed_ty =
  has_crossed_seal t ~code_vp ~caller_vp
  || Option.exists sealed_ty ~f:(t.opens_type ~code_vp ~caller_vp)
;;
