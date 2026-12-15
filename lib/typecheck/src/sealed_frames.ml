open! Import

module Witness = struct
  type t =
    { params : (Type.ty, Nothing.t) Type.Var.t list
    ; definition : Type.ty
    }

  let instantiate { params; definition } fresh args =
    let by_id =
      List.zip_exn params args
      |> List.map ~f:(fun ((param : (Type.ty, Nothing.t) Type.Var.t), arg) ->
        param.id, arg)
      |> Int.Map.of_alist_exn
    in
    Type.map_ty
      { ty =
          (fun var ->
            Map.find by_id var.id |> Option.value ~default:(Type.TVar var))
      ; row = (fun var -> RVar var)
      ; presence = (fun var -> PVar var)
      ; keeps = (fun var -> not (Map.mem by_id var.id))
      ; id = (fun () -> Fresh.id fresh)
      ; mode = Fn.id
      }
      definition
  ;;

  let sexp_of_t { params; definition } =
    [%sexp
      { params = (List.map params ~f:(fun var -> Type.TVar var) : Type.ty list)
      ; definition : Type.ty
      }]
  ;;
end

type t = Witness.t Frame_id.Table.t

let create () = Frame_id.Table.create ()

let record t id witness =
  match Hashtbl.add t ~key:id ~data:witness with
  | `Ok | `Duplicate -> ()
;;

let find t id = Hashtbl.find t id

let expand t fresh id args =
  let%map.Option witness = find t id in
  Witness.instantiate witness fresh args
;;

let resolve t fresh ty =
  let rec go ~seen (ty : Type.ty) =
    match Type.canonical_ty ty with
    | TFrame { id = Sealed _ as id; args } as frame ->
      if List.mem seen id ~equal:Frame_id.equal
      then frame
      else (
        match expand t fresh id args with
        | Some ty -> go ~seen:(id :: seen) ty
        | None -> frame)
    | ty -> ty
  in
  go ~seen:[] ty
;;
