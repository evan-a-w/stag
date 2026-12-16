open! Import

type t =
  { params : (Type.ty, Nothing.t) Type.Var.t list
  ; definition : Type.ty
  }

let instantiate { params; definition } ~id args =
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
    ; id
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
