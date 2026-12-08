open! Import

module Via = struct
  type t =
    { toplevel : Canonical_name.t
    ; loc : Loc.t
    }
end

type t =
  { awaited : Typed.Toplevel_ident.t
  ; ty : Type.ty
  ; loc : Loc.t
  ; via : Via.t list
  ; reporter : Reporter.t
  ; failed : Error_sink.Reported.t option ref
  ; templates : Error_sink.Reported.t option ref list
  }

let sexp_of_t { awaited; loc; _ } =
  [%sexp (awaited : Typed.Toplevel_ident.t), (loc : Loc.t)]
;;

let create ~awaited ~ty ~loc ~reporter =
  { awaited; ty; loc; via = []; reporter; failed = ref None; templates = [] }
;;

let in_instance t = not (List.is_empty t.via)

let instance t ~toplevel ~ty ~loc ~via ~reporter =
  { t with
    ty
  ; loc
  ; reporter
  ; via = via @ ({ Via.toplevel; loc = t.loc } :: t.via)
  ; failed = ref None
  }
;;

let local_instance t ~ty ~loc ~reporter =
  { t with
    ty
  ; loc
  ; reporter
  ; failed = ref None
  ; templates = t.failed :: t.templates
  }
;;

let fail t reported = t.failed := Some reported
let template_failed t = List.find_map t.templates ~f:( ! )

let error t error =
  let error = Typecheck_error.unification_error ~loc:t.loc error in
  List.fold (List.rev t.via) ~init:error ~f:(fun error { Via.toplevel; loc } ->
    { error with
      kind = Via_quote { toplevel; quote = loc; error = error.kind }
    })
;;
