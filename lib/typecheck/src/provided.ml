open! Import

type t =
  { provider : Typed.Provider.t
  ; binding : (Typed.Ident.t * Typed.Expr.t) option
  }

let of_provider provider = { provider; binding = None }

let bind_around provided (splice : Typed.Expr.t) =
  List.fold
    (List.filter_map provided ~f:(fun t -> t.binding))
    ~init:splice
    ~f:(fun (in_ : Typed.Expr.t) (ident, (body : Typed.Expr.t)) ->
      { in_ with
        desc =
          Let
            { ident
            ; args = []
            ; annots = []
            ; result_annot = None
            ; mode = None
            ; generalized = false
            ; yielding = false
            ; body
            ; in_
            }
      ; made = Typed.Expr.Made.none
      })
;;
