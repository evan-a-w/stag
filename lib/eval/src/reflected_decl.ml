open! Import

module Kind = struct
  type t =
    | Variant of (Syntax.Decl_name.t * Syntax.Type_expr.t list) list
    | Record of (Syntax.Decl_name.t * Syntax.Type_expr.t) list
    | Alias of Syntax.Type_expr.t
end

type t =
  { params : Syntax.Type_decl.Param.t Located.t list
  ; kind : Kind.t
  }

let seen_through { params; kind } views =
  let ty = Seen_through.type_expr views in
  let name (decl : Syntax.Decl_name.t) =
    Seen_through.canonical decl.name views ~own:decl.views
  in
  { params
  ; kind =
      (match kind with
       | Variant constructors ->
         Variant
           (List.map constructors ~f:(fun (c, args) ->
              name c, List.map args ~f:ty))
       | Record fields ->
         Record (List.map fields ~f:(fun (f, field_ty) -> name f, ty field_ty))
       | Alias alias -> Alias (ty alias))
  }
;;

module Reflection = struct
  type nonrec t =
    { decl : t option
    ; decl_type : Typed.Record_type.t
    }
end
