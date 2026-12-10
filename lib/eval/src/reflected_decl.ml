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

let map_paths { params; kind } ~f =
  let map_view (v : Syntax.Decl_name.View.t) : Syntax.Decl_name.View.t =
    { path = f v.path; target = f v.target }
  in
  let map_decl_name ({ name; views } : Syntax.Decl_name.t) : Syntax.Decl_name.t =
    { name = { name with module_ = f name.module_ }
    ; views = List.map views ~f:map_view
    }
  in
  let map_decl_path : Syntax.Decl_path.t -> Syntax.Decl_path.t = function
    | Resolved decl -> Resolved (map_decl_name decl)
    | Resolved_module path -> Resolved_module (f path)
    | (Path _ | Root _) as path -> path
  in
  let visitor =
    { (Traverse.Visitor.default
         ~enter:(fun () (_ : Traverse.Child.t) -> ())
         ~into_expansions:false)
      with
      decl_path =
        (fun () (_ : Traverse.Namespace.t) path ->
          { path with txt = map_decl_path path.txt })
    }
  in
  let ty = Traverse.type_expr visitor () in
  { params
  ; kind =
      (match kind with
       | Variant constructors ->
         Variant
           (List.map constructors ~f:(fun (c, args) ->
              map_decl_name c, List.map args ~f:ty))
       | Record fields ->
         Record
           (List.map fields ~f:(fun (field, field_ty) ->
              map_decl_name field, ty field_ty))
       | Alias alias -> Alias (ty alias))
  }
;;

module Reflection = struct
  type nonrec t =
    { decl : t option
    ; decl_type : Typed.Record_type.t
    }
end
