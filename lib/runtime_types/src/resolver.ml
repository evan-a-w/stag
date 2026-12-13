open! Import

type t = Signature.Type_decl.t Canonical_name.Map.t

let empty = Canonical_name.Map.empty

let add_decl t ~name ~decl =
  match Map.find t name with
  | Some _ -> t
  | None -> Map.set t ~key:name ~data:decl
;;

let rec add_items declarations ~module_ items =
  List.fold
    items
    ~init:declarations
    ~f:(fun declarations (item : Signature.Item.t) ->
      match item with
      | Value _
      | Exception _
      | Module_alias _
      | Module_type _
      | Module_functor _
      | Functor _
      | Implicit_module _ -> declarations
      | Type declaration ->
        add_decl
          declarations
          ~name:(Canonical_name.create module_ declaration.name)
          ~decl:declaration
      | Module { name; items } ->
        add_items
          declarations
          ~module_:(Module_path.child module_ (Name name))
          items)
;;

let add t ~module_ signature = add_items t ~module_ signature

let of_signatures signatures =
  List.fold signatures ~init:empty ~f:(fun t (module_, signature) ->
    add t ~module_ signature)
;;

let find t name = Map.find t name
