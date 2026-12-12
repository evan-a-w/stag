open! Import
open Syntax

let rec map_type_paths (ty : Type_expr.t) ~f : Type_expr.t =
  let go ty = map_type_paths ty ~f in
  let row row = map_row_paths row ~f in
  { ty with
    txt =
      (match ty.txt with
       | (Var _ | Splice _) as desc -> desc
       | Con (path, args) ->
         Con
           ( f path
           , List.map args ~f:(fun (arg : Type_expr.arg) : Type_expr.arg ->
               match arg with
               | Ty { txt = Con ({ txt = Path names; _ }, []); _ }
                 when match names with
                      | [ Name name ] ->
                        Option.is_some (Mode_expr.Atom.of_string name)
                      | _ -> false ->
                 (* A mode argument, read as one by the parameter's kind. *)
                 arg
               | Ty ty -> Ty (go ty)
               | Row r -> Row (row r)
               | Mode _ -> arg) )
       | Arrow (a, b) -> Arrow (go a, go b)
       | Curried_arrow (a, m, b) -> Curried_arrow (go a, m, go b)
       | Tuple tys -> Tuple (List.map tys ~f:go)
       | Code { inner; context } ->
         Code { inner = go inner; context = row context }
       | Record r -> Record (row r)
       | Variant r -> Variant (row r)
       | Mut ty -> Mut (go ty)
       | Immut ty -> Immut (go ty)
       | Maybe_mut (p, ty) -> Maybe_mut (p, go ty)
       | Maybe_present (p, ty) -> Maybe_present (p, go ty)
       | Moded (ty, m) -> Moded (go ty, m)
       | Write_mode (ty, m) -> Write_mode (go ty, m)
       | Constrained (ty, c) -> Constrained (go ty, c)
       | Bounded (ty, bounds) ->
         Bounded (go ty, List.map bounds ~f:(map_bound_paths ~f))
       | Recursive (ty, var) -> Recursive (go ty, var)
       | Modality (ty, m) -> Modality (go ty, m)
       | Package mty -> Package (map_mty_paths mty ~f))
  }

and map_mty_paths (mty : Module_type.t) ~f : Module_type.t =
  let go_mty m = map_mty_paths m ~f in
  let go_ty t = map_type_paths t ~f in
  let rec go_kind : Type_decl.Kind.t -> Type_decl.Kind.t = function
    | Variant ctors ->
      Variant (List.map ctors ~f:(fun (n, ts) -> n, List.map ts ~f:go_ty))
    | Record fields -> Record (List.map fields ~f:(fun (n, t) -> n, go_ty t))
    | Alias t -> Alias (go_ty t)
    | (Abstract | Splice _) as k -> k
    | Malformed k -> Malformed (go_kind k)
  in
  let go_decl (d : Type_decl.t) : Type_decl.t =
    { d with kind = go_kind d.kind }
  in
  { mty with
    txt =
      (match mty.txt with
       | Path _ as desc -> desc
       | Sig items ->
         Sig
           (List.map items ~f:(fun (item : Module_type.Item.t) ->
              { item with
                txt =
                  (match item.txt with
                   | Module_type.Item.Type d ->
                     Module_type.Item.Type (go_decl d)
                   | Val { name; mut_; ty } ->
                     Module_type.Item.Val { name; mut_; ty = go_ty ty }
                   | Exception (n, ts) -> Exception (n, List.map ts ~f:go_ty)
                   | Module (n, m) -> Module (n, go_mty m)
                   | Module_type (n, m) -> Module_type (n, go_mty m)
                   | Include m -> Include (go_mty m)
                   | (Module_alias _ | Default_modality _) as d -> d)
              }))
       | With (inner, With_type (mods, decl)) ->
         With (go_mty inner, With_type (mods, go_decl decl))
       | With (inner, (With_module _ as c)) -> With (go_mty inner, c)
       | Functor ((name, param), res) ->
         Functor ((name, go_mty param), go_mty res))
  }

and map_bound_paths (bound : Type_expr.Bound.t) ~f : Type_expr.Bound.t =
  { bound with
    txt =
      (match bound.txt with
       | Row_bound { lower; upper; except; locks } ->
         Row_bound
           { lower = map_row_paths lower ~f
           ; upper = map_row_paths upper ~f
           ; except
           ; locks
           }
       | Presence_bound _ as desc -> desc
       | Equal { guard; left; right } ->
         Equal
           { guard
           ; left = map_type_paths left ~f
           ; right = map_type_paths right ~f
           }
       | Assign { guard; name; ty; inner; outer; locks } ->
         Assign { guard; name; ty = map_type_paths ty ~f; inner; outer; locks })
  }

and map_row_paths (row : Type_expr.row) ~f : Type_expr.row =
  { row with
    txt =
      (match row.txt with
       | (Empty | Var _) as desc -> desc
       | Extend (name, ty, rest) ->
         Extend (name, map_type_paths ty ~f, map_row_paths rest ~f)
       | Absent (name, rest) -> Absent (name, map_row_paths rest ~f))
  }
;;
