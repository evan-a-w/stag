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
       | Modality (ty, m) -> Modality (go ty, m))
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
