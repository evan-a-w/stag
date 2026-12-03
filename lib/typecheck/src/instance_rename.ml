open! Import
open Syntax

let visitor ~rename =
  { (Traverse.Visitor.default ~enter:(fun () _ -> ()) ~into_expansions:true) with
    decl_path =
      (fun () _ (path : Decl_path.t Located.t) ->
        match path.txt with
        | Resolved name -> { path with txt = Resolved (rename name) }
        | Path _ | Root _ -> path)
  }
;;

let toplevels toplevels ~rename =
  List.map toplevels ~f:(Traverse.toplevel (visitor ~rename) ())
;;

let type_expr ty ~rename = Traverse.type_expr (visitor ~rename) () ty
let expr e ~rename = Traverse.expr (visitor ~rename) () e

let annot (annot : Annot.t) ~rename =
  { annot with ty = Option.map annot.ty ~f:(type_expr ~rename) }
;;

let ident (ident : Typed.Ident.t) ~rename =
  { ident with name = rename ident.name }
;;

let binder (binder : Typed.Binder.t) ~rename : Typed.Binder.t =
  match binder with
  | Local _ -> binder
  | Toplevel id -> Toplevel (ident id ~rename)
;;

let var_ref (var_ref : Typed.Var_ref.t) ~rename : Typed.Var_ref.t =
  match var_ref with
  | Bound b -> Bound (binder b ~rename)
  | Persistent b -> Persistent (binder b ~rename)
  | Free _ | Prim _ | Intrinsic _ -> var_ref
;;

let constructor (ref : Typed.Constructor_ref.t) ~rename =
  { ref with
    type_name = rename ref.type_name
  ; name =
      (if Typed.Constructor_ref.is_exception ref
       then rename ref.name
       else ref.name)
  }
;;

let record (record : Typed.Record_type.t) ~rename =
  { record with name = rename record.name }
;;

let field (field : Typed.Field_ref.t) ~rename =
  { field with record = record field.record ~rename }
;;

let rec pattern (p : Typed.Pattern.t) ~rename : Typed.Pattern.t =
  let pattern = pattern ~rename in
  let desc : _ Typed.Pattern.Desc.t =
    match p.desc with
    | (Any | Var _ | Lit _) as desc -> desc
    | Tuple ps -> Tuple (List.map ps ~f:pattern)
    | Array { items; open_ } ->
      Array { items = List.map items ~f:pattern; open_ }
    | Deref p -> Deref (pattern p)
    | Construct (c, ps) ->
      Construct (constructor c ~rename, List.map ps ~f:pattern)
    | Record fields ->
      Record (List.map fields ~f:(fun (f, p) -> field f ~rename, pattern p))
    | Poly_variant (tag, p) -> Poly_variant (tag, Option.map p ~f:pattern)
    | Poly_record { fields; rest } ->
      Poly_record
        { fields = List.map fields ~f:(fun (l, p) -> l, pattern p); rest }
    | Or (a, b) -> Or (pattern a, pattern b)
    | Error ps -> Error (List.map ps ~f:pattern)
  in
  { p with desc }
;;

let rec typed (e : Typed.Expr.t) ~rename : Typed.Expr.t =
  let e = Typed.Expr.map_children e ~f:(fun _ child -> typed child ~rename) in
  let annots = List.map ~f:(fun (id, a) -> id, annot a ~rename) in
  let cases = List.map ~f:(fun (p, body) -> pattern p ~rename, body) in
  let desc : _ Typed.Expr.Desc.t =
    match e.desc with
    | Var v -> Var (var_ref v ~rename)
    | Assign (v, value) -> Assign (var_ref v ~rename, value)
    | Let l ->
      Let
        { l with
          annots = annots l.annots
        ; result_annot = Option.map l.result_annot ~f:(type_expr ~rename)
        }
    | Let_mut l ->
      Let_mut { l with annot = Option.map l.annot ~f:(type_expr ~rename) }
    | Fun f -> Fun { f with annots = annots f.annots }
    | Annotated (inner, a) -> Annotated (inner, annot a ~rename)
    | Splice { code; subs = Implicit binders } ->
      Splice { code; subs = Implicit (Map.map binders ~f:(binder ~rename)) }
    | Construct (c, args) -> Construct (constructor c ~rename, args)
    | Record { record = r; fields } ->
      Record
        { record = record r ~rename
        ; fields = List.map fields ~f:(fun (f, v) -> field f ~rename, v)
        }
    | Field (inner, f) -> Field (inner, field f ~rename)
    | Record_update { record = r; expr; fields } ->
      Record_update
        { record = record r ~rename
        ; expr
        ; fields = List.map fields ~f:(fun (f, v) -> field f ~rename, v)
        }
    | Match { scrutinee; cases = c; exception_cases } ->
      Match
        { scrutinee; cases = cases c; exception_cases = cases exception_cases }
    | Type ty -> Type (type_expr ty ~rename)
    | desc -> desc
  in
  { e with desc }
;;
