open! Import
open Syntax

let ( let* ) x f = Option.bind x ~f
let ( let+ ) x f = Option.map x ~f

let list f gs ws =
  match List.zip gs ws with
  | Unequal_lengths -> None
  | Ok pairs -> Option.all (List.map pairs ~f:(fun (g, w) -> f g w))
;;

let option f g w =
  match g, w with
  | None, None -> Some None
  | Some g, Some w -> Option.map (f g w) ~f:Option.some
  | None, Some _ | Some _, None -> None
;;

let pair f1 f2 (g1, g2) (w1, w2) =
  let* x1 = f1 g1 w1 in
  let+ x2 = f2 g2 w2 in
  x1, x2
;;

let same equal g w = Option.some_if (equal g w) g

let located f (g : _ Located.t) (w : _ Located.t) =
  let+ txt = f g.txt w.txt in
  { Located.txt; loc = w.loc }
;;

let name = located (same String.equal)

let attribute
  ({ name = n; payload } : Attribute.t)
  ({ name = n'; payload = payload' } : Attribute.t)
  =
  let* n = name n n' in
  let+ payload = option (located (same String.equal)) payload payload' in
  { Attribute.name = n; payload }
;;

let decl_path_desc (g : Decl_path.t) (w : Decl_path.t) =
  match g, w with
  | (Resolved _ | Root _), (Path _ | Root _) -> Some g
  | _ -> same Decl_path.equal g w
;;

let decl_path = located decl_path_desc

let rec type_expr g w = located type_desc g w

and type_desc (g : Type_expr.desc) (w : Type_expr.desc) : Type_expr.desc option =
  match g, w with
  | Var a, Var b -> Option.some_if (String.equal a b) g
  | Wildcard, Wildcard -> Some g
  | Con (p, args), Con (p', args') ->
    let* p = decl_path p p' in
    let+ args = list arg args args' in
    Type_expr.Con (p, args)
  | Arrow (a, b), Arrow (a', b') ->
    let* a = type_expr a a' in
    let+ b = type_expr b b' in
    Type_expr.Arrow (a, b)
  | Curried_arrow (a, m, b), Curried_arrow (a', m', b') ->
    let* a = type_expr a a' in
    let* m = mode_expr m m' in
    let+ b = type_expr b b' in
    Type_expr.Curried_arrow (a, m, b)
  | Implicit_arrow (n, s, b), Implicit_arrow (n', s', b') ->
    let* n = name n n' in
    let* s = module_type s s' in
    let+ b = type_expr b b' in
    Type_expr.Implicit_arrow (n, s, b)
  | Tuple ts, Tuple ts' ->
    let+ ts = list type_expr ts ts' in
    Type_expr.Tuple ts
  | Code { inner; context }, Code { inner = inner'; context = context' } ->
    let* inner = type_expr inner inner' in
    let+ context = row context context' in
    Type_expr.Code { inner; context }
  | Record r, Record r' ->
    let+ r = row r r' in
    Type_expr.Record r
  | Variant r, Variant r' ->
    let+ r = row r r' in
    Type_expr.Variant r
  | Mut t, Mut t' ->
    let+ t = type_expr t t' in
    Type_expr.Mut t
  | Immut t, Immut t' ->
    let+ t = type_expr t t' in
    Type_expr.Immut t
  | Maybe_mut (p, t), Maybe_mut (p', t') ->
    let* p = name p p' in
    let+ t = type_expr t t' in
    Type_expr.Maybe_mut (p, t)
  | Maybe_present (p, t), Maybe_present (p', t') ->
    let* p = name p p' in
    let+ t = type_expr t t' in
    Type_expr.Maybe_present (p, t)
  | Recursive (t, var), Recursive (t', var') ->
    let* t = type_expr t t' in
    let+ var = name var var' in
    Type_expr.Recursive (t, var)
  | Bounded (t, bs), Bounded (t', bs') ->
    let* t = type_expr t t' in
    let+ bs = list bound bs bs' in
    Type_expr.Bounded (t, bs)
  | Splice e, Splice e' ->
    let+ e = expr e e' in
    Type_expr.Splice e
  | Moded (t, m), Moded (t', m') ->
    let* t = type_expr t t' in
    let+ m = mode_expr m m' in
    Type_expr.Moded (t, m)
  | Constrained (t, cs), Constrained (t', cs') ->
    let* t = type_expr t t' in
    let+ cs = list mode_constraint cs cs' in
    Type_expr.Constrained (t, cs)
  | Modality (t, m), Modality (t', m') ->
    let* t = type_expr t t' in
    let+ m = mode_expr m m' in
    Type_expr.Modality (t, m)
  | Write_mode (t, m), Write_mode (t', m') ->
    let* t = type_expr t t' in
    let+ m = mode_expr m m' in
    Type_expr.Write_mode (t, m)
  | Package mty, Package mty' ->
    let+ mty = module_type mty mty' in
    Type_expr.Package mty
  | ( Coroutine { arg; yield; ret; frame }
    , Coroutine { arg = arg'; yield = yield'; ret = ret'; frame = frame' } ) ->
    let* arg = type_expr arg arg' in
    let* yield = type_expr yield yield' in
    let* ret = type_expr ret ret' in
    let+ frame = option frame_spec frame frame' in
    Type_expr.Coroutine { arg; yield; ret; frame }
  | ( Unboxed_arrow { arg; ret; frame }
    , Unboxed_arrow { arg = arg'; ret = ret'; frame = frame' } ) ->
    let* arg = type_expr arg arg' in
    let* ret = type_expr ret ret' in
    let+ frame = option frame_spec frame frame' in
    Type_expr.Unboxed_arrow { arg; ret; frame }
  | ( ( Var _
      | Con _
      | Arrow _
      | Curried_arrow _
      | Implicit_arrow _
      | Tuple _
      | Code _
      | Record _
      | Variant _
      | Mut _
      | Immut _
      | Maybe_mut _
      | Maybe_present _
      | Wildcard
      | Splice _
      | Moded _
      | Write_mode _
      | Constrained _
      | Bounded _
      | Recursive _
      | Modality _
      | Package _
      | Coroutine _
      | Unboxed_arrow _ )
    , _ ) -> None

and frame_spec (g : Type_expr.Frame.t) (w : Type_expr.Frame.t) =
  match g, w with
  | Wildcard a, Wildcard a' when Frame_ability.equal a a' ->
    Some (Type_expr.Frame.Wildcard a)
  | Type ty, Type ty' ->
    let+ ty = type_expr ty ty' in
    Type_expr.Frame.Type ty
  | (Wildcard _ | Type _), _ -> None

and bound g w = located bound_desc g w

and bound_desc (g : Type_expr.Bound.desc) (w : Type_expr.Bound.desc) =
  match g, w with
  | ( Row_bound { lower; upper; except; locks }
    , Row_bound
        { lower = lower'; upper = upper'; except = except'; locks = locks' } )
    ->
    let* lower = row lower lower' in
    let* upper = row upper upper' in
    let* except = list name except except' in
    let+ locks = list lock locks locks' in
    Type_expr.Bound.Row_bound { lower; upper; except; locks }
  | ( Presence_bound { lower; upper }
    , Presence_bound { lower = lower'; upper = upper' } ) ->
    let* lower = name lower lower' in
    let+ upper = name upper upper' in
    Type_expr.Bound.Presence_bound { lower; upper }
  | ( Equal { guard; left; right }
    , Equal { guard = guard'; left = left'; right = right' } ) ->
    let* guard = option name guard guard' in
    let* left = type_expr left left' in
    let+ right = type_expr right right' in
    Type_expr.Bound.Equal { guard; left; right }
  | ( Assign { guard; name = n; ty; inner; outer; locks }
    , Assign
        { guard = guard'
        ; name = n'
        ; ty = ty'
        ; inner = inner'
        ; outer = outer'
        ; locks = locks'
        } ) ->
    let* guard = option name guard guard' in
    let* n = name n n' in
    let* ty = type_expr ty ty' in
    let* inner = mode_expr inner inner' in
    let* outer = mode_expr outer outer' in
    let+ locks = list lock locks locks' in
    Type_expr.Bound.Assign { guard; name = n; ty; inner; outer; locks }
  | (Row_bound _ | Presence_bound _ | Equal _ | Assign _), _ -> None

and lock g w = located lock_desc g w

and lock_desc (g : Type_expr.Bound.Lock.t) (w : Type_expr.Bound.Lock.t) =
  match g, w with
  | Closure None, Closure None -> Some g
  | Closure (Some m), Closure (Some m') ->
    let+ m = mode_expr m m' in
    Type_expr.Bound.Lock.Closure (Some m)
  | Region, Region | Exclave, Exclave -> Some g
  | (Closure _ | Region | Exclave), _ -> None

and mode_expr m m' = located mode_desc m m'

and mode_desc (g : Mode_expr.desc) (w : Mode_expr.desc) : Mode_expr.desc option =
  match g, w with
  | Exclave m, Exclave m' ->
    let+ m = mode_expr m m' in
    Mode_expr.Exclave m
  | Bounded (base, bounds), Bounded (base', bounds') ->
    let* base = option mode_expr base base' in
    let+ bounds = same (List.equal Mode_expr.Bound.equal) bounds bounds' in
    Mode_expr.Bounded (base, bounds)
  | (Var _ | Var_bounded _ | Atoms _ | Var_at _ | Meet_vars _), _ ->
    same Mode_expr.equal_desc g w
  | (Exclave _ | Bounded _), _ -> None

and mode_term (term : Mode_expr.Term.t) (term' : Mode_expr.Term.t) =
  match term, term' with
  | Mode m, Mode m' ->
    let+ m = mode_expr m m' in
    Mode_expr.Term.Mode m
  | Axis (axis, m), Axis (axis', m') ->
    let* axis = same Mode_expr.Axis.equal axis axis' in
    let+ m = mode_expr m m' in
    Mode_expr.Term.Axis (axis, m)
  | Axis_join (axis, ms), Axis_join (axis', ms') ->
    let* axis = same Mode_expr.Axis.equal axis axis' in
    let+ ms = list mode_expr ms ms' in
    Mode_expr.Term.Axis_join (axis, ms)
  | Meet (t, atom), Meet (t', atom') ->
    let* atom = same Mode_expr.Atom.equal atom atom' in
    let+ t = mode_term t t' in
    Mode_expr.Term.Meet (t, atom)
  | Meet_terms (a, b), Meet_terms (a', b') ->
    let* a = mode_term a a' in
    let+ b = mode_term b b' in
    Mode_expr.Term.Meet_terms (a, b)
  | Release t, Release t' ->
    let+ t = mode_term t t' in
    Mode_expr.Term.Release t
  | Static_if_const t, Static_if_const t' ->
    let+ t = mode_term t t' in
    Mode_expr.Term.Static_if_const t
  | Const_if_static t, Const_if_static t' ->
    let+ t = mode_term t t' in
    Mode_expr.Term.Const_if_static t
  | ( ( Mode _
      | Axis _
      | Axis_join _
      | Meet _
      | Meet_terms _
      | Release _
      | Static_if_const _
      | Const_if_static _ )
    , _ ) -> None

and mode_constraint
  (generated : Mode_expr.Constraint.t)
  (written : Mode_expr.Constraint.t)
  =
  match generated, written with
  | Submode { lower; upper }, Submode { lower = lower'; upper = upper' } ->
    let* lower = mode_term lower lower' in
    let+ upper = mode_term upper upper' in
    Mode_expr.Constraint.Submode { lower; upper }
  | Pointer_free var, Pointer_free var' when Mode_expr.Layout_var.equal var var'
    -> Some generated
  | Unsized var, Unsized var' when Mode_expr.Layout_var.equal var var' ->
    Some generated
  | ( Row_implicit { row; sig_path }
    , Row_implicit { row = row'; sig_path = sig_path' } )
    when String.equal row row' ->
    let+ sig_path = decl_path sig_path sig_path' in
    Mode_expr.Constraint.Row_implicit { row; sig_path }
  | (Submode _ | Pointer_free _ | Unsized _ | Row_implicit _), _ -> None

and annot ({ ty; mode } : Annot.t) ({ ty = ty'; mode = mode' } : Annot.t) =
  let* ty = option type_expr ty ty' in
  let+ mode = option mode_expr mode mode' in
  { Annot.ty; mode }

and row g w = located row_desc g w

and row_desc (g : Type_expr.row_desc) (w : Type_expr.row_desc) =
  match g, w with
  | Empty, Empty -> Some g
  | Extend (n, t, r), Extend (n', t', r') ->
    let* n = name n n' in
    let* t = type_expr t t' in
    let+ r = row r r' in
    Type_expr.Extend (n, t, r)
  | Absent (n, r), Absent (n', r') ->
    let* n = name n n' in
    let+ r = row r r' in
    Type_expr.Absent (n, r)
  | Var n, Var n' ->
    let+ n = name n n' in
    Type_expr.Var n
  | (Empty | Extend _ | Absent _ | Var _), _ -> None

and arg (g : Type_expr.arg) (w : Type_expr.arg) =
  match g, w with
  | Ty t, Ty t' ->
    let+ t = type_expr t t' in
    Type_expr.Ty t
  | Row r, Row r' ->
    let+ r = row r r' in
    Type_expr.Row r
  | Mode m, Mode m' ->
    let+ m = mode_expr m m' in
    Type_expr.Mode m
  | (Ty _ | Row _ | Mode _), _ -> None

and binder (g : Binder.t) (w : Binder.t) : Binder.t option =
  match g, w with
  | Name a, Name b ->
    let+ n = name a b in
    Binder.Name n
  | Wildcard _, Wildcard loc -> Some (Wildcard loc)
  | (Name _ | Wildcard _), _ -> None

and binding b b' = pair binder annot b b'
and pattern g w = located pattern_desc g w

and pattern_desc (g : Pattern.desc) (w : Pattern.desc) : Pattern.desc option =
  match g, w with
  | Any, Any -> Some g
  | Var a, Var b -> Option.some_if (String.equal a b) g
  | Lit a, Lit b -> Option.some_if (Lit.equal a b) g
  | Tuple ps, Tuple ps' ->
    let+ ps = list pattern ps ps' in
    Pattern.Tuple ps
  | Array { items; open_ }, Array { items = items'; open_ = open_' } ->
    if Bool.equal open_ open_'
    then
      let+ items = list pattern items items' in
      Pattern.Array { items; open_ }
    else None
  | Deref p, Deref p' ->
    let+ p = pattern p p' in
    Pattern.Deref p
  | Construct (p, ps), Construct (p', ps') ->
    let* p = decl_path p p' in
    let+ ps = list pattern ps ps' in
    Pattern.Construct (p, ps)
  | Record fs, Record fs' ->
    let+ fs = list (pair decl_path pattern) fs fs' in
    Pattern.Record fs
  | Poly_variant (n, p), Poly_variant (n', p') ->
    let* n = name n n' in
    let+ p = option pattern p p' in
    Pattern.Poly_variant (n, p)
  | Poly_record { fields; rest }, Poly_record { fields = fields'; rest = rest' }
    ->
    let* fields = list (pair name pattern) fields fields' in
    let+ rest =
      match rest, rest' with
      | Bind n, Bind n' ->
        let+ n = name n n' in
        Pattern.Rest.Bind n
      | (Closed | Open), _ -> same Pattern.Rest.equal rest rest'
      | Bind _, _ -> None
    in
    Pattern.Poly_record { fields; rest }
  | Exception p, Exception p' ->
    let+ p = pattern p p' in
    Pattern.Exception p
  | Or (p, q), Or (p', q') ->
    let* p = pattern p p' in
    let+ q = pattern q q' in
    Pattern.Or (p, q)
  | ( ( Any
      | Var _
      | Lit _
      | Tuple _
      | Array _
      | Deref _
      | Construct _
      | Record _
      | Poly_variant _
      | Poly_record _
      | Exception _
      | Or _ )
    , _ ) -> None

and expr g w = located expr_desc g w

and expr_desc (g : Expr.desc) (w : Expr.desc) : Expr.desc option =
  let fields = list (pair decl_path expr) in
  let poly_fields = list (pair name expr) in
  match g, w with
  | Lit a, Lit b -> Option.some_if (Lit.equal a b) g
  | Error, Error -> Some Error
  | Var (p, t), Var (p', t') ->
    let* p = decl_path_desc p p' in
    let+ t = annot t t' in
    Expr.Var (p, t)
  | App (f, x), App (f', x') ->
    let* f = expr f f' in
    let+ x = expr x x' in
    Expr.App (f, x)
  | Implicit_app (f, m), Implicit_app (f', m') ->
    let* f = expr f f' in
    let+ m = decl_path m m' in
    Expr.Implicit_app (f, m)
  | Let (n, ips, bs, t, e, in_), Let (n', ips', bs', t', e', in_') ->
    let* n = binder n n' in
    let* ips = list functor_param ips ips' in
    let* bs = list binding bs bs' in
    let* t = annot t t' in
    let* e = expr e e' in
    let+ in_ = expr in_ in_' in
    Expr.Let (n, ips, bs, t, e, in_)
  | Let_nonrec (n, ips, bs, t, e, in_), Let_nonrec (n', ips', bs', t', e', in_')
    ->
    let* n = binder n n' in
    let* ips = list functor_param ips ips' in
    let* bs = list binding bs bs' in
    let* t = annot t t' in
    let* e = expr e e' in
    let+ in_ = expr in_ in_' in
    Expr.Let_nonrec (n, ips, bs, t, e, in_)
  | Seq (a, b), Seq (a', b') ->
    let* a = expr a a' in
    let+ b = expr b b' in
    Expr.Seq (a, b)
  | Let_mut (n, t, e, in_), Let_mut (n', t', e', in_') ->
    let* n = binder n n' in
    let* t = annot t t' in
    let* e = expr e e' in
    let+ in_ = expr in_ in_' in
    Expr.Let_mut (n, t, e, in_)
  | Assign (p, e), Assign (p', e') ->
    let* p = decl_path p p' in
    let+ e = expr e e' in
    Expr.Assign (p, e)
  | Store (target, value), Store (target', value') ->
    let* target = expr target target' in
    let+ value = expr value value' in
    Expr.Store (target, value)
  | Fun (ips, bs, e), Fun (ips', bs', e') ->
    let* ips = list functor_param ips ips' in
    let* bs = list binding bs bs' in
    let+ e = expr e e' in
    Expr.Fun (ips, bs, e)
  | Splice { expr = e; subs }, Splice { expr = e'; subs = subs' } ->
    let* e = expr e e' in
    let+ subs = option (list (pair name (option expr))) subs subs' in
    Expr.Splice { expr = e; subs }
  | Quote e, Quote e' ->
    let+ e = expr e e' in
    Expr.Quote e
  | Tuple es, Tuple es' ->
    let+ es = list expr es es' in
    Expr.Tuple es
  | Array es, Array es' ->
    let+ es = list expr es es' in
    Expr.Array es
  | Index (a, i), Index (a', i') ->
    let* a = expr a a' in
    let+ i = expr i i' in
    Expr.Index (a, i)
  | Index_set (a, i, v), Index_set (a', i', v') ->
    let* a = expr a a' in
    let* i = expr i i' in
    let+ v = expr v v' in
    Expr.Index_set (a, i, v)
  | Deref e, Deref e' ->
    let+ e = expr e e' in
    Expr.Deref e
  | Addr e, Addr e' ->
    let+ e = expr e e' in
    Expr.Addr e
  | Offset steps, Offset steps' ->
    let+ steps =
      list
        (fun (g : Offset_step.t) (w : Offset_step.t) ->
          match g, w with
          | Field p, Field p' ->
            let+ p = decl_path p p' in
            Offset_step.Field p
          | Poly_field n, Poly_field n' ->
            let+ n = name n n' in
            Offset_step.Poly_field n
          | (Field _ | Poly_field _), _ -> None)
        steps
        steps'
    in
    Expr.Offset steps
  | At_offset (e, o), At_offset (e', o') ->
    let* e = expr e e' in
    let+ o = expr o o' in
    Expr.At_offset (e, o)
  | Construct (p, es), Construct (p', es') ->
    let* p = decl_path p p' in
    let+ es = list expr es es' in
    Expr.Construct (p, es)
  | Record fs, Record fs' ->
    let+ fs = fields fs fs' in
    Expr.Record fs
  | Field (e, p), Field (e', p') ->
    let* e = expr e e' in
    let+ p = decl_path p p' in
    Expr.Field (e, p)
  | Record_update (e, fs), Record_update (e', fs') ->
    let* e = expr e e' in
    let+ fs = fields fs fs' in
    Expr.Record_update (e, fs)
  | Type t, Type t' ->
    let+ t = type_expr t t' in
    Expr.Type t
  | Match (e, cases), Match (e', cases') ->
    let* e = expr e e' in
    let+ cases = list (pair pattern expr) cases cases' in
    Expr.Match (e, cases)
  | Poly_record fs, Poly_record fs' ->
    let+ fs = poly_fields fs fs' in
    Expr.Poly_record fs
  | Poly_field (e, n), Poly_field (e', n') ->
    let* e = expr e e' in
    let+ n = name n n' in
    Expr.Poly_field (e, n)
  | Poly_extend (fs, e), Poly_extend (fs', e') ->
    let* fs = poly_fields fs fs' in
    let+ e = expr e e' in
    Expr.Poly_extend (fs, e)
  | Poly_restrict (e, n), Poly_restrict (e', n') ->
    let* e = expr e e' in
    let+ n = name n n' in
    Expr.Poly_restrict (e, n)
  | Poly_update (e, fs), Poly_update (e', fs') ->
    let* e = expr e e' in
    let+ fs = poly_fields fs fs' in
    Expr.Poly_update (e, fs)
  | Poly_variant (n, e), Poly_variant (n', e') ->
    let* n = name n n' in
    let+ e = option expr e e' in
    Expr.Poly_variant (n, e)
  | Expect s, Expect s' ->
    let+ s = located (same String.equal) s s' in
    Expr.Expect s
  | Struct_quote ts, Struct_quote ts' ->
    let+ ts = toplevels ts ts' in
    Expr.Struct_quote ts
  | Stack e, Stack e' ->
    let+ e = expr e e' in
    Expr.Stack e
  | Exclave e, Exclave e' ->
    let+ e = expr e e' in
    Expr.Exclave e
  | Region e, Region e' ->
    let+ e = expr e e' in
    Expr.Region e
  | Nontail e, Nontail e' ->
    let+ e = expr e e' in
    Expr.Nontail e
  | Attributed (e, a), Attributed (e', a') ->
    let* e = expr e e' in
    let+ a = attribute a a' in
    Expr.Attributed (e, a)
  | Annotated (e, a), Annotated (e', a') ->
    let* e = expr e e' in
    let+ a = annot a a' in
    Expr.Annotated (e, a)
  | Forget (ns, e), Forget (ns', e') ->
    let* ns = list name ns ns' in
    let+ e = expr e e' in
    Expr.Forget (ns, e)
  | Pack (me, mty), Pack (me', mty') ->
    let* me = module_expr me me' in
    let+ mty = option module_type mty mty' in
    Expr.Pack (me, mty)
  | ( Let_module { name = n; mty; mod_expr = me; body; implicit_ }
    , Let_module
        { name = n'
        ; mty = mty'
        ; mod_expr = me'
        ; body = body'
        ; implicit_ = implicit_'
        } )
    when Bool.equal implicit_ implicit_' ->
    let* n = name n n' in
    let* mty = option module_type mty mty' in
    let* me = module_expr me me' in
    let+ body = expr body body' in
    Expr.Let_module { name = n; mty; mod_expr = me; body; implicit_ }
  | ( In_viewpoint { viewpoint; sealed_ty; expr = e }
    , In_viewpoint { viewpoint = vp'; sealed_ty = ty'; expr = e' } )
    when Module_path.equal viewpoint vp'
         && Option.equal Syntax.Sealed_ty.equal sealed_ty ty' ->
    let+ e = expr e e' in
    Expr.In_viewpoint { viewpoint; sealed_ty; expr = e }
  | Apply_macro (m, e), Apply_macro (m', e') ->
    let* m = macro m m' in
    let+ e = expr e e' in
    Expr.Apply_macro (m, e)
  | ( Coroutine { arg; arg_annot; ret_annot; body; unboxed_closure }
    , Coroutine
        { arg = arg'
        ; arg_annot = arg_annot'
        ; ret_annot = ret_annot'
        ; body = body'
        ; unboxed_closure = unboxed_closure'
        } )
    when Bool.equal unboxed_closure unboxed_closure' ->
    let* arg = pattern arg arg' in
    let* arg_annot = annot arg_annot arg_annot' in
    let* ret_annot = option type_expr ret_annot ret_annot' in
    let+ body = expr body body' in
    Expr.Coroutine { arg; arg_annot; ret_annot; body; unboxed_closure }
  | Yield e, Yield e' ->
    let+ e = expr e e' in
    Expr.Yield e
  | Yield_from (c, a), Yield_from (c', a') ->
    let* c = expr c c' in
    let+ a = expr a a' in
    Expr.Yield_from (c, a)
  | Antiquote i, Antiquote i' when Int.equal i i' -> Some (Expr.Antiquote i)
  | ( ( Lit _
      | Var _
      | App _
      | Implicit_app _
      | Let _
      | Let_nonrec _
      | Let_mut _
      | Seq _
      | Assign _
      | Store _
      | Fun _
      | Splice _
      | Quote _
      | Tuple _
      | Array _
      | Index _
      | Index_set _
      | Deref _
      | Addr _
      | Offset _
      | At_offset _
      | Construct _
      | Record _
      | Field _
      | Record_update _
      | Type _
      | Match _
      | Poly_record _
      | Poly_field _
      | Poly_extend _
      | Poly_restrict _
      | Poly_update _
      | Poly_variant _
      | Expect _
      | Struct_quote _
      | Stack _
      | Exclave _
      | Region _
      | Nontail _
      | Attributed _
      | Annotated _
      | Forget _
      | Pack _
      | Let_module _
      | In_viewpoint _
      | Apply_macro _
      | Coroutine _
      | Yield _
      | Yield_from _
      | Antiquote _
      | Error )
    , _ ) -> None

and macro g w = located macro_desc g w

and macro_desc (g : Macro.desc) (w : Macro.desc) =
  match g, w with
  | Path p, Path p' ->
    let+ p = decl_path p p' in
    Macro.Path p
  | Expr e, Expr e' ->
    let+ e = expr e e' in
    Macro.Expr e
  | (Path _ | Expr _), _ -> None

and module_expr g w = located module_expr_desc g w

and module_expr_desc (g : Module_expr.desc) (w : Module_expr.desc) =
  match g, w with
  | Struct ts, Struct ts' ->
    let+ ts = toplevels ts ts' in
    Module_expr.Struct ts
  | Path p, Path p' ->
    let+ p = decl_path p p' in
    Module_expr.Path p
  | Apply (f, a), Apply (f', a') ->
    let* f = module_expr f f' in
    let+ a = module_expr a a' in
    Module_expr.Apply (f, a)
  | Unpack (e, mty), Unpack (e', mty') ->
    let* e = expr e e' in
    let+ mty = option module_type mty mty' in
    Module_expr.Unpack (e, mty)
  | Constrained (me, mty), Constrained (me', mty') ->
    let* me = module_expr me me' in
    let+ mty = module_type mty mty' in
    Module_expr.Constrained (me, mty)
  | (Struct _ | Path _ | Apply _ | Unpack _ | Constrained _), _ -> None

and type_decl
  ({ name = n; params; kind; nonrec_ } : Type_decl.t)
  ({ name = n'; params = params'; kind = kind'; nonrec_ = nonrec' } :
    Type_decl.t)
  =
  let* () = Option.some_if (Bool.equal nonrec_ nonrec') () in
  let* n = name n n' in
  let* params = list (located (same Type_decl.Param.equal)) params params' in
  let+ kind =
    match kind, kind' with
    | Variant cs, Variant cs' ->
      let+ cs = list (pair name (list type_expr)) cs cs' in
      Type_decl.Kind.Variant cs
    | Record fs, Record fs' ->
      let+ fs = list (pair name type_expr) fs fs' in
      Type_decl.Kind.Record fs
    | Alias t, Alias t' ->
      let+ t = type_expr t t' in
      Type_decl.Kind.Alias t
    | Abstract, Abstract -> Some kind
    | Abstract_unsized, Abstract_unsized -> Some kind
    | Splice e, Splice e' ->
      let+ txt = expr e.txt e'.txt in
      Type_decl.Kind.Splice { e' with txt }
    | ( ( Variant _
        | Record _
        | Alias _
        | Abstract
        | Abstract_unsized
        | Splice _
        | Malformed _ )
      , _ ) -> None
  in
  { Type_decl.name = n; params; kind; nonrec_ }

and module_type g w = located module_type_desc g w

and module_type_desc (g : Module_type.desc) (w : Module_type.desc) =
  match g, w with
  | Path p, Path p' ->
    let+ p = decl_path_desc p p' in
    Module_type.Path p
  | Sig items, Sig items' ->
    let+ items = list sig_item items items' in
    Module_type.Sig items
  | With (s, c), With (s', c') ->
    let* s = module_type s s' in
    let+ c = module_constraint c c' in
    Module_type.With (s, c)
  | Functor (p, s), Functor (p', s') ->
    let* p = functor_param p p' in
    let+ s = module_type s s' in
    Module_type.Functor (p, s)
  | (Path _ | Sig _ | With _ | Functor _), _ -> None

and functor_param p p' = pair name module_type p p'

and module_constraint
  (g : Module_type.Constraint.t)
  (w : Module_type.Constraint.t)
  =
  match g, w with
  | With_type (ns, d), With_type (ns', d') ->
    let* ns = list name ns ns' in
    let+ d = type_decl d d' in
    Module_type.Constraint.With_type (ns, d)
  | With_module (n, p), With_module (n', p') ->
    let* n = name n n' in
    let+ p = decl_path p p' in
    Module_type.Constraint.With_module (n, p)
  | (With_type _ | With_module _), _ -> None

and sig_item g w = located sig_item_desc g w

and sig_item_desc (g : Module_type.Item.desc) (w : Module_type.Item.desc) =
  match g, w with
  | Type d, Type d' ->
    let+ d = type_decl d d' in
    Module_type.Item.Type d
  | Val { name = n; mut_; ty }, Val { name = n'; mut_ = mut'; ty = ty' }
    when Bool.equal mut_ mut' ->
    let* n = name n n' in
    let+ ty = type_expr ty ty' in
    Module_type.Item.Val { name = n; mut_; ty }
  | Exception (n, ts), Exception (n', ts') ->
    let* n = name n n' in
    let+ ts = list type_expr ts ts' in
    Module_type.Item.Exception (n, ts)
  | Module (n, s), Module (n', s') ->
    let* n = name n n' in
    let+ s = module_type s s' in
    Module_type.Item.Module (n, s)
  | Module_alias (n, p), Module_alias (n', p') ->
    let* n = name n n' in
    let+ p = decl_path p p' in
    Module_type.Item.Module_alias (n, p)
  | ( Implicit_module
        { name = n; type_params = tps; implicit_params = ips; mty; fallback }
    , Implicit_module
        { name = n'
        ; type_params = tps'
        ; implicit_params = ips'
        ; mty = mty'
        ; fallback = fallback'
        } ) ->
    let* fallback = same Bool.equal fallback fallback' in
    let* n = name n n' in
    let* tps = list (located (same Type_decl.Param.equal)) tps tps' in
    let* ips = list functor_param ips ips' in
    let+ mty = module_type mty mty' in
    Module_type.Item.Implicit_module
      { name = n; type_params = tps; implicit_params = ips; mty; fallback }
  | Module_type (n, s), Module_type (n', s') ->
    let* n = name n n' in
    let+ s = module_type s s' in
    Module_type.Item.Module_type (n, s)
  | Include s, Include s' ->
    let+ s = module_type s s' in
    Module_type.Item.Include s
  | Include_splice e, Include_splice e' ->
    let+ e = expr e e' in
    Module_type.Item.Include_splice e
  | Apply (m, item), Apply (m', item') ->
    let* m = macro m m' in
    let+ item = sig_item item item' in
    Module_type.Item.Apply (m, item)
  | Include_apply (m, items), Include_apply (m', items') ->
    let* m = macro m m' in
    let+ items = list sig_item items items' in
    Module_type.Item.Include_apply (m, items)
  | Default_apply m, Default_apply m' ->
    let+ m = macro m m' in
    Module_type.Item.Default_apply m
  | Apply_rest m, Apply_rest m' ->
    let+ m = macro m m' in
    Module_type.Item.Apply_rest m
  | ( ( Type _
      | Val _
      | Exception _
      | Module _
      | Module_alias _
      | Implicit_module _
      | Module_type _
      | Include _
      | Include_splice _
      | Apply _
      | Include_apply _
      | Default_apply _
      | Apply_rest _ )
    , _ ) -> None

and toplevel g w = located toplevel_desc g w

and toplevel_desc (g : Toplevel.desc) (w : Toplevel.desc) =
  match g, w with
  | Let (n, ips, bs, t, e), Let (n', ips', bs', t', e') ->
    let* n = name n n' in
    let* ips = list functor_param ips ips' in
    let* bs = list binding bs bs' in
    let* t = annot t t' in
    let+ e = expr e e' in
    Toplevel.Let (n, ips, bs, t, e)
  | Let_nonrec (n, ips, bs, t, e), Let_nonrec (n', ips', bs', t', e') ->
    let* n = name n n' in
    let* ips = list functor_param ips ips' in
    let* bs = list binding bs bs' in
    let* t = annot t t' in
    let+ e = expr e e' in
    Toplevel.Let_nonrec (n, ips, bs, t, e)
  | Let_mut (n, t, e), Let_mut (n', t', e') ->
    let* n = name n n' in
    let* t = annot t t' in
    let+ e = expr e e' in
    Toplevel.Let_mut (n, t, e)
  | Type d, Type d' ->
    let+ d = type_decl d d' in
    Toplevel.Type d
  | Exception (n, ts), Exception (n', ts') ->
    let* n = name n n' in
    let+ ts = list type_expr ts ts' in
    Toplevel.Exception (n, ts)
  | ( External { name = n; ty; symbol }
    , External { name = n'; ty = ty'; symbol = s' } ) ->
    let* n = name n n' in
    let* ty = type_expr ty ty' in
    let+ symbol = located (same String.equal) symbol s' in
    Toplevel.External { name = n; ty; symbol }
  | Module (n, ts), Module (n', ts') ->
    let* n = name n n' in
    let+ ts = toplevels ts ts' in
    Toplevel.Module (n, ts)
  | Sealed_module (n, s, Struct ts), Sealed_module (n', s', Struct ts') ->
    let* n = name n n' in
    let* s = module_type s s' in
    let+ ts = toplevels ts ts' in
    Toplevel.Sealed_module (n, s, Struct ts)
  | Sealed_module (n, s, Interface_stub), Sealed_module (n', s', Interface_stub)
    ->
    let* n = name n n' in
    let+ s = module_type s s' in
    Toplevel.Sealed_module (n, s, Interface_stub)
  | Module_alias (n, s, p), Module_alias (n', s', p') ->
    let* n = name n n' in
    let* s = option module_type s s' in
    let+ p = decl_path p p' in
    Toplevel.Module_alias (n, s, p)
  | Module_type (n, s), Module_type (n', s') ->
    let* n = name n n' in
    let+ s = module_type s s' in
    Toplevel.Module_type (n, s)
  | ( Functor { name = n; params; result; body }
    , Functor { name = n'; params = params'; result = result'; body = body' } )
    when List.equal
           (fun ((p : Name.t), s) ((p' : Name.t), s') ->
             String.equal p.txt p'.txt && Module_type.equal s s')
           params
           params'
         && Option.equal Module_type.equal result result' ->
    let* n = name n n' in
    let+ body = toplevels body body' in
    Toplevel.Functor { name = n; params; result; body }
  | ( Module_apply { name = n; mty; functor_; args }
    , Module_apply { name = n'; mty = mty'; functor_ = functor'; args = args' }
    )
    when Option.equal Module_type.equal mty mty'
         && Decl_path.equal functor_.txt functor'.txt ->
    let* n = name n n' in
    let+ args =
      list
        (fun (arg : Module_arg.t) (arg' : Module_arg.t) ->
          match arg, arg' with
          | Arg_path p, Arg_path p' when Decl_path.equal p.txt p'.txt ->
            Some arg
          | Arg_struct ts, Arg_struct ts' ->
            let+ ts = located toplevels ts ts' in
            Module_arg.Arg_struct ts
          | (Arg_path _ | Arg_struct _), _ -> None)
        args
        args'
    in
    Toplevel.Module_apply { name = n; mty; functor_; args }
  | ( Implicit_module
        { name = n; type_params = tps; implicit_params = ips; mty; rhs }
    , Implicit_module
        { name = n'
        ; type_params = tps'
        ; implicit_params = ips'
        ; mty = mty'
        ; rhs = rhs'
        } ) ->
    let* n = name n n' in
    let* tps = list (located (same Type_decl.Param.equal)) tps tps' in
    let* ips = list functor_param ips ips' in
    let* mty = option module_type mty mty' in
    let+ rhs =
      match rhs, rhs' with
      | Implicit_struct ts, Implicit_struct ts' ->
        let+ ts = toplevels ts ts' in
        Implicit_module_rhs.Implicit_struct ts
      | Implicit_alias p, Implicit_alias p' ->
        let+ p = decl_path p p' in
        Implicit_module_rhs.Implicit_alias p
      | ( Implicit_apply { functor_; args }
        , Implicit_apply { functor_ = functor'; args = args' } ) ->
        let* functor_ = decl_path functor_ functor' in
        let+ args =
          list
            (fun (arg : Module_arg.t) (arg' : Module_arg.t) ->
              match arg, arg' with
              | Arg_path p, Arg_path p' ->
                let+ p = decl_path p p' in
                Module_arg.Arg_path p
              | Arg_struct ts, Arg_struct ts' ->
                let+ ts = located toplevels ts ts' in
                Module_arg.Arg_struct ts
              | (Arg_path _ | Arg_struct _), _ -> None)
            args
            args'
        in
        Implicit_module_rhs.Implicit_apply { functor_; args }
      | (Implicit_struct _ | Implicit_alias _ | Implicit_apply _), _ -> None
    in
    Toplevel.Implicit_module
      { name = n; type_params = tps; implicit_params = ips; mty; rhs }
  | Module_splice (n, e, x), Module_splice (n', e', x') ->
    let* n = name n n' in
    let* e = expr e e' in
    let+ x = option (located toplevels) x x' in
    Toplevel.Module_splice (n, e, x)
  | Include (e, x), Include (e', x') ->
    let* e = expr e e' in
    let+ x = option (located toplevels) x x' in
    Toplevel.Include (e, x)
  | Expect_test { name = n; body }, Expect_test { name = n'; body = body' } ->
    let* n = located (same String.equal) n n' in
    let+ body = expr body body' in
    Toplevel.Expect_test { name = n; body }
  | ( Bench { name = n; param; body }
    , Bench { name = n'; param = param'; body = body' } ) ->
    let* n = located (same String.equal) n n' in
    let* param =
      option
        (fun ({ name = x; args } : Bench_param.t)
          ({ name = x'; args = args' } : Bench_param.t) ->
          let* x = name x x' in
          let+ args = list expr args args' in
          { Bench_param.name = x; args })
        param
        param'
    in
    let+ body = expr body body' in
    Toplevel.Bench { name = n; param; body }
  | Attributed (t, a), Attributed (t', a') ->
    let* t = toplevel t t' in
    let+ a = attribute a a' in
    Toplevel.Attributed (t, a)
  | Attribute a, Attribute a' ->
    let+ a = attribute a a' in
    Toplevel.Attribute a
  | Apply (m, t), Apply (m', t') ->
    let* m = macro m m' in
    let+ t = toplevel t t' in
    Toplevel.Apply (m, t)
  | Include_apply (m, ts), Include_apply (m', ts') ->
    let* m = macro m m' in
    let+ ts = toplevels ts ts' in
    Toplevel.Include_apply (m, ts)
  | Default_apply m, Default_apply m' ->
    let+ m = macro m m' in
    Toplevel.Default_apply m
  | Apply_rest m, Apply_rest m' ->
    let+ m = macro m m' in
    Toplevel.Apply_rest m
  | ( ( Let _
      | Let_nonrec _
      | Let_mut _
      | Type _
      | Exception _
      | External _
      | Malformed_exception _
      | Module _
      | Module_alias _
      | Sealed_module _
      | Module_type _
      | Functor _
      | Module_apply _
      | Implicit_module _
      | Module_splice _
      | Include _
      | Expect_test _
      | Bench _
      | Attributed _
      | Attribute _
      | Apply _
      | Include_apply _
      | Default_apply _
      | Apply_rest _ )
    , _ ) -> None

and toplevels gs ws = list toplevel gs ws

module Preserve = struct
  module Expr_key = struct
    type t = Expr.t [@@deriving compare, sexp_of]
  end

  module Expr_map = Map.Make_plain (Expr_key)

  module Type_expr_key = struct
    type t = Type_expr.t [@@deriving compare, sexp_of]
  end

  module Type_expr_map = Map.Make_plain (Type_expr_key)

  module Pattern_key = struct
    type t = Pattern.t [@@deriving compare, sexp_of]
  end

  module Pattern_map = Map.Make_plain (Pattern_key)

  module Sig_item_key = struct
    type t = Module_type.Item.t [@@deriving compare, sexp_of]
  end

  module Sig_item_map = Map.Make_plain (Sig_item_key)

  module Toplevel_key = struct
    type t = Toplevel.t [@@deriving compare, sexp_of]
  end

  module Toplevel_map = Map.Make_plain (Toplevel_key)

  type item_locs =
    { name_loc : Loc.t
    ; item_loc : Loc.t
    }

  type pool =
    { mutable exprs : Expr.t Expr_map.t
    ; mutable type_exprs : Type_expr.t Type_expr_map.t
    ; mutable patterns : Pattern.t Pattern_map.t
    ; mutable sig_items : Module_type.Item.t Sig_item_map.t
    ; mutable toplevels : Toplevel.t Toplevel_map.t
    ; val_names : item_locs String.Table.t
    ; let_names : item_locs String.Table.t
    ; type_names : item_locs String.Table.t
    ; exception_names : item_locs String.Table.t
    ; module_names : item_locs String.Table.t
    ; module_type_names : item_locs String.Table.t
    }

  let create_pool () =
    { exprs = Expr_map.empty
    ; type_exprs = Type_expr_map.empty
    ; patterns = Pattern_map.empty
    ; sig_items = Sig_item_map.empty
    ; toplevels = Toplevel_map.empty
    ; val_names = String.Table.create ()
    ; let_names = String.Table.create ()
    ; type_names = String.Table.create ()
    ; exception_names = String.Table.create ()
    ; module_names = String.Table.create ()
    ; module_type_names = String.Table.create ()
    }
  ;;

  let add_first map key data =
    if Map.mem map key then map else Map.set map ~key ~data
  ;;

  let add_name table ~item_loc (n : Name.t) =
    if not (Hashtbl.mem table n.txt)
    then Hashtbl.set table ~key:n.txt ~data:{ name_loc = n.loc; item_loc }
  ;;

  let collect_visitor pool =
    let default =
      Traverse.Visitor.default ~enter:(fun () _ -> ()) ~into_expansions:false
    in
    { default with
      expr =
        (fun v () _ e ->
          pool.exprs <- add_first pool.exprs e e;
          Traverse.expr v () e)
    ; type_expr =
        (fun v () ty ->
          pool.type_exprs <- add_first pool.type_exprs ty ty;
          Traverse.type_expr v () ty)
    ; pattern =
        (fun v () p ->
          pool.patterns <- add_first pool.patterns p p;
          Traverse.pattern v () p)
    ; toplevel =
        (fun v () tl ->
          pool.toplevels <- add_first pool.toplevels tl tl;
          Traverse.toplevel v () tl)
    }
  ;;

  (* Only top-level declarations of [origin] populate name-fallback tables so a
     synthesized top-level item never steals a nested module's location. *)
  let rec collect_top_toplevel_names pool (tl : Toplevel.t) =
    let item_loc = tl.loc in
    match tl.txt with
    | Attributed (inner, _) | Apply (_, inner) ->
      collect_top_toplevel_names pool inner
    | Include_apply (_, items) ->
      List.iter items ~f:(collect_top_toplevel_names pool)
    | Let (n, _, _, _, _)
    | Let_nonrec (n, _, _, _, _)
    | Let_mut (n, _, _)
    | External { name = n; _ } -> add_name pool.let_names ~item_loc n
    | Type d -> add_name pool.type_names ~item_loc d.name
    | Exception (n, _) | Malformed_exception (n, _) ->
      add_name pool.exception_names ~item_loc n
    | Module (n, _)
    | Sealed_module (n, _, _)
    | Module_alias (n, _, _)
    | Functor { name = n; _ }
    | Module_apply { name = n; _ }
    | Module_splice (n, _, _)
    | Implicit_module { name = n; _ } -> add_name pool.module_names ~item_loc n
    | Module_type (n, _) -> add_name pool.module_type_names ~item_loc n
    | Expect_test _
    | Bench _
    | Include _
    | Attribute _
    | Default_apply _
    | Apply_rest _ -> ()
  ;;

  let rec collect_top_sig_item pool (item : Module_type.Item.t) =
    let item_loc = item.loc in
    pool.sig_items <- add_first pool.sig_items item item;
    match item.txt with
    | Val { name; _ } -> add_name pool.val_names ~item_loc name
    | Type d -> add_name pool.type_names ~item_loc d.name
    | Exception (n, _) -> add_name pool.exception_names ~item_loc n
    | Module (n, _) | Module_alias (n, _) | Implicit_module { name = n; _ } ->
      add_name pool.module_names ~item_loc n
    | Module_type (n, _) -> add_name pool.module_type_names ~item_loc n
    | Apply (_, inner) -> collect_top_sig_item pool inner
    | Include_apply (_, items) -> List.iter items ~f:(collect_top_sig_item pool)
    | Include _ | Include_splice _ | Default_apply _ | Apply_rest _ -> ()
  ;;

  let apply_visitor pool =
    let default =
      Traverse.Visitor.default ~enter:(fun () _ -> ()) ~into_expansions:false
    in
    { default with
      expr =
        (fun v () _ e ->
          match Map.find pool.exprs e with
          | Some orig -> Option.value (expr e orig) ~default:e
          | None -> Traverse.expr v () e)
    ; type_expr =
        (fun v () ty ->
          match Map.find pool.type_exprs ty with
          | Some orig -> Option.value (type_expr ty orig) ~default:ty
          | None -> Traverse.type_expr v () ty)
    ; pattern =
        (fun v () p ->
          match Map.find pool.patterns p with
          | Some orig -> Option.value (pattern p orig) ~default:p
          | None -> Traverse.pattern v () p)
    ; toplevel =
        (fun v () tl ->
          match Map.find pool.toplevels tl with
          | Some orig -> Option.value (toplevel tl orig) ~default:tl
          | None -> Traverse.toplevel v () tl)
    }
  ;;

  let relocate_name_and_loc table ~default_loc (n : Name.t) =
    match Hashtbl.find table n.txt with
    | Some { name_loc; item_loc } -> { n with loc = name_loc }, item_loc
    | None -> n, default_loc
  ;;

  let rec preserve_top_toplevel_names pool (tl : Toplevel.t) =
    let default_loc = tl.loc in
    let txt, loc =
      match tl.txt with
      | Attributed (inner, a) ->
        let inner = preserve_top_toplevel_names pool inner in
        Toplevel.Attributed (inner, a), inner.loc
      | Apply (m, inner) ->
        let inner = preserve_top_toplevel_names pool inner in
        Toplevel.Apply (m, inner), inner.loc
      | Let (n, ips, bs, a, e) ->
        let n, loc = relocate_name_and_loc pool.let_names ~default_loc n in
        Toplevel.Let (n, ips, bs, a, e), loc
      | Let_nonrec (n, ips, bs, a, e) ->
        let n, loc = relocate_name_and_loc pool.let_names ~default_loc n in
        Toplevel.Let_nonrec (n, ips, bs, a, e), loc
      | Let_mut (n, a, e) ->
        let n, loc = relocate_name_and_loc pool.let_names ~default_loc n in
        Toplevel.Let_mut (n, a, e), loc
      | External { name; ty; symbol } ->
        let name, loc =
          relocate_name_and_loc pool.let_names ~default_loc name
        in
        Toplevel.External { name; ty; symbol }, loc
      | Type d ->
        let name, loc =
          relocate_name_and_loc pool.type_names ~default_loc d.name
        in
        Toplevel.Type { d with name }, loc
      | Exception (n, args) ->
        let n, loc =
          relocate_name_and_loc pool.exception_names ~default_loc n
        in
        Toplevel.Exception (n, args), loc
      | Malformed_exception (n, args) ->
        let n, loc =
          relocate_name_and_loc pool.exception_names ~default_loc n
        in
        Toplevel.Malformed_exception (n, args), loc
      | Module (n, body) ->
        let n, loc = relocate_name_and_loc pool.module_names ~default_loc n in
        Toplevel.Module (n, body), loc
      | Sealed_module (n, mty, body) ->
        let n, loc = relocate_name_and_loc pool.module_names ~default_loc n in
        Toplevel.Sealed_module (n, mty, body), loc
      | Module_alias (n, mty, target) ->
        let n, loc = relocate_name_and_loc pool.module_names ~default_loc n in
        Toplevel.Module_alias (n, mty, target), loc
      | Functor { name; params; result; body } ->
        let name, loc =
          relocate_name_and_loc pool.module_names ~default_loc name
        in
        Toplevel.Functor { name; params; result; body }, loc
      | Module_apply { name; mty; functor_; args } ->
        let name, loc =
          relocate_name_and_loc pool.module_names ~default_loc name
        in
        Toplevel.Module_apply { name; mty; functor_; args }, loc
      | Module_splice (n, e, exp) ->
        let n, loc = relocate_name_and_loc pool.module_names ~default_loc n in
        Toplevel.Module_splice (n, e, exp), loc
      | Implicit_module { name; type_params; implicit_params; mty; rhs } ->
        let name, loc =
          relocate_name_and_loc pool.module_names ~default_loc name
        in
        ( Toplevel.Implicit_module
            { name; type_params; implicit_params; mty; rhs }
        , loc )
      | Module_type (n, mty) ->
        let n, loc =
          relocate_name_and_loc pool.module_type_names ~default_loc n
        in
        Toplevel.Module_type (n, mty), loc
      | ( Expect_test _
        | Bench _
        | Include _
        | Attribute _
        | Include_apply _
        | Default_apply _
        | Apply_rest _ ) as desc -> desc, default_loc
    in
    { txt; loc }
  ;;

  let preserve_toplevel pool av (tl : Toplevel.t) =
    match Map.find pool.toplevels tl with
    | Some orig -> Option.value (toplevel tl orig) ~default:tl
    | None ->
      let tl = Traverse.Root.toplevel av () tl in
      preserve_top_toplevel_names pool tl
  ;;

  let rec preserve_sig_item pool v (item : Module_type.Item.t) =
    match Map.find pool.sig_items item with
    | Some orig -> Option.value (sig_item item orig) ~default:item
    | None ->
      (match item.txt with
       | Apply (m, inner) ->
         let m = Traverse.macro v () m in
         let inner = preserve_sig_item pool v inner in
         { txt = Module_type.Item.Apply (m, inner); loc = inner.loc }
       | Include_apply (m, items) ->
         let m = Traverse.macro v () m in
         let items = List.map items ~f:(preserve_sig_item pool v) in
         { item with txt = Module_type.Item.Include_apply (m, items) }
       | Val _
       | Type _
       | Exception _
       | Module _
       | Module_alias _
       | Implicit_module _
       | Module_type _
       | Include _
       | Include_splice _
       | Default_apply _
       | Apply_rest _ ->
         let item = Traverse.sig_item v () item in
         let default_loc = item.loc in
         let txt, loc =
           match item.txt with
           | Val { name; mut_; ty } ->
             let name, loc =
               relocate_name_and_loc pool.val_names ~default_loc name
             in
             Module_type.Item.Val { name; mut_; ty }, loc
           | Type d ->
             let name, loc =
               relocate_name_and_loc pool.type_names ~default_loc d.name
             in
             Module_type.Item.Type { d with name }, loc
           | Exception (n, args) ->
             let n, loc =
               relocate_name_and_loc pool.exception_names ~default_loc n
             in
             Module_type.Item.Exception (n, args), loc
           | Module (n, mty) ->
             let n, loc =
               relocate_name_and_loc pool.module_names ~default_loc n
             in
             Module_type.Item.Module (n, mty), loc
           | Module_alias (n, target) ->
             let n, loc =
               relocate_name_and_loc pool.module_names ~default_loc n
             in
             Module_type.Item.Module_alias (n, target), loc
           | Implicit_module
               { name; type_params; implicit_params; mty; fallback } ->
             let name, loc =
               relocate_name_and_loc pool.module_names ~default_loc name
             in
             ( Module_type.Item.Implicit_module
                 { name; type_params; implicit_params; mty; fallback }
             , loc )
           | Module_type (n, mty) ->
             let n, loc =
               relocate_name_and_loc pool.module_type_names ~default_loc n
             in
             Module_type.Item.Module_type (n, mty), loc
           | ( Include _
             | Include_splice _
             | Apply _
             | Include_apply _
             | Default_apply _
             | Apply_rest _ ) as desc -> desc, default_loc
         in
         { txt; loc })
  ;;

  let sig_items ~origin generated =
    let pool = create_pool () in
    let cv = collect_visitor pool in
    List.iter origin ~f:(fun item ->
      collect_top_sig_item pool item;
      ignore (Traverse.sig_item cv () item : Module_type.Item.t));
    let av = apply_visitor pool in
    List.map generated ~f:(preserve_sig_item pool av)
  ;;

  let toplevels ~origin generated =
    let pool = create_pool () in
    let cv = collect_visitor pool in
    List.iter origin ~f:(fun tl ->
      collect_top_toplevel_names pool tl;
      ignore (Traverse.Root.toplevel cv () tl : Toplevel.t));
    let av = apply_visitor pool in
    List.map generated ~f:(preserve_toplevel pool av)
  ;;

  let expr ~origin generated =
    let pool = create_pool () in
    let cv = collect_visitor pool in
    ignore (Traverse.Root.expr cv () origin : Expr.t);
    let av = apply_visitor pool in
    Traverse.Root.expr av () generated
  ;;
end

let toplevels ~written generated = toplevels generated written
let preserve_sig_items = Preserve.sig_items
let preserve_toplevels = Preserve.toplevels
let preserve_expr = Preserve.expr
