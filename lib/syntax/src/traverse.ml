open! Import
open Syntax

module Splice = struct
  module Kind = struct
    type t =
      | Item
      | Sig_item
      | Type_expr
      | Type_kind
      | Expr
    [@@deriving sexp_of, compare, equal]
  end

  type t =
    { kind : Kind.t
    ; loc : Loc.t
    ; has_subs : bool
    }
  [@@deriving sexp_of]
end

module Namespace = struct
  type t =
    | Type
    | Constructor
    | Field
    | Value
    | Module
    | Module_type
  [@@deriving sexp_of, compare, equal]
end

module Members = struct
  type t =
    | Module of string
    | Struct_quote
    | Expansion
  [@@deriving sexp_of, compare, equal]
end

module Child = struct
  type t =
    { depth : int
    ; binds : string list
    ; splice : Splice.t option
    ; members : Members.t option
    }
  [@@deriving sexp_of]

  let same = { depth = 0; binds = []; splice = None; members = None }
  let binding binds = { same with binds }

  let splice kind ~loc ~has_subs =
    { same with depth = -1; splice = Some { kind; loc; has_subs } }
  ;;
end

let rec pattern_binders (p : Pattern.t) =
  match p.txt with
  | Any | Lit _ -> []
  | Var name -> [ name ]
  | Tuple ps | Array { items = ps; open_ = _ } | Construct (_, ps) ->
    List.concat_map ps ~f:pattern_binders
  | Deref p | Exception p -> pattern_binders p
  | Or (p, q) ->
    List.stable_dedup
      (pattern_binders p @ pattern_binders q)
      ~compare:String.compare
  | Record fs -> List.concat_map fs ~f:(fun (_, p) -> pattern_binders p)
  | Poly_variant (_, p) -> Option.value_map p ~default:[] ~f:pattern_binders
  | Poly_record { fields; rest } ->
    List.concat_map fields ~f:(fun (_, p) -> pattern_binders p)
    @
      (match rest with
      | Bind name -> [ name.txt ]
      | Closed | Open -> [])
;;

module Visitor_type = struct
  type 'ctx t =
    { enter : 'ctx -> Child.t -> 'ctx
    ; into_expansions : bool
    ; expr : 'ctx t -> 'ctx -> Child.t -> Expr.t -> Expr.t
    ; pattern : 'ctx t -> 'ctx -> Pattern.t -> Pattern.t
    ; type_expr : 'ctx t -> 'ctx -> Type_expr.t -> Type_expr.t
    ; toplevel : 'ctx t -> 'ctx -> Toplevel.t -> Toplevel.t
    ; decl_path :
        'ctx -> Namespace.t -> Decl_path.t Located.t -> Decl_path.t Located.t
    }
end

(* Children are mapped in source order: where a constructor has several, they
   are mapped by [let]s first, as OCaml evaluates its arguments in no set order. *)
let map = List.map
let map_snd list ~f = map list ~f:(fun (a, b) -> a, f b)

let rec type_expr (v : _ Visitor_type.t) ctx (t : Type_expr.t) : Type_expr.t =
  let sub = v.type_expr v (v.enter ctx Child.same) in
  let txt : Type_expr.desc =
    match t.txt with
    | Var _ | Wildcard -> t.txt
    | Con (p, args) ->
      let p = v.decl_path ctx Type p in
      Con (p, map args ~f:(arg v ctx))
    | Arrow (a, b) ->
      let a = sub a in
      Arrow (a, sub b)
    | Curried_arrow (a, m, b) ->
      let a = sub a in
      Curried_arrow (a, m, sub b)
    | Implicit_arrow (name, mty, b) ->
      let mty = module_type v ctx mty in
      Implicit_arrow (name, mty, sub b)
    | Tuple ts -> Tuple (map ts ~f:sub)
    | Code { inner; context } ->
      let inner = sub inner in
      Code { inner; context = row v ctx context }
    | Record r -> Record (row v ctx r)
    | Variant r -> Variant (row v ctx r)
    | Mut t -> Mut (sub t)
    | Immut t -> Immut (sub t)
    | Maybe_mut (p, t) -> Maybe_mut (p, sub t)
    | Maybe_present (p, t) -> Maybe_present (p, sub t)
    | Moded (t, m) -> Moded (sub t, m)
    | Write_mode (t, m) -> Write_mode (sub t, m)
    | Modality (t, m) -> Modality (sub t, m)
    | Constrained (t, cs) ->
      let t = sub t in
      Constrained (t, map cs ~f:(mode_constraint v ctx))
    | Recursive (t, var) -> Recursive (sub t, var)
    | Bounded (t, bounds) ->
      let t = sub t in
      Bounded (t, map bounds ~f:(bound v ctx))
    | Package mty -> Package (module_type v ctx mty)
    | Coroutine { arg; yield; ret; frame } ->
      let arg = sub arg in
      let yield = sub yield in
      let ret = sub ret in
      let frame =
        Option.map frame ~f:(function
          | Type_expr.Frame.Wildcard ability -> Type_expr.Frame.Wildcard ability
          | Type ty -> Type (sub ty))
      in
      Coroutine { arg; yield; ret; frame }
    | Unboxed_arrow { arg; ret; frame } ->
      let arg = sub arg in
      let ret = sub ret in
      let frame =
        Option.map frame ~f:(function
          | Type_expr.Frame.Wildcard ability -> Type_expr.Frame.Wildcard ability
          | Type ty -> Type (sub ty))
      in
      Unboxed_arrow { arg; ret; frame }
    | Splice e ->
      let child = Child.splice Type_expr ~loc:t.loc ~has_subs:false in
      Splice (v.expr v (v.enter ctx child) child e)
  in
  { t with txt }

and mode_constraint v ctx (c : Mode_expr.Constraint.t) : Mode_expr.Constraint.t =
  match c with
  | Row_implicit { row; sig_path } ->
    Row_implicit { row; sig_path = v.decl_path ctx Module_type sig_path }
  | Submode _ | Pointer_free _ | Unsized _ -> c

and implicit_params v ctx ps = map_snd ps ~f:(module_type v ctx)

and module_type v ctx (mty : Module_type.t) : Module_type.t =
  let txt : Module_type.desc =
    match mty.txt with
    | Path p ->
      let p = v.decl_path ctx Module_type { txt = p; loc = mty.loc } in
      Path p.txt
    | Sig items -> Sig (map items ~f:(sig_item v ctx))
    | With (inner, c) ->
      let inner = module_type v ctx inner in
      let c : Module_type.Constraint.t =
        match c with
        | With_type (mods, decl) ->
          With_type (mods, { decl with kind = type_decl_kind v ctx decl.kind })
        | With_module (lhs, path) ->
          With_module (lhs, v.decl_path ctx Module path)
      in
      With (inner, c)
    | Functor ((name, param_mty), res_mty) ->
      let param_mty = module_type v ctx param_mty in
      Functor ((name, param_mty), module_type v ctx res_mty)
  in
  { mty with txt }

and sig_item v ctx (item : Module_type.Item.t) : Module_type.Item.t =
  let sub = v.type_expr v (v.enter ctx Child.same) in
  let txt : Module_type.Item.desc =
    match item.txt with
    | Type decl -> Type { decl with kind = type_decl_kind v ctx decl.kind }
    | Val { name; mut_; ty } -> Val { name; mut_; ty = sub ty }
    | Exception (name, ts) -> Exception (name, map ts ~f:sub)
    | Module (name, mty) -> Module (name, module_type v ctx mty)
    | Module_alias (name, target) ->
      Module_alias (name, v.decl_path ctx Module target)
    | Implicit_module
        { name; type_params; implicit_params = ips; mty; fallback } ->
      let ips = implicit_params v ctx ips in
      Implicit_module
        { name
        ; type_params
        ; implicit_params = ips
        ; mty = module_type v ctx mty
        ; fallback
        }
    | Module_type (name, mty) -> Module_type (name, module_type v ctx mty)
    | Include mty -> Include (module_type v ctx mty)
    | Include_splice e ->
      let child = Child.splice Sig_item ~loc:item.loc ~has_subs:false in
      Include_splice (v.expr v (v.enter ctx child) child e)
    | Apply (m, inner) ->
      let m = macro v ctx m in
      Apply (m, sig_item v ctx inner)
    | Include_apply (m, items) ->
      let m = macro v ctx m in
      Include_apply (m, map items ~f:(sig_item v ctx))
    | Default_apply m -> Default_apply (macro v ctx m)
    | Apply_rest m -> Apply_rest (macro v ctx m)
  in
  { item with txt }

and macro v ctx (m : Macro.t) : Macro.t =
  let txt : Macro.desc =
    match m.txt with
    | Path p -> Path (v.decl_path ctx Value p)
    | Expr e -> Expr (v.expr v (v.enter ctx Child.same) Child.same e)
  in
  { m with txt }

and type_decl_kind v ctx (kind : Type_decl.Kind.t) : Type_decl.Kind.t =
  let sub = v.type_expr v (v.enter ctx Child.same) in
  match kind with
  | Malformed kind -> Malformed (type_decl_kind v ctx kind)
  | Variant cs -> Variant (map_snd cs ~f:(map ~f:sub))
  | Record fs -> Record (map_snd fs ~f:sub)
  | Alias t -> Alias (sub t)
  | Abstract -> Abstract
  | Abstract_unsized -> Abstract_unsized
  | Splice e ->
    let child = Child.splice Type_kind ~loc:e.loc ~has_subs:false in
    Splice { e with txt = v.expr v (v.enter ctx child) child e.txt }

and row v ctx (r : Type_expr.row) : Type_expr.row =
  match r.txt with
  | Empty | Var _ -> r
  | Extend (n, t, rest) ->
    let t = v.type_expr v (v.enter ctx Child.same) t in
    { r with txt = Extend (n, t, row v ctx rest) }
  | Absent (n, rest) -> { r with txt = Absent (n, row v ctx rest) }

and bound v ctx (b : Type_expr.Bound.t) : Type_expr.Bound.t =
  let sub = v.type_expr v (v.enter ctx Child.same) in
  let txt : Type_expr.Bound.desc =
    match b.txt with
    | Row_bound { lower; upper; except; locks } ->
      Row_bound
        { lower = row v ctx lower; upper = row v ctx upper; except; locks }
    | Presence_bound _ -> b.txt
    | Equal { guard; left; right } ->
      let left = sub left in
      Equal { guard; left; right = sub right }
    | Assign { guard; name; ty; inner; outer; locks } ->
      Assign { guard; name; ty = sub ty; inner; outer; locks }
  in
  { b with txt }

and arg v ctx : Type_expr.arg -> Type_expr.arg = function
  | Ty t -> Ty (v.type_expr v (v.enter ctx Child.same) t)
  | Row r -> Row (row v ctx r)
  | Mode _ as arg -> arg
;;

let annot (v : _ Visitor_type.t) ctx annot =
  Annot.map annot ~f:(v.type_expr v (v.enter ctx Child.same))
;;

let bindings v ctx bs = map_snd bs ~f:(annot v ctx)

let binder_name (b : Binder.t) =
  match b with
  | Name n -> [ n.txt ]
  | Wildcard _ -> []
;;

let binding_names bs = List.concat_map bs ~f:(fun (b, _) -> binder_name b)

let pattern (v : _ Visitor_type.t) ctx (p : Pattern.t) : Pattern.t =
  let sub = v.pattern v (v.enter ctx Child.same) in
  let txt : Pattern.desc =
    match p.txt with
    | Any | Var _ | Lit _ -> p.txt
    | Tuple ps -> Tuple (map ps ~f:sub)
    | Array { items; open_ } -> Array { items = map items ~f:sub; open_ }
    | Deref p -> Deref (sub p)
    | Construct (c, ps) ->
      let c = v.decl_path ctx Constructor c in
      Construct (c, map ps ~f:sub)
    | Record fs ->
      Record
        (map fs ~f:(fun (f, p) ->
           let f = v.decl_path ctx Field f in
           f, sub p))
    | Poly_variant (n, p) -> Poly_variant (n, Option.map p ~f:sub)
    | Poly_record { fields; rest } ->
      Poly_record { fields = map_snd fields ~f:sub; rest }
    | Exception p -> Exception (sub p)
    | Or (p, q) -> Or (sub p, sub q)
  in
  { p with txt }
;;

let rec expr (v : _ Visitor_type.t) ctx (e : Expr.t) : Expr.t =
  let child child e = v.expr v (v.enter ctx child) child e in
  let sub = child Child.same in
  let annot = annot v ctx in
  let decl_path = v.decl_path ctx in
  let fields =
    map ~f:(fun (p, e) ->
      let p = decl_path Field p in
      p, sub e)
  in
  let poly_fields = map_snd ~f:sub in
  let txt : Expr.desc =
    match e.txt with
    | Lit _ | Expect _ | Antiquote _ | Error -> e.txt
    | Var (p, a) ->
      let p = decl_path Value { txt = p; loc = e.loc } in
      Var (p.txt, annot a)
    | App (a, b) ->
      let a = sub a in
      App (a, sub b)
    | Implicit_app (f, mod_path) ->
      let f = sub f in
      Implicit_app (f, decl_path Module mod_path)
    | Let (n, ips, bs, a, value, body) ->
      let ips' = implicit_params v ctx ips in
      let bs' = bindings v ctx bs in
      let a = annot a in
      let value =
        child (Child.binding (binder_name n @ binding_names bs)) value
      in
      Let (n, ips', bs', a, value, child (Child.binding (binder_name n)) body)
    | Let_nonrec (n, ips, bs, a, value, body) ->
      let ips' = implicit_params v ctx ips in
      let bs' = bindings v ctx bs in
      let a = annot a in
      let value = child (Child.binding (binding_names bs)) value in
      Let_nonrec
        (n, ips', bs', a, value, child (Child.binding (binder_name n)) body)
    | Let_mut (n, a, value, body) ->
      let a = annot a in
      let value = sub value in
      Let_mut (n, a, value, child (Child.binding (binder_name n)) body)
    | Seq (first, second) ->
      let first = sub first in
      Seq (first, sub second)
    | Assign (p, value) ->
      let p = decl_path Value p in
      Assign (p, sub value)
    | Store (target, value) ->
      let target = sub target in
      Store (target, sub value)
    | Fun (ips, bs, body) ->
      let ips' = implicit_params v ctx ips in
      let bs' = bindings v ctx bs in
      Fun (ips', bs', child (Child.binding (binding_names bs)) body)
    | Splice { expr = spliced; subs } ->
      let spliced =
        child
          (Child.splice Expr ~loc:e.loc ~has_subs:(Option.is_some subs))
          spliced
      in
      Splice
        { expr = spliced
        ; subs = Option.map subs ~f:(map_snd ~f:(fun e -> Option.map e ~f:sub))
        }
    | Quote q -> Quote (child { Child.same with depth = 1 } q)
    | Struct_quote ts ->
      Struct_quote
        (members
           v
           ctx
           ts
           { Child.same with depth = 1; members = Some Struct_quote })
    | Tuple es -> Tuple (map es ~f:sub)
    | Array es -> Array (map es ~f:sub)
    | Index (arr, idx) ->
      let arr = sub arr in
      Index (arr, sub idx)
    | Index_set (arr, idx, value) ->
      let arr = sub arr in
      let idx = sub idx in
      Index_set (arr, idx, sub value)
    | Deref e -> Deref (sub e)
    | Addr e -> Addr (sub e)
    | Offset steps ->
      Offset
        (map steps ~f:(fun (step : Offset_step.t) : Offset_step.t ->
           match step with
           | Field p -> Field (decl_path Field p)
           | Poly_field _ -> step))
    | At_offset (place, offset) ->
      let place = sub place in
      At_offset (place, sub offset)
    | Construct (c, es) ->
      let c = decl_path Constructor c in
      Construct (c, map es ~f:sub)
    | Record fs -> Record (fields fs)
    | Field (e, p) ->
      let e = sub e in
      Field (e, decl_path Field p)
    | Record_update (e, fs) ->
      let e = sub e in
      Record_update (e, fields fs)
    | Type t -> Type (v.type_expr v (v.enter ctx Child.same) t)
    | Match (e, cases) ->
      let e = sub e in
      Match
        ( e
        , map cases ~f:(fun (p, body) ->
            let p = v.pattern v (v.enter ctx Child.same) p in
            p, child (Child.binding (pattern_binders p)) body) )
    | Poly_record fs -> Poly_record (poly_fields fs)
    | Poly_field (e, n) -> Poly_field (sub e, n)
    | Poly_extend (fs, e) ->
      let fs = poly_fields fs in
      Poly_extend (fs, sub e)
    | Poly_restrict (e, n) -> Poly_restrict (sub e, n)
    | Poly_update (e, fs) ->
      let e = sub e in
      Poly_update (e, poly_fields fs)
    | Poly_variant (n, e) -> Poly_variant (n, Option.map e ~f:sub)
    | Stack e -> Stack (sub e)
    | Exclave e -> Exclave (sub e)
    | Region e -> Region (sub e)
    | Nontail e -> Nontail (sub e)
    | Attributed (e, a) -> Attributed (sub e, a)
    | Annotated (e, a) ->
      let e = sub e in
      Annotated (e, annot a)
    | Forget (names, e) ->
      let hidden = List.map names ~f:(fun (n : Name.t) -> n.txt) in
      Forget (names, child (Child.binding hidden) e)
    | Pack (me, mty) ->
      let me = module_expr v ctx me in
      Pack (me, Option.map mty ~f:(module_type v ctx))
    | Let_module { name; mty; mod_expr; body; implicit_ } ->
      let mty = Option.map mty ~f:(module_type v ctx) in
      let mod_expr = module_expr ~module_name:name.txt v ctx mod_expr in
      Let_module { name; mty; mod_expr; body = sub body; implicit_ }
    | In_viewpoint { viewpoint; sealed_ty; expr } ->
      In_viewpoint { viewpoint; sealed_ty; expr = sub expr }
    | Apply_macro (m, inner) ->
      let m = macro v ctx m in
      Apply_macro (m, sub inner)
    | Coroutine { arg; arg_annot; ret_annot; body; unboxed_closure } ->
      let arg = v.pattern v (v.enter ctx Child.same) arg in
      let arg_annot = annot arg_annot in
      let ret_annot =
        Option.map ret_annot ~f:(v.type_expr v (v.enter ctx Child.same))
      in
      let body = child (Child.binding (pattern_binders arg)) body in
      Coroutine { arg; arg_annot; ret_annot; body; unboxed_closure }
    | Yield inner -> Yield (sub inner)
    | Yield_from (co, arg) ->
      let co = sub co in
      Yield_from (co, sub arg)
  in
  { e with txt }

and module_expr ?module_name v ctx (me : Module_expr.t) : Module_expr.t =
  let sub = v.expr v (v.enter ctx Child.same) Child.same in
  let txt : Module_expr.desc =
    match me.txt with
    | Struct ts ->
      let child =
        match module_name with
        | Some name -> { Child.same with members = Some (Module name) }
        | None -> Child.same
      in
      Struct (members v ctx ts child)
    | Path p -> Path (v.decl_path ctx Module p)
    | Apply (f, arg) ->
      let f = module_expr v ctx f in
      Apply (f, module_expr v ctx arg)
    | Unpack (e, mty) ->
      let e = sub e in
      Unpack (e, Option.map mty ~f:(module_type v ctx))
    | Constrained (inner, mty) ->
      let inner = module_expr ?module_name v ctx inner in
      Constrained (inner, module_type v ctx mty)
  in
  { me with txt }

and members v ctx ts (child : Child.t) =
  map ts ~f:(v.toplevel v (v.enter ctx child))

and toplevel (v : _ Visitor_type.t) ctx (t : Toplevel.t) : Toplevel.t =
  let child child e = v.expr v (v.enter ctx child) child e in
  let sub = child Child.same in
  let type_expr = v.type_expr v (v.enter ctx Child.same) in
  let annot = annot v ctx in
  let item e = child (Child.splice Item ~loc:t.loc ~has_subs:false) e in
  let expansion =
    Option.map ~f:(fun (expansion : _ Located.t) ->
      if v.into_expansions
      then
        { expansion with
          txt =
            members
              v
              ctx
              expansion.txt
              { Child.same with members = Some Expansion }
        }
      else expansion)
  in
  let txt : Toplevel.desc =
    match t.txt with
    | Let (n, ips, bs, a, body) ->
      let ips' = implicit_params v ctx ips in
      let bs' = bindings v ctx bs in
      let a = annot a in
      Let (n, ips', bs', a, child (Child.binding (binding_names bs)) body)
    | Let_nonrec (n, ips, bs, a, body) ->
      let ips' = implicit_params v ctx ips in
      let bs' = bindings v ctx bs in
      let a = annot a in
      Let_nonrec (n, ips', bs', a, child (Child.binding (binding_names bs)) body)
    | Let_mut (n, a, body) ->
      let a = annot a in
      Let_mut (n, a, sub body)
    | Type { name; params; kind; nonrec_ } ->
      let rec decl_kind : Type_decl.Kind.t -> Type_decl.Kind.t = function
        | Malformed kind -> Malformed (decl_kind kind)
        | Variant cs -> Variant (map_snd cs ~f:(map ~f:type_expr))
        | Record fs -> Record (map_snd fs ~f:type_expr)
        | Alias t -> Alias (type_expr t)
        | Abstract -> Abstract
        | Abstract_unsized -> Abstract_unsized
        | Splice e ->
          Splice
            { e with
              txt =
                child (Child.splice Type_kind ~loc:e.loc ~has_subs:false) e.txt
            }
      in
      Type { name; params; kind = decl_kind kind; nonrec_ }
    | Exception (n, ts) -> Exception (n, map ts ~f:type_expr)
    | External { name; ty; symbol } ->
      External { name; ty = type_expr ty; symbol }
    | Malformed_exception (n, ts) -> Malformed_exception (n, map ts ~f:type_expr)
    | Module (n, ts) ->
      Module
        (n, members v ctx ts { Child.same with members = Some (Module n.txt) })
    | Module_alias (n, mty, target) ->
      let mty = Option.map mty ~f:(module_type v ctx) in
      Module_alias (n, mty, v.decl_path ctx Module target)
    | Sealed_module (n, s, Interface_stub) ->
      Sealed_module (n, module_type v ctx s, Interface_stub)
    | Sealed_module (n, s, Struct ts) ->
      let s = module_type v ctx s in
      Sealed_module
        ( n
        , s
        , Struct
            (members v ctx ts { Child.same with members = Some (Module n.txt) })
        )
    | Module_type (n, s) -> Module_type (n, module_type v ctx s)
    | Functor { name; params; result; body } ->
      let params = map_snd params ~f:(module_type v ctx) in
      let result = Option.map result ~f:(module_type v ctx) in
      Functor
        { name
        ; params
        ; result
        ; body =
            members
              v
              ctx
              body
              { Child.same with members = Some (Module name.txt) }
        }
    | Module_apply { name; mty; functor_; args } ->
      let mty = Option.map mty ~f:(module_type v ctx) in
      let functor_ = v.decl_path ctx Module functor_ in
      let args =
        List.map args ~f:(function
          | Module_arg.Arg_path p ->
            Module_arg.Arg_path (v.decl_path ctx Module p)
          | Arg_struct ts ->
            Module_arg.Arg_struct
              { ts with
                txt =
                  members
                    v
                    ctx
                    ts.txt
                    { Child.same with members = Some (Module name.txt) }
              })
      in
      Module_apply { name; mty; functor_; args }
    | Implicit_module { name; type_params; implicit_params = ips; mty; rhs } ->
      let ips = implicit_params v ctx ips in
      let mty = Option.map mty ~f:(module_type v ctx) in
      let rhs : Implicit_module_rhs.t =
        match rhs with
        | Implicit_struct ts ->
          Implicit_struct
            (members
               v
               ctx
               ts
               { Child.same with members = Some (Module name.txt) })
        | Implicit_alias target ->
          Implicit_alias (v.decl_path ctx Module target)
        | Implicit_apply { functor_; args } ->
          let functor_ = v.decl_path ctx Module functor_ in
          let args =
            List.map args ~f:(function
              | Module_arg.Arg_path p ->
                Module_arg.Arg_path (v.decl_path ctx Module p)
              | Arg_struct ts ->
                Module_arg.Arg_struct
                  { ts with
                    txt =
                      members
                        v
                        ctx
                        ts.txt
                        { Child.same with members = Some (Module name.txt) }
                  })
          in
          Implicit_apply { functor_; args }
      in
      Implicit_module { name; type_params; implicit_params = ips; mty; rhs }
    | Module_splice (n, e, x) ->
      let e = item e in
      Module_splice (n, e, expansion x)
    | Include (e, x) ->
      let e = item e in
      Include (e, expansion x)
    | Expect_test { name; body } -> Expect_test { name; body = sub body }
    | Bench { name; param; body } ->
      let param =
        Option.map param ~f:(fun (p : Bench_param.t) ->
          { p with args = map p.args ~f:sub })
      in
      let binds =
        Option.value_map param ~default:[] ~f:(fun p -> [ p.name.txt ])
      in
      Bench { name; param; body = child (Child.binding binds) body }
    | Attributed (item, a) -> Attributed (v.toplevel v ctx item, a)
    | Attribute _ -> t.txt
    | Apply (m, item) ->
      let m = macro v ctx m in
      Apply (m, v.toplevel v ctx item)
    | Include_apply (m, items) ->
      let m = macro v ctx m in
      Include_apply (m, map items ~f:(v.toplevel v ctx))
    | Default_apply m -> Default_apply (macro v ctx m)
    | Apply_rest m -> Apply_rest (macro v ctx m)
  in
  { t with txt }
;;

module Visitor = struct
  include Visitor_type

  let default ~enter ~into_expansions : _ t =
    { enter
    ; into_expansions
    ; expr = (fun v ctx _ e -> expr v ctx e)
    ; pattern
    ; type_expr
    ; toplevel
    ; decl_path = (fun _ _ p -> p)
    }
  ;;
end

module Root = struct
  let expr (v : _ Visitor_type.t) ctx e = v.expr v ctx Child.same e
  let type_expr (v : _ Visitor_type.t) ctx t = v.type_expr v ctx t
  let sig_item (v : _ Visitor_type.t) ctx item = sig_item v ctx item
  let toplevel (v : _ Visitor_type.t) ctx t = v.toplevel v ctx t
end
