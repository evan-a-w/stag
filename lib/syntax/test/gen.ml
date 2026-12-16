open! Import
open Syntax

let loc txt = Located.create txt

type t =
  { random : Random.State.t
  ; mutable size : int
  ; deep : bool (** Whether to take the recursive choices while size is left. *)
  }

let int t n = Random.State.int t.random n
let bool t = Random.State.bool t.random
let pick t xs = List.nth_exn xs (int t (List.length xs))

let list t ~min ~max f =
  List.init (min + int t (max - min + 1)) ~f:(fun _ -> f t)
;;

(* Each choice is weighted, and the recursive ones are only taken while there is
   size left, which they use up. *)
let choose t ~leaves ~nodes =
  if t.size <= 0 || ((not t.deep) && int t 4 = 0)
  then (pick t leaves) t
  else (
    t.size <- t.size - 1;
    (pick t nodes) t)
;;

let lident t =
  pick t [ "x"; "y"; "long_name"; "f"; "x'"; "_x"; "in_"; "letx"; "with'" ]
;;

let uident t = pick t [ "A"; "B"; "Some_constructor"; "A'"; "B_" ]
let label t = loc (pick t [ "a"; "b"; "long_label"; "A"; "Some_tag"; "_x'" ])
let name t = loc (lident t)

(* [_] too, so that [let _ = a in b] is checked to stay apart from [a; b]. *)
let binder t : Binder.t =
  if int t 4 = 0 then Wildcard Loc.none else Name (name t)
;;

let path t ~last =
  Path.of_list_exn
    (List.init (int t 3 / 2) ~f:(fun _ -> pick t [ "M"; "N" ]) @ [ last t ])
;;

(* Root or not by the path's hash, keeping the random sequence as it was before
   root paths. *)
let decl_path t ~last =
  let path = path t ~last in
  if String.hash (Path.to_string path) % 3 = 0
  then Decl_path.Root path
  else Path path
;;

let string t =
  pick
    t
    [ ""
    ; "s"
    ; "a\"b\\c\n\t\001é"
    ; "|}"
    ; "{|"
    ; "a |x} b |} c"
    ; "\r\n"
    ; "\255\254 bytes"
    ; "a long string literal"
    ; "\n\nleading and trailing blank lines\n\n"
    ; "\n  indented\n    more\n  less\n"
    ; "line one\nline two"
    ]
;;

(* Of the attributes the parser accepts in any position: [warning], with specs
   needing escapes or written with spaces, tabs, newlines and commas. *)
let attribute t : Attribute.t =
  { name = loc "warning"
  ; payload =
      Some
        (loc
           (pick
              t
              [ "-unused-arm"
              ; "@unused-arm +non-exhaustive"
              ; "-all"
              ; "+all,-unused-arm"
              ; "\t@all ,\n -non-exhaustive\n"
              ]))
  }
;;

(* Unlocated, as the rest. *)
let list_items items = List.map items ~f:(fun item -> Loc.none, item)

let lit t : Lit.t =
  pick
    t
    [ Lit.Int 0L
    ; Int 42L
    ; Int (-1L)
    ; Int Int64.min_value
    ; Int Int64.max_value
    ; Bool true
    ; Bool false
    ; String (string t)
    ; Char (Char.of_int_exn (int t 256))
    ; Unit
    ]
;;

let rec row ?(label = label) t ~entry : Type_expr.row =
  loc
    (match int t 5 with
     | 0 -> Type_expr.Empty
     | 1 -> Var (loc "r")
     | 2 -> Absent (label t, row ~label t ~entry)
     | 3 ->
       let entry' = entry t in
       Extend
         ( label t
         , loc (Type_expr.Maybe_present (loc (pick t [ "p"; "q" ]), entry'))
         , row ~label t ~entry )
     | _ -> Extend (label t, entry t, row ~label t ~entry))

and mode_atoms t : Mode_expr.Atom.t list =
  List.filter_map
    [ [ Mode_expr.Atom.Global; Regional; Local ]
    ; [ Const; Portable; Nonportable ]
    ; [ Static; Gc; External ]
    ]
    ~f:(fun atoms -> Option.some_if (bool t) (pick t atoms))
  |> function
  | [] -> [ Mode_expr.Atom.Local ]
  | atoms -> atoms

and mode_expr t : Mode_expr.t =
  loc
    (if int t 4 = 0
     then Mode_expr.Var (Named (pick t [ "m"; "n" ]))
     else Atoms (mode_atoms t))

and var_bound t : Mode_expr.Var_bound.t =
  let named () = Mode_expr.Var_name.Named (pick t [ "m"; "n"; "p" ]) in
  let axis () = pick t Mode_expr.Axis.[ Stage; Provenance; Locality; Access ] in
  if bool t
  then (
    let target : Mode_expr.Var_bound.Target.t =
      match int t 3 with
      | 0 -> Atoms (mode_atoms t)
      | 1 -> Var (named ())
      | _ -> Axis (axis (), [ named () ])
    in
    At_most target)
  else (
    let target : Mode_expr.Var_bound.Target.t =
      match int t 3 with
      | 0 -> Atoms (mode_atoms t)
      | 1 -> Var (named ())
      | _ -> Axis (axis (), list t ~min:1 ~max:3 (fun _ -> named ()))
    in
    At_least target)

(* A mode after [@], which may also be [exclave(m)], bounds, or inline var
   bounds. *)
and side_mode t : Mode_expr.t =
  match int t 7 with
  | 0 -> loc (Mode_expr.Exclave (side_mode t))
  | 1 ->
    let bound t : Mode_expr.Bound.t =
      if bool t then At_most (mode_atoms t) else At_least (mode_atoms t)
    in
    loc
      (Mode_expr.Bounded
         (Option.some_if (bool t) (side_mode t), list t ~min:1 ~max:2 bound))
  | 2 ->
    let name : Mode_expr.Var_name.t =
      if bool t then Named (pick t [ "m"; "n" ]) else Anonymous
    in
    loc (Mode_expr.Var_bounded (name, list t ~min:1 ~max:2 var_bound))
  | _ -> mode_expr t

and moded t : Type_expr.t =
  let ty = type_expr t in
  if int t 3 = 0 then loc (Type_expr.Moded (ty, side_mode t)) else ty

and maybe_modality t : Type_expr.t =
  let ty = type_expr t in
  if int t 4 = 0 then loc (Type_expr.Modality (ty, mode_expr t)) else ty

and annot t : Annot.t =
  { ty = Option.some_if (bool t) (annot_type t)
  ; mode = Option.some_if (int t 3 = 0) (side_mode t)
  }

(* An annotation's type, maybe with mode constraints. *)
and annot_type t : Type_expr.t =
  let ty = type_expr t in
  if int t 3 = 0
  then (
    let var () = loc (Mode_expr.Var (Named (pick t [ "m"; "n" ]))) in
    let submode () : Mode_expr.Term.t * Mode_expr.Term.t =
      let on axis : Mode_expr.Term.t = Axis (axis, var ()) in
      match int t 7 with
      | 0 -> Mode (var ()), Mode (mode_expr t)
      | 1 -> Mode (mode_expr t), Mode (var ())
      | 2 -> Mode (var ()), Mode (var ())
      | 3 ->
        let axis = pick t [ Mode_expr.Axis.Stage; Locality; Provenance ] in
        on axis, on axis
      | 4 ->
        let axis = pick t [ Mode_expr.Axis.Stage; Locality; Provenance ] in
        Axis_join (axis, list t ~min:2 ~max:3 (fun _ -> var ())), on axis
      | _ ->
        (* Functions nested up to three deep, each of a term on its axis. *)
        let rec left (axis : Mode_expr.Axis.t) depth : Mode_expr.Term.t =
          match int t (if depth = 0 then 1 else 3) with
          | 1 ->
            let atom =
              pick
                t
                (List.filter Mode_expr.Atom.all ~f:(fun atom ->
                   Mode_expr.Axis.equal (Mode_expr.Atom.axis atom) axis))
            in
            Meet (left axis (depth - 1), atom)
          | 2 when Mode_expr.Axis.equal axis Locality ->
            Release (left axis (depth - 1))
          | _ -> on axis
        in
        let rec right (axis : Mode_expr.Axis.t) depth : Mode_expr.Term.t =
          match axis, int t (if depth = 0 then 1 else 2) with
          | Provenance, 1 -> Static_if_const (right Stage (depth - 1))
          | Stage, 1 -> Const_if_static (right Provenance (depth - 1))
          | _ -> on axis
        in
        let axis = pick t [ Mode_expr.Axis.Stage; Locality; Provenance ] in
        left axis 3, right axis 3
    in
    let layout_var () : Mode_expr.Layout_var.t =
      pick t Mode_expr.Layout_var.[ Ty "a"; Ty "b"; Row "r" ]
    in
    let constraint_ () : Mode_expr.Constraint.t =
      match int t 10 with
      | 0 -> Pointer_free (layout_var ())
      | 1 -> Unsized (layout_var ())
      | 2 ->
        Row_implicit
          { row = pick t [ "r"; "s" ]
          ; sig_path = loc (decl_path t ~last:uident)
          }
      | _ ->
        let lower, upper = submode () in
        Submode { lower; upper }
    in
    loc
      (Type_expr.Constrained
         (ty, List.init (1 + int t 2) ~f:(fun _ -> constraint_ ()))))
  else ty

and type_expr t : Type_expr.t =
  let unit =
    loc (Type_expr.Con (loc (Decl_path.Root (Path.name "unit")), []))
  in
  loc
    (choose
       t
       ~leaves:
         [ (fun t : Type_expr.desc -> Var (pick t [ "a"; "b" ]))
         ; (fun t -> Con (loc (decl_path t ~last:lident), []))
         ; (fun _ -> Tuple [])
         ]
       ~nodes:
         [ (fun t ->
             Con
               ( loc (decl_path t ~last:lident)
               , list t ~min:1 ~max:3 (fun t : Type_expr.arg ->
                   match int t 5 with
                   | 0 | 1 -> Ty (type_expr t)
                   | 2 -> Ty (maybe_modality t)
                   | 3 -> Row (row t ~entry:type_expr)
                   | _ ->
                     (* One atom would read back as a type. *)
                     Mode
                       (loc
                          (Mode_expr.Atoms
                             [ pick
                                 t
                                 [ Mode_expr.Atom.Const; Portable; Nonportable ]
                             ; pick t [ Mode_expr.Atom.Static; Gc; External ]
                             ]))) ))
         ; (fun t -> Arrow (moded t, moded t))
         ; (fun t -> Curried_arrow (moded t, side_mode t, moded t))
         ; (fun t ->
             Implicit_arrow (loc (uident t), simple_module_type t, moded t))
         ; (fun t ->
             Coroutine
               { arg = moded t
               ; yield = moded t
               ; ret = moded t
               ; frame = frame_opt t
               })
         ; (fun t ->
             Unboxed_arrow { arg = moded t; ret = moded t; frame = frame_opt t })
         ; (fun t -> Tuple (list t ~min:2 ~max:3 type_expr))
         ; (fun t ->
             Code
               { inner = type_expr t
               ; context =
                   row ~label:name t ~entry:(fun t ->
                     match int t 7 with
                     | 0 -> loc (Type_expr.Mut (type_expr t))
                     | 1 -> loc (Type_expr.Immut (type_expr t))
                     | 2 ->
                       loc
                         (Type_expr.Maybe_mut
                            (loc (pick t [ "p"; "q" ]), type_expr t))
                     | _ -> type_expr t)
               })
         ; (fun t -> Record (row t ~entry:type_expr))
         ; (fun t ->
             Variant
               (row t ~entry:(fun t -> if bool t then unit else type_expr t)))
         ; (fun t -> Recursive (type_expr t, loc (pick t [ "a"; "b" ])))
         ; (fun t -> Splice (expr t))
         ])

and frame_opt t : Type_expr.Frame.t option =
  match int t 4 with
  | 0 -> None
  | 1 -> Some (Wildcard (pick t [ Frame_ability.Opaque; Free; Copy ]))
  | 2 -> Some (Type (loc (Var (pick t [ "k"; "f" ]) : Type_expr.desc)))
  | _ ->
    Some
      (Type
         (loc
            (Type_expr.Con
               (loc (decl_path t ~last:(if bool t then uident else lident)), []))))

and pattern t : Pattern.t =
  loc
    (choose
       t
       ~leaves:
         [ (fun _ -> Pattern.Any)
         ; (fun t -> Var (lident t))
         ; (fun t -> Lit (lit t))
         ; (fun t -> Construct (loc (decl_path t ~last:uident), []))
         ; (fun t -> Poly_variant (label t, None))
         ; (fun _ -> Construct (loc List_literal.nil, []))
         ; (fun _ -> Pattern.Array { items = []; open_ = false })
         ; (fun _ -> Pattern.Array { items = []; open_ = true })
         ]
       ~nodes:
         [ (fun t -> Tuple (list t ~min:2 ~max:3 pattern))
         ; (fun t ->
             Pattern.Array
               { items = list t ~min:1 ~max:3 pattern; open_ = bool t })
         ; (fun t ->
             (List_literal.pattern
                ~items:(list_items (list t ~min:1 ~max:4 pattern))
                ~close:Loc.none)
               .txt)
         ; (fun t ->
             Construct (loc List_literal.cons, [ pattern t; pattern t ]))
         ; (fun t -> Construct (loc (decl_path t ~last:uident), [ pattern t ]))
         ; (fun t ->
             Construct
               (loc (decl_path t ~last:uident), list t ~min:2 ~max:3 pattern))
         ; (fun t -> Poly_variant (label t, Some (pattern t)))
         ; (fun t ->
             Record
               (list t ~min:1 ~max:3 (fun t ->
                  loc (decl_path t ~last:lident), pattern t)))
         ; (fun t ->
             Poly_record
               { fields = list t ~min:0 ~max:3 (fun t -> label t, pattern t)
               ; rest = pick t [ Pattern.Rest.Closed; Open; Bind (name t) ]
               })
         ; (fun t -> Exception (pattern t))
         ; (fun t -> Or (pattern t, pattern t))
         ])

and simple_module_type t : Module_type.t =
  loc (Module_type.Path (decl_path t ~last:uident))

and implicit_param t : Implicit_param.t = loc (uident t), simple_module_type t

and implicit_params t : Implicit_param.t list =
  if int t 4 = 0 then list t ~min:1 ~max:2 implicit_param else []

and binding t : Binding.t = binder t, annot t

and macro t : Macro.t =
  loc
    (match int t 3 with
     | 0 -> Macro.Path (loc (Decl_path.Path (path t ~last:lident)))
     | 1 -> Macro.Path (loc (Decl_path.Root (path t ~last:lident)))
     | _ -> Macro.Expr (expr t))

and expr t : Expr.t =
  loc
    (choose
       t
       ~leaves:
         [ (fun t -> Expr.Lit (lit t))
         ; (fun t -> Var (decl_path t ~last:lident, Annot.none))
         ; (fun t ->
             Var
               ( decl_path t ~last:lident
               , if bool t
                 then { ty = Some (annot_type t); mode = None }
                 else { ty = None; mode = Some (mode_expr t) } ))
         ; (fun t -> Construct (loc (decl_path t ~last:uident), []))
         ; (fun t -> Poly_variant (label t, None))
         ; (fun t -> Expect (loc (string t)))
         ; (fun _ -> Poly_record [])
         ; (fun _ -> Construct (loc List_literal.nil, []))
         ; (fun _ -> Expr.Array [])
         ]
       ~nodes:
         [ (fun t -> App (expr t, expr t))
         ; (fun t -> App (expr t, expr t))
         ; (fun t -> Implicit_app (expr t, loc (decl_path t ~last:uident)))
         ; (fun t -> Expr.Array (list t ~min:1 ~max:3 expr))
         ; (fun t -> Expr.Index (expr t, expr t))
         ; (fun t -> Expr.Index_set (expr t, expr t, expr t))
         ; (fun t ->
             Let
               ( binder t
               , implicit_params t
               , list t ~min:0 ~max:2 binding
               , annot t
               , expr t
               , expr t ))
         ; (fun t ->
             Let_nonrec
               ( binder t
               , implicit_params t
               , list t ~min:0 ~max:2 binding
               , annot t
               , expr t
               , expr t ))
         ; (fun t -> Seq (expr t, expr t))
         ; (fun t -> Let_mut (Name (name t), annot t, expr t, expr t))
         ; (fun t ->
             let inner =
               loc
                 (Expr.Let
                    ( binder t
                    , implicit_params t
                    , list t ~min:0 ~max:2 binding
                    , annot t
                    , expr t
                    , expr t ))
             in
             let inner =
               if bool t then loc (Expr.Apply_macro (macro t, inner)) else inner
             in
             Apply_macro (macro t, inner))
         ; (fun t -> Assign (loc (decl_path t ~last:lident), expr t))
         ; (fun t -> Store (loc (Expr.Deref (expr t)), expr t))
         ; (fun t ->
             Store
               ( loc
                   (Expr.Field
                      (loc (Expr.Deref (expr t)), loc (decl_path t ~last:lident)))
               , expr t ))
         ; (fun t ->
             Store
               ( loc (Expr.Poly_field (loc (Expr.Deref (expr t)), label t))
               , expr t ))
         ; (fun t ->
             let ips = implicit_params t in
             let min = if List.is_empty ips then 1 else 0 in
             Fun (ips, list t ~min ~max:2 binding, expr t))
         ; (fun t ->
             Splice
               { expr = expr t
               ; subs =
                   Option.some_if
                     (bool t)
                     (list t ~min:0 ~max:2 (fun t ->
                        name t, Option.some_if (bool t) (expr t)))
               })
         ; (fun t -> Quote (expr t))
         ; (fun t -> Type (type_expr t))
         ; (fun t -> Tuple (list t ~min:2 ~max:3 expr))
         ; (fun t ->
             (List_literal.expr
                ~items:(list_items (list t ~min:1 ~max:4 expr))
                ~close:Loc.none)
               .txt)
         ; (fun t -> Construct (loc List_literal.cons, [ expr t; expr t ]))
         ; (fun t -> Construct (loc (decl_path t ~last:uident), [ expr t ]))
         ; (fun t ->
             Construct
               (loc (decl_path t ~last:uident), list t ~min:2 ~max:3 expr))
         ; (fun t ->
             Record
               (list t ~min:1 ~max:3 (fun t ->
                  loc (decl_path t ~last:lident), expr t)))
         ; (fun t -> Field (expr t, loc (decl_path t ~last:lident)))
         ; (fun t ->
             Record_update
               ( expr t
               , list t ~min:1 ~max:3 (fun t ->
                   loc (decl_path t ~last:lident), expr t) ))
         ; (fun t ->
             Match (expr t, list t ~min:1 ~max:3 (fun t -> pattern t, expr t)))
         ; (fun t ->
             Poly_record (list t ~min:1 ~max:3 (fun t -> label t, expr t)))
         ; (fun t -> Poly_field (expr t, label t))
         ; (fun t ->
             Poly_extend
               (list t ~min:1 ~max:3 (fun t -> label t, expr t), expr t))
         ; (fun t -> Poly_restrict (expr t, label t))
         ; (fun t ->
             Poly_update
               (expr t, list t ~min:1 ~max:3 (fun t -> label t, expr t)))
         ; (fun t -> Poly_variant (label t, Some (expr t)))
         ; (fun t -> Struct_quote (list t ~min:0 ~max:3 toplevel))
         ; (fun t -> Stack (expr t))
         ; (fun t -> Exclave (expr t))
         ; (fun t -> Region (expr t))
         ; (fun t -> Yield (expr t))
         ; (fun t -> Yield_from (expr t, expr t))
         ; (fun t ->
             Coroutine
               { arg = pattern t
               ; arg_annot =
                   (if bool t
                    then Annot.none
                    else if bool t
                    then { ty = Some (annot_type t); mode = None }
                    else { ty = None; mode = Some (mode_expr t) })
               ; ret_annot = Option.some_if (bool t) (moded t)
               ; body = expr t
               ; unboxed_closure = bool t
               })
         ; (fun t -> Nontail (loc (Expr.App (expr t, expr t))))
         ; (fun t ->
             Annotated
               ( loc (Expr.App (expr t, expr t))
               , if bool t
                 then { ty = Some (annot_type t); mode = None }
                 else { ty = None; mode = Some (mode_expr t) } ))
         ; (fun t -> Forget (list t ~min:1 ~max:3 name, expr t))
         ; (fun t -> Attributed (expr t, attribute t))
         ])

and type_decl t : Type_decl.t =
  { name = name t
  ; params =
      list t ~min:0 ~max:2 (fun t ->
        loc
          (match int t 3 with
           | 0 -> Type_decl.Param.Ty "a"
           | 1 -> Row "r"
           | _ -> Mode "p"))
  ; kind =
      (match int t 6 with
       | 0 -> Abstract
       | 1 -> Abstract_unsized
       | 2 -> Alias (type_expr t)
       | 3 ->
         Variant
           (list t ~min:0 ~max:3 (fun t ->
              loc (uident t), list t ~min:0 ~max:3 maybe_modality))
       | 4 -> Record (list t ~min:1 ~max:3 (fun t -> name t, maybe_modality t))
       | _ -> Splice (Located.create (expr t)))
  ; nonrec_ = bool t
  }

and toplevel t : Toplevel.t =
  loc
    (match int t 20 with
     | 0 ->
       Toplevel.Let
         ( name t
         , implicit_params t
         , list t ~min:0 ~max:2 binding
         , annot t
         , expr t )
     | 1 | 2 -> Type (type_decl t)
     | 3 -> Expect_test { name = loc (string t); body = expr t }
     | 4 when t.size > 0 ->
       t.size <- t.size - 1;
       Module (loc (uident t), list t ~min:0 ~max:3 toplevel)
     | 5 -> Module_splice (loc (uident t), expr t, expansion t)
     | 6 -> Include (expr t, expansion t)
     | 7 -> Exception (loc (uident t), list t ~min:0 ~max:3 type_expr)
     | 8 ->
       Bench
         { name = loc (string t)
         ; param =
             (if bool t
              then
                Some
                  { Bench_param.name = name t
                  ; args = list t ~min:1 ~max:3 expr
                  }
              else None)
         ; body = expr t
         }
     | 9 ->
       External { name = name t; ty = type_expr t; symbol = loc (string t) }
     | 10 -> Let_mut (name t, annot t, expr t)
     | 11 ->
       Let_nonrec
         ( name t
         , implicit_params t
         , list t ~min:0 ~max:2 binding
         , annot t
         , expr t )
     | 12 when t.size > 0 ->
       t.size <- t.size - 1;
       (match toplevel t with
        | { txt = Attribute _ as floating; _ } -> floating
        | toplevel -> Attributed (toplevel, attribute t))
     | 13 -> Attribute (attribute t)
     | 14 ->
       Module_type
         (loc (uident t), loc (Module_type.Sig (list t ~min:0 ~max:4 sig_item)))
     | 15 when t.size > 0 ->
       t.size <- t.size - 1;
       let rhs, mty =
         match int t 3 with
         | 0 ->
           ( Implicit_module_rhs.Implicit_struct (list t ~min:0 ~max:2 toplevel)
           , Some (simple_module_type t) )
         | 1 ->
           ( Implicit_alias (loc (decl_path t ~last:uident))
           , Option.some_if (bool t) (simple_module_type t) )
         | _ ->
           ( Implicit_apply
               { functor_ = loc (decl_path t ~last:uident)
               ; args =
                   list t ~min:1 ~max:2 (fun t ->
                     Module_arg.Arg_path (loc (decl_path t ~last:uident)))
               }
           , Option.some_if (bool t) (simple_module_type t) )
       in
       Implicit_module
         { name = loc (uident t)
         ; type_params =
             list t ~min:0 ~max:2 (fun t ->
               loc (Type_decl.Param.Ty (pick t [ "a"; "b" ])))
         ; implicit_params = implicit_params t
         ; mty
         ; rhs
         }
     | 16 when t.size > 0 ->
       t.size <- t.size - 1;
       let inner =
         match int t 3 with
         | 0 -> loc (Toplevel.Let (name t, [], [], Annot.none, expr t))
         | 1 ->
           loc
             (Toplevel.Apply
                ( macro t
                , loc (Toplevel.Let (name t, [], [], Annot.none, expr t)) ))
         | _ ->
           loc (Toplevel.Include_apply (macro t, list t ~min:0 ~max:2 toplevel))
       in
       Apply (macro t, inner)
     | 17 when t.size > 0 ->
       t.size <- t.size - 1;
       Include_apply (macro t, list t ~min:0 ~max:2 toplevel)
     | 18 when t.size > 0 ->
       t.size <- t.size - 1;
       Default_apply (macro t)
     | 19 when t.size > 0 ->
       t.size <- t.size - 1;
       Apply_rest (macro t)
     | _ -> Let (name t, [], [], Annot.none, expr t))

(* Module types are not traversed, so their types have no splices: arrows
   between variables, their sides maybe moded. *)
and sig_item t : Module_type.Item.t =
  let side t =
    let var = loc (Type_expr.Var (pick t [ "a"; "b" ]) : Type_expr.desc) in
    if bool t then loc (Type_expr.Moded (var, side_mode t)) else var
  in
  let val_item t =
    let ty = loc (Type_expr.Arrow (side t, side t)) in
    let ty =
      if int t 3 = 0 then loc (Type_expr.Modality (ty, mode_expr t)) else ty
    in
    Module_type.Item.Val { name = name t; mut_ = bool t; ty }
  in
  loc
    (match int t 8 with
     | 0 ->
       Module_type.Item.Implicit_module
         { name = loc (uident t)
         ; type_params =
             list t ~min:0 ~max:2 (fun t ->
               loc (Type_decl.Param.Ty (pick t [ "a"; "b" ])))
         ; implicit_params = implicit_params t
         ; mty = simple_module_type t
         ; fallback = bool t
         }
     | 1 when t.size > 0 ->
       t.size <- t.size - 1;
       Module_type.Item.Include_splice (expr t)
     | 2 when t.size > 0 ->
       t.size <- t.size - 1;
       let inner =
         match int t 3 with
         | 0 -> loc (val_item t)
         | 1 -> loc (Module_type.Item.Apply (macro t, loc (val_item t)))
         | _ ->
           loc
             (Module_type.Item.Include_apply
                (macro t, list t ~min:0 ~max:2 sig_item))
       in
       Module_type.Item.Apply (macro t, inner)
     | 3 when t.size > 0 ->
       t.size <- t.size - 1;
       Module_type.Item.Include_apply (macro t, list t ~min:0 ~max:2 sig_item)
     | 4 when t.size > 0 ->
       t.size <- t.size - 1;
       Module_type.Item.Default_apply (macro t)
     | 5 when t.size > 0 ->
       t.size <- t.size - 1;
       Module_type.Item.Apply_rest (macro t)
     | _ -> val_item t)

and expansion t =
  if t.size > 0 && bool t
  then (
    t.size <- t.size - 1;
    Some (loc (list t ~min:0 ~max:3 toplevel)))
  else None
;;
