open! Import
open Syntax
include Lift_intf

let stag modules name = Canonical_name.prelude ("Stag" :: modules) name
let prelude name = Canonical_name.prelude [] name

let indirect_constructors =
  [ stag [ "Type_expr" ] "Arrow", 2
  ; stag [ "Type_expr" ] "Implicit_arrow", 3
  ; stag [ "Type_expr" ] "Code", 1
  ; stag [ "Type_expr" ] "Mut", 1
  ; stag [ "Type_expr" ] "Immut", 1
  ; stag [ "Type_expr" ] "Maybe_mut", 2
  ; stag [ "Type_expr" ] "Maybe_present", 2
  ; stag [ "Type_expr" ] "Recursive", 2
  ; stag [ "Type_expr" ] "Splice", 1
  ; stag [ "Type_expr" ] "Moded", 2
  ; stag [ "Type_expr" ] "Write_mode", 2
  ; stag [ "Type_expr" ] "Constrained", 2
  ; stag [ "Type_expr" ] "Modality", 2
  ; stag [ "Type_expr" ] "Curried_arrow", 3
  ; stag [ "Type_expr" ] "Bounded", 2
  ; stag [ "Type_expr" ] "Coroutine", 1
  ; stag [ "Type_expr" ] "Unboxed_arrow", 1
  ; stag [ "Type_expr"; "Row" ] "Extend", 3
  ; stag [ "Type_expr"; "Row" ] "Absent", 2
  ; stag [ "Module_type" ] "With", 2
  ; stag [ "Module_type" ] "Functor", 3
  ; stag [ "Module_type"; "Item" ] "Apply", 2
  ; stag [ "Module_expr" ] "Apply", 2
  ; stag [ "Module_expr" ] "Unpack", 2
  ; stag [ "Module_expr" ] "Constrained", 2
  ; stag [ "Mode_expr"; "Term" ] "Meet", 2
  ; stag [ "Mode_expr"; "Term" ] "Meet_terms", 2
  ; stag [ "Mode_expr"; "Term" ] "Release", 1
  ; stag [ "Mode_expr"; "Term" ] "Static_if_const", 1
  ; stag [ "Mode_expr"; "Term" ] "Const_if_static", 1
  ; stag [ "Mode_expr"; "Constraint" ] "Submode", 2
  ; stag [ "Pattern" ] "Deref", 1
  ; stag [ "Pattern" ] "Poly_variant", 2
  ; stag [ "Pattern" ] "Exception", 1
  ; stag [ "Pattern" ] "Or", 2
  ; stag [ "Expr" ] "App", 2
  ; stag [ "Expr" ] "Implicit_app", 2
  ; stag [ "Expr" ] "Let", 6
  ; stag [ "Expr" ] "Let_nonrec", 6
  ; stag [ "Expr" ] "Seq", 2
  ; stag [ "Expr" ] "Let_mut", 4
  ; stag [ "Expr" ] "Assign", 2
  ; stag [ "Expr" ] "Store", 2
  ; stag [ "Expr" ] "Fun", 3
  ; stag [ "Expr" ] "Splice", 1
  ; stag [ "Expr" ] "Quote", 1
  ; stag [ "Expr" ] "Deref", 1
  ; stag [ "Expr" ] "Addr", 1
  ; stag [ "Expr" ] "At_offset", 2
  ; stag [ "Expr" ] "Index", 2
  ; stag [ "Expr" ] "Index_set", 3
  ; stag [ "Expr" ] "Field", 2
  ; stag [ "Expr" ] "Record_update", 2
  ; stag [ "Expr" ] "Match", 2
  ; stag [ "Expr" ] "Poly_field", 2
  ; stag [ "Expr" ] "Poly_extend", 2
  ; stag [ "Expr" ] "Poly_restrict", 2
  ; stag [ "Expr" ] "Poly_update", 2
  ; stag [ "Expr" ] "Poly_variant", 2
  ; stag [ "Expr" ] "Stack", 1
  ; stag [ "Expr" ] "Exclave", 1
  ; stag [ "Expr" ] "Region", 1
  ; stag [ "Expr" ] "Nontail", 1
  ; stag [ "Expr" ] "Annotated", 2
  ; stag [ "Expr" ] "Forget", 2
  ; stag [ "Expr" ] "Attributed", 2
  ; stag [ "Expr" ] "Let_module", 1
  ; stag [ "Expr" ] "Apply_macro", 2
  ; stag [ "Expr" ] "Coroutine", 1
  ; stag [ "Expr" ] "Yield", 1
  ; stag [ "Expr" ] "Yield_from", 2
  ; stag [ "Toplevel" ] "Attributed", 2
  ; stag [ "Toplevel" ] "Apply", 2
  ; stag [ "Mode_expr" ] "Exclave", 1
  ; stag [ "Mode_expr" ] "Bounded", 2
  ]
;;

let indirect_arity =
  let table = Canonical_name.Table.of_alist_exn indirect_constructors in
  fun name -> Hashtbl.find table name
;;

module Make (B : Builder) = struct
  let con name args =
    match indirect_arity name, args with
    | None, _ -> B.con name args
    | Some 1, [ arg ] -> B.con name [ B.ptr arg ]
    | Some _, _ -> B.con name [ B.ptr (B.tuple args) ]
  ;;

  let con_in modules name args = con (stag modules name) args
  let cons x xs = con Prelude_name.cons [ B.box (B.tuple [ x; xs ]) ]

  let list f xs =
    List.fold_right xs ~init:(con Prelude_name.nil []) ~f:(fun x tail ->
      cons (f x) tail)
  ;;

  let option f = function
    | None -> con Prelude_name.none []
    | Some x -> con Prelude_name.some [ f x ]
  ;;

  let name (name : Name.t) = B.string name.txt
  let pair f g (a, b) = B.tuple [ f a; g b ]

  let decl_path_txt kind : Decl_path.t -> B.t = function
    | Path p -> con (stag [ "Path" ] "Name") [ B.string (Path.to_string p) ]
    | Root p ->
      con (stag [ "Path" ] "Name") [ B.string ("." ^ Path.to_string p) ]
    | Resolved name ->
      con (stag [ "Path" ] "Ref") [ B.ref_ (Decl { kind; name }) ]
    | Resolved_module _ ->
      raise_s [%message "Lift: a module's path is not a declaration's"]
  ;;

  let module_path ({ txt; loc = _ } : Decl_path.t Located.t) =
    match txt with
    | Path _ | Root _ -> decl_path_txt Value txt
    | Resolved_module path ->
      con (stag [ "Path" ] "Ref") [ B.ref_ (Module path) ]
    | Resolved _ ->
      raise_s [%message "Lift: a declaration's path is not a module's"]
  ;;

  let decl_path kind ({ txt; loc = _ } : Decl_path.t Located.t) =
    decl_path_txt kind txt
  ;;

  let attribute ({ name = attribute_name; payload } : Attribute.t) =
    B.record
      [ "name", name attribute_name
      ; "payload", option (fun (p : string Located.t) -> B.string p.txt) payload
      ]
  ;;

  let lit : Lit.t -> B.t = function
    | Int n -> con (stag [ "Lit" ] "Int") [ B.int n ]
    | Bool b -> con (stag [ "Lit" ] "Bool") [ B.bool b ]
    | String s -> con (stag [ "Lit" ] "String") [ B.string s ]
    | Char c -> con (stag [ "Lit" ] "Char") [ B.char c ]
    | Unit -> con (stag [ "Lit" ] "Unit") []
  ;;

  let no_antiquote _ _ = None

  let mode_atom atom =
    con
      (stag
         [ "Mode_expr"; "Atom" ]
         (Sexp.to_string (Mode_expr.Atom.sexp_of_t atom)))
      []
  ;;

  let mode_var : Mode_expr.Var_name.t -> _ = function
    | Named name ->
      con (stag [ "Mode_expr"; "Var_name" ] "Named") [ B.string name ]
    | Anonymous -> con (stag [ "Mode_expr"; "Var_name" ] "Anonymous") []
  ;;

  let mode_axis (axis : Mode_expr.Axis.t) =
    con
      (stag
         [ "Mode_expr"; "Axis" ]
         (Sexp.to_string (Mode_expr.Axis.sexp_of_t axis)))
      []
  ;;

  let mode_bound : Mode_expr.Bound.t -> _ = function
    | At_most atoms ->
      con (stag [ "Mode_expr"; "Bound" ] "At_most") [ list mode_atom atoms ]
    | At_least atoms ->
      con (stag [ "Mode_expr"; "Bound" ] "At_least") [ list mode_atom atoms ]
  ;;

  let mode_var_bound_target : Mode_expr.Var_bound.Target.t -> _ = function
    | Atoms atoms ->
      con
        (stag [ "Mode_expr"; "Var_bound"; "Target" ] "Atoms")
        [ list mode_atom atoms ]
    | Var var ->
      con (stag [ "Mode_expr"; "Var_bound"; "Target" ] "Var") [ mode_var var ]
    | Axis (axis, vars) ->
      con
        (stag [ "Mode_expr"; "Var_bound"; "Target" ] "Axis")
        [ mode_axis axis; list mode_var vars ]
  ;;

  let mode_var_bound : Mode_expr.Var_bound.t -> _ = function
    | At_most target ->
      con
        (stag [ "Mode_expr"; "Var_bound" ] "At_most")
        [ mode_var_bound_target target ]
    | At_least target ->
      con
        (stag [ "Mode_expr"; "Var_bound" ] "At_least")
        [ mode_var_bound_target target ]
  ;;

  let rec mode_expr ({ txt; loc = _ } : Mode_expr.t) =
    match txt with
    | Var var -> con (stag [ "Mode_expr" ] "Var") [ mode_var var ]
    | Var_bounded (var, bounds) ->
      con
        (stag [ "Mode_expr" ] "Var_bounded")
        [ mode_var var; list mode_var_bound bounds ]
    | Atoms atoms -> con (stag [ "Mode_expr" ] "Atoms") [ list mode_atom atoms ]
    | Var_at (locality, var) ->
      con (stag [ "Mode_expr" ] "Var_at") [ mode_atom locality; mode_var var ]
    | Meet_vars (a, b) ->
      con (stag [ "Mode_expr" ] "Meet_vars") [ mode_var a; mode_var b ]
    | Exclave m -> con (stag [ "Mode_expr" ] "Exclave") [ mode_expr m ]
    | Bounded (base, bounds) ->
      con
        (stag [ "Mode_expr" ] "Bounded")
        [ option mode_expr base; list mode_bound bounds ]
  ;;

  let rec mode_term (term : Mode_expr.Term.t) =
    let con = con_in [ "Mode_expr"; "Term" ] in
    match term with
    | Mode m -> con "Mode" [ mode_expr m ]
    | Axis (axis, m) -> con "Axis" [ mode_axis axis; mode_expr m ]
    | Axis_join (axis, ms) ->
      con "Axis_join" [ mode_axis axis; list mode_expr ms ]
    | Meet (t, atom) -> con "Meet" [ mode_term t; mode_atom atom ]
    | Meet_terms (a, b) -> con "Meet_terms" [ mode_term a; mode_term b ]
    | Release t -> con "Release" [ mode_term t ]
    | Static_if_const t -> con "Static_if_const" [ mode_term t ]
    | Const_if_static t -> con "Const_if_static" [ mode_term t ]
  ;;

  let module_type_path : Decl_path.t -> B.t = function
    | Path p -> B.string (Path.to_string p)
    | Root p -> B.string ("." ^ Path.to_string p)
    | Resolved _ | Resolved_module _ ->
      raise_s [%message "Lift: a module type's path is not resolved"]
  ;;

  let mode_constraint : Mode_expr.Constraint.t -> _ = function
    | Submode { lower; upper } ->
      con
        (stag [ "Mode_expr"; "Constraint" ] "Submode")
        [ mode_term lower; mode_term upper ]
    | Pointer_free var ->
      con
        (stag [ "Mode_expr"; "Constraint" ] "Pointer_free")
        [ (match var with
           | Ty name ->
             con (stag [ "Mode_expr"; "Layout_var" ] "Ty") [ B.string name ]
           | Row name ->
             con (stag [ "Mode_expr"; "Layout_var" ] "Row") [ B.string name ])
        ]
    | Unsized var ->
      con
        (stag [ "Mode_expr"; "Constraint" ] "Unsized")
        [ (match var with
           | Ty name ->
             con (stag [ "Mode_expr"; "Layout_var" ] "Ty") [ B.string name ]
           | Row name ->
             con (stag [ "Mode_expr"; "Layout_var" ] "Row") [ B.string name ])
        ]
    | Row_implicit { row; sig_path } ->
      con
        (stag [ "Mode_expr"; "Constraint" ] "Row_implicit")
        [ B.string row; module_type_path sig_path.txt ]
  ;;

  let type_param ({ txt; loc = _ } : Type_decl.Param.t Located.t) =
    match txt with
    | Ty var -> con (stag [ "Type_decl"; "Param" ] "Ty") [ B.string var ]
    | Unsized_ty var ->
      con (stag [ "Type_decl"; "Param" ] "Unsized_ty") [ B.string var ]
    | Row var -> con (stag [ "Type_decl"; "Param" ] "Row") [ B.string var ]
    | Mode var -> con (stag [ "Type_decl"; "Param" ] "Mode") [ B.string var ]
  ;;

  let rec pattern ({ txt; loc = _ } : Pattern.t) =
    let con = con_in [ "Pattern" ] in
    match txt with
    | Any -> con "Any" []
    | Var var -> con "Var" [ B.string var ]
    | Lit l -> con "Lit" [ lit l ]
    | Tuple ps -> con "Tuple" [ list pattern ps ]
    | Array { items; open_ } ->
      con
        "Array"
        [ B.record [ "items", list pattern items; "open_", B.bool open_ ] ]
    | Deref p -> con "Deref" [ pattern p ]
    | Construct (p, args) ->
      con "Construct" [ decl_path Constructor p; list pattern args ]
    | Record fields ->
      con "Record" [ list (pair (decl_path Field) pattern) fields ]
    | Poly_variant (tag, arg) ->
      con "Poly_variant" [ name tag; option pattern arg ]
    | Poly_record { fields; rest } ->
      let rest_value : Pattern.Rest.t -> B.t = function
        | Closed -> con_in [ "Pattern"; "Rest" ] "Closed" []
        | Open -> con_in [ "Pattern"; "Rest" ] "Open" []
        | Bind var -> con_in [ "Pattern"; "Rest" ] "Bind" [ name var ]
      in
      con
        "Poly_record"
        [ B.record
            [ "fields", list (pair name pattern) fields
            ; "rest", rest_value rest
            ]
        ]
    | Exception p -> con "Exception" [ pattern p ]
    | Or (p, q) -> con "Or" [ pattern p; pattern q ]
  ;;

  (* [antiquote] replaces splices, the expression of each splice it doesn't
     being lifted as any other. *)
  module Lifter (A : sig
      val antiquote : Antiquote.Kind.t -> Expr.t -> B.t option
    end) =
  struct
    let rec type_expr ({ txt; loc = _ } : Type_expr.t) =
      let con = con_in [ "Type_expr" ] in
      match txt with
      | Var var -> con "Var" [ B.string var ]
      | Wildcard -> con "Wildcard" []
      | Con (p, args) -> con "Con" [ decl_path Type p; list type_arg args ]
      | Arrow (a, b) -> con "Arrow" [ type_expr a; type_expr b ]
      | Tuple ts -> con "Tuple" [ list type_expr ts ]
      | Code { inner; context } ->
        con
          "Code"
          [ B.record [ "inner", type_expr inner; "context", row context ] ]
      | Record r -> con "Record" [ row r ]
      | Variant r -> con "Variant" [ row r ]
      | Mut t -> con "Mut" [ type_expr t ]
      | Immut t -> con "Immut" [ type_expr t ]
      | Maybe_mut (p, t) -> con "Maybe_mut" [ name p; type_expr t ]
      | Maybe_present (p, t) -> con "Maybe_present" [ name p; type_expr t ]
      | Moded (t, m) -> con "Moded" [ type_expr t; mode_expr m ]
      | Write_mode (t, m) -> con "Write_mode" [ type_expr t; mode_expr m ]
      | Modality (t, m) -> con "Modality" [ type_expr t; mode_expr m ]
      | Constrained (t, cs) ->
        con "Constrained" [ type_expr t; list mode_constraint cs ]
      | Recursive (t, var) -> con "Recursive" [ type_expr t; name var ]
      | Curried_arrow (a, m, b) ->
        con "Curried_arrow" [ type_expr a; mode_expr m; type_expr b ]
      | Bounded (t, bounds) ->
        con "Bounded" [ type_expr t; list type_bound bounds ]
      | Implicit_arrow (param, mty, res) ->
        con "Implicit_arrow" [ name param; module_type mty; type_expr res ]
      | Package mty -> con "Package" [ module_type mty ]
      | Coroutine { arg; yield; ret; frame = f } ->
        con
          "Coroutine"
          [ B.record
              [ "arg", type_expr arg
              ; "yield", type_expr yield
              ; "ret", type_expr ret
              ; "frame", option frame f
              ]
          ]
      | Unboxed_arrow { arg; ret; frame = f } ->
        con
          "Unboxed_arrow"
          [ B.record
              [ "arg", type_expr arg
              ; "ret", type_expr ret
              ; "frame", option frame f
              ]
          ]
      | Splice e ->
        (match A.antiquote Type_expr e with
         | Some lifted -> lifted
         | None -> con "Splice" [ expr e ])

    and frame : Type_expr.Frame.t -> B.t = function
      | Wildcard ability ->
        con
          (stag [ "Type_expr"; "Frame" ] "Wildcard")
          [ con
              (stag
                 [ "Type_expr"; "Frame_ability" ]
                 (match ability with
                  | Opaque -> "Opaque"
                  | Free -> "Free"
                  | Copy -> "Copy"))
              []
          ]
      | Type ty -> con (stag [ "Type_expr"; "Frame" ] "Type") [ type_expr ty ]

    and bound_lock ({ txt; loc = _ } : Type_expr.Bound.Lock.t Located.t) =
      let con = con_in [ "Type_expr"; "Bound_lock" ] in
      match txt with
      | Closure m -> con "Closure" [ option mode_expr m ]
      | Region -> con "Region" []
      | Exclave -> con "Exclave" []

    and type_bound ({ txt; loc = _ } : Type_expr.Bound.t) =
      let con = con_in [ "Type_expr"; "Bound" ] in
      match txt with
      | Row_bound { lower; upper; except; locks } ->
        con
          "Row_bound"
          [ B.record
              [ "lower", row lower
              ; "upper", row upper
              ; "except", list name except
              ; "locks", list bound_lock locks
              ]
          ]
      | Presence_bound { lower; upper } ->
        con
          "Presence_bound"
          [ B.record [ "lower", name lower; "upper", name upper ] ]
      | Equal { guard; left; right } ->
        con
          "Equal"
          [ B.record
              [ "guard", option name guard
              ; "left", type_expr left
              ; "right", type_expr right
              ]
          ]
      | Assign { guard; name = entry_name; ty; inner; outer; locks } ->
        con
          "Assign"
          [ B.record
              [ "guard", option name guard
              ; "name", name entry_name
              ; "ty", type_expr ty
              ; "inner", mode_expr inner
              ; "outer", mode_expr outer
              ; "locks", list bound_lock locks
              ]
          ]

    and row ({ txt; loc = _ } : Type_expr.row) =
      let con = con_in [ "Type_expr"; "Row" ] in
      match txt with
      | Empty -> con "Empty" []
      | Extend (label, ty, rest) ->
        con "Extend" [ name label; type_expr ty; row rest ]
      | Absent (label, rest) -> con "Absent" [ name label; row rest ]
      | Var var -> con "Var" [ name var ]

    and type_arg : Type_expr.arg -> B.t = function
      | Ty ty -> con (stag [ "Type_expr"; "Arg" ] "Ty") [ type_expr ty ]
      | Row r -> con (stag [ "Type_expr"; "Arg" ] "Row") [ row r ]
      | Mode m -> con (stag [ "Type_expr"; "Arg" ] "Mode") [ mode_expr m ]

    and type_decl
      ({ name = decl_name; params; kind; nonrec_ = _ } : Type_decl.t)
      =
      B.record
        [ "name", name decl_name
        ; "params", list type_param params
        ; "kind", type_decl_kind kind
        ]

    and type_decl_kind : Type_decl.Kind.t -> B.t = function
      | Variant constructors ->
        con
          (stag [ "Type_decl"; "Kind" ] "Variant")
          [ list (pair name (list type_expr)) constructors ]
      | Record fields ->
        con
          (stag [ "Type_decl"; "Kind" ] "Record")
          [ list (pair name type_expr) fields ]
      | Alias ty -> con (stag [ "Type_decl"; "Kind" ] "Alias") [ type_expr ty ]
      | Abstract -> con (stag [ "Type_decl"; "Kind" ] "Abstract") []
      | Abstract_unsized ->
        con (stag [ "Type_decl"; "Kind" ] "Abstract_unsized") []
      | Malformed kind -> type_decl_kind kind
      | Splice { txt = e; loc = _ } ->
        (match A.antiquote Type_kind e with
         | Some lifted -> lifted
         | None -> con (stag [ "Type_decl"; "Kind" ] "Splice") [ expr e ])

    and offset_step : Offset_step.t -> B.t = function
      | Field p -> B.con (stag [ "Offset_step" ] "Field") [ decl_path Field p ]
      | Poly_field label ->
        B.con (stag [ "Offset_step" ] "Poly_field") [ name label ]

    and binder (b : Binder.t) = B.string (Binder.to_string b)
    and binding b = pair binder annot b

    and annot ({ ty; mode } : Annot.t) =
      B.record [ "ty", option type_expr ty; "mode", option mode_expr mode ]

    and implicit_param ((param_name, mty) : Implicit_param.t) =
      pair name module_type (param_name, mty)

    and module_type ({ txt; loc = _ } : Module_type.t) =
      let con = con_in [ "Module_type" ] in
      match txt with
      | Path p -> con "Path" [ module_type_path p ]
      | Sig items -> con "Sig" [ sig_items items ]
      | With (mty, c) -> con "With" [ module_type mty; module_constraint c ]
      | Functor ((param_name, param_mty), res) ->
        con
          "Functor"
          [ name param_name; module_type param_mty; module_type res ]

    and module_constraint : Module_type.Constraint.t -> B.t = function
      | With_type (modules, decl) ->
        con_in
          [ "Module_type"; "Constraint" ]
          "With_type"
          [ list name modules; type_decl decl ]
      | With_module (mod_name, target) ->
        con_in
          [ "Module_type"; "Constraint" ]
          "With_module"
          [ name mod_name; module_path target ]

    and macro ({ txt; loc = _ } : Macro.t) =
      let con = con_in [ "Macro" ] in
      match txt with
      | Path p -> con "Path" [ decl_path Value p ]
      | Expr e -> con "Expr" [ expr e ]

    and sig_item ({ txt; loc = _ } : Module_type.Item.t) =
      let con = con_in [ "Module_type"; "Item" ] in
      match txt with
      | Type decl -> con "Type" [ type_decl decl ]
      | Val { name = val_name; mut_; ty } ->
        con
          "Val"
          [ B.record
              [ "name", name val_name; "mut_", B.bool mut_; "ty", type_expr ty ]
          ]
      | Exception (exn_name, args) ->
        con "Exception" [ name exn_name; list type_expr args ]
      | Module (mod_name, mty) ->
        con "Module" [ name mod_name; module_type mty ]
      | Module_alias (alias_name, target) ->
        con "Module_alias" [ name alias_name; module_path target ]
      | Implicit_module
          { name = im_name; type_params; implicit_params; mty; fallback } ->
        con
          "Implicit_module"
          [ B.record
              [ "name", name im_name
              ; "type_params", list type_param type_params
              ; "implicit_params", list implicit_param implicit_params
              ; "mty", module_type mty
              ; "fallback", B.bool fallback
              ]
          ]
      | Module_type (mty_name, mty) ->
        con "Module_type" [ name mty_name; module_type mty ]
      | Include mty -> con "Include" [ module_type mty ]
      | Include_splice e ->
        (match A.antiquote Sig_item e with
         | Some _ ->
           raise_s [%message "Lift: unexpanded signature item antiquote"]
         | None -> con "Include_splice" [ expr e ])
      | Apply (m, item) -> con "Apply" [ macro m; sig_item item ]
      | Include_apply (m, items) ->
        con "Include_apply" [ macro m; sig_items items ]
      | Default_apply m -> con "Default_apply" [ macro m ]
      | Apply_rest m -> con "Apply_rest" [ macro m ]

    and sig_items (items : Module_type.Item.t list) =
      match items with
      | [] -> con Prelude_name.nil []
      | item :: rest ->
        let antiquoted =
          match item.txt with
          | Include_splice e -> A.antiquote Sig_item e
          | _ -> None
        in
        (match antiquoted, rest with
         | Some items, [] -> items
         | Some items, _ :: _ -> B.append items (sig_items rest)
         | None, _ -> cons (sig_item item) (sig_items rest))

    and module_expr ({ txt; loc = _ } : Module_expr.t) =
      let con = con_in [ "Module_expr" ] in
      match txt with
      | Struct items -> con "Struct" [ program items ]
      | Path p -> con "Path" [ module_path p ]
      | Apply (f, arg) -> con "Apply" [ module_expr f; module_expr arg ]
      | Unpack (e, mty) -> con "Unpack" [ expr e; option module_type mty ]
      | Constrained (me, mty) ->
        con "Constrained" [ module_expr me; module_type mty ]

    and module_arg : Module_arg.t -> B.t = function
      | Arg_path p -> con_in [ "Module_arg" ] "Arg_path" [ module_path p ]
      | Arg_struct items ->
        con_in [ "Module_arg" ] "Arg_struct" [ program items.txt ]

    and implicit_module_rhs : Implicit_module_rhs.t -> B.t = function
      | Implicit_struct items ->
        con_in [ "Implicit_module_rhs" ] "Implicit_struct" [ program items ]
      | Implicit_alias target ->
        con_in [ "Implicit_module_rhs" ] "Implicit_alias" [ module_path target ]
      | Implicit_apply { functor_; args } ->
        con_in
          [ "Implicit_module_rhs" ]
          "Implicit_apply"
          [ B.record
              [ "functor_", module_path functor_; "args", list module_arg args ]
          ]

    and expr ({ txt; loc = _ } : Expr.t) =
      let con = con_in [ "Expr" ] in
      let fields = list (pair name expr) in
      match txt with
      | Lit l -> con "Lit" [ lit l ]
      | Var (p, a) -> con "Var" [ decl_path_txt Value p; annot a ]
      | App (f, x) -> con "App" [ expr f; expr x ]
      | Implicit_app (f, mod_path) ->
        con "Implicit_app" [ expr f; module_path mod_path ]
      | Let (var, ips, bindings, a, equal, body) ->
        con
          "Let"
          [ binder var
          ; list implicit_param ips
          ; list binding bindings
          ; annot a
          ; expr equal
          ; expr body
          ]
      | Let_nonrec (var, ips, bindings, a, equal, body) ->
        con
          "Let_nonrec"
          [ binder var
          ; list implicit_param ips
          ; list binding bindings
          ; annot a
          ; expr equal
          ; expr body
          ]
      | Seq (first, second) -> con "Seq" [ expr first; expr second ]
      | Let_mut (var, a, equal, body) ->
        con "Let_mut" [ binder var; annot a; expr equal; expr body ]
      | Assign (p, value) ->
        con "Assign" [ decl_path_txt Value p.txt; expr value ]
      | Store (target, value) -> con "Store" [ expr target; expr value ]
      | Fun (ips, params, body) ->
        con "Fun" [ list implicit_param ips; list binding params; expr body ]
      | Splice { expr = spliced; subs } ->
        (match A.antiquote Expr spliced with
         | Some lifted -> lifted
         | None ->
           con
             "Splice"
             [ B.record
                 [ "expr", expr spliced
                 ; "subs", option (list (pair name (option expr))) subs
                 ]
             ])
      | Quote e -> con "Quote" [ expr e ]
      | Struct_quote toplevels -> con "Struct_quote" [ program toplevels ]
      | Tuple es -> con "Tuple" [ list expr es ]
      | Array es -> con "Array" [ list expr es ]
      | Index (arr, idx) -> con "Index" [ expr arr; expr idx ]
      | Index_set (arr, idx, value) ->
        con "Index_set" [ expr arr; expr idx; expr value ]
      | Deref e -> con "Deref" [ expr e ]
      | Addr e -> con "Addr" [ expr e ]
      | Offset steps -> con "Offset" [ list offset_step steps ]
      | At_offset (e, offset) -> con "At_offset" [ expr e; expr offset ]
      | Construct (p, args) ->
        con "Construct" [ decl_path Constructor p; list expr args ]
      | Record record_fields ->
        con "Record" [ list (pair (decl_path Field) expr) record_fields ]
      | Record_update (e, record_fields) ->
        con
          "Record_update"
          [ expr e; list (pair (decl_path Field) expr) record_fields ]
      | Field (e, p) -> con "Field" [ expr e; decl_path Field p ]
      | Type ty -> con "Type" [ type_expr ty ]
      | Match (e, arms) -> con "Match" [ expr e; list (pair pattern expr) arms ]
      | Poly_record poly_fields -> con "Poly_record" [ fields poly_fields ]
      | Poly_field (e, label) -> con "Poly_field" [ expr e; name label ]
      | Poly_extend (extension, e) ->
        con "Poly_extend" [ fields extension; expr e ]
      | Poly_restrict (e, label) -> con "Poly_restrict" [ expr e; name label ]
      | Poly_update (e, updates) -> con "Poly_update" [ expr e; fields updates ]
      | Poly_variant (tag, arg) ->
        con "Poly_variant" [ name tag; option expr arg ]
      | Expect expected -> con "Expect" [ B.string expected.txt ]
      | Stack e -> con "Stack" [ expr e ]
      | Exclave e -> con "Exclave" [ expr e ]
      | Region e -> con "Region" [ expr e ]
      | Nontail e -> con "Nontail" [ expr e ]
      | Attributed (e, a) -> con "Attributed" [ expr e; attribute a ]
      | Annotated (e, a) -> con "Annotated" [ expr e; annot a ]
      | Forget (names, e) -> con "Forget" [ list name names; expr e ]
      | Pack _ ->
        raise_s
          [%message
            "Lift: first-class modules are not supported in struct quotes"]
      | Let_module { name = mod_name; mty; mod_expr; body; implicit_ } ->
        con
          "Let_module"
          [ B.record
              [ "name", name mod_name
              ; "mty", option module_type mty
              ; "mod_expr", module_expr mod_expr
              ; "body", expr body
              ; "implicit_", B.bool implicit_
              ]
          ]
      | In_viewpoint sealed -> con "Sealed" [ B.sealed_expr sealed ]
      | Apply_macro (m, e) -> con "Apply_macro" [ macro m; expr e ]
      | Coroutine { arg; arg_annot; ret_annot; body; unboxed_closure } ->
        con
          "Coroutine"
          [ B.record
              [ "arg", pattern arg
              ; "arg_annot", annot arg_annot
              ; "ret_annot", option type_expr ret_annot
              ; "body", expr body
              ; "unboxed_closure", B.bool unboxed_closure
              ]
          ]
      | Yield e -> con "Yield" [ expr e ]
      | Yield_from (c, a) -> con "Yield_from" [ expr c; expr a ]
      | Antiquote i ->
        raise_s [%message "Lift: unexpanded antiquote placeholder" (i : int)]
      | Error -> raise_s [%message "Lift: an expression that did not parse"]

    and toplevel ({ txt; loc = _ } : Toplevel.t) =
      let con = con_in [ "Toplevel" ] in
      match txt with
      | Let (var, ips, bindings, a, body) ->
        con
          "Let"
          [ name var
          ; list implicit_param ips
          ; list binding bindings
          ; annot a
          ; expr body
          ]
      | Let_nonrec (var, ips, bindings, a, body) ->
        con
          "Let_nonrec"
          [ name var
          ; list implicit_param ips
          ; list binding bindings
          ; annot a
          ; expr body
          ]
      | Let_mut (var, a, body) -> con "Let_mut" [ name var; annot a; expr body ]
      | Type decl ->
        con (if decl.nonrec_ then "Type_nonrec" else "Type") [ type_decl decl ]
      | Exception (exn_name, args) | Malformed_exception (exn_name, args) ->
        con "Exception" [ name exn_name; list type_expr args ]
      | External { name = ext_name; ty; symbol } ->
        con
          "External"
          [ B.record
              [ "name", name ext_name
              ; "ty", type_expr ty
              ; "symbol", B.string symbol.txt
              ]
          ]
      | Module (module_name, items) ->
        con "Module" [ name module_name; program items ]
      | Sealed_module (module_name, mty, Struct items) ->
        con "Sealed_module" [ name module_name; module_type mty; program items ]
      | Sealed_module (_, _, Interface_stub) ->
        raise_s [%message "Lift: interface stub cannot be lifted"]
      | Module_alias (alias_name, mty, target) ->
        con
          "Module_alias"
          [ name alias_name; option module_type mty; module_path target ]
      | Module_type (mty_name, mty) ->
        con "Module_type" [ name mty_name; module_type mty ]
      | Functor { name = fn_name; params; result; body } ->
        con
          "Functor"
          [ B.record
              [ "name", name fn_name
              ; "params", list implicit_param params
              ; "result", option module_type result
              ; "body", program body
              ]
          ]
      | Module_apply { name = app_name; mty; functor_; args } ->
        con
          "Module_apply"
          [ B.record
              [ "name", name app_name
              ; "mty", option module_type mty
              ; "functor_", module_path functor_
              ; "args", list module_arg args
              ]
          ]
      | Implicit_module
          { name = im_name; type_params; implicit_params; mty; rhs } ->
        con
          "Implicit_module"
          [ B.record
              [ "name", name im_name
              ; "type_params", list type_param type_params
              ; "implicit_params", list implicit_param implicit_params
              ; "mty", option module_type mty
              ; "rhs", implicit_module_rhs rhs
              ]
          ]
      | Module_splice (module_name, e, _) ->
        (match A.antiquote Item e with
         | Some items -> con "Module" [ name module_name; items ]
         | None -> con "Module_splice" [ name module_name; expr e ])
      | Include (e, _) ->
        (match A.antiquote Item e with
         | Some _ ->
           raise_s [%message "Lift: an antiquoted include with an attribute"]
         | None -> con "Include" [ expr e ])
      | Expect_test { name = test_name; body } ->
        con
          "Expect_test"
          [ B.record [ "name", B.string test_name.txt; "body", expr body ] ]
      | Bench { name = bench_name; param; body } ->
        con
          "Bench"
          [ B.record
              [ "name", B.string bench_name.txt
              ; ( "param"
                , option
                    (fun ({ name = param; args } : Bench_param.t) ->
                      pair name (list expr) (param, args))
                    param )
              ; "body", expr body
              ]
          ]
      | Attributed (item, a) -> con "Attributed" [ toplevel item; attribute a ]
      | Attribute a -> con "Attribute" [ attribute a ]
      | Apply (m, item) -> con "Apply" [ macro m; toplevel item ]
      | Include_apply (m, items) ->
        con "Include_apply" [ macro m; program items ]
      | Default_apply m -> con "Default_apply" [ macro m ]
      | Apply_rest m -> con "Apply_rest" [ macro m ]

    and program (toplevels : Toplevel.t list) =
      match toplevels with
      | [] -> con Prelude_name.nil []
      | item :: rest ->
        let antiquoted =
          match item.txt with
          | Include (e, _) -> A.antiquote Item e
          | _ -> None
        in
        (match antiquoted, rest with
         | Some items, [] -> items
         | Some items, _ :: _ -> B.append items (program rest)
         | None, _ -> cons (toplevel item) (program rest))
    ;;
  end

  include Lifter (struct
      let antiquote = no_antiquote
    end)

  let program ?antiquote t =
    match antiquote with
    | None -> program t
    | Some antiquote ->
      let module L =
        Lifter (struct
          let antiquote = antiquote
        end)
      in
      L.program t
  ;;
end
