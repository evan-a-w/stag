open! Import
open Syntax
open Type_layout_util
module Addr = Memory.Addr

module Cursor = struct
  type t =
    { ty : Type.ty
    ; layout : Layout.t
    ; src_s : Addr.t
    ; src_p : Addr.t
    }

  let sub t ~ty ~(place : Layout.Place.t) =
    { ty
    ; layout = place.layout
    ; src_s = Addr.add t.src_s place.scalar_offset
    ; src_p = Addr.add t.src_p (place.ptr_index * 8)
    }
  ;;
end

module Step = struct
  type t =
    | Constructor of
        { name : string
        ; argument : int option
        }
    | Element of int
    | Component of int
    | Field of string

  let to_string = function
    | Constructor { name; argument = None } -> name
    | Constructor { name; argument = Some i } -> sprintf "%s argument %d" name i
    | Element i -> sprintf "element %d" i
    | Component i -> sprintf "component %d" i
    | Field label -> sprintf "field `%s" label
  ;;
end

module Malformed = struct
  type t =
    { expected : string
    ; got : string
    ; within : Step.t list
    }

  let to_string { expected; got; within } =
    let within =
      match within with
      | [] -> ""
      | steps ->
        sprintf
          ", within %s"
          (String.concat ~sep:" > " (List.map steps ~f:Step.to_string))
    in
    sprintf "Malformed syntax: expected %s, got %s%s" expected got within
  ;;
end

exception Malformed of Malformed.t
exception Bad_arguments

let decode
  (type a)
  ?decl_ref
  ~state
  ~runtime_types
  ~format_value
  ~loc
  (kind : a Generated_syntax.t)
  ~ty
  ~layout
  ~src_s
  ~src_p
  : a Or_error.t
  =
  let root = { Cursor.ty; layout; src_s; src_p } in
  let resolver = Runtime_types.resolver runtime_types in
  let format_cursor (c : Cursor.t) =
    format_value ~ty:c.ty ~layout:c.layout ~src_s:c.src_s ~src_p:c.src_p
  in
  let unexpected ~expected cursor =
    raise (Malformed { expected; got = format_cursor cursor; within = [] })
  in
  let within step read cursor =
    try read cursor with
    | Malformed malformed ->
      raise (Malformed { malformed with within = step :: malformed.within })
  in
  let args_count (values : Cursor.t array) = Array.length values in
  let read_arg ~constructor (values : Cursor.t array) i read =
    let argument = Option.some_if (args_count values > 1) i in
    within (Constructor { name = constructor; argument }) read values.(i)
  in
  let deref_block ~(expected : Builtin_type.Kind.t) (cursor : Cursor.t) =
    match expand_ty runtime_types cursor.ty with
    | TCon (name, args)
      when Option.equal
             Builtin_type.Kind.equal
             (Builtin_type.find_kind name)
             (Some expected) ->
      (match extract_single_ty_arg args with
       | Some inner_ty ->
         let addr = Memory.load_addr cursor.src_p in
         let inner_layout = layout_of_ty_exn runtime_types inner_ty in
         Some
           { Cursor.ty = inner_ty
           ; layout = inner_layout
           ; src_s = addr
           ; src_p = Layout_mem.block_ptrs inner_layout addr
           }
       | None -> None)
    | _ -> None
  in
  let constructor ty (cursor : Cursor.t) =
    match expand_ty runtime_types cursor.ty with
    | TCon (type_name', args) when Canonical_name.equal ty type_name' ->
      let decl =
        Runtime_types.Resolver.find resolver type_name' |> Option.value_exn
      in
      let subst = subst_decl_params decl args in
      (match decl.kind with
       | Variant constructors ->
         let disc = Layout.discriminant cursor.layout |> Option.value_exn in
         let case =
           Layout_mem.read_discriminant
             disc
             ~src_s:cursor.src_s
             ~src_p:cursor.src_p
         in
         let ctor = List.nth_exn constructors case in
         let canon_name = qualify_member ~type_name:type_name' ctor.name in
         let hum_name = Canonical_name.to_string_hum canon_name in
         let arg_cursors =
           List.mapi ctor.args ~f:(fun j arg_ty ->
             let place = Layout.place cursor.layout [ Case case; Field j ] in
             Cursor.sub cursor ~ty:(subst arg_ty) ~place)
         in
         let values =
           match Lift.indirect_arity canon_name, arg_cursors with
           | None, _ -> Array.of_list arg_cursors
           | Some arity, [ ptr_cursor ] ->
             (match deref_block ~expected:Ptr ptr_cursor with
              | None ->
                unexpected ~expected:"an indirect constructor's pointer" cursor
              | Some cell ->
                if arity = 1
                then [| cell |]
                else (
                  match expand_ty runtime_types cell.ty with
                  | TTuple elem_tys when List.length elem_tys = arity ->
                    Array.of_list
                      (List.mapi elem_tys ~f:(fun i elem_ty ->
                         let place = Layout.place cell.layout [ Field i ] in
                         Cursor.sub cell ~ty:elem_ty ~place))
                  | _ ->
                    unexpected ~expected:"an indirect constructor's tuple" cell))
           | Some _, _ ->
             unexpected ~expected:"an indirect constructor's pointer" cursor
         in
         ctor.name, hum_name, values
       | Record _ | Alias _ | Abstract ->
         unexpected ~expected:(Canonical_name.to_string_hum ty) cursor)
    | _ -> unexpected ~expected:(Canonical_name.to_string_hum ty) cursor
  in
  let variant ty cursor ~f =
    let name, hum_name, values = constructor ty cursor in
    match f name hum_name values with
    | result -> result
    | exception Bad_arguments ->
      unexpected
        ~expected:(hum_name ^ " applied to its declared arguments")
        cursor
  in
  let list f cursor =
    let rec loop i acc cursor =
      match constructor (Canonical_name.prelude [] "list") cursor with
      | "Nil", _, [||] -> List.rev acc
      | "Cons", _, [| box_cursor |] ->
        (match deref_block ~expected:Box box_cursor with
         | Some cell ->
           (match expand_ty runtime_types cell.ty with
            | TTuple [ x_ty; tail_ty ] ->
              let x =
                Cursor.sub
                  cell
                  ~ty:x_ty
                  ~place:(Layout.place cell.layout [ Field 0 ])
              in
              let tail =
                Cursor.sub
                  cell
                  ~ty:tail_ty
                  ~place:(Layout.place cell.layout [ Field 1 ])
              in
              loop (i + 1) (within (Element i) f x :: acc) tail
            | _ -> unexpected ~expected:"a list cell's pair" cell)
         | None ->
           unexpected ~expected:"Cons applied to its declared arguments" cursor)
      | _, hum_name, _ ->
        unexpected
          ~expected:(hum_name ^ " applied to its declared arguments")
          cursor
    in
    loop 0 [] cursor
  in
  let option f cursor =
    match constructor (Canonical_name.prelude [] "option") cursor with
    | "None", _, [||] -> None
    | "Some", _, [| x |] -> Some (f x)
    | _, hum_name, _ ->
      unexpected
        ~expected:(hum_name ^ " applied to its declared arguments")
        cursor
  in
  let expect_prim (expected : Builtin_type.Kind.t) name args =
    List.is_empty args
    && Option.equal
         Builtin_type.Kind.equal
         (Builtin_type.find_kind name)
         (Some expected)
  in
  let int (cursor : Cursor.t) =
    match expand_ty runtime_types cursor.ty with
    | TCon (name, args) when expect_prim Int name args ->
      Int64_u.to_int64 (Memory.load_64 cursor.src_s)
    | _ -> unexpected ~expected:"an int" cursor
  in
  let bool (cursor : Cursor.t) =
    match expand_ty runtime_types cursor.ty with
    | TCon (name, args) when expect_prim Bool name args ->
      Layout_mem.load_scalar_int I8 cursor.src_s <> 0
    | _ -> unexpected ~expected:"a bool" cursor
  in
  let char (cursor : Cursor.t) =
    match expand_ty runtime_types cursor.ty with
    | TCon (name, args) when expect_prim Char name args ->
      Char.of_int_exn (Layout_mem.load_scalar_int I8 cursor.src_s)
    | _ -> unexpected ~expected:"a char" cursor
  in
  let string (cursor : Cursor.t) =
    match expand_ty runtime_types cursor.ty with
    | TCon (name, args) when expect_prim String name args ->
      Runtime_state.read_string (Memory.load_addr cursor.src_p)
    | _ -> unexpected ~expected:"a string" cursor
  in
  let pair f g (cursor : Cursor.t) =
    match expand_ty runtime_types cursor.ty with
    | TTuple [ a_ty; b_ty ] ->
      let a =
        Cursor.sub
          cursor
          ~ty:a_ty
          ~place:(Layout.place cursor.layout [ Field 0 ])
      in
      let b =
        Cursor.sub
          cursor
          ~ty:b_ty
          ~place:(Layout.place cursor.layout [ Field 1 ])
      in
      within (Component 0) f a, within (Component 1) g b
    | _ -> unexpected ~expected:"a pair" cursor
  in
  let field label read (cursor : Cursor.t) =
    match expand_ty runtime_types cursor.ty with
    | TRecord { row; _ } ->
      let entries = Mono_type.Subst.sorted_concrete_row_entries row in
      (match List.findi entries ~f:(fun _ (l, _) -> String.equal l label) with
       | Some (i, (_, field_ty)) ->
         let place = Layout.place cursor.layout [ Field i ] in
         within (Field label) read (Cursor.sub cursor ~ty:field_ty ~place)
       | None ->
         unexpected ~expected:(sprintf "a record with a field `%s" label) cursor)
    | _ ->
      unexpected ~expected:(sprintf "a record with a field `%s" label) cursor
  in
  let ident kind cursor =
    let text = string cursor in
    if Ident_kind.accepts kind text
    then text
    else unexpected ~expected:(Ident_kind.describe kind) cursor
  in
  let name kind cursor = Located.create ~loc (ident kind cursor) in
  let path (kind : Ident_kind.Decl_path_kind.t) cursor : Decl_path.t =
    match Ident_kind.parse_decl_path kind (string cursor) with
    | Some decl_path -> decl_path
    | None ->
      unexpected
        ~expected:
          (sprintf
             "a path, optionally from the root ([.M.x]), of capitalized \
              identifiers ending in %s"
             (Ident_kind.Decl_path_kind.describe kind))
        cursor
  in
  let decl_path kind cursor =
    Located.create
      ~loc
      (variant
         (Canonical_name.prelude [ "Stag"; "Path" ] "t")
         cursor
         ~f:(fun ctor constructor values : Decl_path.t ->
           let arg i read = read_arg ~constructor values i read in
           match ctor, args_count values with
           | "Name", 1 -> arg 0 (path kind)
           | "Ref", 1 ->
             arg 0 (fun (c : Cursor.t) : Decl_path.t ->
               match expand_ty runtime_types c.ty with
               | TCon (n, _) when Prelude_type.is_ref_name n ->
                 let addr = Memory.load_addr c.src_p in
                 (match
                    match decl_ref with
                    | Some decl_ref -> decl_ref addr
                    | None ->
                      Runtime_state.get_handle
                        state
                        Runtime_objects.Decl_ref_val.handle_kind
                        addr
                  with
                  | Some { name; kind = _ } -> Resolved name
                  | None -> unexpected ~expected:"a ref" c)
               | _ -> unexpected ~expected:"a ref" c)
           | _ -> raise Bad_arguments))
  in
  let components ~min read cursor =
    let components = list read cursor in
    if List.length components < min || List.length components = 1
    then
      unexpected
        ~expected:
          (if min = 0
           then "no components or at least two"
           else "at least two components")
        cursor
    else components
  in
  let params read cursor =
    match list read cursor with
    | [] -> unexpected ~expected:"at least one parameter" cursor
    | params -> params
  in
  let fields read cursor =
    match list read cursor with
    | [] -> unexpected ~expected:"at least one field" cursor
    | fields -> fields
  in
  let lit cursor =
    variant
      (Canonical_name.prelude [ "Stag"; "Lit" ] "t")
      cursor
      ~f:(fun ctor constructor values : Lit.t ->
        let arg i read = read_arg ~constructor values i read in
        match ctor, args_count values with
        | "Int", 1 -> Int (arg 0 int)
        | "Bool", 1 -> Bool (arg 0 bool)
        | "String", 1 -> String (arg 0 string)
        | "Char", 1 -> Char (arg 0 char)
        | "Unit", 0 -> Unit
        | _ -> raise Bad_arguments)
  in
  let open Ident_kind in
  let rec type_expr
    ?(at =
      (`Plain : [ `Plain | `Arrow_side | `Member | `Annotation | `Type_arg ]))
    cursor
    : Type_expr.t
    =
    Located.create
      ~loc
      (variant
         (Canonical_name.prelude [ "Stag"; "Type_expr" ] "t")
         cursor
         ~f:(fun ctor constructor values : Type_expr.desc ->
           let arg i read = read_arg ~constructor values i read in
           match ctor, args_count values with
           | "Var", 1 -> Var (arg 0 (ident Tyvar))
           | "Con", 2 -> Con (arg 0 (decl_path Lower), arg 1 (list type_arg))
           | "Arrow", 2 ->
             Arrow
               ( arg 0 (type_expr ~at:`Arrow_side)
               , arg 1 (type_expr ~at:`Arrow_side) )
           | "Tuple", 1 -> Tuple (arg 0 (components ~min:0 type_expr))
           | "Code", 1 ->
             arg 0 (fun code : Type_expr.desc ->
               Code
                 { inner = field "inner" type_expr code
                 ; context = field "context" (row ~labels:Lower) code
                 })
           | "Record", 1 -> Record (arg 0 (row ~labels:Label))
           | "Variant", 1 -> Variant (arg 0 (row ~labels:Label))
           | "Mut", 1 -> Mut (arg 0 type_expr)
           | "Immut", 1 -> Immut (arg 0 type_expr)
           | "Maybe_mut", 2 -> Maybe_mut (arg 0 (name Tyvar), arg 1 type_expr)
           | "Maybe_present", 2 ->
             Maybe_present (arg 0 (name Tyvar), arg 1 type_expr)
           | "Recursive", 2 -> Recursive (arg 0 type_expr, arg 1 (name Tyvar))
           | "Splice", 1 -> Splice (arg 0 expr)
           | "Moded", 2 ->
             (match at with
              | `Arrow_side -> Moded (arg 0 type_expr, arg 1 mode_expr)
              | `Plain | `Member | `Annotation | `Type_arg ->
                unexpected
                  ~expected:
                    "a type without a mode: a mode is only on a function \
                     type's argument or result"
                  cursor)
           | "Write_mode", 2 -> Write_mode (arg 0 type_expr, arg 1 mode_expr)
           | "Constrained", 2 ->
             (match at with
              | `Annotation ->
                let constraint_ cursor : Mode_expr.Constraint.t =
                  let constraint_ =
                    variant
                      (Canonical_name.prelude
                         [ "Stag"; "Mode_expr"; "Constraint" ]
                         "t")
                      cursor
                      ~f:
                        (fun
                          ctor constructor values : Mode_expr.Constraint.t ->
                        let arg i read = read_arg ~constructor values i read in
                        match ctor, args_count values with
                        | "Submode", 2 ->
                          Submode
                            { lower = arg 0 mode_term; upper = arg 1 mode_term }
                        | "Pointer_free", 1 -> Pointer_free (arg 0 layout_var)
                        | _ -> raise Bad_arguments)
                  in
                  match Mode_expr.Constraint.check constraint_ with
                  | Ok () -> constraint_
                  | Error message ->
                    unexpected
                      ~expected:
                        (sprintf "a well-formed mode constraint (%s)" message)
                      cursor
                in
                (match arg 1 (list constraint_) with
                 | [] ->
                   unexpected ~expected:"at least one mode constraint" cursor
                 | constraints -> Constrained (arg 0 type_expr, constraints))
              | `Plain | `Arrow_side | `Member | `Type_arg ->
                unexpected
                  ~expected:
                    "a type without mode constraints: they are only on an \
                     annotation's type"
                  cursor)
           | "Modality", 2 ->
             (match at with
              | `Type_arg | `Member ->
                Modality (arg 0 type_expr, arg 1 mode_expr)
              | `Plain | `Arrow_side | `Annotation ->
                unexpected
                  ~expected:
                    "a type without a modality: a modality is only on a type \
                     argument, a record field or a constructor's argument, as \
                     in [ptr[t @@ external]]"
                  cursor)
           | _ -> raise Bad_arguments))
  and mode_axis cursor : Mode_expr.Axis.t =
    variant
      (Canonical_name.prelude [ "Stag"; "Mode_expr"; "Axis" ] "t")
      cursor
      ~f:(fun ctor _constructor values : Mode_expr.Axis.t ->
        match ctor, args_count values with
        | "Stage", 0 -> Stage
        | "Provenance", 0 -> Provenance
        | "Locality", 0 -> Locality
        | "Access", 0 -> Access
        | _ -> raise Bad_arguments)
  and mode_atom cursor : Mode_expr.Atom.t =
    variant
      (Canonical_name.prelude [ "Stag"; "Mode_expr"; "Atom" ] "t")
      cursor
      ~f:(fun ctor _constructor values : Mode_expr.Atom.t ->
        match args_count values with
        | 0 -> Mode_expr.Atom.t_of_sexp (Atom ctor)
        | _ -> raise Bad_arguments)
  and mode_term cursor : Mode_expr.Term.t =
    variant
      (Canonical_name.prelude [ "Stag"; "Mode_expr"; "Term" ] "t")
      cursor
      ~f:(fun ctor constructor values : Mode_expr.Term.t ->
        let arg i read = read_arg ~constructor values i read in
        match ctor, args_count values with
        | "Mode", 1 -> Mode (arg 0 mode_expr)
        | "Axis", 2 -> Axis (arg 0 mode_axis, arg 1 mode_expr)
        | "Meet", 2 -> Meet (arg 0 mode_term, arg 1 mode_atom)
        | "Meet_terms", 2 -> Meet_terms (arg 0 mode_term, arg 1 mode_term)
        | "Release", 1 -> Release (arg 0 mode_term)
        | "Static_if_const", 1 -> Static_if_const (arg 0 mode_term)
        | "Const_if_static", 1 -> Const_if_static (arg 0 mode_term)
        | _ -> raise Bad_arguments)
  and mode_var cursor : Mode_expr.Var_name.t =
    variant
      (Canonical_name.prelude [ "Stag"; "Mode_expr"; "Var_name" ] "t")
      cursor
      ~f:(fun ctor constructor values : Mode_expr.Var_name.t ->
        let arg i read = read_arg ~constructor values i read in
        match ctor, args_count values with
        | "Named", 1 -> Named (arg 0 (ident Tyvar))
        | "Anonymous", 0 -> Anonymous
        | _ -> raise Bad_arguments)
  and layout_var cursor : Mode_expr.Layout_var.t =
    variant
      (Canonical_name.prelude [ "Stag"; "Mode_expr"; "Layout_var" ] "t")
      cursor
      ~f:(fun ctor constructor values : Mode_expr.Layout_var.t ->
        let arg i read = read_arg ~constructor values i read in
        match ctor, args_count values with
        | "Ty", 1 -> Ty (arg 0 (ident Tyvar))
        | "Row", 1 -> Row (arg 0 (ident Tyvar))
        | _ -> raise Bad_arguments)
  and mode_expr cursor : Mode_expr.t =
    Located.create
      ~loc
      (variant
         (Canonical_name.prelude [ "Stag"; "Mode_expr" ] "t")
         cursor
         ~f:(fun ctor constructor values : Mode_expr.desc ->
           let arg i read = read_arg ~constructor values i read in
           match ctor, args_count values with
           | "Var", 1 -> Var (arg 0 mode_var)
           | "Atoms", 1 ->
             arg 0 (fun c : Mode_expr.desc ->
               let atoms = list mode_atom c in
               if List.is_empty atoms
                  || List.contains_dup
                       (List.map atoms ~f:Mode_expr.Atom.axis)
                       ~compare:Mode_expr.Axis.compare
               then
                 unexpected ~expected:"atoms of distinct axes, at least one" c
               else Atoms atoms)
           | "Var_at", 2 ->
             let locality =
               arg 0 (fun c ->
                 let atom = mode_atom c in
                 match Mode_expr.Atom.axis atom with
                 | Locality -> atom
                 | Stage | Provenance | Access ->
                   unexpected ~expected:"a locality" c)
             in
             Var_at (locality, arg 1 mode_var)
           | "Meet_vars", 2 -> Meet_vars (arg 0 mode_var, arg 1 mode_var)
           | _ -> raise Bad_arguments))
  and row ~(labels : Ident_kind.t) cursor : Type_expr.row =
    Located.create
      ~loc
      (variant
         (Canonical_name.prelude [ "Stag"; "Type_expr"; "Row" ] "t")
         cursor
         ~f:(fun ctor constructor values : Type_expr.row_desc ->
           let arg i read = read_arg ~constructor values i read in
           match ctor, args_count values with
           | "Empty", 0 -> Empty
           | "Extend", 3 ->
             Extend (arg 0 (name labels), arg 1 type_expr, arg 2 (row ~labels))
           | "Absent", 2 -> Absent (arg 0 (name labels), arg 1 (row ~labels))
           | "Var", 1 -> Var (arg 0 (name Tyvar))
           | _ -> raise Bad_arguments))
  and type_arg cursor =
    variant
      (Canonical_name.prelude [ "Stag"; "Type_expr"; "Arg" ] "t")
      cursor
      ~f:(fun ctor constructor values : Type_expr.arg ->
        let arg i read = read_arg ~constructor values i read in
        match ctor, args_count values with
        | "Ty", 1 -> Ty (arg 0 (type_expr ~at:`Type_arg))
        | "Row", 1 -> Row (arg 0 (row ~labels:Label))
        | "Mode", 1 -> Mode (arg 0 mode_expr)
        | _ -> raise Bad_arguments)
  and type_decl cursor : Type_decl.t =
    let param cursor =
      Located.create
        ~loc
        (variant
           (Canonical_name.prelude [ "Stag"; "Type_decl"; "Param" ] "t")
           cursor
           ~f:(fun ctor constructor values : Type_decl.Param.t ->
             let arg i read = read_arg ~constructor values i read in
             match ctor, args_count values with
             | "Ty", 1 -> Ty (arg 0 (ident Tyvar))
             | "Row", 1 -> Row (arg 0 (ident Tyvar))
             | "Mode", 1 -> Mode (arg 0 (ident Tyvar))
             | _ -> raise Bad_arguments))
    in
    { name = field "name" (name Lower) cursor
    ; params = field "params" (list param) cursor
    ; kind = field "kind" type_decl_kind cursor
    ; nonrec_ = false
    }
  and type_decl_kind cursor : Type_decl.Kind.t =
    variant
      (Canonical_name.prelude [ "Stag"; "Type_decl"; "Kind" ] "t")
      cursor
      ~f:(fun ctor constructor values : Type_decl.Kind.t ->
        let arg i read = read_arg ~constructor values i read in
        match ctor, args_count values with
        | "Variant", 1 ->
          Variant
            (arg 0 (list (pair (name Upper) (list (type_expr ~at:`Member)))))
        | "Record", 1 ->
          Record (arg 0 (fields (pair (name Lower) (type_expr ~at:`Member))))
        | "Alias", 1 -> Alias (arg 0 type_expr)
        | "Abstract", 0 -> Abstract
        | "Splice", 1 -> Splice (Located.create ~loc (arg 0 expr))
        | _ -> raise Bad_arguments)
  and binder cursor : Binder.t =
    let text = ident Binder cursor in
    if String.equal text "_"
    then Wildcard loc
    else Name (Located.create ~loc text)
  and binding cursor = pair binder annot cursor
  and annot cursor : Annot.t =
    { ty = field "ty" (option (type_expr ~at:`Annotation)) cursor
    ; mode = field "mode" (option mode_expr) cursor
    }
  and offset_step cursor : Offset_step.t =
    variant
      (Canonical_name.prelude [ "Stag"; "Offset_step" ] "t")
      cursor
      ~f:(fun ctor constructor values : Offset_step.t ->
        let arg i read = read_arg ~constructor values i read in
        match ctor, args_count values with
        | "Field", 1 -> Field (arg 0 (decl_path Lower))
        | "Poly_field", 1 -> Poly_field (arg 0 (name Label))
        | _ -> raise Bad_arguments)
  and pattern cursor : Pattern.t =
    Located.create
      ~loc
      (variant
         (Canonical_name.prelude [ "Stag"; "Pattern" ] "t")
         cursor
         ~f:(fun ctor constructor values : Pattern.desc ->
           let arg i read = read_arg ~constructor values i read in
           match ctor, args_count values with
           | "Any", 0 -> Any
           | "Var", 1 -> Var (arg 0 (ident Lower))
           | "Lit", 1 -> Lit (arg 0 lit)
           | "Tuple", 1 -> Tuple (arg 0 (components ~min:2 pattern))
           | "Array", 1 ->
             arg 0 (fun record : Pattern.desc ->
               Array
                 { items = field "items" (list pattern) record
                 ; open_ = field "open_" bool record
                 })
           | "Deref", 1 -> Deref (arg 0 pattern)
           | "Construct", 2 ->
             Construct (arg 0 (decl_path Upper), arg 1 (list pattern))
           | "Record", 1 ->
             Record (arg 0 (fields (pair (decl_path Lower) pattern)))
           | "Poly_variant", 2 ->
             Poly_variant (arg 0 (name Label), arg 1 (option pattern))
           | "Poly_record", 1 ->
             arg 0 (fun record : Pattern.desc ->
               Poly_record
                 { fields =
                     field "fields" (list (pair (name Label) pattern)) record
                 ; rest = field "rest" rest record
                 })
           | "Exception", 1 -> Exception (arg 0 pattern)
           | "Or", 2 -> Or (arg 0 pattern, arg 1 pattern)
           | _ -> raise Bad_arguments))
  and rest cursor =
    variant
      (Canonical_name.prelude [ "Stag"; "Pattern"; "Rest" ] "t")
      cursor
      ~f:(fun ctor constructor values : Pattern.Rest.t ->
        let arg i read = read_arg ~constructor values i read in
        match ctor, args_count values with
        | "Closed", 0 -> Closed
        | "Open", 0 -> Open
        | "Bind", 1 -> Bind (arg 0 (name Lower))
        | _ -> raise Bad_arguments)
  and expr cursor : Expr.t =
    let labelled = list (pair (name Label) expr) in
    Located.create
      ~loc
      (variant
         (Canonical_name.prelude [ "Stag"; "Expr" ] "t")
         cursor
         ~f:(fun ctor constructor values : Expr.desc ->
           let arg i read = read_arg ~constructor values i read in
           match ctor, args_count values with
           | "Lit", 1 -> Lit (arg 0 lit)
           | "Var", 2 ->
             Var (arg 0 (fun c -> (decl_path Lower c).txt), arg 1 annot)
           | "App", 2 -> App (arg 0 expr, arg 1 expr)
           | "Seq", 2 -> Seq (arg 0 expr, arg 1 expr)
           | "Let", 5 ->
             Let
               ( arg 0 binder
               , arg 1 (list binding)
               , arg 2 annot
               , arg 3 expr
               , arg 4 expr )
           | "Let_nonrec", 5 ->
             Let_nonrec
               ( arg 0 binder
               , arg 1 (list binding)
               , arg 2 annot
               , arg 3 expr
               , arg 4 expr )
           | "Let_mut", 4 ->
             Let_mut (arg 0 binder, arg 1 annot, arg 2 expr, arg 3 expr)
           | "Assign", 2 -> Assign (arg 0 (decl_path Lower), arg 1 expr)
           | "Store", 2 -> Store (arg 0 expr, arg 1 expr)
           | "Fun", 2 -> Fun (arg 0 (params binding), arg 1 expr)
           | "Splice", 1 ->
             arg 0 (fun splice : Expr.desc ->
               Splice
                 { expr = field "expr" expr splice
                 ; subs =
                     field
                       "subs"
                       (option (list (pair (name Lower) (option expr))))
                       splice
                 })
           | "Quote", 1 -> Quote (arg 0 expr)
           | "Tuple", 1 -> Tuple (arg 0 (components ~min:2 expr))
           | "Array", 1 -> Array (arg 0 (list expr))
           | "Index", 2 -> Index (arg 0 expr, arg 1 expr)
           | "Index_set", 3 -> Index_set (arg 0 expr, arg 1 expr, arg 2 expr)
           | "Deref", 1 -> Deref (arg 0 expr)
           | "Addr", 1 -> Addr (arg 0 expr)
           | "Construct", 2 ->
             Construct (arg 0 (decl_path Upper), arg 1 (list expr))
           | "Record", 1 ->
             Record (arg 0 (fields (pair (decl_path Lower) expr)))
           | "Field", 2 -> Field (arg 0 expr, arg 1 (decl_path Lower))
           | "Record_update", 2 ->
             Record_update
               (arg 0 expr, arg 1 (fields (pair (decl_path Lower) expr)))
           | "Type", 1 -> Type (arg 0 type_expr)
           | "Match", 2 -> Match (arg 0 expr, arg 1 (list (pair pattern expr)))
           | "Poly_record", 1 -> Poly_record (arg 0 labelled)
           | "Poly_field", 2 -> Poly_field (arg 0 expr, arg 1 (name Label))
           | "Offset", 1 -> Offset (arg 0 (list offset_step))
           | "At_offset", 2 -> At_offset (arg 0 expr, arg 1 expr)
           | "Poly_extend", 2 -> Poly_extend (arg 0 labelled, arg 1 expr)
           | "Poly_restrict", 2 -> Poly_restrict (arg 0 expr, arg 1 (name Label))
           | "Poly_update", 2 -> Poly_update (arg 0 expr, arg 1 labelled)
           | "Poly_variant", 2 ->
             Poly_variant (arg 0 (name Label), arg 1 (option expr))
           | "Expect", 1 -> Expect (Located.create ~loc (arg 0 string))
           | "Struct_quote", 1 -> Struct_quote (arg 0 (list toplevel))
           | "Stack", 1 -> Stack (arg 0 expr)
           | "Exclave", 1 -> Exclave (arg 0 expr)
           | "Region", 1 -> Region (arg 0 expr)
           | "Nontail", 1 ->
             (match arg 0 expr with
              | { txt = App _; _ } as app -> Nontail app
              | _ -> unexpected ~expected:"an application under Nontail" cursor)
           | "Annotated", 2 -> Expr.annotated (arg 0 expr) (arg 1 annot)
           | "Forget", 2 -> Forget (arg 0 (list (name Binder)), arg 1 expr)
           | "Attributed", 2 ->
             Attributed
               (arg 0 expr, arg 1 (attribute ~position:Attribute.Position.Expr))
           | "Sealed", 1 ->
             In_viewpoint
               (arg 0 (fun (c : Cursor.t) : Syntax.Sealed_expr.t ->
                  match expand_ty runtime_types c.ty with
                  | TCon (n, [])
                    when Option.equal
                           Prelude_type.equal
                           (Prelude_type.find n)
                           (Some Sealed_expr) ->
                    let addr = Memory.load_addr c.src_p in
                    (match
                       Runtime_state.get_handle
                         state
                         Runtime_objects.Sealed_expr_val.handle_kind
                         addr
                     with
                     | Some sealed -> sealed
                     | None -> unexpected ~expected:"a Stag.Sealed_expr.t" c)
                  | _ -> unexpected ~expected:"a Stag.Sealed_expr.t" c))
           | _ -> raise Bad_arguments))
  and attribute cursor ~position : Attribute.t =
    let attribute : Attribute.t =
      { name = Located.create ~loc (field "name" string cursor)
      ; payload =
          field
            "payload"
            (option (fun payload -> Located.create ~loc (string payload)))
            cursor
      }
    in
    match position, attribute.name.txt with
    | Attribute.Position.Expr, "nontail" ->
      unexpected
        ~expected:"an attribute other than `nontail` (use Stag.Expr.Nontail)"
        cursor
    | _ ->
      (match Attribute.validate attribute ~position with
       | Ok () -> attribute
       | Error (_, message) -> unexpected ~expected:message cursor)
  and toplevel cursor : Toplevel.t =
    Located.create
      ~loc
      (variant
         (Canonical_name.prelude [ "Stag"; "Toplevel" ] "t")
         cursor
         ~f:(fun ctor constructor values : Toplevel.desc ->
           let arg i read = read_arg ~constructor values i read in
           match ctor, args_count values with
           | "Let", 4 ->
             Let
               ( arg 0 (name Binder)
               , arg 1 (list binding)
               , arg 2 annot
               , arg 3 expr )
           | "Let_nonrec", 4 ->
             Let_nonrec
               ( arg 0 (name Binder)
               , arg 1 (list binding)
               , arg 2 annot
               , arg 3 expr )
           | "Let_mut", 3 ->
             Let_mut (arg 0 (name Binder), arg 1 annot, arg 2 expr)
           | "Type", 1 -> Type (arg 0 type_decl)
           | "Type_nonrec", 1 -> Type { (arg 0 type_decl) with nonrec_ = true }
           | "Exception", 2 ->
             Exception (arg 0 (name Upper), arg 1 (list type_expr))
           | "External", 1 ->
             arg 0 (fun external_ : Toplevel.desc ->
               External
                 { name = field "name" (name Lower) external_
                 ; ty = field "ty" type_expr external_
                 ; symbol =
                     Located.create ~loc (field "symbol" string external_)
                 })
           | "Module", 2 -> Module (arg 0 (name Upper), arg 1 (list toplevel))
           | "Module_alias", 2 ->
             Module_alias
               ( arg 0 (name Upper)
               , None
               , Located.create ~loc (arg 1 (path Upper)) )
           | "Module_splice", 2 ->
             Module_splice (arg 0 (name Upper), arg 1 expr, None)
           | "Include", 1 -> Include (arg 0 expr, None)
           | "Expect_test", 1 ->
             arg 0 (fun test : Toplevel.desc ->
               Expect_test
                 { name = Located.create ~loc (field "name" string test)
                 ; body = field "body" expr test
                 })
           | "Bench", 1 ->
             arg 0 (fun bench : Toplevel.desc ->
               Bench
                 { name = Located.create ~loc (field "name" string bench)
                 ; param =
                     field
                       "param"
                       (option (fun c : Bench_param.t ->
                          let name, args = pair (name Lower) (list expr) c in
                          match args with
                          | [] ->
                            unexpected
                              ~expected:"a parameter with at least one argument"
                              c
                          | args -> { name; args }))
                       bench
                 ; body = field "body" expr bench
                 })
           | "Attributed", 2 ->
             Attributed (arg 0 toplevel, arg 1 (attribute ~position:Item))
           | "Attribute", 1 -> Attribute (arg 0 (attribute ~position:Floating))
           | _ -> raise Bad_arguments))
  in
  let program cursor = list toplevel cursor in
  match
    match kind with
    | Expr -> (expr root : a)
    | Type_expr -> type_expr root
    | Type_decl_kind -> type_decl_kind root
    | Program -> program root
  with
  | result -> Ok result
  | exception Malformed malformed ->
    Error (Error.of_string (Malformed.to_string malformed))
;;
