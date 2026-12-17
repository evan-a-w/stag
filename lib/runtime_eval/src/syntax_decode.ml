open! Import
open Syntax
open Type_layout_util
module Addr = Memory.Addr

module Cursor = struct
  type t =
    { ty : Type.ty
    ; layout : Layout.t
    ; addr : Addr.t
    }

  let sub t ~ty ~(place : Layout.Place.t) =
    { ty; layout = place.layout; addr = Addr.add t.addr place.offset }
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
  ~src
  : a Or_error.t
  =
  let root = { Cursor.ty; layout; addr = src } in
  let resolver = Runtime_types.resolver runtime_types in
  let format_cursor (c : Cursor.t) =
    format_value ~ty:c.ty ~layout:c.layout ~src:c.addr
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
         let addr = Memory.load_addr cursor.addr in
         let inner_layout = layout_of_ty_exn runtime_types inner_ty in
         Some { Cursor.ty = inner_ty; layout = inner_layout; addr }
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
         let case = Layout_mem.read_discriminant disc ~src:cursor.addr in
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
       | Record _ | Alias _ | Abstract | Abstract_unsized ->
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
      match constructor Prelude_name.list cursor with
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
    match constructor Prelude_name.option cursor with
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
      Int64_u.to_int64 (Memory.load_64 cursor.addr)
    | _ -> unexpected ~expected:"an int" cursor
  in
  let bool (cursor : Cursor.t) =
    match expand_ty runtime_types cursor.ty with
    | TCon (name, args) when expect_prim Bool name args ->
      Layout_mem.load_scalar_int I8 cursor.addr <> 0
    | _ -> unexpected ~expected:"a bool" cursor
  in
  let char (cursor : Cursor.t) =
    match expand_ty runtime_types cursor.ty with
    | TCon (name, args) when expect_prim Char name args ->
      Char.of_int_exn (Layout_mem.load_scalar_int I8 cursor.addr)
    | _ -> unexpected ~expected:"a char" cursor
  in
  let string (cursor : Cursor.t) =
    match expand_ty runtime_types cursor.ty with
    | TCon (name, args) when expect_prim String name args ->
      Runtime_state.read_string (Memory.load_addr cursor.addr)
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
         Prelude_name.Stag.Path.t
         cursor
         ~f:(fun ctor constructor values : Decl_path.t ->
           let arg i read = read_arg ~constructor values i read in
           match ctor, args_count values with
           | "Name", 1 -> arg 0 (path kind)
           | "Ref", 1 ->
             arg 0 (fun (c : Cursor.t) : Decl_path.t ->
               match expand_ty runtime_types c.ty with
               | TCon (n, _) when Prelude_type.is_ref_name n ->
                 let addr = Memory.load_addr c.addr in
                 (match
                    match decl_ref with
                    | Some decl_ref -> decl_ref addr
                    | None ->
                      Runtime_state.get_handle
                        state
                        Runtime_objects.Decl_ref_val.handle_kind
                        addr
                  with
                  | Some (Decl { name; kind = _ }) -> Resolved name
                  | Some (Module path) -> Resolved_module path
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
  let fields read cursor =
    match list read cursor with
    | [] -> unexpected ~expected:"at least one field" cursor
    | fields -> fields
  in
  let lit cursor =
    variant
      Prelude_name.Stag.Lit.t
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
      (`Plain
       : [ `Plain
         | `Frame
         | `Arrow_side
         | `Member
         | `Annotation
         | `Constrained_inner
         | `Type_arg
         | `Val_sig
         ]))
    cursor
    : Type_expr.t
    =
    Located.create
      ~loc
      (variant
         Prelude_name.Stag.Type_expr.t
         cursor
         ~f:(fun ctor constructor values : Type_expr.desc ->
           let arg i read = read_arg ~constructor values i read in
           match ctor, args_count values with
           | "Var", 1 -> Var (arg 0 (ident Tyvar))
           | "Wildcard", 0 -> Wildcard
           | "Con", 2 ->
             let path_kind : Decl_path_kind.t =
               match at with
               | `Frame -> Frame
               | _ -> Type
             in
             Con (arg 0 (decl_path path_kind), arg 1 (list type_arg))
           | "Arrow", 2 ->
             Arrow
               ( arg 0 (type_expr ~at:`Arrow_side)
               , arg 1 (type_expr ~at:`Arrow_side) )
           | "Curried_arrow", 3 ->
             Curried_arrow
               ( arg 0 (type_expr ~at:`Arrow_side)
               , arg 1 mode_expr
               , arg 2 (type_expr ~at:`Arrow_side) )
           | "Implicit_arrow", 3 ->
             Implicit_arrow
               ( arg 0 (name Upper)
               , arg 1 module_type
               , arg 2 (type_expr ~at:`Arrow_side) )
           | "Package", 1 -> Package (arg 0 module_type)
           | "Coroutine", 1 ->
             arg 0 (fun co : Type_expr.desc ->
               Coroutine
                 { arg = field "arg" (type_expr ~at:`Arrow_side) co
                 ; yield = field "yield" (type_expr ~at:`Arrow_side) co
                 ; ret = field "ret" (type_expr ~at:`Arrow_side) co
                 ; frame = field "frame" (option frame) co
                 })
           | "Unboxed_arrow", 1 ->
             arg 0 (fun u : Type_expr.desc ->
               Unboxed_arrow
                 { arg = field "arg" (type_expr ~at:`Arrow_side) u
                 ; ret = field "ret" (type_expr ~at:`Arrow_side) u
                 ; frame = field "frame" (option frame) u
                 })
           | "Tuple", 1 -> Tuple (arg 0 (components ~min:0 type_expr))
           | "Code", 1 ->
             arg 0 (fun code : Type_expr.desc ->
               Code
                 { inner = field "inner" (type_expr ~at:`Arrow_side) code
                 ; context = field "context" (row ~labels:Lower) code
                 })
           | "Record", 1 -> Record (arg 0 (row ~labels:Label))
           | "Variant", 1 -> Variant (arg 0 (row ~labels:Label))
           | "Mut", 1 -> Mut (arg 0 (type_expr ~at:`Arrow_side))
           | "Immut", 1 ->
             let inner = arg 0 (type_expr ~at:`Arrow_side) in
             (match inner.txt with
              | Write_mode _ ->
                unexpected
                  ~expected:
                    "an `immut` context entry without a write mode `<- ...`"
                  cursor
              | _ -> Immut inner)
           | "Maybe_mut", 2 ->
             Maybe_mut (arg 0 (name Tyvar), arg 1 (type_expr ~at:`Arrow_side))
           | "Maybe_present", 2 ->
             Maybe_present (arg 0 (name Tyvar), arg 1 (type_expr ~at))
           | "Recursive", 2 -> Recursive (arg 0 type_expr, arg 1 (name Tyvar))
           | "Splice", 1 -> Splice (arg 0 expr)
           | "Moded", 2 ->
             (match at with
              | `Arrow_side -> Moded (arg 0 type_expr, arg 1 mode_expr)
              | `Plain
              | `Frame
              | `Member
              | `Annotation
              | `Constrained_inner
              | `Type_arg
              | `Val_sig ->
                unexpected
                  ~expected:
                    "a type without a mode: a mode is only on a function \
                     type's argument or result, a code type's value, or a \
                     context entry"
                  cursor)
           | "Write_mode", 2 ->
             Write_mode (arg 0 (type_expr ~at:`Arrow_side), arg 1 mode_expr)
           | "Constrained", 2 ->
             (match at with
              | `Annotation | `Val_sig ->
                let constraint_ cursor : Mode_expr.Constraint.t =
                  let constraint_ =
                    variant
                      Prelude_name.Stag.Mode_expr.Constraint.t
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
                        | "Unsized", 1 -> Unsized (arg 0 layout_var)
                        | "Row_implicit", 2 ->
                          Row_implicit
                            { row = arg 0 (ident Tyvar)
                            ; sig_path =
                                Located.create ~loc (arg 1 (path Upper))
                            }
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
                 | constraints ->
                   Constrained
                     (arg 0 (type_expr ~at:`Constrained_inner), constraints))
              | `Plain
              | `Frame
              | `Arrow_side
              | `Member
              | `Constrained_inner
              | `Type_arg ->
                unexpected
                  ~expected:
                    "a type without mode constraints: they are only on an \
                     annotation's type"
                  cursor)
           | "Bounded", 2 ->
             (match at with
              | `Annotation | `Val_sig | `Constrained_inner ->
                (match arg 1 (list type_bound) with
                 | [] -> unexpected ~expected:"at least one type bound" cursor
                 | bounds -> Bounded (arg 0 type_expr, bounds))
              | `Plain | `Frame | `Arrow_side | `Member | `Type_arg ->
                unexpected
                  ~expected:
                    "a type without a `where` bound: bounds are only on a \
                     `val` or annotation's type"
                  cursor)
           | "Modality", 2 ->
             (match at with
              | `Type_arg | `Member ->
                Modality (arg 0 type_expr, arg 1 mode_expr)
              | `Val_sig ->
                Modality (arg 0 (type_expr ~at:`Annotation), arg 1 mode_expr)
              | `Plain | `Frame | `Arrow_side | `Annotation | `Constrained_inner
                ->
                unexpected
                  ~expected:
                    "a type without a modality: a modality is only on a type \
                     argument, a record field or a constructor's argument, as \
                     in [ptr[t @@ external]]"
                  cursor)
           | _ -> raise Bad_arguments))
  and frame cursor : Type_expr.Frame.t =
    variant
      Prelude_name.Stag.Type_expr.Frame.t
      cursor
      ~f:(fun ctor constructor values : Type_expr.Frame.t ->
        let arg i read = read_arg ~constructor values i read in
        match ctor, args_count values with
        | "Wildcard", 1 -> Wildcard (arg 0 frame_ability)
        | "Type", 1 -> Type (arg 0 (type_expr ~at:`Frame))
        | _ -> raise Bad_arguments)
  and frame_ability cursor : Frame_ability.t =
    variant
      Prelude_name.Stag.Type_expr.Frame_ability.t
      cursor
      ~f:(fun ctor _constructor values : Frame_ability.t ->
        match ctor, args_count values with
        | "Opaque", 0 -> Opaque
        | "Free", 0 -> Free
        | "Copy", 0 -> Copy
        | _ -> raise Bad_arguments)
  and bound_lock cursor : Type_expr.Bound.Lock.t Located.t =
    Located.create
      ~loc
      (variant
         Prelude_name.Stag.Type_expr.Bound_lock.t
         cursor
         ~f:(fun ctor constructor values : Type_expr.Bound.Lock.t ->
           let arg i read = read_arg ~constructor values i read in
           match ctor, args_count values with
           | "Closure", 1 -> Closure (arg 0 (option mode_expr))
           | "Region", 0 -> Region
           | "Exclave", 0 -> Exclave
           | _ -> raise Bad_arguments))
  and type_bound cursor : Type_expr.Bound.t =
    Located.create
      ~loc
      (variant
         Prelude_name.Stag.Type_expr.Bound.t
         cursor
         ~f:(fun ctor constructor values : Type_expr.Bound.desc ->
           let arg i read = read_arg ~constructor values i read in
           match ctor, args_count values with
           | "Row_bound", 1 ->
             arg 0 (fun r : Type_expr.Bound.desc ->
               Row_bound
                 { lower = field "lower" (row ~labels:Lower) r
                 ; upper = field "upper" (row ~labels:Lower) r
                 ; except = field "except" (list (name Lower)) r
                 ; locks = field "locks" (list bound_lock) r
                 })
           | "Presence_bound", 1 ->
             arg 0 (fun r : Type_expr.Bound.desc ->
               Presence_bound
                 { lower = field "lower" (name Tyvar) r
                 ; upper = field "upper" (name Tyvar) r
                 })
           | "Equal", 1 ->
             arg 0 (fun r : Type_expr.Bound.desc ->
               Equal
                 { guard = field "guard" (option (name Tyvar)) r
                 ; left = field "left" type_expr r
                 ; right = field "right" type_expr r
                 })
           | "Assign", 1 ->
             arg 0 (fun r : Type_expr.Bound.desc ->
               Assign
                 { guard = field "guard" (option (name Tyvar)) r
                 ; name = field "name" (name Lower) r
                 ; ty = field "ty" type_expr r
                 ; inner = field "inner" mode_expr r
                 ; outer = field "outer" mode_expr r
                 ; locks = field "locks" (list bound_lock) r
                 })
           | _ -> raise Bad_arguments))
  and mode_axis cursor : Mode_expr.Axis.t =
    variant
      Prelude_name.Stag.Mode_expr.Axis.t
      cursor
      ~f:(fun ctor _constructor values : Mode_expr.Axis.t ->
        match ctor, args_count values with
        | "Stage", 0 -> Stage
        | "Provenance", 0 -> Provenance
        | "Locality", 0 -> Locality
        | "Access", 0 -> Access
        | "Ownership", 0 -> Ownership
        | _ -> raise Bad_arguments)
  and mode_atom cursor : Mode_expr.Atom.t =
    variant
      Prelude_name.Stag.Mode_expr.Atom.t
      cursor
      ~f:(fun ctor _constructor values : Mode_expr.Atom.t ->
        match args_count values, Mode_expr.Atom.of_constructor_name ctor with
        | 0, Some atom -> atom
        | _ -> raise Bad_arguments)
  and mode_term cursor : Mode_expr.Term.t =
    variant
      Prelude_name.Stag.Mode_expr.Term.t
      cursor
      ~f:(fun ctor constructor values : Mode_expr.Term.t ->
        let arg i read = read_arg ~constructor values i read in
        match ctor, args_count values with
        | "Mode", 1 -> Mode (arg 0 mode_expr)
        | "Axis", 2 -> Axis (arg 0 mode_axis, arg 1 mode_expr)
        | "Axis_join", 2 ->
          let axis = arg 0 mode_axis in
          let modes = arg 1 (list mode_expr) in
          if List.length modes < 2
             || not
                  (List.for_all modes ~f:(function
                    | { txt = Var _; _ } -> true
                    | _ -> false))
          then
            unexpected
              ~expected:"at least two mode variables in Axis_join"
              cursor
          else Axis_join (axis, modes)
        | "Meet", 2 -> Meet (arg 0 mode_term, arg 1 mode_atom)
        | "Meet_terms", 2 -> Meet_terms (arg 0 mode_term, arg 1 mode_term)
        | "Release", 1 -> Release (arg 0 mode_term)
        | "Static_if_const", 1 -> Static_if_const (arg 0 mode_term)
        | "Const_if_static", 1 -> Const_if_static (arg 0 mode_term)
        | _ -> raise Bad_arguments)
  and mode_var cursor : Mode_expr.Var_name.t =
    variant
      Prelude_name.Stag.Mode_expr.Var_name.t
      cursor
      ~f:(fun ctor constructor values : Mode_expr.Var_name.t ->
        let arg i read = read_arg ~constructor values i read in
        match ctor, args_count values with
        | "Named", 1 -> Named (arg 0 (ident Tyvar))
        | "Anonymous", 0 -> Anonymous
        | _ -> raise Bad_arguments)
  and layout_var cursor : Mode_expr.Layout_var.t =
    variant
      Prelude_name.Stag.Mode_expr.Layout_var.t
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
         Prelude_name.Stag.Mode_expr.t
         cursor
         ~f:(fun ctor constructor values : Mode_expr.desc ->
           let arg i read = read_arg ~constructor values i read in
           match ctor, args_count values with
           | "Var", 1 -> Var (arg 0 mode_var)
           | "Var_bounded", 2 ->
             let var = arg 0 mode_var in
             let bounds = arg 1 (list mode_var_bound) in
             if List.is_empty bounds
             then unexpected ~expected:"at least one inline mode bound" cursor
             else Var_bounded (var, bounds)
           | "Atoms", 1 -> Atoms (arg 0 mode_atoms)
           | "Var_at", 2 ->
             let locality =
               arg 0 (fun c ->
                 let atom = mode_atom c in
                 match Mode_expr.Atom.axis atom with
                 | Locality -> atom
                 | Stage | Provenance | Access | Ownership ->
                   unexpected ~expected:"a locality" c)
             in
             Var_at (locality, arg 1 mode_var)
           | "Meet_vars", 2 -> Meet_vars (arg 0 mode_var, arg 1 mode_var)
           | "Exclave", 1 -> Exclave (arg 0 mode_expr)
           | "Bounded", 2 ->
             let base = arg 0 (option mode_expr) in
             let bounds = arg 1 (list mode_bound) in
             if List.is_empty bounds
             then unexpected ~expected:"at least one mode bound" cursor
             else Bounded (base, bounds)
           | _ -> raise Bad_arguments))
  and mode_atoms cursor =
    let atoms = list mode_atom cursor in
    if List.is_empty atoms || Mode_expr.Atom.has_duplicate_axis atoms
    then unexpected ~expected:"atoms of distinct axes, at least one" cursor
    else atoms
  and mode_bound cursor : Mode_expr.Bound.t =
    variant
      Prelude_name.Stag.Mode_expr.Bound.t
      cursor
      ~f:(fun ctor constructor values : Mode_expr.Bound.t ->
        let arg i read = read_arg ~constructor values i read in
        match ctor, args_count values with
        | "At_most", 1 -> At_most (arg 0 mode_atoms)
        | "At_least", 1 -> At_least (arg 0 mode_atoms)
        | _ -> raise Bad_arguments)
  and named_mode_var cursor : Mode_expr.Var_name.t =
    match mode_var cursor with
    | Named _ as name -> name
    | Anonymous -> unexpected ~expected:"a named mode variable" cursor
  and mode_var_bound_target cursor : Mode_expr.Var_bound.Target.t =
    variant
      Prelude_name.Stag.Mode_expr.Var_bound.Target.t
      cursor
      ~f:(fun ctor constructor values : Mode_expr.Var_bound.Target.t ->
        let arg i read = read_arg ~constructor values i read in
        match ctor, args_count values with
        | "Atoms", 1 -> Atoms (arg 0 mode_atoms)
        | "Var", 1 -> Var (arg 0 named_mode_var)
        | "Axis", 2 ->
          let axis = arg 0 mode_axis in
          let vars = arg 1 (list named_mode_var) in
          if List.is_empty vars
          then unexpected ~expected:"at least one named mode variable" cursor
          else Axis (axis, vars)
        | _ -> raise Bad_arguments)
  and mode_var_bound cursor : Mode_expr.Var_bound.t =
    variant
      Prelude_name.Stag.Mode_expr.Var_bound.t
      cursor
      ~f:(fun ctor constructor values : Mode_expr.Var_bound.t ->
        let arg i read = read_arg ~constructor values i read in
        match ctor, args_count values with
        | "At_most", 1 ->
          let target = arg 0 mode_var_bound_target in
          (match target with
           | Axis (_, _ :: _ :: _) ->
             unexpected ~expected:"a single variable for <= axis bound" cursor
           | _ -> At_most target)
        | "At_least", 1 -> At_least (arg 0 mode_var_bound_target)
        | _ -> raise Bad_arguments)
  and row ~(labels : Ident_kind.t) cursor : Type_expr.row =
    Located.create
      ~loc
      (variant
         Prelude_name.Stag.Type_expr.Row.t
         cursor
         ~f:(fun ctor constructor values : Type_expr.row_desc ->
           let arg i read = read_arg ~constructor values i read in
           match ctor, args_count values with
           | "Empty", 0 -> Empty
           | "Extend", 3 ->
             let entry_at =
               match labels with
               | Lower -> `Arrow_side
               | Type_name | Frame_name | Upper | Label | Tyvar | Binder ->
                 `Plain
             in
             Extend
               ( arg 0 (name labels)
               , arg 1 (type_expr ~at:entry_at)
               , arg 2 (row ~labels) )
           | "Absent", 2 -> Absent (arg 0 (name labels), arg 1 (row ~labels))
           | "Var", 1 -> Var (arg 0 (name Tyvar))
           | _ -> raise Bad_arguments))
  and type_arg cursor =
    variant
      Prelude_name.Stag.Type_expr.Arg.t
      cursor
      ~f:(fun ctor constructor values : Type_expr.arg ->
        let arg i read = read_arg ~constructor values i read in
        match ctor, args_count values with
        | "Ty", 1 -> Ty (arg 0 (type_expr ~at:`Type_arg))
        | "Row", 1 -> Row (arg 0 (row ~labels:Label))
        | "Mode", 1 -> Mode (arg 0 mode_expr)
        | _ -> raise Bad_arguments)
  and type_param cursor : Type_decl.Param.t Located.t =
    Located.create
      ~loc
      (variant
         Prelude_name.Stag.Type_decl.Param.t
         cursor
         ~f:(fun ctor constructor values : Type_decl.Param.t ->
           let arg i read = read_arg ~constructor values i read in
           match ctor, args_count values with
           | "Ty", 1 -> Ty (arg 0 (ident Tyvar))
           | "Unsized_ty", 1 -> Unsized_ty (arg 0 (ident Tyvar))
           | "Row", 1 -> Row (arg 0 (ident Tyvar))
           | "Mode", 1 -> Mode (arg 0 (ident Tyvar))
           | _ -> raise Bad_arguments))
  and type_decl cursor : Type_decl.t =
    { name = field "name" (name Type_name) cursor
    ; params = field "params" (list type_param) cursor
    ; kind = field "kind" type_decl_kind cursor
    ; nonrec_ = false
    }
  and type_decl_kind cursor : Type_decl.Kind.t =
    variant
      Prelude_name.Stag.Type_decl.Kind.t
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
        | "Abstract_unsized", 0 -> Abstract_unsized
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
      Prelude_name.Stag.Offset_step.t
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
         Prelude_name.Stag.Pattern.t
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
      Prelude_name.Stag.Pattern.Rest.t
      cursor
      ~f:(fun ctor constructor values : Pattern.Rest.t ->
        let arg i read = read_arg ~constructor values i read in
        match ctor, args_count values with
        | "Closed", 0 -> Closed
        | "Open", 0 -> Open
        | "Bind", 1 -> Bind (arg 0 (name Lower))
        | _ -> raise Bad_arguments)
  and implicit_param cursor = pair (name Upper) module_type cursor
  and module_type cursor : Module_type.t =
    Located.create
      ~loc
      (variant
         Prelude_name.Stag.Module_type.t
         cursor
         ~f:(fun ctor constructor values : Module_type.desc ->
           let arg i read = read_arg ~constructor values i read in
           match ctor, args_count values with
           | "Path", 1 -> Path (arg 0 (path Upper))
           | "Sig", 1 -> Sig (arg 0 (list sig_item))
           | "With", 2 -> With (arg 0 module_type, arg 1 module_constraint)
           | "Functor", 3 ->
             Functor ((arg 0 (name Upper), arg 1 module_type), arg 2 module_type)
           | _ -> raise Bad_arguments))
  and module_constraint cursor : Module_type.Constraint.t =
    variant
      Prelude_name.Stag.Module_type.Constraint.t
      cursor
      ~f:(fun ctor constructor values : Module_type.Constraint.t ->
        let arg i read = read_arg ~constructor values i read in
        match ctor, args_count values with
        | "With_type", 2 ->
          let modules = arg 0 (list (name Upper)) in
          let decl = arg 1 type_decl in
          (match decl.kind with
           | Alias _ -> With_type (modules, decl)
           | _ ->
             unexpected ~expected:"a type alias declaration in With_type" cursor)
        | "With_module", 2 ->
          With_module (arg 0 (name Upper), arg 1 (decl_path Module))
        | _ -> raise Bad_arguments)
  and sig_item cursor : Module_type.Item.t =
    Located.create
      ~loc
      (variant
         Prelude_name.Stag.Module_type.Item.t
         cursor
         ~f:(fun ctor constructor values : Module_type.Item.desc ->
           let arg i read = read_arg ~constructor values i read in
           match ctor, args_count values with
           | "Type", 1 -> Type (arg 0 type_decl)
           | "Val", 1 ->
             arg 0 (fun v : Module_type.Item.desc ->
               Val
                 { name = field "name" (name Lower) v
                 ; mut_ = field "mut_" bool v
                 ; ty = field "ty" (type_expr ~at:`Val_sig) v
                 })
           | "Exception", 2 ->
             Exception (arg 0 (name Upper), arg 1 (list (type_expr ~at:`Member)))
           | "Module", 2 -> Module (arg 0 (name Upper), arg 1 module_type)
           | "Module_alias", 2 ->
             Module_alias (arg 0 (name Upper), arg 1 (decl_path Module))
           | "Implicit_module", 1 ->
             arg 0 (fun im : Module_type.Item.desc ->
               Implicit_module
                 { name = field "name" (name Upper) im
                 ; type_params = field "type_params" (list type_param) im
                 ; implicit_params =
                     field "implicit_params" (list implicit_param) im
                 ; fallback = field "fallback" bool im
                 ; mty = field "mty" module_type im
                 })
           | "Module_type", 2 ->
             Module_type (arg 0 (name Upper), arg 1 module_type)
           | "Include", 1 -> Include (arg 0 module_type)
           | "Include_splice", 1 -> Include_splice (arg 0 expr)
           | "Apply", 2 -> Apply (arg 0 macro, arg 1 sig_item)
           | "Include_apply", 2 ->
             Include_apply (arg 0 macro, arg 1 (list sig_item))
           | "Default_apply", 1 -> Default_apply (arg 0 macro)
           | "Apply_rest", 1 -> Apply_rest (arg 0 macro)
           | _ -> raise Bad_arguments))
  and macro cursor : Macro.t =
    Located.create
      ~loc
      (variant
         Prelude_name.Stag.Macro.t
         cursor
         ~f:(fun ctor constructor values : Macro.desc ->
           let arg i read = read_arg ~constructor values i read in
           match ctor, args_count values with
           | "Path", 1 -> Path (arg 0 (decl_path Lower))
           | "Expr", 1 -> Expr (arg 0 expr)
           | _ -> raise Bad_arguments))
  and module_expr cursor : Module_expr.t =
    Located.create
      ~loc
      (variant
         Prelude_name.Stag.Module_expr.t
         cursor
         ~f:(fun ctor constructor values : Module_expr.desc ->
           let arg i read = read_arg ~constructor values i read in
           match ctor, args_count values with
           | "Struct", 1 -> Struct (arg 0 (list toplevel))
           | "Path", 1 -> Path (arg 0 (decl_path Module))
           | "Apply", 2 -> Apply (arg 0 module_expr, arg 1 module_expr)
           | "Unpack", 2 -> Unpack (arg 0 expr, arg 1 (option module_type))
           | "Constrained", 2 ->
             Constrained (arg 0 module_expr, arg 1 module_type)
           | _ -> raise Bad_arguments))
  and module_arg cursor : Module_arg.t =
    variant
      Prelude_name.Stag.Module_arg.t
      cursor
      ~f:(fun ctor constructor values : Module_arg.t ->
        let arg i read = read_arg ~constructor values i read in
        match ctor, args_count values with
        | "Arg_path", 1 -> Arg_path (arg 0 (decl_path Module))
        | "Arg_struct", 1 ->
          Arg_struct (Located.create ~loc (arg 0 (list toplevel)))
        | _ -> raise Bad_arguments)
  and implicit_module_rhs cursor : Implicit_module_rhs.t =
    variant
      Prelude_name.Stag.Implicit_module_rhs.t
      cursor
      ~f:(fun ctor constructor values : Implicit_module_rhs.t ->
        let arg i read = read_arg ~constructor values i read in
        match ctor, args_count values with
        | "Implicit_struct", 1 -> Implicit_struct (arg 0 (list toplevel))
        | "Implicit_alias", 1 -> Implicit_alias (arg 0 (decl_path Module))
        | "Implicit_apply", 1 ->
          arg 0 (fun apply : Implicit_module_rhs.t ->
            let functor_ = field "functor_" (decl_path Module) apply in
            let args =
              match field "args" (list module_arg) apply with
              | [] ->
                unexpected
                  ~expected:"at least one functor argument in Implicit_apply"
                  cursor
              | args -> args
            in
            Implicit_apply { functor_; args })
        | _ -> raise Bad_arguments)
  and expr cursor : Expr.t =
    let labelled = list (pair (name Label) expr) in
    Located.create
      ~loc
      (variant
         Prelude_name.Stag.Expr.t
         cursor
         ~f:(fun ctor constructor values : Expr.desc ->
           let arg i read = read_arg ~constructor values i read in
           match ctor, args_count values with
           | "Lit", 1 -> Lit (arg 0 lit)
           | "Var", 2 ->
             Var (arg 0 (fun c -> (decl_path Lower c).txt), arg 1 annot)
           | "App", 2 -> App (arg 0 expr, arg 1 expr)
           | "Implicit_app", 2 ->
             Implicit_app (arg 0 expr, arg 1 (decl_path Module))
           | "Seq", 2 -> Seq (arg 0 expr, arg 1 expr)
           | "Let", 6 ->
             Let
               ( arg 0 binder
               , arg 1 (list implicit_param)
               , arg 2 (list binding)
               , arg 3 annot
               , arg 4 expr
               , arg 5 expr )
           | "Let_nonrec", 6 ->
             Let_nonrec
               ( arg 0 binder
               , arg 1 (list implicit_param)
               , arg 2 (list binding)
               , arg 3 annot
               , arg 4 expr
               , arg 5 expr )
           | "Let_mut", 4 ->
             Let_mut (arg 0 binder, arg 1 annot, arg 2 expr, arg 3 expr)
           | "Assign", 2 -> Assign (arg 0 (decl_path Lower), arg 1 expr)
           | "Store", 2 -> Store (arg 0 expr, arg 1 expr)
           | "Fun", 3 ->
             let ips = arg 0 (list implicit_param) in
             let bindings = arg 1 (list binding) in
             if List.is_empty ips && List.is_empty bindings
             then unexpected ~expected:"at least one parameter" cursor
             else Fun (ips, bindings, arg 2 expr)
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
              | { txt = App _ | Implicit_app _; _ } as app -> Nontail app
              | _ -> unexpected ~expected:"an application under Nontail" cursor)
           | "Annotated", 2 -> Expr.annotated (arg 0 expr) (arg 1 annot)
           | "Forget", 2 -> Forget (arg 0 (list (name Binder)), arg 1 expr)
           | "Attributed", 2 ->
             Attributed
               (arg 0 expr, arg 1 (attribute ~position:Attribute.Position.Expr))
           | "Let_module", 1 ->
             arg 0 (fun lm : Expr.desc ->
               Let_module
                 { name = field "name" (name Upper) lm
                 ; mty = field "mty" (option module_type) lm
                 ; mod_expr = field "mod_expr" module_expr lm
                 ; body = field "body" expr lm
                 ; implicit_ = field "implicit_" bool lm
                 })
           | "Sealed", 1 ->
             In_viewpoint
               (arg 0 (fun (c : Cursor.t) : Syntax.Sealed_expr.t ->
                  match expand_ty runtime_types c.ty with
                  | TCon (n, [])
                    when Option.equal
                           Prelude_type.equal
                           (Prelude_type.find n)
                           (Some Sealed_expr) ->
                    let addr = Memory.load_addr c.addr in
                    (match
                       Runtime_state.get_handle
                         state
                         Runtime_objects.Sealed_expr_val.handle_kind
                         addr
                     with
                     | Some sealed -> sealed
                     | None -> unexpected ~expected:"a Stag.Sealed_expr.t" c)
                  | _ -> unexpected ~expected:"a Stag.Sealed_expr.t" c))
           | "Apply_macro", 2 -> Apply_macro (arg 0 macro, arg 1 expr)
           | "Coroutine", 1 ->
             arg 0 (fun co : Expr.desc ->
               Coroutine
                 { arg = field "arg" pattern co
                 ; arg_annot = field "arg_annot" annot co
                 ; ret_annot =
                     field "ret_annot" (option (type_expr ~at:`Arrow_side)) co
                 ; body = field "body" expr co
                 ; unboxed_closure = field "unboxed_closure" bool co
                 })
           | "Yield", 1 -> Yield (arg 0 expr)
           | "Yield_from", 2 -> Yield_from (arg 0 expr, arg 1 expr)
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
         Prelude_name.Stag.Toplevel.t
         cursor
         ~f:(fun ctor constructor values : Toplevel.desc ->
           let arg i read = read_arg ~constructor values i read in
           match ctor, args_count values with
           | "Let", 5 ->
             Let
               ( arg 0 (name Binder)
               , arg 1 (list implicit_param)
               , arg 2 (list binding)
               , arg 3 annot
               , arg 4 expr )
           | "Let_nonrec", 5 ->
             Let_nonrec
               ( arg 0 (name Binder)
               , arg 1 (list implicit_param)
               , arg 2 (list binding)
               , arg 3 annot
               , arg 4 expr )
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
           | "Sealed_module", 3 ->
             Sealed_module
               ( arg 0 (name Upper)
               , arg 1 module_type
               , Struct (arg 2 (list toplevel)) )
           | "Module_alias", 3 ->
             Module_alias
               ( arg 0 (name Upper)
               , arg 1 (option module_type)
               , arg 2 (decl_path Module) )
           | "Module_type", 2 ->
             Module_type (arg 0 (name Upper), arg 1 module_type)
           | "Functor", 1 ->
             arg 0 (fun fn : Toplevel.desc ->
               let name = field "name" (name Upper) fn in
               let params =
                 match field "params" (list implicit_param) fn with
                 | [] ->
                   unexpected
                     ~expected:"at least one functor parameter in Functor"
                     cursor
                 | params -> params
               in
               let result = field "result" (option module_type) fn in
               let body = field "body" (list toplevel) fn in
               Functor { name; params; result; body })
           | "Module_apply", 1 ->
             arg 0 (fun apply : Toplevel.desc ->
               let name = field "name" (name Upper) apply in
               let mty = field "mty" (option module_type) apply in
               let functor_ = field "functor_" (decl_path Module) apply in
               let args =
                 match field "args" (list module_arg) apply with
                 | [] ->
                   unexpected
                     ~expected:"at least one functor argument in Module_apply"
                     cursor
                 | args -> args
               in
               Module_apply { name; mty; functor_; args })
           | "Implicit_module", 1 ->
             arg 0 (fun im : Toplevel.desc ->
               let name = field "name" (name Upper) im in
               let type_params = field "type_params" (list type_param) im in
               let implicit_params =
                 field "implicit_params" (list implicit_param) im
               in
               let mty = field "mty" (option module_type) im in
               let rhs = field "rhs" implicit_module_rhs im in
               (match mty, rhs with
                | None, Implicit_struct _ ->
                  unexpected
                    ~expected:"a signature annotation for Implicit_struct"
                    im
                | Some _, _ | None, (Implicit_alias _ | Implicit_apply _) -> ());
               Implicit_module { name; type_params; implicit_params; mty; rhs })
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
           | "Apply", 2 -> Apply (arg 0 macro, arg 1 toplevel)
           | "Include_apply", 2 ->
             Include_apply (arg 0 macro, arg 1 (list toplevel))
           | "Default_apply", 1 -> Default_apply (arg 0 macro)
           | "Apply_rest", 1 -> Apply_rest (arg 0 macro)
           | _ -> raise Bad_arguments))
  in
  let program cursor = list toplevel cursor in
  let sig_items cursor = list sig_item cursor in
  match
    match kind with
    | Expr -> (expr root : a)
    | Type_expr -> type_expr root
    | Type_decl_kind -> type_decl_kind root
    | Toplevel -> toplevel root
    | Program -> program root
    | Sig_item -> sig_item root
    | Sig_items -> sig_items root
  with
  | result -> Ok result
  | exception Malformed malformed ->
    Error (Error.of_string (Malformed.to_string malformed))
;;
