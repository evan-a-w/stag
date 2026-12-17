open! Import

module type S = Syntax_value_intf.S with type value := Value.t

(* By canonical name, from the prelude's declarations, so they agree with the
   refs the typechecker makes. *)
let constructor_refs =
  lazy
    (let refs = Canonical_name.Table.create () in
     let qualify = Canonical_name.create in
     let rec add ~(module_ : Module_path.t) (item : Syntax.Toplevel.t) =
       match item.txt with
       | Module (name, items) | Sealed_module (name, _, Struct items) ->
         List.iter
           items
           ~f:(add ~module_:(Module_path.child module_ (Name name.txt)))
       | Attributed (item, _) -> add ~module_ item
       | Type { name; kind = Variant constructors; params = _; nonrec_ = _ } ->
         let type_name = qualify module_ name.txt in
         List.iteri constructors ~f:(fun index (constructor, _) ->
           let name = qualify module_ constructor.txt in
           Hashtbl.add_exn
             refs
             ~key:name
             ~data:{ Typed.Constructor_ref.type_name; name; index; views = [] })
       | Type _
       | Exception _
       | External _
       | Malformed_exception _
       | Let _
       | Let_nonrec _
       | Let_mut _
       | Expect_test _
       | Bench _
       | Module_alias _
       | Module_splice _
       | Module_type _
       | Functor _
       | Module_apply _
       | Implicit_module _
       | Include _
       | Sealed_module (_, _, Interface_stub)
       | Attribute _
       | Apply _
       | Include_apply _
       | Default_apply _
       | Apply_rest _ -> ()
     in
     List.iter
       (force Prelude.toplevels)
       ~f:(add ~module_:(Module_path.prelude []));
     refs)
;;

module To_value = struct
  let con name args =
    Value.Construct (Hashtbl.find_exn (force constructor_refs) name, args)
  ;;

  include Lift.Make (struct
      type t = Value.t

      let con = con
      let int n = Value.Int n
      let bool b = Value.Bool b
      let string s = Value.String s
      let char c = Value.Char c
      let tuple vs = Value.Tuple vs
      let ptr = Value.ptr
      let box v = Value.Box v
      let record fields = Value.Poly_record (String.Map.of_alist_exn fields)
      let ref_ ref_ = Value.Ref ref_
      let sealed_expr sealed = Value.Sealed_expr sealed

      let rec append (xs : Value.t) ys =
        match xs with
        | Construct ({ name; _ }, [ Box (Tuple [ x; rest ]) ])
          when Option.equal
                 Prelude_type.Constructor.equal
                 (Prelude_type.Constructor.find name)
                 (Some Cons) ->
          con
            (Prelude_type.Constructor.canonical_name Cons)
            [ box (tuple [ x; append rest ys ]) ]
        | Construct ({ name; _ }, [])
          when Option.equal
                 Prelude_type.Constructor.equal
                 (Prelude_type.Constructor.find name)
                 (Some Nil) -> ys
        | _ ->
          raise_s [%message "Syntax_value.append: not a list" (xs : Value.t)]
      ;;
    end)

  let reflected_decl decl ~decl_type =
    option
      (fun ({ params; kind } : Reflected_decl.t) ->
        let ref_ kind name = Value.Ref (Decl { kind; name }) in
        let pair f g (a, b) = Value.Tuple [ f a; g b ] in
        let kind =
          match kind with
          | Variant constructors ->
            con
              Prelude_name.Stag.Type.Kind.variant
              [ list (pair (ref_ Constructor) (list type_expr)) constructors ]
          | Record fields ->
            con
              Prelude_name.Stag.Type.Kind.record
              [ list (pair (ref_ Field) type_expr) fields ]
          | Alias ty -> con Prelude_name.Stag.Type.Kind.alias [ type_expr ty ]
        in
        Value.Record (decl_type, [| list type_param params; kind |]))
      decl
  ;;
end

module Of_value = struct
  open Syntax

  module Step = struct
    type t =
      | Constructor of
          { name : string
          ; argument : int option (** Of a constructor of several. *)
          }
      | Element of int
      | Component of int
      | Field of string

    let to_string = function
      | Constructor { name; argument = None } -> name
      | Constructor { name; argument = Some i } ->
        sprintf "%s argument %d" name i
      | Element i -> sprintf "element %d" i
      | Component i -> sprintf "component %d" i
      | Field label -> sprintf "field `%s" label
    ;;
  end

  module Malformed = struct
    type t =
      { expected : string
      ; got : Value.t
      ; within : Step.t list (** Outermost first. *)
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
      sprintf
        "Malformed syntax: expected %s, got %s%s"
        expected
        (Value.to_string_for_message got)
        within
    ;;
  end

  exception Malformed of Malformed.t

  let unexpected ~expected got =
    raise (Malformed { expected; got; within = [] })
  ;;

  let within step read value =
    try read value with
    | Malformed malformed ->
      raise (Malformed { malformed with within = step :: malformed.within })
  ;;

  module Args = struct
    type t =
      { constructor : string
      ; values : Value.t array
      }

    let count t = Array.length t.values

    let read t i read =
      let argument = Option.some_if (count t > 1) i in
      within (Constructor { name = t.constructor; argument }) read t.values.(i)
    ;;
  end

  (* Raised by a [variant] case for a constructor applied to a number of
     arguments other than it is declared with. *)
  exception Bad_arguments

  (** The constructor of [value], of the prelude's type [ty], by its name
      relative to its type's module. *)
  let constructor ty value =
    let expected_type = ty in
    match (value : Value.t) with
    | Construct ({ type_name = type_name'; name = ctor; index = _ }, args)
      when Canonical_name.equal expected_type type_name' ->
      if not (Module_path.equal ctor.module_ expected_type.module_)
      then
        raise_s
          [%message
            "Syntax_value.constructor: constructor outside type's module"
              (expected_type : Canonical_name.t)
              (ctor : Canonical_name.t)];
      let hum_name = Canonical_name.to_string_hum ctor in
      let args =
        match Lift.indirect_arity ctor, args with
        | None, _ -> args
        | Some arity, [ (Ptr { cell; path } as pointer) ] ->
          let contents =
            match Value.load ~cell ~path with
            | Ok contents -> contents
            | Error _ -> unexpected ~expected:"a valid pointer" pointer
          in
          if arity = 1
          then [ contents ]
          else (
            match contents with
            | Tuple args when List.length args = arity -> args
            | _ ->
              unexpected ~expected:"an indirect constructor's tuple" contents)
        | Some _, _ ->
          unexpected ~expected:"an indirect constructor's pointer" value
      in
      ctor.name, { Args.constructor = hum_name; values = Array.of_list args }
    | _ -> unexpected ~expected:(Canonical_name.to_string_hum ty) value
  ;;

  let variant ty value ~f =
    let name, args = constructor ty value in
    match f name args with
    | result -> result
    | exception Bad_arguments ->
      unexpected
        ~expected:(args.constructor ^ " applied to its declared arguments")
        value
  ;;

  let list f value =
    let rec loop i acc value =
      match constructor Prelude_name.list value with
      | "Nil", { values = [||]; _ } -> List.rev acc
      | "Cons", { values = [| Box cell |]; _ } ->
        (match cell with
         | Tuple [ x; tail ] ->
           loop (i + 1) (within (Element i) f x :: acc) tail
         | other -> unexpected ~expected:"a list cell's pair" other)
      | _, { constructor; _ } ->
        unexpected
          ~expected:(constructor ^ " applied to its declared arguments")
          value
    in
    loop 0 [] value
  ;;

  let option f value =
    match constructor Prelude_name.option value with
    | "None", { values = [||]; _ } -> None
    | "Some", { values = [| x |]; _ } -> Some (f x)
    | _, { constructor; _ } ->
      unexpected
        ~expected:(constructor ^ " applied to its declared arguments")
        value
  ;;

  let int : Value.t -> int64 = function
    | Int n -> n
    | value -> unexpected ~expected:"an int" value
  ;;

  let bool : Value.t -> bool = function
    | Bool b -> b
    | value -> unexpected ~expected:"a bool" value
  ;;

  let char : Value.t -> char = function
    | Char c -> c
    | value -> unexpected ~expected:"a char" value
  ;;

  let string : Value.t -> string = function
    | String s -> s
    | value -> unexpected ~expected:"a string" value
  ;;

  let pair f g : Value.t -> _ = function
    | Tuple [ a; b ] -> within (Component 0) f a, within (Component 1) g b
    | value -> unexpected ~expected:"a pair" value
  ;;

  let field label read (value : Value.t) =
    match value with
    | Poly_record fields when Map.mem fields label ->
      within (Field label) read (Map.find_exn fields label)
    | _ ->
      unexpected ~expected:(sprintf "a record with a field `%s" label) value
  ;;

  let ident kind value =
    let text = string value in
    if Ident_kind.accepts kind text
    then text
    else unexpected ~expected:(Ident_kind.describe kind) value
  ;;

  let name kind value ~loc = Located.create ~loc (ident kind value)

  (* The modules of a path are capitalized, its last name of [kind]. A leading
     [.] makes it a root path. *)
  let path (kind : Ident_kind.Decl_path_kind.t) value : Decl_path.t =
    match Ident_kind.parse_decl_path kind (string value) with
    | Some decl_path -> decl_path
    | None ->
      unexpected
        ~expected:
          (sprintf
             "a path, optionally from the root ([.M.x]), of capitalized \
              identifiers ending in %s"
             (Ident_kind.Decl_path_kind.describe kind))
        value
  ;;

  let decl_path kind value ~loc =
    Located.create
      ~loc
      (variant
         Prelude_name.Stag.Path.t
         value
         ~f:(fun constructor args : Decl_path.t ->
           let arg i read = Args.read args i read in
           match constructor, Args.count args with
           | "Name", 1 -> arg 0 (path kind)
           | "Ref", 1 ->
             arg 0 (fun (value : Value.t) : Decl_path.t ->
               match value with
               | Ref (Decl { name; kind = _ }) -> Resolved name
               | Ref (Module path) -> Resolved_module path
               | _ -> unexpected ~expected:"a ref" value)
           | _ -> raise Bad_arguments))
  ;;

  (* [Tuple []] is the type [()], but [Lit Unit] in patterns and expressions. *)
  let components ~min read value =
    let components = list read value in
    if List.length components < min || List.length components = 1
    then
      unexpected
        ~expected:
          (if min = 0
           then "no components or at least two"
           else "at least two components")
        value
    else components
  ;;

  let fields read value =
    match list read value with
    | [] -> unexpected ~expected:"at least one field" value
    | fields -> fields
  ;;

  open Ident_kind

  let lit value =
    variant Prelude_name.Stag.Lit.t value ~f:(fun constructor args : Lit.t ->
      let arg i read = Args.read args i read in
      match constructor, Args.count args with
      | "Int", 1 -> Int (arg 0 int)
      | "Bool", 1 -> Bool (arg 0 bool)
      | "String", 1 -> String (arg 0 string)
      | "Char", 1 -> Char (arg 0 char)
      | "Unit", 0 -> Unit
      | _ -> raise Bad_arguments)
  ;;

  (* Where a type is, so which of [t @ m], [t @@ m] and [t with ...] it may be,
     as the parser allows. *)
  module Type_position = struct
    type t =
      | Plain
      | Frame
      | Arrow_side
      | Member
      | Annotation
      | Constrained_inner
      | Type_arg
      | Val_sig
  end

  let rec type_expr ?(at = Type_position.Plain) value ~loc : Type_expr.t =
    Located.create
      ~loc
      (variant
         Prelude_name.Stag.Type_expr.t
         value
         ~f:(fun constructor args : Type_expr.desc ->
           let arg i read = Args.read args i read in
           match constructor, Args.count args with
           | "Var", 1 -> Var (arg 0 (ident Tyvar))
           | "Wildcard", 0 -> Wildcard
           | "Con", 2 ->
             let path_kind : Decl_path_kind.t =
               match at with
               | Frame -> Frame
               | _ -> Type
             in
             Con (arg 0 (decl_path path_kind ~loc), arg 1 (list (type_arg ~loc)))
           | "Arrow", 2 ->
             Arrow
               ( arg 0 (type_expr ~at:Arrow_side ~loc)
               , arg 1 (type_expr ~at:Arrow_side ~loc) )
           | "Curried_arrow", 3 ->
             Curried_arrow
               ( arg 0 (type_expr ~at:Arrow_side ~loc)
               , arg 1 (mode_expr ~loc)
               , arg 2 (type_expr ~at:Arrow_side ~loc) )
           | "Implicit_arrow", 3 ->
             Implicit_arrow
               ( arg 0 (name Upper ~loc)
               , arg 1 (module_type ~loc)
               , arg 2 (type_expr ~at:Arrow_side ~loc) )
           | "Package", 1 -> Package (arg 0 (module_type ~loc))
           | "Coroutine", 1 ->
             arg 0 (fun co : Type_expr.desc ->
               Coroutine
                 { arg = field "arg" (type_expr ~at:Arrow_side ~loc) co
                 ; yield = field "yield" (type_expr ~at:Arrow_side ~loc) co
                 ; ret = field "ret" (type_expr ~at:Arrow_side ~loc) co
                 ; frame = field "frame" (option (frame ~loc)) co
                 })
           | "Unboxed_arrow", 1 ->
             arg 0 (fun u : Type_expr.desc ->
               Unboxed_arrow
                 { arg = field "arg" (type_expr ~at:Arrow_side ~loc) u
                 ; ret = field "ret" (type_expr ~at:Arrow_side ~loc) u
                 ; frame = field "frame" (option (frame ~loc)) u
                 })
           | "Tuple", 1 -> Tuple (arg 0 (components ~min:0 (type_expr ~loc)))
           | "Code", 1 ->
             arg 0 (fun code : Type_expr.desc ->
               Code
                 { inner = field "inner" (type_expr ~at:Arrow_side ~loc) code
                 ; context = field "context" (row ~labels:Lower ~loc) code
                 })
           | "Record", 1 -> Record (arg 0 (row ~labels:Label ~loc))
           | "Variant", 1 -> Variant (arg 0 (row ~labels:Label ~loc))
           | "Mut", 1 -> Mut (arg 0 (type_expr ~at:Arrow_side ~loc))
           | "Immut", 1 ->
             let inner = arg 0 (type_expr ~at:Arrow_side ~loc) in
             (match inner.txt with
              | Write_mode _ ->
                unexpected
                  ~expected:
                    "an `immut` context entry without a write mode `<- ...`"
                  value
              | _ -> Immut inner)
           | "Maybe_mut", 2 ->
             Maybe_mut
               (arg 0 (name Tyvar ~loc), arg 1 (type_expr ~at:Arrow_side ~loc))
           | "Maybe_present", 2 ->
             Maybe_present (arg 0 (name Tyvar ~loc), arg 1 (type_expr ~at ~loc))
           | "Recursive", 2 ->
             Recursive (arg 0 (type_expr ~loc), arg 1 (name Tyvar ~loc))
           | "Splice", 1 -> Splice (arg 0 (expr ~loc))
           | "Moded", 2 ->
             (match at with
              | Arrow_side ->
                Moded (arg 0 (type_expr ~loc), arg 1 (mode_expr ~loc))
              | Plain
              | Frame
              | Member
              | Annotation
              | Constrained_inner
              | Type_arg
              | Val_sig ->
                unexpected
                  ~expected:
                    "a type without a mode: a mode is only on a function \
                     type's argument or result, a code type's value, or a \
                     context entry"
                  value)
           | "Write_mode", 2 ->
             Write_mode
               (arg 0 (type_expr ~at:Arrow_side ~loc), arg 1 (mode_expr ~loc))
           | "Constrained", 2 ->
             (match at with
              | Annotation | Val_sig ->
                let constraint_ value : Mode_expr.Constraint.t =
                  let constraint_ =
                    variant
                      Prelude_name.Stag.Mode_expr.Constraint.t
                      value
                      ~f:(fun constructor args : Mode_expr.Constraint.t ->
                        let arg i read = Args.read args i read in
                        match constructor, Args.count args with
                        | "Submode", 2 ->
                          Submode
                            { lower = arg 0 (mode_term ~loc)
                            ; upper = arg 1 (mode_term ~loc)
                            }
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
                      value
                in
                (match arg 1 (list constraint_) with
                 | [] ->
                   unexpected ~expected:"at least one mode constraint" value
                 | constraints ->
                   Constrained
                     (arg 0 (type_expr ~at:Constrained_inner ~loc), constraints))
              | Plain
              | Frame
              | Arrow_side
              | Member
              | Constrained_inner
              | Type_arg ->
                unexpected
                  ~expected:
                    "a type without mode constraints: they are only on an \
                     annotation's type"
                  value)
           | "Bounded", 2 ->
             (match at with
              | Annotation | Val_sig | Constrained_inner ->
                (match arg 1 (list (type_bound ~loc)) with
                 | [] -> unexpected ~expected:"at least one type bound" value
                 | bounds -> Bounded (arg 0 (type_expr ~loc), bounds))
              | Plain | Frame | Arrow_side | Member | Type_arg ->
                unexpected
                  ~expected:
                    "a type without a `where` bound: bounds are only on a \
                     `val` or annotation's type"
                  value)
           | "Modality", 2 ->
             (match at with
              | Type_arg | Member ->
                Modality (arg 0 (type_expr ~loc), arg 1 (mode_expr ~loc))
              | Val_sig ->
                Modality
                  (arg 0 (type_expr ~at:Annotation ~loc), arg 1 (mode_expr ~loc))
              | Plain | Frame | Arrow_side | Annotation | Constrained_inner ->
                unexpected
                  ~expected:
                    "a type without a modality: a modality is only on a type \
                     argument, a record field or a constructor's argument, as \
                     in [ptr[t @@ external]]"
                  value)
           | _ -> raise Bad_arguments))

  and frame value ~loc : Type_expr.Frame.t =
    variant
      Prelude_name.Stag.Type_expr.Frame.t
      value
      ~f:(fun constructor args : Type_expr.Frame.t ->
        let arg i read = Args.read args i read in
        match constructor, Args.count args with
        | "Wildcard", 1 -> Wildcard (arg 0 frame_ability)
        | "Type", 1 -> Type (arg 0 (type_expr ~at:Frame ~loc))
        | _ -> raise Bad_arguments)

  and frame_ability value : Frame_ability.t =
    variant
      Prelude_name.Stag.Type_expr.Frame_ability.t
      value
      ~f:(fun constructor args : Frame_ability.t ->
        match constructor, Args.count args with
        | "Opaque", 0 -> Opaque
        | "Free", 0 -> Free
        | "Copy", 0 -> Copy
        | _ -> raise Bad_arguments)

  and bound_lock value ~loc : Type_expr.Bound.Lock.t Located.t =
    Located.create
      ~loc
      (variant
         Prelude_name.Stag.Type_expr.Bound_lock.t
         value
         ~f:(fun constructor args : Type_expr.Bound.Lock.t ->
           let arg i read = Args.read args i read in
           match constructor, Args.count args with
           | "Closure", 1 -> Closure (arg 0 (option (mode_expr ~loc)))
           | "Region", 0 -> Region
           | "Exclave", 0 -> Exclave
           | _ -> raise Bad_arguments))

  and type_bound value ~loc : Type_expr.Bound.t =
    Located.create
      ~loc
      (variant
         Prelude_name.Stag.Type_expr.Bound.t
         value
         ~f:(fun constructor args : Type_expr.Bound.desc ->
           let arg i read = Args.read args i read in
           match constructor, Args.count args with
           | "Row_bound", 1 ->
             arg 0 (fun r : Type_expr.Bound.desc ->
               Row_bound
                 { lower = field "lower" (row ~labels:Lower ~loc) r
                 ; upper = field "upper" (row ~labels:Lower ~loc) r
                 ; except = field "except" (list (name Lower ~loc)) r
                 ; locks = field "locks" (list (bound_lock ~loc)) r
                 })
           | "Presence_bound", 1 ->
             arg 0 (fun r : Type_expr.Bound.desc ->
               Presence_bound
                 { lower = field "lower" (name Tyvar ~loc) r
                 ; upper = field "upper" (name Tyvar ~loc) r
                 })
           | "Equal", 1 ->
             arg 0 (fun r : Type_expr.Bound.desc ->
               Equal
                 { guard = field "guard" (option (name Tyvar ~loc)) r
                 ; left = field "left" (type_expr ~loc) r
                 ; right = field "right" (type_expr ~loc) r
                 })
           | "Assign", 1 ->
             arg 0 (fun r : Type_expr.Bound.desc ->
               Assign
                 { guard = field "guard" (option (name Tyvar ~loc)) r
                 ; name = field "name" (name Lower ~loc) r
                 ; ty = field "ty" (type_expr ~loc) r
                 ; inner = field "inner" (mode_expr ~loc) r
                 ; outer = field "outer" (mode_expr ~loc) r
                 ; locks = field "locks" (list (bound_lock ~loc)) r
                 })
           | _ -> raise Bad_arguments))

  and mode_axis value : Mode_expr.Axis.t =
    variant
      Prelude_name.Stag.Mode_expr.Axis.t
      value
      ~f:(fun constructor args : Mode_expr.Axis.t ->
        match constructor, Args.count args with
        | "Stage", 0 -> Stage
        | "Provenance", 0 -> Provenance
        | "Locality", 0 -> Locality
        | "Access", 0 -> Access
        | "Ownership", 0 -> Ownership
        | _ -> raise Bad_arguments)

  and mode_atom value : Mode_expr.Atom.t =
    variant
      Prelude_name.Stag.Mode_expr.Atom.t
      value
      ~f:(fun constructor args : Mode_expr.Atom.t ->
        match
          Args.count args, Mode_expr.Atom.of_constructor_name constructor
        with
        | 0, Some atom -> atom
        | _ -> raise Bad_arguments)

  and mode_term value ~loc : Mode_expr.Term.t =
    variant
      Prelude_name.Stag.Mode_expr.Term.t
      value
      ~f:(fun constructor args : Mode_expr.Term.t ->
        let arg i read = Args.read args i read in
        match constructor, Args.count args with
        | "Mode", 1 -> Mode (arg 0 (mode_expr ~loc))
        | "Axis", 2 -> Axis (arg 0 mode_axis, arg 1 (mode_expr ~loc))
        | "Axis_join", 2 ->
          let axis = arg 0 mode_axis in
          let modes = arg 1 (list (mode_expr ~loc)) in
          if List.length modes < 2
             || not
                  (List.for_all modes ~f:(function
                    | { txt = Var _; _ } -> true
                    | _ -> false))
          then
            unexpected
              ~expected:"at least two mode variables in Axis_join"
              value
          else Axis_join (axis, modes)
        | "Meet", 2 -> Meet (arg 0 (mode_term ~loc), arg 1 mode_atom)
        | "Meet_terms", 2 ->
          Meet_terms (arg 0 (mode_term ~loc), arg 1 (mode_term ~loc))
        | "Release", 1 -> Release (arg 0 (mode_term ~loc))
        | "Static_if_const", 1 -> Static_if_const (arg 0 (mode_term ~loc))
        | "Const_if_static", 1 -> Const_if_static (arg 0 (mode_term ~loc))
        | _ -> raise Bad_arguments)

  and mode_var value : Mode_expr.Var_name.t =
    variant
      Prelude_name.Stag.Mode_expr.Var_name.t
      value
      ~f:(fun constructor args : Mode_expr.Var_name.t ->
        let arg i read = Args.read args i read in
        match constructor, Args.count args with
        | "Named", 1 -> Named (arg 0 (ident Tyvar))
        | "Anonymous", 0 -> Anonymous
        | _ -> raise Bad_arguments)

  and layout_var value : Mode_expr.Layout_var.t =
    variant
      Prelude_name.Stag.Mode_expr.Layout_var.t
      value
      ~f:(fun constructor args : Mode_expr.Layout_var.t ->
        let arg i read = Args.read args i read in
        match constructor, Args.count args with
        | "Ty", 1 -> Ty (arg 0 (ident Tyvar))
        | "Row", 1 -> Row (arg 0 (ident Tyvar))
        | _ -> raise Bad_arguments)

  and mode_expr value ~loc : Mode_expr.t =
    Located.create
      ~loc
      (variant
         Prelude_name.Stag.Mode_expr.t
         value
         ~f:(fun constructor args : Mode_expr.desc ->
           let arg i read = Args.read args i read in
           match constructor, Args.count args with
           | "Var", 1 -> Var (arg 0 mode_var)
           | "Var_bounded", 2 ->
             let var = arg 0 mode_var in
             let bounds = arg 1 (list mode_var_bound) in
             if List.is_empty bounds
             then unexpected ~expected:"at least one inline mode bound" value
             else Var_bounded (var, bounds)
           | "Atoms", 1 -> Atoms (arg 0 mode_atoms)
           | "Var_at", 2 ->
             let locality =
               arg 0 (fun value ->
                 let atom = mode_atom value in
                 match Mode_expr.Atom.axis atom with
                 | Locality -> atom
                 | Stage | Provenance | Access | Ownership ->
                   unexpected ~expected:"a locality" value)
             in
             Var_at (locality, arg 1 mode_var)
           | "Meet_vars", 2 -> Meet_vars (arg 0 mode_var, arg 1 mode_var)
           | "Exclave", 1 -> Exclave (arg 0 (mode_expr ~loc))
           | "Bounded", 2 ->
             let base = arg 0 (option (mode_expr ~loc)) in
             let bounds = arg 1 (list mode_bound) in
             if List.is_empty bounds
             then unexpected ~expected:"at least one mode bound" value
             else Bounded (base, bounds)
           | _ -> raise Bad_arguments))

  and mode_atoms value =
    let atoms = list mode_atom value in
    if List.is_empty atoms || Mode_expr.Atom.has_duplicate_axis atoms
    then unexpected ~expected:"atoms of distinct axes, at least one" value
    else atoms

  and mode_bound value : Mode_expr.Bound.t =
    variant
      Prelude_name.Stag.Mode_expr.Bound.t
      value
      ~f:(fun constructor args : Mode_expr.Bound.t ->
        let arg i read = Args.read args i read in
        match constructor, Args.count args with
        | "At_most", 1 -> At_most (arg 0 mode_atoms)
        | "At_least", 1 -> At_least (arg 0 mode_atoms)
        | _ -> raise Bad_arguments)

  and named_mode_var value : Mode_expr.Var_name.t =
    match mode_var value with
    | Named _ as name -> name
    | Anonymous -> unexpected ~expected:"a named mode variable" value

  and mode_var_bound_target value : Mode_expr.Var_bound.Target.t =
    variant
      Prelude_name.Stag.Mode_expr.Var_bound.Target.t
      value
      ~f:(fun constructor args : Mode_expr.Var_bound.Target.t ->
        let arg i read = Args.read args i read in
        match constructor, Args.count args with
        | "Atoms", 1 -> Atoms (arg 0 mode_atoms)
        | "Var", 1 -> Var (arg 0 named_mode_var)
        | "Axis", 2 ->
          let axis = arg 0 mode_axis in
          let vars = arg 1 (list named_mode_var) in
          if List.is_empty vars
          then unexpected ~expected:"at least one named mode variable" value
          else Axis (axis, vars)
        | _ -> raise Bad_arguments)

  and mode_var_bound value : Mode_expr.Var_bound.t =
    variant
      Prelude_name.Stag.Mode_expr.Var_bound.t
      value
      ~f:(fun constructor args : Mode_expr.Var_bound.t ->
        let arg i read = Args.read args i read in
        match constructor, Args.count args with
        | "At_most", 1 ->
          let target = arg 0 mode_var_bound_target in
          (match target with
           | Axis (_, _ :: _ :: _) ->
             unexpected ~expected:"a single variable for <= axis bound" value
           | _ -> At_most target)
        | "At_least", 1 -> At_least (arg 0 mode_var_bound_target)
        | _ -> raise Bad_arguments)

  and row ~(labels : Ident_kind.t) value ~loc : Type_expr.row =
    Located.create
      ~loc
      (variant
         Prelude_name.Stag.Type_expr.Row.t
         value
         ~f:(fun constructor args : Type_expr.row_desc ->
           let arg i read = Args.read args i read in
           match constructor, Args.count args with
           | "Empty", 0 -> Empty
           | "Extend", 3 ->
             let entry_at =
               match labels with
               | Lower -> Type_position.Arrow_side
               | Type_name | Frame_name | Upper | Label | Tyvar | Binder ->
                 Type_position.Plain
             in
             Extend
               ( arg 0 (name labels ~loc)
               , arg 1 (type_expr ~at:entry_at ~loc)
               , arg 2 (row ~labels ~loc) )
           | "Absent", 2 ->
             Absent (arg 0 (name labels ~loc), arg 1 (row ~labels ~loc))
           | "Var", 1 -> Var (arg 0 (name Tyvar ~loc))
           | _ -> raise Bad_arguments))

  and type_arg value ~loc =
    variant
      Prelude_name.Stag.Type_expr.Arg.t
      value
      ~f:(fun constructor args : Type_expr.arg ->
        let arg i read = Args.read args i read in
        match constructor, Args.count args with
        | "Ty", 1 -> Ty (arg 0 (type_expr ~at:Type_arg ~loc))
        | "Row", 1 -> Row (arg 0 (row ~labels:Label ~loc))
        | "Mode", 1 -> Mode (arg 0 (mode_expr ~loc))
        | _ -> raise Bad_arguments)

  and type_param value ~loc : Type_decl.Param.t Located.t =
    Located.create
      ~loc
      (variant
         Prelude_name.Stag.Type_decl.Param.t
         value
         ~f:(fun constructor args : Type_decl.Param.t ->
           let arg i read = Args.read args i read in
           match constructor, Args.count args with
           | "Ty", 1 -> Ty (arg 0 (ident Tyvar))
           | "Unsized_ty", 1 -> Unsized_ty (arg 0 (ident Tyvar))
           | "Row", 1 -> Row (arg 0 (ident Tyvar))
           | "Mode", 1 -> Mode (arg 0 (ident Tyvar))
           | _ -> raise Bad_arguments))

  and type_decl value ~loc : Type_decl.t =
    { name = field "name" (name Type_name ~loc) value
    ; params = field "params" (list (type_param ~loc)) value
    ; kind = field "kind" (type_decl_kind ~loc) value
    ; nonrec_ = false
    }

  and type_decl_kind value ~loc : Type_decl.Kind.t =
    variant
      Prelude_name.Stag.Type_decl.Kind.t
      value
      ~f:(fun constructor args : Type_decl.Kind.t ->
        let arg i read = Args.read args i read in
        match constructor, Args.count args with
        | "Variant", 1 ->
          Variant
            (arg
               0
               (list
                  (pair (name Upper ~loc) (list (type_expr ~at:Member ~loc)))))
        | "Record", 1 ->
          Record
            (arg
               0
               (fields (pair (name Lower ~loc) (type_expr ~at:Member ~loc))))
        | "Alias", 1 -> Alias (arg 0 (type_expr ~loc))
        | "Abstract", 0 -> Abstract
        | "Abstract_unsized", 0 -> Abstract_unsized
        | "Splice", 1 -> Splice (Located.create ~loc (arg 0 (expr ~loc)))
        | _ -> raise Bad_arguments)

  and binder value ~loc : Binder.t =
    let text = ident Binder value in
    if String.equal text "_"
    then Wildcard loc
    else Name (Located.create ~loc text)

  and binding ~loc = pair (binder ~loc) (annot ~loc)

  and annot value ~loc : Annot.t =
    { ty = field "ty" (option (type_expr ~at:Annotation ~loc)) value
    ; mode = field "mode" (option (mode_expr ~loc)) value
    }

  and offset_step value ~loc : Offset_step.t =
    variant
      Prelude_name.Stag.Offset_step.t
      value
      ~f:(fun constructor args : Offset_step.t ->
        let arg i read = Args.read args i read in
        match constructor, Args.count args with
        | "Field", 1 -> Field (arg 0 (decl_path Lower ~loc))
        | "Poly_field", 1 -> Poly_field (arg 0 (name Label ~loc))
        | _ -> raise Bad_arguments)

  and pattern value ~loc : Pattern.t =
    Located.create
      ~loc
      (variant
         Prelude_name.Stag.Pattern.t
         value
         ~f:(fun constructor args : Pattern.desc ->
           let arg i read = Args.read args i read in
           match constructor, Args.count args with
           | "Any", 0 -> Any
           | "Var", 1 -> Var (arg 0 (ident Lower))
           | "Lit", 1 -> Lit (arg 0 lit)
           | "Tuple", 1 -> Tuple (arg 0 (components ~min:2 (pattern ~loc)))
           | "Array", 1 ->
             arg 0 (fun record : Pattern.desc ->
               Array
                 { items = field "items" (list (pattern ~loc)) record
                 ; open_ = field "open_" bool record
                 })
           | "Deref", 1 -> Deref (arg 0 (pattern ~loc))
           | "Construct", 2 ->
             Construct
               (arg 0 (decl_path Upper ~loc), arg 1 (list (pattern ~loc)))
           | "Record", 1 ->
             Record
               (arg 0 (fields (pair (decl_path Lower ~loc) (pattern ~loc))))
           | "Poly_variant", 2 ->
             Poly_variant
               (arg 0 (name Label ~loc), arg 1 (option (pattern ~loc)))
           | "Poly_record", 1 ->
             arg 0 (fun record : Pattern.desc ->
               Poly_record
                 { fields =
                     field
                       "fields"
                       (list (pair (name Label ~loc) (pattern ~loc)))
                       record
                 ; rest = field "rest" (rest ~loc) record
                 })
           | "Exception", 1 -> Exception (arg 0 (pattern ~loc))
           | "Or", 2 -> Or (arg 0 (pattern ~loc), arg 1 (pattern ~loc))
           | _ -> raise Bad_arguments))

  and rest value ~loc =
    variant
      Prelude_name.Stag.Pattern.Rest.t
      value
      ~f:(fun constructor args : Pattern.Rest.t ->
        let arg i read = Args.read args i read in
        match constructor, Args.count args with
        | "Closed", 0 -> Closed
        | "Open", 0 -> Open
        | "Bind", 1 -> Bind (arg 0 (name Lower ~loc))
        | _ -> raise Bad_arguments)

  and implicit_param ~loc = pair (name Upper ~loc) (module_type ~loc)

  and module_type value ~loc : Module_type.t =
    Located.create
      ~loc
      (variant
         Prelude_name.Stag.Module_type.t
         value
         ~f:(fun constructor args : Module_type.desc ->
           let arg i read = Args.read args i read in
           match constructor, Args.count args with
           | "Path", 1 -> Path (arg 0 (path Upper))
           | "Sig", 1 -> Sig (arg 0 (list (sig_item ~loc)))
           | "With", 2 ->
             With (arg 0 (module_type ~loc), arg 1 (module_constraint ~loc))
           | "Functor", 3 ->
             Functor
               ( (arg 0 (name Upper ~loc), arg 1 (module_type ~loc))
               , arg 2 (module_type ~loc) )
           | _ -> raise Bad_arguments))

  and module_constraint value ~loc : Module_type.Constraint.t =
    variant
      Prelude_name.Stag.Module_type.Constraint.t
      value
      ~f:(fun constructor args : Module_type.Constraint.t ->
        let arg i read = Args.read args i read in
        match constructor, Args.count args with
        | "With_type", 2 ->
          let modules = arg 0 (list (name Upper ~loc)) in
          let decl = arg 1 (type_decl ~loc) in
          (match decl.kind with
           | Alias _ -> With_type (modules, decl)
           | _ ->
             unexpected ~expected:"a type alias declaration in With_type" value)
        | "With_module", 2 ->
          With_module (arg 0 (name Upper ~loc), arg 1 (decl_path Module ~loc))
        | _ -> raise Bad_arguments)

  and sig_item value ~loc : Module_type.Item.t =
    Located.create
      ~loc
      (variant
         Prelude_name.Stag.Module_type.Item.t
         value
         ~f:(fun constructor args : Module_type.Item.desc ->
           let arg i read = Args.read args i read in
           match constructor, Args.count args with
           | "Type", 1 -> Type (arg 0 (type_decl ~loc))
           | "Val", 1 ->
             arg 0 (fun v : Module_type.Item.desc ->
               Val
                 { name = field "name" (name Lower ~loc) v
                 ; mut_ = field "mut_" bool v
                 ; ty = field "ty" (type_expr ~at:Val_sig ~loc) v
                 })
           | "Exception", 2 ->
             Exception
               ( arg 0 (name Upper ~loc)
               , arg 1 (list (type_expr ~at:Member ~loc)) )
           | "Module", 2 ->
             Module (arg 0 (name Upper ~loc), arg 1 (module_type ~loc))
           | "Module_alias", 2 ->
             Module_alias
               (arg 0 (name Upper ~loc), arg 1 (decl_path Module ~loc))
           | "Implicit_module", 1 ->
             arg 0 (fun im : Module_type.Item.desc ->
               Implicit_module
                 { name = field "name" (name Upper ~loc) im
                 ; type_params = field "type_params" (list (type_param ~loc)) im
                 ; implicit_params =
                     field "implicit_params" (list (implicit_param ~loc)) im
                 ; fallback = field "fallback" bool im
                 ; mty = field "mty" (module_type ~loc) im
                 })
           | "Module_type", 2 ->
             Module_type (arg 0 (name Upper ~loc), arg 1 (module_type ~loc))
           | "Include", 1 -> Include (arg 0 (module_type ~loc))
           | "Include_splice", 1 -> Include_splice (arg 0 (expr ~loc))
           | "Apply", 2 -> Apply (arg 0 (macro ~loc), arg 1 (sig_item ~loc))
           | "Include_apply", 2 ->
             Include_apply (arg 0 (macro ~loc), arg 1 (list (sig_item ~loc)))
           | "Default_apply", 1 -> Default_apply (arg 0 (macro ~loc))
           | "Apply_rest", 1 -> Apply_rest (arg 0 (macro ~loc))
           | _ -> raise Bad_arguments))

  and macro value ~loc : Macro.t =
    Located.create
      ~loc
      (variant
         Prelude_name.Stag.Macro.t
         value
         ~f:(fun constructor args : Macro.desc ->
           let arg i read = Args.read args i read in
           match constructor, Args.count args with
           | "Path", 1 -> Path (arg 0 (decl_path Lower ~loc))
           | "Expr", 1 -> Expr (arg 0 (expr ~loc))
           | _ -> raise Bad_arguments))

  and module_expr value ~loc : Module_expr.t =
    Located.create
      ~loc
      (variant
         Prelude_name.Stag.Module_expr.t
         value
         ~f:(fun constructor args : Module_expr.desc ->
           let arg i read = Args.read args i read in
           match constructor, Args.count args with
           | "Struct", 1 -> Struct (arg 0 (list (toplevel ~loc)))
           | "Path", 1 -> Path (arg 0 (decl_path Module ~loc))
           | "Apply", 2 ->
             Apply (arg 0 (module_expr ~loc), arg 1 (module_expr ~loc))
           | "Unpack", 2 ->
             Unpack (arg 0 (expr ~loc), arg 1 (option (module_type ~loc)))
           | "Constrained", 2 ->
             Constrained (arg 0 (module_expr ~loc), arg 1 (module_type ~loc))
           | _ -> raise Bad_arguments))

  and module_arg value ~loc : Module_arg.t =
    variant
      Prelude_name.Stag.Module_arg.t
      value
      ~f:(fun constructor args : Module_arg.t ->
        let arg i read = Args.read args i read in
        match constructor, Args.count args with
        | "Arg_path", 1 -> Arg_path (arg 0 (decl_path Module ~loc))
        | "Arg_struct", 1 ->
          Arg_struct (Located.create ~loc (arg 0 (list (toplevel ~loc))))
        | _ -> raise Bad_arguments)

  and implicit_module_rhs value ~loc : Implicit_module_rhs.t =
    variant
      Prelude_name.Stag.Implicit_module_rhs.t
      value
      ~f:(fun constructor args : Implicit_module_rhs.t ->
        let arg i read = Args.read args i read in
        match constructor, Args.count args with
        | "Implicit_struct", 1 -> Implicit_struct (arg 0 (list (toplevel ~loc)))
        | "Implicit_alias", 1 -> Implicit_alias (arg 0 (decl_path Module ~loc))
        | "Implicit_apply", 1 ->
          arg 0 (fun apply : Implicit_module_rhs.t ->
            let functor_ = field "functor_" (decl_path Module ~loc) apply in
            let args =
              match field "args" (list (module_arg ~loc)) apply with
              | [] ->
                unexpected
                  ~expected:"at least one functor argument in Implicit_apply"
                  value
              | args -> args
            in
            Implicit_apply { functor_; args })
        | _ -> raise Bad_arguments)

  and expr value ~loc : Expr.t =
    let labelled = list (pair (name Label ~loc) (expr ~loc)) in
    Located.create
      ~loc
      (variant
         Prelude_name.Stag.Expr.t
         value
         ~f:(fun constructor args : Expr.desc ->
           let arg i read = Args.read args i read in
           match constructor, Args.count args with
           | "Lit", 1 -> Lit (arg 0 lit)
           | "Var", 2 ->
             Var
               ( arg 0 (fun value -> (decl_path Lower value ~loc).txt)
               , arg 1 (annot ~loc) )
           | "App", 2 -> App (arg 0 (expr ~loc), arg 1 (expr ~loc))
           | "Implicit_app", 2 ->
             Implicit_app (arg 0 (expr ~loc), arg 1 (decl_path Module ~loc))
           | "Seq", 2 -> Seq (arg 0 (expr ~loc), arg 1 (expr ~loc))
           | "Let", 6 ->
             Let
               ( arg 0 (binder ~loc)
               , arg 1 (list (implicit_param ~loc))
               , arg 2 (list (binding ~loc))
               , arg 3 (annot ~loc)
               , arg 4 (expr ~loc)
               , arg 5 (expr ~loc) )
           | "Let_nonrec", 6 ->
             Let_nonrec
               ( arg 0 (binder ~loc)
               , arg 1 (list (implicit_param ~loc))
               , arg 2 (list (binding ~loc))
               , arg 3 (annot ~loc)
               , arg 4 (expr ~loc)
               , arg 5 (expr ~loc) )
           | "Let_mut", 4 ->
             Let_mut
               ( arg 0 (binder ~loc)
               , arg 1 (annot ~loc)
               , arg 2 (expr ~loc)
               , arg 3 (expr ~loc) )
           | "Assign", 2 ->
             Assign (arg 0 (decl_path Lower ~loc), arg 1 (expr ~loc))
           | "Store", 2 -> Store (arg 0 (expr ~loc), arg 1 (expr ~loc))
           | "Fun", 3 ->
             let ips = arg 0 (list (implicit_param ~loc)) in
             let bindings = arg 1 (list (binding ~loc)) in
             if List.is_empty ips && List.is_empty bindings
             then unexpected ~expected:"at least one parameter" value
             else Fun (ips, bindings, arg 2 (expr ~loc))
           | "Splice", 1 ->
             arg 0 (fun splice : Expr.desc ->
               Splice
                 { expr = field "expr" (expr ~loc) splice
                 ; subs =
                     field
                       "subs"
                       (option
                          (list (pair (name Lower ~loc) (option (expr ~loc)))))
                       splice
                 })
           | "Quote", 1 -> Quote (arg 0 (expr ~loc))
           | "Tuple", 1 -> Tuple (arg 0 (components ~min:2 (expr ~loc)))
           | "Array", 1 -> Array (arg 0 (list (expr ~loc)))
           | "Index", 2 -> Index (arg 0 (expr ~loc), arg 1 (expr ~loc))
           | "Index_set", 3 ->
             Index_set (arg 0 (expr ~loc), arg 1 (expr ~loc), arg 2 (expr ~loc))
           | "Deref", 1 -> Deref (arg 0 (expr ~loc))
           | "Addr", 1 -> Addr (arg 0 (expr ~loc))
           | "Construct", 2 ->
             Construct (arg 0 (decl_path Upper ~loc), arg 1 (list (expr ~loc)))
           | "Record", 1 ->
             Record (arg 0 (fields (pair (decl_path Lower ~loc) (expr ~loc))))
           | "Field", 2 ->
             Field (arg 0 (expr ~loc), arg 1 (decl_path Lower ~loc))
           | "Record_update", 2 ->
             Record_update
               ( arg 0 (expr ~loc)
               , arg 1 (fields (pair (decl_path Lower ~loc) (expr ~loc))) )
           | "Type", 1 -> Type (arg 0 (type_expr ~loc))
           | "Match", 2 ->
             Match
               ( arg 0 (expr ~loc)
               , arg 1 (list (pair (pattern ~loc) (expr ~loc))) )
           | "Poly_record", 1 -> Poly_record (arg 0 labelled)
           | "Poly_field", 2 ->
             Poly_field (arg 0 (expr ~loc), arg 1 (name Label ~loc))
           | "Offset", 1 -> Offset (arg 0 (list (offset_step ~loc)))
           | "At_offset", 2 -> At_offset (arg 0 (expr ~loc), arg 1 (expr ~loc))
           | "Poly_extend", 2 -> Poly_extend (arg 0 labelled, arg 1 (expr ~loc))
           | "Poly_restrict", 2 ->
             Poly_restrict (arg 0 (expr ~loc), arg 1 (name Label ~loc))
           | "Poly_update", 2 -> Poly_update (arg 0 (expr ~loc), arg 1 labelled)
           | "Poly_variant", 2 ->
             Poly_variant (arg 0 (name Label ~loc), arg 1 (option (expr ~loc)))
           | "Expect", 1 -> Expect (Located.create ~loc (arg 0 string))
           | "Struct_quote", 1 -> Struct_quote (arg 0 (list (toplevel ~loc)))
           | "Stack", 1 -> Stack (arg 0 (expr ~loc))
           | "Exclave", 1 -> Exclave (arg 0 (expr ~loc))
           | "Region", 1 -> Region (arg 0 (expr ~loc))
           | "Nontail", 1 ->
             (match arg 0 (expr ~loc) with
              | { txt = App _ | Implicit_app _; _ } as app -> Nontail app
              | _ -> unexpected ~expected:"an application under Nontail" value)
           | "Annotated", 2 ->
             Expr.annotated (arg 0 (expr ~loc)) (arg 1 (annot ~loc))
           | "Forget", 2 ->
             Forget (arg 0 (list (name Binder ~loc)), arg 1 (expr ~loc))
           | "Attributed", 2 ->
             Attributed
               ( arg 0 (expr ~loc)
               , arg 1 (attribute ~loc ~position:Attribute.Position.Expr) )
           | "Let_module", 1 ->
             arg 0 (fun lm : Expr.desc ->
               Let_module
                 { name = field "name" (name Upper ~loc) lm
                 ; mty = field "mty" (option (module_type ~loc)) lm
                 ; mod_expr = field "mod_expr" (module_expr ~loc) lm
                 ; body = field "body" (expr ~loc) lm
                 ; implicit_ = field "implicit_" bool lm
                 })
           | "Sealed", 1 ->
             In_viewpoint
               (arg 0 (function
                 | Value.Sealed_expr sealed -> sealed
                 | value -> unexpected ~expected:"a Stag.Sealed_expr.t" value))
           | "Apply_macro", 2 ->
             Apply_macro (arg 0 (macro ~loc), arg 1 (expr ~loc))
           | "Coroutine", 1 ->
             arg 0 (fun co : Expr.desc ->
               Coroutine
                 { arg = field "arg" (pattern ~loc) co
                 ; arg_annot = field "arg_annot" (annot ~loc) co
                 ; ret_annot =
                     field
                       "ret_annot"
                       (option (type_expr ~at:Arrow_side ~loc))
                       co
                 ; body = field "body" (expr ~loc) co
                 ; unboxed_closure = field "unboxed_closure" bool co
                 })
           | "Yield", 1 -> Yield (arg 0 (expr ~loc))
           | "Yield_from", 2 -> Yield_from (arg 0 (expr ~loc), arg 1 (expr ~loc))
           | _ -> raise Bad_arguments))

  and attribute value ~loc ~position : Attribute.t =
    let attribute : Attribute.t =
      { name = Located.create ~loc (field "name" string value)
      ; payload =
          field
            "payload"
            (option (fun payload -> Located.create ~loc (string payload)))
            value
      }
    in
    match position, attribute.name.txt with
    | Attribute.Position.Expr, "nontail" ->
      unexpected
        ~expected:"an attribute other than `nontail` (use Stag.Expr.Nontail)"
        value
    | _ ->
      (match Attribute.validate attribute ~position with
       | Ok () -> attribute
       | Error (_, message) -> unexpected ~expected:message value)

  and toplevel value ~loc : Toplevel.t =
    Located.create
      ~loc
      (variant
         Prelude_name.Stag.Toplevel.t
         value
         ~f:(fun constructor args : Toplevel.desc ->
           let arg i read = Args.read args i read in
           match constructor, Args.count args with
           | "Let", 5 ->
             Let
               ( arg 0 (name Binder ~loc)
               , arg 1 (list (implicit_param ~loc))
               , arg 2 (list (binding ~loc))
               , arg 3 (annot ~loc)
               , arg 4 (expr ~loc) )
           | "Let_nonrec", 5 ->
             Let_nonrec
               ( arg 0 (name Binder ~loc)
               , arg 1 (list (implicit_param ~loc))
               , arg 2 (list (binding ~loc))
               , arg 3 (annot ~loc)
               , arg 4 (expr ~loc) )
           | "Let_mut", 3 ->
             Let_mut
               (arg 0 (name Binder ~loc), arg 1 (annot ~loc), arg 2 (expr ~loc))
           | "Type", 1 -> Type (arg 0 (type_decl ~loc))
           | "Type_nonrec", 1 ->
             Type { (arg 0 (type_decl ~loc)) with nonrec_ = true }
           | "Exception", 2 ->
             Exception (arg 0 (name Upper ~loc), arg 1 (list (type_expr ~loc)))
           | "External", 1 ->
             arg 0 (fun external_ : Toplevel.desc ->
               External
                 { name = field "name" (name Lower ~loc) external_
                 ; ty = field "ty" (type_expr ~loc) external_
                 ; symbol =
                     Located.create ~loc (field "symbol" string external_)
                 })
           | "Module", 2 ->
             Module (arg 0 (name Upper ~loc), arg 1 (list (toplevel ~loc)))
           | "Sealed_module", 3 ->
             Sealed_module
               ( arg 0 (name Upper ~loc)
               , arg 1 (module_type ~loc)
               , Struct (arg 2 (list (toplevel ~loc))) )
           | "Module_alias", 3 ->
             Module_alias
               ( arg 0 (name Upper ~loc)
               , arg 1 (option (module_type ~loc))
               , arg 2 (decl_path Module ~loc) )
           | "Module_type", 2 ->
             Module_type (arg 0 (name Upper ~loc), arg 1 (module_type ~loc))
           | "Functor", 1 ->
             arg 0 (fun fn : Toplevel.desc ->
               let name = field "name" (name Upper ~loc) fn in
               let params =
                 match field "params" (list (implicit_param ~loc)) fn with
                 | [] ->
                   unexpected
                     ~expected:"at least one functor parameter in Functor"
                     value
                 | params -> params
               in
               let result = field "result" (option (module_type ~loc)) fn in
               let body = field "body" (list (toplevel ~loc)) fn in
               Functor { name; params; result; body })
           | "Module_apply", 1 ->
             arg 0 (fun apply : Toplevel.desc ->
               let name = field "name" (name Upper ~loc) apply in
               let mty = field "mty" (option (module_type ~loc)) apply in
               let functor_ = field "functor_" (decl_path Module ~loc) apply in
               let args =
                 match field "args" (list (module_arg ~loc)) apply with
                 | [] ->
                   unexpected
                     ~expected:"at least one functor argument in Module_apply"
                     value
                 | args -> args
               in
               Module_apply { name; mty; functor_; args })
           | "Implicit_module", 1 ->
             arg 0 (fun im : Toplevel.desc ->
               let name = field "name" (name Upper ~loc) im in
               let type_params =
                 field "type_params" (list (type_param ~loc)) im
               in
               let implicit_params =
                 field "implicit_params" (list (implicit_param ~loc)) im
               in
               let mty = field "mty" (option (module_type ~loc)) im in
               let rhs = field "rhs" (implicit_module_rhs ~loc) im in
               (match mty, rhs with
                | None, Implicit_struct _ ->
                  unexpected
                    ~expected:"a signature annotation for Implicit_struct"
                    im
                | Some _, _ | None, (Implicit_alias _ | Implicit_apply _) -> ());
               Implicit_module { name; type_params; implicit_params; mty; rhs })
           | "Module_splice", 2 ->
             Module_splice (arg 0 (name Upper ~loc), arg 1 (expr ~loc), None)
           | "Include", 1 -> Include (arg 0 (expr ~loc), None)
           | "Expect_test", 1 ->
             arg 0 (fun test : Toplevel.desc ->
               Expect_test
                 { name = Located.create ~loc (field "name" string test)
                 ; body = field "body" (expr ~loc) test
                 })
           | "Bench", 1 ->
             arg 0 (fun bench : Toplevel.desc ->
               Bench
                 { name = Located.create ~loc (field "name" string bench)
                 ; param =
                     field
                       "param"
                       (option (fun value : Bench_param.t ->
                          let name, args =
                            pair (name Lower ~loc) (list (expr ~loc)) value
                          in
                          match args with
                          | [] ->
                            unexpected
                              ~expected:"a parameter with at least one argument"
                              value
                          | args -> { name; args }))
                       bench
                 ; body = field "body" (expr ~loc) bench
                 })
           | "Attributed", 2 ->
             Attributed
               (arg 0 (toplevel ~loc), arg 1 (attribute ~loc ~position:Item))
           | "Attribute", 1 ->
             Attribute (arg 0 (attribute ~loc ~position:Floating))
           | "Apply", 2 -> Apply (arg 0 (macro ~loc), arg 1 (toplevel ~loc))
           | "Include_apply", 2 ->
             Include_apply (arg 0 (macro ~loc), arg 1 (list (toplevel ~loc)))
           | "Default_apply", 1 -> Default_apply (arg 0 (macro ~loc))
           | "Apply_rest", 1 -> Apply_rest (arg 0 (macro ~loc))
           | _ -> raise Bad_arguments))
  ;;

  let sig_items value ~loc = list (sig_item ~loc) value
  let program value ~loc = list (toplevel ~loc) value

  let run read value ~loc =
    match read value ~loc with
    | result -> Ok result
    | exception Malformed malformed ->
      Error (Error.of_string (Malformed.to_string malformed))
  ;;
end

let reflected_decl = To_value.reflected_decl

module Type_expr = struct
  let to_value t = To_value.type_expr t
  let of_value = Of_value.(run (fun value ~loc -> type_expr value ~loc))
end

module Type_decl = struct
  let to_value t = To_value.type_decl t
  let of_value = Of_value.(run type_decl)

  module Kind = struct
    let to_value t = To_value.type_decl_kind t
    let of_value = Of_value.(run type_decl_kind)
  end
end

module Pattern = struct
  let to_value = To_value.pattern
  let of_value = Of_value.(run pattern)
end

module Expr = struct
  let to_value t = To_value.expr t
  let of_value = Of_value.(run expr)
end

module Sig_item = struct
  let to_value t = To_value.sig_item t
  let of_value = Of_value.(run sig_item)
end

module Sig_items = struct
  let to_value ts = To_value.list To_value.sig_item ts
  let of_value = Of_value.(run sig_items)
end

module Toplevel = struct
  let to_value t = To_value.toplevel t
  let of_value = Of_value.(run toplevel)
end

module Program = struct
  let to_value t = To_value.program t
  let of_value = Of_value.(run program)
end

let type_ref_path path =
  let names = To_value.list (fun s -> Value.String s) in
  match path with
  | `Prelude path ->
    To_value.con Prelude_name.Stag.Type_ref.Path.prelude [ names path ]
  | `Program path ->
    To_value.con Prelude_name.Stag.Type_ref.Path.program [ names path ]
;;

let of_prim : Prim.Value.t -> Value.t = function
  | Int n -> Int n
  | Bool b -> Bool b
  | String s -> String s
  | Char c -> Char c
  | Unit -> Unit
  | String_list strings ->
    List.fold_right
      strings
      ~init:(To_value.con Prelude_name.nil [])
      ~f:(fun s rest ->
        To_value.con Prelude_name.cons [ Box (Tuple [ String s; rest ]) ])
  | String_option None -> To_value.con Prelude_name.none []
  | String_option (Some s) -> To_value.con Prelude_name.some [ String s ]
;;
