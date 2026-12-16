open! Import

(* What each of [Prelude_name]'s names names in the checked prelude's signature. *)

let rec module_items (items : Signature.Item.t list) = function
  | [] -> Some items
  | segment :: rest ->
    List.find_map items ~f:(function
      | Module { name; items; _ }
        when [%equal: Module_path.segment] (Name name) segment ->
        module_items items rest
      | Value _
      | Type _
      | Exception _
      | Module _
      | Module_alias _
      | Module_type _
      | Module_functor _
      | Functor _
      | Implicit_module _ -> None)
;;

let resolutions (items : Signature.Item.t list) ~name =
  List.concat_map items ~f:(function
    | Value value when String.equal value.name name ->
      [ "value : " ^ Type.to_string_hum value.scheme ]
    | Type decl ->
      let constructors =
        match decl.kind with
        | Variant constructors ->
          List.filter_map constructors ~f:(fun constructor ->
            Option.some_if
              (String.equal constructor.name name)
              ("constructor of type " ^ decl.name))
        | Record _ | Alias _ | Abstract | Abstract_unsized -> []
      in
      if String.equal decl.name name
      then
        (match decl.kind with
         | Variant _ -> "variant type"
         | Record _ -> "record type"
         | Alias _ -> "type alias"
         | Abstract -> "abstract type"
         | Abstract_unsized -> "unsized abstract type")
        :: constructors
      else constructors
    | Exception exn when String.equal exn.name name -> [ "exception" ]
    | Module_type { name = mt_name; _ } when String.equal mt_name name ->
      [ "module type" ]
    | Value _
    | Exception _
    | Module _
    | Module_alias _
    | Module_type _
    | Module_functor _
    | Functor _
    | Implicit_module _ -> [])
;;

let%expect_test "every name of [Prelude_name] names a declaration of the \
                 prelude"
  =
  let checked =
    match
      Driver.check_prelude ~limits:Limits.unlimited (force Prelude.toplevels)
    with
    | Ok checked -> checked
    | Error _ -> raise_s [%message "The prelude doesn't check"]
  in
  let signature = (Driver.checked checked).signature in
  List.iter Prelude_name.all ~f:(fun (canonical : Canonical_name.t) ->
    let found =
      match canonical.module_.root with
      | Program | Self _ | Local _ -> []
      | Prelude ->
        (match module_items signature canonical.module_.segments with
         | None -> []
         | Some items -> resolutions items ~name:canonical.name)
    in
    printf
      "%s: %s\n"
      (Canonical_name.to_string canonical)
      (match found with
       | [] -> "NOT FOUND"
       | found -> String.concat found ~sep:", "));
  [%expect
    {|
    prelude.Cons: constructor of type list
    prelude.Coroutine_done: exception
    prelude.Coroutine_running: exception
    prelude.Division_by_zero: exception
    prelude.never: variant type
    prelude.Nil: constructor of type list
    prelude.None: constructor of type option
    prelude.Return: constructor of type step
    prelude.Some: constructor of type option
    prelude.step: variant type
    prelude.Yield: constructor of type step
    prelude.box: abstract type
    prelude.call: value : {F : Fn_mut} -> ptr[F.t] @ local -> F.arg -> F.ret
    prelude.resume: value : {C : Coroutine} -> ptr[C.t] @ local -> C.arg -> step[C.yield, C.ret]
    prelude.coroutine_instance: value : {C : Coroutine} -> unit -> (module sig type t = C.t type arg = C.arg type yield = C.yield type ret = C.ret val resume : ptr[C.t] @ local -> (C.arg -> step[C.yield, C.ret]) @ local end)
    prelude.resume_instance: value : (module sig type t = 'a type arg = 'b type yield = 'c type ret = 'd val resume : ptr['a] @ local -> ('b -> step['c, 'd]) @ local end) -> ptr['a] @ local -> 'b -> step['c, 'd]
    prelude.call_read_only: value : {F : Fn} -> ptr[F.t] @ local read_only -> F.arg -> F.ret
    prelude.Copy: module type
    prelude.Free: module type
    prelude.copy: value : {C : Copy} -> C.t -> C.t
    prelude.free: value : {F : Free} -> F.t @ local -> unit
    prelude.list: variant type
    prelude.offset: abstract type
    prelude.option: variant type
    prelude.Box.make: value : 'a -> box['a]
    prelude.Ptr.make: value : 'a -> ptr['a]
    prelude.Stag.append: value : list['a] -> list['a] -> list['a]
    prelude.Stag.Constructor_ref.t: abstract type
    prelude.Stag.Expr.t: variant type
    prelude.Stag.Field_ref.t: abstract type
    prelude.Stag.Implicit_module_rhs.t: variant type
    prelude.Stag.Layout.size_of: value : Stag.Type.t['a] -> int
    prelude.Stag.Lit.t: variant type
    prelude.Stag.Macro.t: variant type
    prelude.Stag.Module_arg.t: variant type
    prelude.Stag.Module_expr.t: variant type
    prelude.Stag.Module_ref.t: abstract type
    prelude.Stag.Module_type.t: variant type
    prelude.Stag.Module_type.Constraint.t: variant type
    prelude.Stag.Module_type.Item.t: variant type
    prelude.Stag.Mode_expr.t: variant type
    prelude.Stag.Mode_expr.Atom.t: variant type
    prelude.Stag.Mode_expr.Axis.t: variant type
    prelude.Stag.Mode_expr.Bound.t: variant type
    prelude.Stag.Mode_expr.Constraint.t: variant type
    prelude.Stag.Mode_expr.Layout_var.t: variant type
    prelude.Stag.Mode_expr.Term.t: variant type
    prelude.Stag.Mode_expr.Var_bound.t: variant type
    prelude.Stag.Mode_expr.Var_bound.Target.t: variant type
    prelude.Stag.Mode_expr.Var_name.t: variant type
    prelude.Stag.Offset_step.t: variant type
    prelude.Stag.Path.t: variant type
    prelude.Stag.Pattern.t: variant type
    prelude.Stag.Pattern.Rest.t: variant type
    prelude.Stag.Sealed_expr.t: abstract type
    prelude.Stag.Toplevel.t: variant type
    prelude.Stag.Type.t: abstract type
    prelude.Stag.Type.Decl.t: record type
    prelude.Stag.Type.Kind.Alias: constructor of type t
    prelude.Stag.Type.Kind.Record: constructor of type t
    prelude.Stag.Type.Kind.Variant: constructor of type t
    prelude.Stag.Type_decl.Kind.t: variant type
    prelude.Stag.Type_decl.Param.t: variant type
    prelude.Stag.Type_expr.t: variant type
    prelude.Stag.Type_expr.Arg.t: variant type
    prelude.Stag.Type_expr.Bound.t: variant type
    prelude.Stag.Type_expr.Bound_lock.t: variant type
    prelude.Stag.Type_expr.Frame.t: variant type
    prelude.Stag.Type_expr.Frame_ability.t: variant type
    prelude.Stag.Type_expr.Row.t: variant type
    prelude.Stag.Type_ref.t: abstract type
    prelude.Stag.Type_ref.Path.Prelude: constructor of type t
    prelude.Stag.Type_ref.Path.Program: constructor of type t
    prelude.Stag.Type_ref.Path.t: variant type
    prelude.Stag.Value_ref.t: abstract type
    prelude.Unsafe.Raw_ptr.t: abstract type
    |}]
;;
