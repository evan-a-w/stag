open! Import

(* Abandons the toplevels of [scc] with the splice whose code reached them, to
   be checked anew. *)
let abandon (program : Program_env.t) (scc : Scc_frame.t) ~unfinished =
  Component.abandon scc.component;
  List.iter scc.pending ~f:(fun (toplevel : Toplevel_binding.t) ->
    Toplevel_binding.set_state toplevel Unchecked);
  Scc_frame.clear scc;
  while Stack.length program.unfinished > unfinished do
    ignore (Stack.pop_exn program.unfinished : Type.ty)
  done
;;

let ensure_body_splice_ok (scope : Scope.t) ~loc ~code_syntax ~ensure_body =
  match Module_scope.innermost_instance scope.module_ with
  | None -> Ok ()
  | Some _ ->
    let status () =
      Program_env.splice_body_status
        scope.program
        ~viewpoint:scope.module_
        ~loc
        ~code:code_syntax
    in
    (match status () with
     | `Expanded -> Ok ()
     | `Failed reported -> Error (Typecheck_error.already_reported reported)
     | `Unchecked ->
       Program_env.with_muted scope.program false ~f:ensure_body;
       (match status () with
        | `Failed reported -> Error (Typecheck_error.already_reported reported)
        | `Expanded | `Unchecked -> Ok ()))
;;

(* The expansion of [splice], if it has one, and whether it is [generated]. *)
let expansion_status splice generated =
  let toplevel = Module_scope.Splice.toplevel splice in
  match toplevel.txt with
  | Include (_, Some written) | Module_splice (_, _, Some written) ->
    Some
      ( written
      , Expansion.status
          ~written:written.txt
          generated
          ~column:toplevel.loc.start.#col
          ~path:(fun namespace ~modules ~locals path ->
            match namespace with
            | Module -> None
            | Type | Constructor | Field | Value | Module_type ->
              Module_scope.path_from_splice
                splice
                generated
                (match namespace with
                 | Type -> Type
                 | Constructor -> Constructor
                 | Field -> Field
                 | Value -> Value
                 | Module_type -> Module_type
                 | Module -> assert false)
                ~modules
                ~locals
                path) )
  | _ -> None
;;

let expansions root =
  Module_scope.splices root
  |> List.filter_map ~f:(fun splice ->
    let%bind.Option generated = Module_scope.Splice.generated splice in
    let%map.Option expansion, status = expansion_status splice generated in
    { Expansion.loc = Module_scope.Splice.loc splice; expansion; status })
  |> List.sort ~compare:(fun (a : Expansion.t) b -> Loc.compare a.loc b.loc)
;;

(* Checks [expr], written in [scope], and runs it at compile time, unless it did
   not check. *)
let run_at_compile_time
  ~check_expr
  t
  (program : Program_env.t)
  (scope : Scope.t)
  ~expr
  ~ty
  ~loc
  ~ensure_body
  ~error
  =
  Type_env.without_active_implicit_modes program.type_env ~f:(fun () ->
    let code_syntax = Some expr in
    let%bind.Result () =
      ensure_body_splice_ok scope ~loc ~code_syntax ~ensure_body
    in
    let scope, expr =
      if Module_scope.in_instance scope.module_
         || Module_scope.in_functor_body scope.module_
      then (
        let expr, index = Implicit_specialize.index_sites expr in
        ( { scope with
            functor_body_binding = "$splice"
          ; functor_body_sites = Some index
          ; functor_body_site = None
          }
        , expr ))
      else scope, expr
    in
    let mark = Program_env.mark program in
    let expr =
      Code_scope.checking_code t scope (fun () ->
        check_expr
          t
          scope
          ~at:(Mode_rules.Expected.fresh (Scope.modes scope))
          ~expr:(Source.Expr.Syntax expr)
          ~ty)
    in
    Scc_frame.hand_over scope.Scope.scc;
    Var_layout.check_waiting (Type_env.layouts program.type_env);
    match Program_env.reported_since program ~since:mark with
    | Some reported ->
      Program_env.record_splice_failure
        program
        ~viewpoint:scope.module_
        ~loc
        ~code:code_syntax
        reported;
      Error (Typecheck_error.already_reported reported)
    | None ->
      Type_env.ensure_expr_types program.type_env expr;
      let res =
        Program_env.at_compile_time
          ~viewpoint:scope.module_
          ~loc
          program
          (fun ~reflect ->
            Interpreter.run
              program.interpreter
              ~viewpoint:(Module_scope.path scope.module_)
              expr
              ~level:(-1)
              ~reflect)
          ~error
      in
      if Result.is_error res
      then
        Program_env.record_splice_failure
          program
          ~viewpoint:scope.module_
          ~loc
          ~code:code_syntax
          (Error_sink.Reported.assume Splice_error);
      let%map.Result value = res in
      Queue.enqueue program.declaration_splices expr;
      value)
;;

let compile_time_scope t program module_ =
  Code_scope.toplevel_scope t program module_ ~level:(-1) ~in_expect_test:false
;;

(* The type a type splice [.~expr] at [loc] gives. Not abandoned like a splice
   of declarations: a toplevel it uses that is being checked is a cycle, unless
   an enclosing splice of declarations is abandoned. *)
let evaluate_type_splice ~check_expr t program module_ expr ~loc =
  Result.map_error ~f:(Module_scope.within module_)
  @@
  let scope = compile_time_scope t program module_ in
  let%bind.Result value =
    run_at_compile_time
      ~check_expr
      t
      program
      scope
      ~expr
      ~ty:(Generated_syntax.ty Generated_syntax.Type_expr)
      ~loc
      ~ensure_body:(fun () ->
        Option.iter (Module_scope.body_scope module_) ~f:(fun body_module ->
          ignore
            (Type_env.evaluate_splice program.type_env body_module expr ~loc
             : (Syntax.Type_expr.t, Typecheck_error.t) Result.t)))
      ~error:(fun error ->
        Typecheck_error.create ~loc (Type_splice_failed error))
  in
  match Interpreter.Value.to_syntax value Generated_syntax.Type_expr ~loc with
  | Error error ->
    Program_env.record_splice_failure
      program
      ~viewpoint:module_
      ~loc
      ~code:(Some expr)
      (Error_sink.Reported.assume Splice_error);
    Error (Typecheck_error.create ~loc (Malformed_type_splice error))
  | Ok ty ->
    Program_env.record_splice
      program
      ~viewpoint:module_
      ~loc
      ~code:(Some expr)
      (Type_expr ty);
    Ok ty
;;

let evaluate_sig_splice ~check_expr t program module_ expr ~loc =
  Result.map_error ~f:(Module_scope.within module_)
  @@
  let scope = compile_time_scope t program module_ in
  let%bind.Result value =
    run_at_compile_time
      ~check_expr
      t
      program
      scope
      ~expr
      ~ty:(Generated_syntax.ty Generated_syntax.Sig_items)
      ~loc
      ~ensure_body:(fun () ->
        Option.iter (Module_scope.body_scope module_) ~f:(fun body_module ->
          ignore
            (Program_env.evaluate_sig_splice program body_module expr ~loc
             : (Syntax.Module_type.Item.t list, Typecheck_error.t) Result.t)))
      ~error:(fun error ->
        Typecheck_error.create ~loc (Declaration_splice_failed error))
  in
  match Interpreter.Value.to_syntax value Generated_syntax.Sig_items ~loc with
  | Error error ->
    Program_env.record_splice_failure
      program
      ~viewpoint:module_
      ~loc
      ~code:(Some expr)
      (Error_sink.Reported.assume Splice_error);
    Error (Typecheck_error.create ~loc (Malformed_declarations error))
  | Ok items ->
    Program_env.record_splice
      program
      ~viewpoint:module_
      ~loc
      ~code:(Some expr)
      (Sig_items items);
    Ok items
;;

(* Runs [f] in [scope], for [splice]: if its code uses a toplevel being checked
   when it began, it is abandoned, to be forced again once that is finished. *)
let forcing (program : Program_env.t) (scope : Scope.t) splice f
  : (_, Module_scope.Force_error.t) Result.t
  =
  let module_ = Module_scope.Splice.module_ splice in
  let unfinished = Stack.length program.unfinished in
  Stack.push program.splice_starts scope.scc.lowlink;
  Program_env.with_muted
    program
    (Module_scope.in_instance module_)
    ~f:(fun () ->
      match f () with
      | exception Program_env.Uses_unfinished ->
        ignore (Stack.pop_exn program.splice_starts : int);
        abandon program scope.scc ~unfinished;
        Error Module_scope.Force_error.Uses_unfinished
      | result ->
        ignore (Stack.pop_exn program.splice_starts : int);
        Result.map_error result ~f:(fun error : Module_scope.Force_error.t ->
          Failed
            (Typecheck_error.already_reported
               (Program_env.report program (Module_scope.within module_ error)))))
;;

(* The type declaration [type t = .~e] defined by what [e] evaluates to. *)
let define_type ~check_expr t (program : Program_env.t) splice =
  let loc = Module_scope.Splice.loc splice in
  let scope =
    compile_time_scope t program (Module_scope.Splice.module_ splice)
  in
  forcing program scope splice (fun () ->
    let%bind.Result value =
      run_at_compile_time
        ~check_expr
        t
        program
        scope
        ~expr:(Module_scope.Splice.expr splice)
        ~ty:(Generated_syntax.ty Generated_syntax.Type_decl_kind)
        ~loc
        ~ensure_body:(fun () -> Module_scope.force_body_splice splice)
        ~error:(fun error ->
          Typecheck_error.create ~loc (Type_splice_failed error))
    in
    let%map.Result kind =
      Interpreter.Value.to_syntax value Generated_syntax.Type_decl_kind ~loc
      |> Result.map_error ~f:(fun error ->
        Typecheck_error.create ~loc (Malformed_type_splice error))
    in
    let toplevel = Module_scope.Splice.toplevel splice in
    match toplevel.txt with
    | Type decl ->
      [ { toplevel with txt = Syntax.Toplevel.Type { decl with kind } } ]
    | _ -> raise_s [%message "Typecheck.define_type: not a type declaration"])
;;

(* Checks a declaration splice's expression in the module it is written in, and
   runs it at compile time, to the declarations it generates. *)
let generate_unrecorded ~check_expr t (program : Program_env.t) splice
  : (Syntax.Toplevel.t list, Module_scope.Force_error.t) Result.t
  =
  if Module_scope.Splice.defines_type splice
  then define_type ~check_expr t program splice
  else (
    let loc = Module_scope.Splice.loc splice in
    let scope =
      compile_time_scope t program (Module_scope.Splice.module_ splice)
    in
    forcing program scope splice (fun () ->
      let%bind.Result value =
        run_at_compile_time
          ~check_expr
          t
          program
          scope
          ~expr:(Module_scope.Splice.expr splice)
          ~ty:(Generated_syntax.ty Generated_syntax.Program)
          ~loc
          ~ensure_body:(fun () -> Module_scope.force_body_splice splice)
          ~error:(fun error ->
            Typecheck_error.create ~loc (Declaration_splice_failed error))
      in
      let%map.Result generated =
        Interpreter.Value.to_syntax value Generated_syntax.Program ~loc
        |> Result.map_error ~f:(fun error ->
          Typecheck_error.create ~loc (Malformed_declarations error))
      in
      match expansion_status splice generated with
      | Some (written, Up_to_date) ->
        Option.value
          (Relocate.toplevels ~written:written.txt generated)
          ~default:generated
      | Some (_, Stale _) | None -> generated))
;;

let generate ~check_expr t (program : Program_env.t) splice
  : (Syntax.Toplevel.t list, Module_scope.Force_error.t) Result.t
  =
  let%map.Result generated = generate_unrecorded ~check_expr t program splice in
  Program_env.record_splice
    program
    ~viewpoint:(Module_scope.Splice.module_ splice)
    ~loc:(Module_scope.Splice.loc splice)
    ~code:(Some (Module_scope.Splice.expr splice))
    (Toplevels generated);
  generated
;;
