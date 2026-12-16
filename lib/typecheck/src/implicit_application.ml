open! Import

let check callbacks fresh (scope : Scope.t) ~loc ~param ~arg_name resolved =
  let program = scope.program in
  let viewpoint = scope.module_ in
  let instantiate subst signature =
    Compiled_sig.substitute_paths fresh subst signature
    |> Compiled_sig.map_types
         (Type_env.expand_aliases_for_viewpoint
            fresh
            program.type_env
            ~viewpoint)
  in
  let mismatch reason =
    Error
      (Typecheck_error.create
         ~loc
         (Implicit_arg_mismatch { param; arg = arg_name; reason }))
  in
  let rec check (arg : Implicit_resolve.Resolved.t) =
    match arg with
    | Local { lm; _ } -> Ok lm
    | Static path ->
      Ok
        (Implicit_specialize.local_module_of_static
           fresh
           program
           ~viewpoint
           ~rank:scope.rank
           path)
    | Synthesized _ -> mismatch "expected an explicit module path"
    | Apply_implicit { functor_path; args } ->
      Program_env.import_module program functor_path;
      (match Implicit_env.find_entry fresh program ~viewpoint functor_path with
       | None -> mismatch "expected an implicit functor"
       | Some entry ->
         let expected = List.length entry.implicit_params in
         let got = List.length args in
         if expected = 0
         then mismatch "expected an implicit functor"
         else if expected <> got
         then mismatch (sprintf "expected %d arguments, got %d" expected got)
         else (
           let params, result =
             Implicit_resolve.instantiate_types
               fresh
               ~type_env:scope.program.type_env
               ~rank:scope.rank
               entry.type_params
               entry.implicit_params
               entry.sig_
           in
           let%bind.Result subst =
             List.fold_result
               (List.zip_exn params args)
               ~init:[]
               ~f:(fun subst (p, arg) ->
                 let%bind.Result source = check arg in
                 let required = instantiate subst p.sig_ in
                 if Pack_check.check_local_matches_sig
                      callbacks
                      fresh
                      scope
                      ~loc
                      ~name:p.name
                      ~source
                      required
                 then Ok ((Module_path.self p.self [], source.path) :: subst)
                 else
                   Error
                     (Typecheck_error.already_reported
                        (Error_sink.Reported.assume Signature_check)))
           in
           match result with
           | Functor _ -> mismatch "expected a module result"
           | Sig { self; _ } ->
             (* Distinct applications of the same functor must not redeclare the
                functor's own types, or one another's. *)
             let target =
               Module_path.local
                 ~id:(Fresh.id fresh)
                 ~name:entry.name
                 ~rank:scope.rank
                 []
             in
             let result = instantiate ((self, target) :: subst) result in
             Ok
               (Local_module.of_compiled_param
                  ~find_outer_local:(Scope.find_local_module_by_path scope)
                  program
                  ~enclosing:viewpoint
                  ~level:scope.level
                  ~modes:(Scope.modes scope)
                  ~loc
                  result)))
  in
  check resolved
;;
