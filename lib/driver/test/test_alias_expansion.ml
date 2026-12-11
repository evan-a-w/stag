open! Import

(* Expands [name] of a.stag's [decls] at [args], as the evaluator expands
   aliases when matching an instance against its scheme, and as compiled
   signatures substitute a declaration's parameters
   ([Compiled_sig.substitute_params]). *)
let expand ~decls name args =
  match
    Driver.check_files
      ~interpreter:Stag_runtime_eval.interpreter
      [ { Source_file.path = "a.stag"; contents = decls } ]
  with
  | Error errors ->
    raise_s [%message "did not check" (errors : Driver.Error.t list)]
  | Ok driver ->
    let resolver =
      Stag_runtime_eval.Lower.runtime_types
        (Stag_runtime_eval.lower
           (Stag_runtime_eval.of_interpreter (Driver.interpreter driver)))
      |> Stag_runtime_types.resolver
    in
    let name =
      Stag_types.Canonical_name.create
        (Stag_types.Module_path.program [ Name "A" ])
        name
    in
    let find = Stag_runtime_types.Resolver.find resolver in
    (match
       Stag_eval.Alias_expansion.expand_once
         ~find
         ~fresh_id:Stag_runtime_eval.Type_layout_util.fresh_id
         name
         args
     with
     | None -> print_endline "not an alias"
     | Some ty -> print_endline ("eval: " ^ Stag_types.Type.to_string_hum ty));
    (match find name with
     | Some { params; kind = Alias body; _ } ->
       print_endline
         ("compiled: "
          ^ Stag_types.Type.to_string_hum
              (Stag_typecheck.Compiled_sig.substitute_params
                 (Stag_types.Fresh.conservative ())
                 ~params
                 ~args
                 body))
     | Some _ | None -> ())
;;

let mode_arg stage provenance : Stag_types.Type.arg =
  AMode (Fixed { stage; provenance })
;;

let%expect_test "a mode argument is substituted for its parameter" =
  let decls =
    {|
type f['p : mode] = int @ 'p -> int
type c['p : mode] = ptr[int @@ 'p]
type g['a, 'p : mode] = 'a @ local 'p -> 'a
|}
  in
  expand ~decls "f" [ mode_arg Portable Gc ];
  expand ~decls "c" [ mode_arg Portable Gc ];
  expand ~decls "g" [ ATy Stag_types.Type.int; mode_arg Portable External ];
  [%expect
    {|
    eval: int @ portable -> int
    compiled: int @ portable -> int
    eval: ptr[int @@ portable]
    compiled: ptr[int @@ portable]
    eval: int @ local portable external -> int
    compiled: int @ local portable external -> int
    |}]
;;
