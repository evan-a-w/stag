open! Import
open Test_helpers

let tests_dir = "../../../tests"
let bench_dir = "../../../bench/programs"
let jit_lib = "../../jit/runner/stag_jit_runner.so"

let corpus_limits =
  { Limits.fuel = Some 100_000_000
  ; max_depth = Some 100_000
  ; time_limit =
      (* Collecting at every allocation makes evaluation much slower. *)
      Some
        (Time_ns.Span.of_int_sec (if Llvm.Gc_debug.enabled () then 600 else 60))
  }
;;

let sorted_stag_files dir =
  Stdlib.Sys.readdir dir
  |> Array.to_list
  |> List.filter ~f:(String.is_suffix ~suffix:".stag")
  |> List.sort ~compare:String.compare
;;

let compile_and_run_both_programs
  ?(opt_level = Llvm.Opt_level.O0)
  ?runtime_codegen
  ?argv
  program
  =
  let c_res =
    compile_and_run_program ~opt_level ?runtime_codegen ?argv program
  in
  let stag_res =
    compile_and_run_program
      ~opt_level
      ?runtime_codegen
      ~rt_archive:Stag_runtime_archive.content
      ?argv
      program
  in
  if not (Run_result.equal c_res stag_res)
  then
    raise_s
      [%message
        "C runtime vs Stag runtime mismatch"
          (c_res : Run_result.t)
          (stag_res : Run_result.t)];
  c_res
;;

let compile_and_run_both_sources ?opt_level ?argv source =
  compile_and_run_both_programs ?opt_level ?argv (lower_source_exn source)
;;

let diff_file ~expect_only ~dir filename =
  let full_path = Filename.concat dir filename in
  let source_file =
    { Source_file.path = filename; contents = In_channel.read_all full_path }
  in
  let runtime_codegen =
    if String.is_substring source_file.contents ~substring:"Code.run"
    then (
      let source =
        Stag_jit.Program_source.create ~expect_tests:true [ source_file ]
      in
      Some
        ( source
        , { Core_ir.Runtime_codegen.program =
              Stag_jit.Program_source.to_string source
          ; lib = Filename_unix.realpath jit_lib
          } ))
    else None
  in
  (* 1. Run Treewalk reference *)
  let tw_out = Buffer.create 256 in
  let tw_driver =
    Driver.check_files
      ~interpreter:Treewalk.interpreter
      ~limits:corpus_limits
      ~output:(Buffer.add_string tw_out)
      [ source_file ]
    |> Result.ok
    |> Option.value_exn
  in
  Buffer.clear tw_out;
  Or_error.ok_exn (Driver.eval ~limits:corpus_limits tw_driver);
  if expect_only then Buffer.clear tw_out;
  let tw_tests = (Driver.checked tw_driver).program.expect_tests in
  List.iter tw_tests ~f:(fun t ->
    Or_error.ok_exn
      (Interpreter.run_expect_test
         (Driver.interpreter tw_driver)
         t
         ~on_expect:(fun _ -> ())));
  let tw_stdout = Buffer.contents tw_out in
  (* 2. Lower to Core IR via Runtime_eval, compile natively, and run *)
  let rt_out = Buffer.create 256 in
  let rt_driver =
    Driver.check_files
      ~interpreter:Runtime_eval.interpreter
      ~limits:corpus_limits
      ~output:(Buffer.add_string rt_out)
      [ source_file ]
    |> Result.ok
    |> Option.value_exn
  in
  let rt = Runtime_eval.of_interpreter (Driver.interpreter rt_driver) in
  let prog_or_err =
    Exn.protect
      ~finally:(fun () -> Runtime_eval.destroy rt)
      ~f:(fun () ->
        let checked = Driver.checked rt_driver in
        let toplevels =
          if expect_only then [] else Driver.eval_order rt_driver
        in
        let expect_exprs =
          match runtime_codegen with
          | Some (source, _) ->
            Stag_jit.Program_source.extra_exprs source rt_driver
          | None ->
            List.mapi checked.program.expect_tests ~f:(fun i t ->
              sprintf "expect_%d" i, t.body)
        in
        Core_ir.Lower.of_lower
          (Runtime_eval.lower rt)
          ~state:(Runtime_eval.runtime_state rt)
          ~toplevels
          ~extra_exprs:expect_exprs
          ?runtime_codegen:(Option.map runtime_codegen ~f:snd)
          ())
  in
  let prog =
    match prog_or_err with
    | Error err ->
      raise_s [%message "Lowering failed" (filename : string) (err : Error.t)]
    | Ok prog -> prog
  in
  Or_error.ok_exn (Core_ir.Verify.check_program prog);
  let res =
    compile_and_run_both_programs
      ~runtime_codegen:(Option.is_some runtime_codegen)
      prog
  in
  if res.exit_code <> 0 || not (String.is_empty res.stderr)
  then
    raise_s
      [%message
        "Native execution failed" (filename : string) (res : Run_result.t)];
  if not (String.equal tw_stdout res.stdout)
  then
    raise_s
      [%message
        "Native vs Treewalk stdout mismatch"
          (filename : string)
          ~tw_len:(String.length tw_stdout : int)
          ~native_len:(String.length res.stdout : int)
          (tw_stdout : string)
          ~native_stdout:(res.stdout : string)];
  `Matched (List.length tw_tests, String.length res.stdout)
;;

let%expect_test "native differential parity: all tests/*.stag" =
  let results =
    sorted_stag_files tests_dir
    |> List.map ~f:(fun file ->
      file, diff_file ~expect_only:false ~dir:tests_dir file)
  in
  print_s
    [%message
      "tests/*.stag native parity"
        (results : (string * [ `Matched of int * int ]) list)];
  [%expect
    {|
    ("tests/*.stag native parity"
     (results
      ((arrays.stag (Matched (9 501))) (basics.stag (Matched (12 223)))
       (code_run.stag (Matched (14 251))) (core_basics.stag (Matched (6 2314)))
       (core_derive_copy.stag (Matched (5 43)))
       (core_derive_sexp.stag (Matched (31 4186)))
       (core_exn.stag (Matched (4 1088))) (core_list.stag (Matched (18 1112)))
       (core_lru.stag (Matched (8 273))) (core_map.stag (Matched (10 544)))
       (core_option.stag (Matched (8 423))) (core_sexp.stag (Matched (15 4519)))
       (core_sexp_conv.stag (Matched (10 1011)))
       (core_shadowing.stag (Matched (2 14)))
       (core_string.stag (Matched (10 524))) (evaluation.stag (Matched (9 174)))
       (functor_instances.stag (Matched (2 13)))
       (functor_interfaces.stag (Matched (1 4)))
       (functor_signatures.stag (Matched (1 5)))
       (functor_splices.stag (Matched (5 161))) (functors.stag (Matched (9 73)))
       (interfaces.stag (Matched (1 4))) (list_literals.stag (Matched (4 86)))
       (places.stag (Matched (23 225))) (sealing.stag (Matched (4 14)))
       (splice_scope.stag (Matched (8 37))))))
    |}]
;;

let%expect_test "native differential parity: all bench/programs/*.stag" =
  let results =
    sorted_stag_files bench_dir
    |> List.map ~f:(fun file ->
      file, diff_file ~expect_only:false ~dir:bench_dir file)
  in
  print_s
    [%message
      "bench/programs/*.stag native parity"
        (results : (string * [ `Matched of int * int ]) list)];
  [%expect
    {|
    ("bench/programs/*.stag native parity"
     (results
      ((fib.stag (Matched (1 4))) (loops.stag (Matched (1 15)))
       (matching.stag (Matched (1 10))) (power.stag (Matched (1 17)))
       (sort.stag (Matched (1 11))) (strings.stag (Matched (1 18))))))
    |}]
;;

let%expect_test "native parity: caught runtime exceptions (Division_by_zero, \
                 Invalid_argument)"
  =
  let source =
    {|
let show_exn f =
  match f () with
  | n -> print_string "ok:"; print_int n; print_endline ""
  | exception Division_by_zero -> print_endline "Division_by_zero"
  | exception Invalid_argument msg ->
    print_string "Invalid_argument:"; print_endline msg

let _ =
  show_exn (fun (_ : unit) -> Int.div 10 0);
  show_exn (fun (_ : unit) -> Int.rem 10 0);
  show_exn (fun (_ : unit) -> Int.div 17 (-5));
  show_exn (fun (_ : unit) -> Int.rem 17 (-5));
  show_exn (fun (_ : unit) ->
    let a = [| 1; 2; 3 |] in
    a.[5]);
  show_exn (fun (_ : unit) ->
    let a = [| 1; 2; 3 |] in
    a.[Int.neg 1] <- 9; 0);
  show_exn (fun (_ : unit) ->
    let _ = Array.make (Int.neg 1) 0 in 0);
  show_exn (fun (_ : unit) -> Char.code (String.get "abc" 5));
  show_exn (fun (_ : unit) -> String.length (String.sub "abc" 2 5));
  show_exn (fun (_ : unit) -> Char.code (Char.of_code 300))
|}
  in
  let tw_out, tw_err = run_treewalk_source source in
  let native = compile_and_run_both_sources source in
  let tw_err = Option.is_some tw_err in
  let exact_stdout_match = String.equal tw_out native.stdout in
  print_s
    [%message
      (tw_err : bool) (exact_stdout_match : bool) (native : Run_result.t)];
  [%expect
    {|
    ((tw_err false) (exact_stdout_match true)
     (native
      ((exit_code 0)
       (stdout
         "Division_by_zero\
        \nDivision_by_zero\
        \nok:-3\
        \nok:2\
        \nInvalid_argument:index out of bounds\
        \nInvalid_argument:index out of bounds\
        \nInvalid_argument:Array.make\
        \nInvalid_argument:String.get: index 5 out of bounds of a string of length 3\
        \nInvalid_argument:String.sub: invalid substring (position 2, length 5) of a string of length 3\
        \nInvalid_argument:Char.of_code: invalid character code 300\
        \n")
       (stderr ""))))
    |}]
;;

let%expect_test "native parity: uncaught exceptions, exit codes, match \
                 failure, argv"
  =
  let cases =
    [ ( "uncaught_failure"
      , []
      , {| let _ = print_string "hi:"; raise (Failure "boom\n\"q\"") |} )
    ; "uncaught_div0", [], {| let _ = print_int (Int.div 1 0) |}
    ; ( "uncaught_user_string"
      , []
      , {| exception Custom of string
           let _ = raise (Custom "details") |}
      )
    ; ( "uncaught_user_unit"
      , []
      , {| exception Boom
           let _ = raise Boom |} )
    ; "exit_0", [], {| let _ = print_endline "bye"; exit 0 |}
    ; "exit_3", [], {| let _ = print_endline "err"; exit 3 |}
    ; ( "match_failure"
      , []
      , {| [@@@warning "-non-exhaustive"]
           type t = A | B
           let f x = match x with | A -> 1
           let _ = print_int (f B) |}
      )
    ; ( "argv_echo"
      , [ "alpha"; "beta gamma"; "" ]
      , {| let show xs =
             match xs with
             | Nil -> ()
             | Cons b ->
               match b.* with
               | (x, rest) ->
                 print_string "["; print_string x; print_endline "]";
                 show rest
           let _ = show (argv ()) |}
      )
    ]
  in
  List.iter cases ~f:(fun (label, argv, source) ->
    let tw_out, _tw_err = run_treewalk_source ~argv source in
    let native = compile_and_run_both_sources ~argv source in
    let stdout_matches = String.equal tw_out native.stdout in
    print_s [%message label (stdout_matches : bool) (native : Run_result.t)]);
  [%expect
    {|
    (uncaught_failure (stdout_matches true)
     (native
      ((exit_code 2) (stdout hi:)
       (stderr "Uncaught exception Failure \"boom\\n\\\"q\\\"\"\n"))))
    (uncaught_div0 (stdout_matches true)
     (native
      ((exit_code 2) (stdout "")
       (stderr "Uncaught exception Division_by_zero\n"))))
    (uncaught_user_string (stdout_matches true)
     (native
      ((exit_code 2) (stdout "")
       (stderr "Uncaught exception Custom \"details\"\n"))))
    (uncaught_user_unit (stdout_matches true)
     (native ((exit_code 2) (stdout "") (stderr "Uncaught exception Boom\n"))))
    (exit_0 (stdout_matches true)
     (native ((exit_code 0) (stdout "bye\n") (stderr ""))))
    (exit_3 (stdout_matches true)
     (native ((exit_code 3) (stdout "err\n") (stderr ""))))
    (match_failure (stdout_matches true)
     (native
      ((exit_code 2) (stdout "")
       (stderr "Fatal error: match failure at test.stag:3:21-42\n"))))
    (argv_echo (stdout_matches true)
     (native
      ((exit_code 0) (stdout  "[alpha]\
                             \n[beta gamma]\
                             \n[]\
                             \n") (stderr ""))))
    |}]
;;

let stag_ast_printer =
  {|
let join_list sep f xs =
  match xs with
  | [] -> ""
  | Cons b ->
    match b.* with
    | (x, []) -> f x
    | (x, rest) -> String.append (f x) (String.append sep (join_list sep f rest))

let show_path name_ref p =
  match p with
  | Stag.Path.Name s -> String.append "Name(" (String.append s ")")
  | Stag.Path.Ref r -> String.append "Ref(" (String.append (name_ref r) ")")

let show_bool b =
  match b with
  | true -> "true"
  | false -> "false"

let show_lit l =
  match l with
  | Stag.Lit.Int n -> String.append "Int(" (String.append (Int.to_string n) ")")
  | Stag.Lit.Bool b -> String.append "Bool(" (String.append (show_bool b) ")")
  | Stag.Lit.String s -> String.append "Str(" (String.append s ")")
  | Stag.Lit.Char c -> String.append "Char(" (String.append (Int.to_string (Char.code c)) ")")
  | Stag.Lit.Unit -> "Unit"

let show_type_expr te =
  match te with
  | Stag.Type_expr.Var v -> String.append "TVar(" (String.append v ")")
  | Stag.Type_expr.Con (p, args) ->
    String.append "TCon("
      (String.append (show_path Stag.Type_ref.name p)
         (String.append ",[" (String.append (join_list "," show_type_arg args) "])")))
  | Stag.Type_expr.Arrow ptr ->
    (match ptr.* with
     | (a, b) ->
       String.append "TArrow("
         (String.append (show_type_expr a)
            (String.append "," (String.append (show_type_expr b) ")"))))
  | Stag.Type_expr.Tuple ts ->
    String.append "TTuple([" (String.append (join_list "," show_type_expr ts) "])")
  | Stag.Type_expr.Moded ptr ->
    (match ptr.* with
     | (t, _) -> String.append "TModed(" (String.append (show_type_expr t) ")"))
  | Stag.Type_expr.Mut ptr ->
    String.append "TMut(" (String.append (show_type_expr ptr.*) ")")
  | Stag.Type_expr.Immut ptr ->
    String.append "TImmut(" (String.append (show_type_expr ptr.*) ")")
  | _ -> "TOther"

let show_type_arg a =
  match a with
  | Stag.Type_expr.Arg.Ty t -> show_type_expr t
  | Stag.Type_expr.Arg.Row _ -> "Row"
  | Stag.Type_expr.Arg.Mode _ -> "Mode"

let show_annot a =
  let ty_s =
    match a.`ty with
    | None -> "_"
    | Some t -> show_type_expr t
  in
  let mode_s =
    match a.`mode with
    | None -> "_"
    | Some _ -> "M"
  in
  match (a.`ty, a.`mode) with
  | (None, None) -> ""
  | _ -> String.append ":" (String.append ty_s (String.append "@" mode_s))

let show_binding b =
  match b with
  | (name, a) -> String.append name (show_annot a)

let show_pat p =
  match p with
  | Stag.Pattern.Any -> "_"
  | Stag.Pattern.Var s -> String.append "PVar(" (String.append s ")")
  | Stag.Pattern.Lit l -> String.append "PLit(" (String.append (show_lit l) ")")
  | Stag.Pattern.Tuple ps ->
    String.append "PTuple(" (String.append (join_list "," show_pat ps) ")")
  | Stag.Pattern.Array r ->
    String.append "PArr("
      (String.append (show_bool r.`open_)
         (String.append "," (String.append (join_list "," show_pat r.`items) ")")))
  | Stag.Pattern.Construct (p, ps) ->
    String.append "PCon("
      (String.append (show_path Stag.Constructor_ref.name p)
         (String.append ",[" (String.append (join_list "," show_pat ps) "])")))
  | Stag.Pattern.Record fs ->
    String.append "PRec("
      (String.append
         (join_list "," (fun fp ->
            match fp with
            | (f, p) -> String.append (show_path Stag.Field_ref.name f) (String.append "=" (show_pat p))) fs)
         ")")
  | Stag.Pattern.Deref ptr ->
    String.append "PDeref(" (String.append (show_pat ptr.*) ")")
  | Stag.Pattern.Poly_variant ptr ->
    (match ptr.* with
     | (tag, None) -> String.append "PPV(" (String.append tag ")")
     | (tag, Some sub) ->
       String.append "PPV(" (String.append tag (String.append "," (String.append (show_pat sub) ")"))))
  | Stag.Pattern.Poly_record r ->
    let rest_s =
      match r.`rest with
      | Stag.Pattern.Rest.Closed -> "Closed"
      | Stag.Pattern.Rest.Open -> "Open"
      | Stag.Pattern.Rest.Bind s -> String.append "Bind(" (String.append s ")")
    in
    String.append "PPRec("
      (String.append
         (join_list "," (fun lp ->
            match lp with
            | (l, p) -> String.append l (String.append "=" (show_pat p))) r.`fields)
         (String.append "|" (String.append rest_s ")")))
  | Stag.Pattern.Exception ptr ->
    String.append "PExn(" (String.append (show_pat ptr.*) ")")
  | Stag.Pattern.Or ptr ->
    (match ptr.* with
     | (l, r) ->
       String.append "POr("
         (String.append (show_pat l) (String.append "," (String.append (show_pat r) ")"))))

let show_expr e =
  match e with
  | Stag.Expr.Lit l -> show_lit l
  | Stag.Expr.Var (p, a) ->
    String.append "Var("
      (String.append (show_path Stag.Value_ref.name p)
         (String.append (show_annot a) ")"))
  | Stag.Expr.App ptr ->
    (match ptr.* with
     | (f, x) ->
       String.append "App("
         (String.append (show_expr f) (String.append "," (String.append (show_expr x) ")"))))
  | Stag.Expr.Let ptr ->
    (match ptr.* with
     | (name, _, bs, a, body, in_) ->
       String.append "Let("
         (String.append name
            (String.append "["
               (String.append (join_list "," show_binding bs)
                  (String.append "]"
                     (String.append (show_annot a)
                        (String.append "="
                           (String.append (show_expr body)
                              (String.append ";" (String.append (show_expr in_) ")"))))))))))
  | Stag.Expr.Fun ptr ->
    (match ptr.* with
     | (_, bs, body) ->
       String.append "Fun(["
         (String.append (join_list "," show_binding bs)
            (String.append "]," (String.append (show_expr body) ")"))))
  | Stag.Expr.Splice ptr ->
    let r = ptr.* in
    let subs_s =
      match r.`subs with
      | None -> "None"
      | Some ss ->
        String.append "Some(["
          (String.append
             (join_list "," (fun kv ->
                match kv with
                | (k, v) ->
                  let vs =
                    match v with
                    | None -> "_"
                    | Some e -> show_expr e
                  in
                  String.append k (String.append "=" vs)) ss)
             "])")
    in
    String.append "Splice("
      (String.append (show_expr r.`expr) (String.append "," (String.append subs_s ")")))
  | Stag.Expr.Quote ptr ->
    String.append "Quote(" (String.append (show_expr ptr.*) ")")
  | Stag.Expr.Tuple es ->
    String.append "Tuple(" (String.append (join_list "," show_expr es) ")")
  | Stag.Expr.Construct (c, es) ->
    String.append "Con("
      (String.append (show_path Stag.Constructor_ref.name c)
         (String.append ",[" (String.append (join_list "," show_expr es) "])")))
  | Stag.Expr.Record fs ->
    String.append "Rec("
      (String.append
         (join_list "," (fun fe ->
            match fe with
            | (f, e) -> String.append (show_path Stag.Field_ref.name f) (String.append "=" (show_expr e))) fs)
         ")")
  | Stag.Expr.Field ptr ->
    (match ptr.* with
     | (e, f) ->
       String.append "Field("
         (String.append (show_expr e)
            (String.append "," (String.append (show_path Stag.Field_ref.name f) ")"))))
  | Stag.Expr.Type te ->
    String.append "Type(" (String.append (show_type_expr te) ")")
  | Stag.Expr.Match ptr ->
    (match ptr.* with
     | (scrut, arms) ->
       String.append "Match("
         (String.append (show_expr scrut)
            (String.append ",["
               (String.append
                  (join_list "," (fun arm ->
                     match arm with
                     | (p, b) -> String.append (show_pat p) (String.append "->" (show_expr b))) arms)
                  "])"))))
  | Stag.Expr.Annotated ptr ->
    (match ptr.* with
     | (e, a) ->
       String.append "Annot("
         (String.append (show_expr e) (String.append (show_annot a) ")")))
  | Stag.Expr.Seq ptr ->
    (match ptr.* with
     | (a, b) ->
       String.append "Seq("
         (String.append (show_expr a) (String.append "," (String.append (show_expr b) ")"))))
  | Stag.Expr.Deref ptr -> String.append "Deref(" (String.append (show_expr ptr.*) ")")
  | Stag.Expr.Addr ptr -> String.append "Addr(" (String.append (show_expr ptr.*) ")")
  | Stag.Expr.Store ptr ->
    (match ptr.* with
     | (a, b) ->
       String.append "Store("
         (String.append (show_expr a) (String.append "," (String.append (show_expr b) ")"))))
  | Stag.Expr.Offset steps ->
    String.append "Offset("
      (String.append
         (join_list "," (fun step ->
            match step with
            | Stag.Offset_step.Field f -> show_path Stag.Field_ref.name f
            | Stag.Offset_step.Poly_field l -> String.append "`" l) steps)
         ")")
  | Stag.Expr.At_offset ptr ->
    (match ptr.* with
     | (a, b) ->
       String.append "At_offset("
         (String.append (show_expr a) (String.append "," (String.append (show_expr b) ")"))))
  | _ -> "OtherExpr"
|}
;;

let%expect_test "native parity: runtime quotes, depth-1 splices \
                 (explicit/let/dup/implicit), erase"
  =
  let source =
    stag_ast_printer
    ^ {|
let show_code label c =
  print_string label;
  print_string ": ";
  print_endline (show_expr (Stag.Code.erase c))

let mk_var_sub body = .< fun z -> .~body.{x = z} >.
let mk_expr_sub body = .< .~body.{x = Int.add 1 2} >.
let mk_multi_sub body = .< fun a b -> .~body.{x = a; y = Int.mul b 2} >.
let mk_implicit body = .< fun x -> .~body >.

let _ =
  let base = .< Int.add x 10 >. in
  let pair_base = .< Int.add x y >. in
  show_code "var_sub" (mk_var_sub base);
  show_code "expr_sub" (mk_expr_sub base);
  show_code "multi_sub" (mk_multi_sub pair_base);
  show_code "implicit" (mk_implicit base);
  let spower x n =
    match Int.equal n 0 with
    | true -> .< 1 >.
    | false -> .< Int.mul .~x .~(spower x (Int.sub n 1)) >.
  in
  show_code "spower3" (spower .< 2 >. 3)
|}
  in
  let tw_out, tw_err = run_treewalk_source source in
  let native = compile_and_run_both_sources source in
  let tw_err = Option.is_some tw_err in
  let exact_stdout_match = String.equal tw_out native.stdout in
  print_s
    [%message
      (tw_err : bool) (exact_stdout_match : bool) (native : Run_result.t)];
  [%expect
    {|
    ((tw_err false) (exact_stdout_match true)
     (native
      ((exit_code 0)
       (stdout
         "var_sub: Fun([z],App(App(Var(Ref(add)),Var(Name(z))),Int(10)))\
        \nexpr_sub: Let(x[]=App(App(Var(Ref(add)),Int(1)),Int(2));App(App(Var(Ref(add)),Var(Name(x))),Int(10)))\
        \nmulti_sub: Fun([a,b],Let(y[]=App(App(Var(Ref(mul)),Var(Name(b))),Int(2));App(App(Var(Ref(add)),Var(Name(a))),Var(Name(y)))))\
        \nimplicit: Fun([x],App(App(Var(Ref(add)),Var(Name(x))),Int(10)))\
        \nspower3: App(App(Var(Ref(mul)),Int(2)),App(App(Var(Ref(mul)),Int(2)),App(App(Var(Ref(mul)),Int(2)),Int(1))))\
        \n")
       (stderr ""))))
    |}]
;;

let%expect_test "native parity: offsets in runtime quotes" =
  let source =
    stag_ast_printer
    ^ {|
let show_code label c =
  print_string label;
  print_string ": ";
  print_endline (show_expr (Stag.Code.erase c))

type t = { a : int; b : int }
type u = { n : int; t : t }
type h = { o : offset[t, int] }

let b_offset = (.b)

let persisted =
  .~(let o = Offset.compose (.t) (.b) in
     .< fun (p : ptr[u]) -> p.*.@o <- 5 >.)

let persisted_pair =
  .~(let h = { o = (.a) } in
     let both = ((.b), Box.make (.a)) in
     .< fun (p : ptr[t]) ->
       match both with
       | (b, a) -> Int.add p.*.@(h.o) (Int.add p.*.@b (p.*.@(a.*))) >.)

let _ =
  show_code "literal" .< (.b) >.;
  show_code "poly" .< (.`x.b) >.;
  show_code "read" .< fun (p : ptr[t]) -> p.*.@(.b) >.;
  show_code "store" .< fun (p : ptr[t]) -> p.*.@(.b) <- 1 >.;
  show_code "addr" .< fun (p : ptr[t]) -> &p.*.@(.b) >.;
  show_code "ptr_at" .< fun (p : ptr[t]) -> Ptr.at p (.a) >.;
  show_code "toplevel" .< fun (p : ptr[t]) -> p.*.@b_offset >.;
  let q = Ptr.make { n = 0; t = { a = 1; b = 2 } } in
  persisted q;
  print_int q.*.t.b;
  print_string " ";
  print_int (persisted_pair (Ptr.make { a = 1; b = 2 }));
  print_endline ""
|}
  in
  let tw_out, tw_err = run_treewalk_source source in
  let native = compile_and_run_both_sources source in
  let tw_err = Option.is_some tw_err in
  let exact_stdout_match = String.equal tw_out native.stdout in
  print_s
    [%message
      (tw_err : bool) (exact_stdout_match : bool) (native : Run_result.t)];
  [%expect
    {|
    ((tw_err false) (exact_stdout_match true)
     (native
      ((exit_code 0)
       (stdout
         "literal: Offset(Ref(b))\
        \npoly: Offset(`x,Ref(b))\
        \nread: Fun([p:TCon(Ref(ptr),[TCon(Ref(t),[])])@_],Deref(Addr(At_offset(Deref(Addr(Deref(Var(Name(p))))),Offset(Ref(b))))))\
        \nstore: Fun([p:TCon(Ref(ptr),[TCon(Ref(t),[])])@_],Store(Deref(Addr(At_offset(Deref(Addr(Deref(Var(Name(p))))),Offset(Ref(b))))),Int(1)))\
        \naddr: Fun([p:TCon(Ref(ptr),[TCon(Ref(t),[])])@_],Addr(Deref(Addr(At_offset(Deref(Addr(Deref(Var(Name(p))))),Offset(Ref(b)))))))\
        \nptr_at: Fun([p:TCon(Ref(ptr),[TCon(Ref(t),[])])@_],App(App(Var(Ref(at)),Var(Name(p))),Offset(Ref(a))))\
        \ntoplevel: Fun([p:TCon(Ref(ptr),[TCon(Ref(t),[])])@_],Deref(Addr(At_offset(Deref(Addr(Deref(Var(Name(p))))),Var(Ref(b_offset))))))\
        \n5 4\
        \n")
       (stderr ""))))
    |}]
;;

let%expect_test "native parity: nested quotes, capture-avoiding renaming, \
                 annotated var folding, match patterns, implicit splice"
  =
  let source =
    stag_ast_printer
    ^ {|
exception Custom of int

let show_code label c =
  print_string label;
  print_string ": ";
  print_endline (show_expr (Stag.Code.erase c))

let under_z = .< fun y -> (x, y) >.

let _ =
  (* Capture-avoiding renaming: x_1 taken, outer x captured *)
  show_code "capture_avoid" .< fun x -> .~under_z.{x = x} >.;
  show_code "taken_x1" .< fun x_1 -> .~under_z.{x = (x, x_1)} >.;
  show_code "shadowing" .< fun x -> fun x -> x >.;
  (* Nested quotes (depth >= 2) with implicit splice unrenamed vs renamed *)
  show_code "implicit_kept" .< fun c -> .< fun x -> .~c >. >.;
  show_code
    "implicit_renamed"
    .< fun c -> .< fun x -> (.~c, forget x in .< x >.) >. >.;
  (* Annotated + Var folding vs Annotated non-Var *)
  show_code "annot_var" .< fun x -> (x : int) >.;
  show_code "annot_expr" .< (Int.add 1 2 : int) >.;
  (* Match with Or-pattern, Poly_record Bind, and exception case *)
  show_code "match_complex"
    .< fun v ->
         match v with
         | {`a = (1 | 2); ..rest} -> rest
         | _ -> {`b = 0}
         | exception Custom n -> {`b = n} >.;
  (* Free variable preserved in erase *)
  show_code "free_var" .< Int.add free_x free_y >.
|}
  in
  let tw_out, tw_err = run_treewalk_source source in
  let native = compile_and_run_both_sources source in
  let tw_err = Option.is_some tw_err in
  let exact_stdout_match = String.equal tw_out native.stdout in
  print_s
    [%message
      (tw_err : bool) (exact_stdout_match : bool) (native : Run_result.t)];
  [%expect
    {|
    ((tw_err false) (exact_stdout_match true)
     (native
      ((exit_code 0)
       (stdout
         "capture_avoid: Fun([x],Fun([y],Tuple(Var(Name(x)),Var(Name(y)))))\
        \ntaken_x1: Fun([x_1],Let(x_2[]=Tuple(Var(Name(x)),Var(Name(x_1)));Fun([y],Tuple(Var(Name(x_2)),Var(Name(y))))))\
        \nshadowing: Fun([x],Fun([x],Var(Name(x))))\
        \nimplicit_kept: Fun([c],Quote(Fun([x],Splice(Var(Name(c)),None))))\
        \nimplicit_renamed: Fun([c],Quote(Fun([x_1],Tuple(Splice(Var(Name(c)),Some([x=Var(Name(x_1))])),Quote(Var(Name(x)))))))\
        \nannot_var: Fun([x],Var(Name(x):TCon(Ref(int),[])@_))\
        \nannot_expr: Annot(App(App(Var(Ref(add)),Int(1)),Int(2)):TCon(Ref(int),[])@_)\
        \nmatch_complex: Fun([v],Match(Var(Name(v)),[PPRec(a=POr(PLit(Int(1)),PLit(Int(2)))|Bind(rest))->Var(Name(rest)),_->OtherExpr,PExn(PCon(Ref(Custom),[PVar(n)]))->OtherExpr]))\
        \nfree_var: App(App(Var(Ref(add)),Var(Name(free_x))),Var(Name(free_y)))\
        \n")
       (stderr ""))))
    |}]
;;

let%expect_test "native parity: Type_val, Stag.Type.expr, Decl_ref name/path \
                 (direct & first-class)"
  =
  let source =
    stag_ast_printer
    ^ {|
module M = struct
  type rec_t = { f1 : int; f2 : string }
  type var_t = C1 of int | C2
end

let show_type_ref_path p =
  match p with
  | Stag.Type_ref.Path.Prelude xs ->
    String.append "Prelude([" (String.append (join_list ";" (fun s -> s) xs) "])")
  | Stag.Type_ref.Path.Program xs ->
    String.append "Program([" (String.append (join_list ";" (fun s -> s) xs) "])")

let inspect_type_ref r =
  print_string (Stag.Type_ref.name r);
  print_string " -> ";
  print_endline (show_type_ref_path (Stag.Type_ref.path r))

let _ =
  (* Direct calls *)
  let te_list = Stag.Type.expr (type list[M.rec_t]) in
  print_endline (show_type_expr te_list);
  (match te_list with
   | Stag.Type_expr.Con (Stag.Path.Ref r_list, [Stag.Type_expr.Arg.Ty (Stag.Type_expr.Con (Stag.Path.Ref r_rec, []))]) ->
     inspect_type_ref r_list;
     inspect_type_ref r_rec
   | _ -> print_endline "unexpected");
  (* First-class intrinsic values *)
  let f_type_expr = Stag.Type.expr in
  let f_erase = Stag.Code.erase in
  let f_tref_name = Stag.Type_ref.name in
  let f_tref_path = Stag.Type_ref.path in
  let f_cref_name = Stag.Constructor_ref.name in
  let f_fref_name = Stag.Field_ref.name in
  let f_vref_name = Stag.Value_ref.name in
  (match f_type_expr (type M.var_t) with
   | Stag.Type_expr.Con (Stag.Path.Ref r, []) ->
     print_string "fc_type_ref: ";
     print_string (f_tref_name r);
     print_string " ";
     print_endline (show_type_ref_path (f_tref_path r))
   | _ -> print_endline "unexpected");
  (match f_erase .< M.C1 7 >. with
   | Stag.Expr.Construct (Stag.Path.Ref c, _) ->
     print_string "fc_ctor_ref: ";
     print_endline (f_cref_name c)
   | _ -> print_endline "unexpected");
  (match f_erase .< { M.f1 = 1; f2 = "a" } >. with
   | Stag.Expr.Record (Cons b) ->
     (match b.* with
      | ((Stag.Path.Ref f, _), _) ->
        print_string "fc_field_ref: ";
        print_endline (f_fref_name f)
      | _ -> print_endline "unexpected")
   | _ -> print_endline "unexpected");
  (match f_erase .< Int.add >. with
   | Stag.Expr.Var (Stag.Path.Ref v, _) ->
     print_string "fc_val_ref: ";
     print_endline (f_vref_name v)
   | _ -> print_endline "unexpected")
|}
  in
  let tw_out, tw_err = run_treewalk_source source in
  let native = compile_and_run_both_sources source in
  let tw_err = Option.is_some tw_err in
  let exact_stdout_match = String.equal tw_out native.stdout in
  print_s
    [%message
      (tw_err : bool) (exact_stdout_match : bool) (native : Run_result.t)];
  [%expect
    {|
    ((tw_err false) (exact_stdout_match true)
     (native
      ((exit_code 0)
       (stdout
         "TCon(Ref(list),[TCon(Ref(rec_t),[])])\
        \nlist -> Prelude([list])\
        \nrec_t -> Program([M;rec_t])\
        \nfc_type_ref: var_t Program([M;var_t])\
        \nfc_ctor_ref: C1\
        \nfc_field_ref: f1\
        \nfc_val_ref: add\
        \n")
       (stderr ""))))
    |}]
;;

let%expect_test "native fatal runtime errors: Type.decl, erase outer local, \
                 erase external"
  =
  let cases =
    [ ( "type_decl_direct"
      , {| let _ =
             match Stag.Type.expr (type int) with
             | Stag.Type_expr.Con (Stag.Path.Ref r, []) ->
               let _ = Stag.Type.decl r in ()
             | _ -> () |}
      )
    ; ( "type_decl_first_class"
      , {| let _ =
             let f = Stag.Type.decl in
             match Stag.Type.expr (type int) with
             | Stag.Type_expr.Con (Stag.Path.Ref r, []) ->
               let _ = f r in ()
             | _ -> () |}
      )
    ; ( "erase_outer_local"
      , {| let _ =
             let k = 42 in
             let _ = Stag.Code.erase .< Int.add k 1 >. in () |}
      )
    ; ( "erase_outer_local_first_class"
      , {| let _ =
             let f = Stag.Code.erase in
             let k = 42 in
             let _ = f .< Int.add k 1 >. in () |}
      )
    ]
  in
  List.iter cases ~f:(fun (label, source) ->
    let _tw_out, tw_err = run_treewalk_source source in
    let native = compile_and_run_both_sources source in
    let tw_failed = Option.is_some tw_err in
    print_s [%message label (tw_failed : bool) (native : Run_result.t)]);
  (* Also test erasing a Typed.Expr.External node (direct & first-class) by
     rewriting a placeholder Var inside .< ext_placeholder >. into External. *)
  let rec rewrite_placeholder_to_external (e : Typed.Expr.t) : Typed.Expr.t =
    match e.desc with
    | Var (Free "ext_placeholder", _) ->
      { e with
        desc =
          External
            { symbol = "abs"
            ; kind =
                C
                  { signature = { args = [ Int ]; result = Int }
                  ; at_compile_time =
                      Stag_ir.Compile_time_c_calls.Policy.Allowed
                  }
            }
      }
    | _ ->
      Typed.Expr.map_children e ~f:(fun _ child ->
        rewrite_placeholder_to_external child)
  in
  let run_rewritten_expect ~rewrite source =
    let program =
      match Parser.program ~file:"test.stag" source with
      | Ok p -> p
      | Error err -> raise_s [%message "Parse error" (err : Parser.Error.t)]
    in
    let tw_out = Buffer.create 128 in
    let tw_driver =
      Driver.check
        ~interpreter:Treewalk.interpreter
        ~output:(Buffer.add_string tw_out)
        program
      |> Result.ok
      |> Option.value_exn
    in
    Buffer.clear tw_out;
    Or_error.ok_exn (Driver.eval tw_driver);
    let tw_tests = (Driver.checked tw_driver).program.expect_tests in
    let tw_err =
      List.fold_until
        tw_tests
        ~init:()
        ~finish:(fun () -> None)
        ~f:(fun () t ->
          let t = { t with body = rewrite t.body } in
          match
            Interpreter.run_expect_test
              (Driver.interpreter tw_driver)
              t
              ~on_expect:(fun _ -> ())
          with
          | Ok () -> Continue ()
          | Error e -> Stop (Some e))
    in
    let rt_driver =
      Driver.check ~interpreter:Runtime_eval.interpreter program
      |> Result.ok
      |> Option.value_exn
    in
    let rt = Runtime_eval.of_interpreter (Driver.interpreter rt_driver) in
    let prog =
      Exn.protect
        ~finally:(fun () -> Runtime_eval.destroy rt)
        ~f:(fun () ->
          let checked = Driver.checked rt_driver in
          let toplevels = Driver.eval_order rt_driver in
          let extra_exprs =
            List.mapi checked.program.expect_tests ~f:(fun i t ->
              sprintf "expect_%d" i, rewrite t.body)
          in
          let prog =
            Core_ir.Lower.of_lower
              (Runtime_eval.lower rt)
              ~state:(Runtime_eval.runtime_state rt)
              ~toplevels
              ~extra_exprs
              ()
            |> Or_error.ok_exn
          in
          Or_error.ok_exn (Core_ir.Verify.check_program prog);
          prog)
    in
    let native = compile_and_run_both_programs prog in
    Buffer.contents tw_out, tw_err, native
  in
  let ext_cases =
    [ ( "erase_external"
      , {| let%expect_test "erase_ext" =
             let _ = Stag.Code.erase .< ext_placeholder >. in () |}
      )
    ; ( "erase_external_first_class"
      , {| let%expect_test "erase_ext_fc" =
             let f = Stag.Code.erase in
             let _ = f .< ext_placeholder >. in () |}
      )
    ]
  in
  List.iter ext_cases ~f:(fun (label, source) ->
    let _tw_out, tw_err, native =
      run_rewritten_expect ~rewrite:rewrite_placeholder_to_external source
    in
    let tw_failed = Option.is_some tw_err in
    print_s [%message label (tw_failed : bool) (native : Run_result.t)]);
  [%expect
    {|
    (type_decl_direct (tw_failed true)
     (native
      ((exit_code 2) (stdout "")
       (stderr
        "Fatal error: test.stag:4:23-39: Stag.Type.decl is only available at compile time\n"))))
    (type_decl_first_class (tw_failed true)
     (native
      ((exit_code 2) (stdout "")
       (stderr
        "Fatal error: test.stag:2:21-35: Stag.Type.decl is only available at compile time\n"))))
    (erase_outer_local (tw_failed true)
     (native
      ((exit_code 2) (stdout "")
       (stderr
        "Fatal error: test.stag:3:21-54: Stag.Code.erase: the code embeds k, a local from outside it, which nothing names where the code is spliced\n"))))
    (erase_outer_local_first_class (tw_failed true)
     (native
      ((exit_code 2) (stdout "")
       (stderr
        "Fatal error: test.stag:2:21-36: Stag.Code.erase: the code embeds k, a local from outside it, which nothing names where the code is spliced\n"))))
    (erase_external (tw_failed true)
     (native
      ((exit_code 2) (stdout "")
       (stderr
        "Fatal error: test.stag:2:21-58: Stag.Code.erase: (\"An external is not code\" (symbol abs))\n"))))
    (erase_external_first_class (tw_failed true)
     (native
      ((exit_code 2) (stdout "")
       (stderr
        "Fatal error: test.stag:2:21-36: Stag.Code.erase: (\"An external is not code\" (symbol abs))\n"))))
    |}]
;;

let%expect_test "native parity: compile-time persistent globals with pointers, \
                 closures, handles, arrays, ptrs, exns"
  =
  let source =
    stag_ast_printer
    ^ {|
type niche_v = NA | NB | NC of string
type rec_p = { tag : string; nums : list[int] }
exception Pers_exn of string * int

let top_mul a b = Int.mul a b

let persisted_test =
  .~(
    let s = "hello-persistent" in
    let xs = ["alpha"; "beta"; "gamma"] in
    let r = { tag = "rec"; nums = [10; 20; 30] } in
    let v_a = NA in
    let v_b = NB in
    let v_c = NC "payload" in
    let bx = Box.make ("boxed", 99) in
    let f0 = top_mul in
    let k = 7 in
    let prefix = "cap:" in
    let f_cap x = String.append prefix (Int.to_string (Int.add x k)) in
    let f_part = top_mul 6 in
    let f_prim_part = String.append "pre-" in
    let tv = type list[string] in
    let code_v = .< Int.add x 5 >. in
    let code_list : list[<int>{x : int}] = [.< Int.add x 1 >.; .< Int.mul x 2 >.] in
    let mk_from_code y = .< Int.add .~code_v.{x = .~y} 100 >. in
    let exn_v = Pers_exn ("boom", 123) in
    .<
      print_endline s;
      print_endline (join_list "," (fun z -> z) xs);
      print_string r.tag;
      print_string ":";
      print_endline (join_list "+" Int.to_string r.nums);
      let show_nv v =
        match v with
        | NA -> "NA"
        | NB -> "NB"
        | NC s -> String.append "NC:" s
      in
      print_endline (show_nv v_a);
      print_endline (show_nv v_b);
      print_endline (show_nv v_c);
      (match bx.* with
       | (bs, bn) ->
         print_string bs; print_string ":"; print_int bn; print_endline "");
      print_int (f0 3 4); print_endline "";
      print_endline (f_cap 5);
      print_int (f_part 7); print_endline "";
      print_endline (f_prim_part "suf");
      print_endline (show_type_expr (Stag.Type.expr tv));
      print_endline (show_expr (Stag.Code.erase .< fun z -> .~code_v.{x = z} >.));
      print_endline
        (join_list " | " (fun c -> show_expr (Stag.Code.erase c)) code_list);
      print_endline (show_expr (Stag.Code.erase (mk_from_code .< 9 >.)));
      (match raise exn_v with
       | () -> ()
       | exception Pers_exn (m, n) ->
         print_string m; print_string ":"; print_int n; print_endline "")
    >.)
|}
  in
  let tw_out, tw_err = run_treewalk_source source in
  let native = compile_and_run_both_sources source in
  let tw_err = Option.is_some tw_err in
  let exact_stdout_match = String.equal tw_out native.stdout in
  print_s
    [%message
      (tw_err : bool) (exact_stdout_match : bool) (native : Run_result.t)];
  [%expect
    {|
    ((tw_err false) (exact_stdout_match true)
     (native
      ((exit_code 0)
       (stdout
         "hello-persistent\
        \nalpha,beta,gamma\
        \nrec:10+20+30\
        \nNA\
        \nNB\
        \nNC:payload\
        \nboxed:99\
        \n12\
        \ncap:12\
        \n42\
        \npre-suf\
        \nTCon(Ref(list),[TCon(Ref(string),[])])\
        \nFun([z],App(App(Var(Ref(add)),Var(Name(z))),Int(5)))\
        \nApp(App(Var(Ref(add)),Var(Name(x))),Int(1)) | App(App(Var(Ref(mul)),Var(Name(x))),Int(2))\
        \nApp(App(Var(Ref(add)),Let(x[]=Int(9);App(App(Var(Ref(add)),Var(Name(x))),Int(5)))),Int(100))\
        \nboom:123\
        \n")
       (stderr ""))))
    |}]
;;

let%expect_test "native parity: persistent interior boxes at their block's \
                 address"
  =
  let source =
    {|
type w = { s : string; t : string; f : int -> int }

let persisted =
  .~(
    let k = 3 in
    let bx = Box.make { s = "x"; t = "y"; f = fun i -> Int.add i k } in
    let s = &bx.*.s in
    let t = &bx.*.t in
    .<
      print_string s.*;
      print_string t.*;
      print_string bx.*.s;
      print_string bx.*.t;
      print_int (bx.*.f 1);
      print_endline ""
    >.)
|}
  in
  let tw_out, tw_err = run_treewalk_source source in
  let native = compile_and_run_both_sources source in
  let tw_err = Option.is_some tw_err in
  let exact_stdout_match = String.equal tw_out native.stdout in
  print_s
    [%message
      (tw_err : bool) (exact_stdout_match : bool) (native : Run_result.t)];
  [%expect
    {|
    ((tw_err false) (exact_stdout_match true)
     (native ((exit_code 0) (stdout "xyxy4\n") (stderr ""))))
    |}]
;;

let%expect_test "native parity: objects kept alive only by interior pointers \
                 across collections"
  =
  let source =
    {|
external gc_set_config : C.size_t -> C.size_t -> unit = "stag_gc_set_config"
external gc_collect : unit -> unit = "stag_gc_collect"

type r = { a : int; b : int; s : string; t : string }

let make n =
  Ptr.make
    { a = n; b = Int.mul n 10; s = Int.to_string n; t = String.concat "" ["t"; Int.to_string n] }

let churn n =
  match Int.le n 0 with
  | true -> ()
  | false ->
    let _ = make n in
    let _ = [| n; n; n |] in
    churn (Int.sub n 1)

let fill bs ts es n =
  match Int.le n 0 with
  | true -> ()
  | false ->
    let p = make n in
    let arr = [| n; Int.add n 1 |] in
    Array.push bs (&p.*.b);
    Array.push ts (&p.*.t);
    Array.push es (&arr.[1]);
    fill bs ts es (Int.sub n 1)

let sum bs ts es i acc =
  match Int.lt i (Array.length bs) with
  | false -> acc
  | true ->
    let b = bs.[i] in
    b.* <- Int.add b.* 1;
    gc_collect ();
    sum bs ts es (Int.add i 1)
      (String.concat "" [acc; " "; Int.to_string b.*; ts.[i].*; Int.to_string es.[i].*])

let _ =
  gc_set_config 0 0;
  let bs = [| &(make 0).*.b |] in
  let ts = [| &(make 0).*.t |] in
  let es = [| &[| 0; 0 |].[0] |] in
  fill bs ts es 5;
  churn 200;
  gc_collect ();
  churn 200;
  gc_collect ();
  print_endline (sum bs ts es 0 "")
|}
  in
  let native = compile_and_run_both_sources source in
  print_s [%message (native : Run_result.t)];
  [%expect
    {|
    (native
     ((exit_code 0) (stdout " 1t00 51t56 41t45 31t34 21t23 11t12\n") (stderr "")))
    |}]
;;

let%expect_test "aggressive GC stress (stag_gc_set_config 0 0) over runtime \
                 quotes, deep spower splicing, and erase"
  =
  let source =
    {|
external gc_set_config : C.size_t -> C.size_t -> unit = "stag_gc_set_config"
external gc_collect : unit -> unit = "stag_gc_collect"
external live_ast_count : unit -> C.uint64 = "stag_quote_live_ast_count"

let spower x n =
  match Int.equal n 0 with
  | true -> .< 1 >.
  | false -> .< Int.mul .~x .~(spower x (Int.sub n 1)) >.

let count_expr_nodes e =
  match e with
  | Stag.Expr.App ptr ->
    (match ptr.* with
     | (f, x) -> Int.add 1 (Int.add (count_expr_nodes f) (count_expr_nodes x)))
  | Stag.Expr.Let ptr ->
    (match ptr.* with
     | (_, _, _, _, body, in_) -> Int.add 1 (Int.add (count_expr_nodes body) (count_expr_nodes in_)))
  | Stag.Expr.Fun ptr ->
    (match ptr.* with
     | (_, _, body) -> Int.add 1 (count_expr_nodes body))
  | _ -> 1

let stress rounds acc =
  match Int.le rounds 0 with
  | true -> acc
  | false ->
    let c = spower .< x >. 16 in
    let wrapped = .< fun x -> .~c.{x = x} >. in
    let e = Stag.Code.erase wrapped in
    let n = count_expr_nodes e in
    stress (Int.sub rounds 1) (Int.add acc n)

let _ =
  gc_set_config 0 0;
  let total = stress 10 0 in
  gc_collect ();
  let live = live_ast_count () in
  print_string "total_nodes=";
  print_int total;
  print_string " live_asts=";
  print_int live;
  print_endline ""
|}
  in
  let native = compile_and_run_both_sources source in
  print_s [%message (native : Run_result.t)];
  [%expect
    {| (native ((exit_code 0) (stdout "total_nodes=660 live_asts=0\n") (stderr ""))) |}]
;;

(* Helper: evaluates all toplevel bindings in Runtime_eval, promotes every [p_*]
   toplevel binding to a distinct [Persistent (Local ident)] global via
   [Runtime_eval.Lower.add_persistent], rewrites references to [p_*] inside
   expect_test bodies to [Persistent (Local ident)], and lowers + compiles
   natively. This exercises [Persistent_lift] across all runtime value kinds
   (mutable ptrs, let-mut cells, arrays, cyclic ptrs, intrinsic/external
   partials, Decl_refs) and compares exact stdout against Treewalk. *)
(* Evaluates [source], persists its [p_*] toplevels, and calls [f] with the
   expressions of its expect tests, which refer to the persisted ones. *)
let with_persisted ?(eval_non_p_toplevels = false) source ~f =
  let program =
    match Parser.program ~file:"test.stag" source with
    | Ok p -> p
    | Error err -> raise_s [%message "Parse error" (err : Parser.Error.t)]
  in
  let rt_driver =
    match Driver.check ~interpreter:Runtime_eval.interpreter program with
    | Ok d -> d
    | Error failed ->
      raise_s
        [%message
          "Typecheck error"
            (failed.errors : Stag_typecheck.Typecheck_error.t list)]
  in
  Or_error.ok_exn (Driver.eval rt_driver);
  let rt = Runtime_eval.of_interpreter (Driver.interpreter rt_driver) in
  Exn.protect
    ~finally:(fun () -> Runtime_eval.destroy rt)
    ~f:(fun () ->
      let checked = Driver.checked rt_driver in
      let lower = Runtime_eval.lower rt in
      let all_toplevels = Driver.eval_order rt_driver in
      let is_persisted (ident : Typed.Toplevel_ident.t) =
        match Typed.Toplevel_ident.name ident with
        | { module_ = { root = Program; segments = [] }; name } ->
          String.is_prefix name ~prefix:"p_"
        | _ -> false
      in
      let p_idents, non_p_idents =
        List.partition_tf all_toplevels ~f:is_persisted
      in
      (* Allocate a fresh Ident stamp per [p_*] binding so [Lower.global_memo]
         never reuses the already-specialized non-persistent toplevel global. *)
      let stamps = Stag_common.Stamp_counter.create ~first:1_000_000 () in
      let persist_map =
        List.fold
          p_idents
          ~init:Typed.Toplevel_ident.Map.empty
          ~f:(fun acc ident ->
            let toplevel = Typed.Toplevel_ident.to_ident ident in
            let fresh =
              Typed.Ident.refresh
                stamps
                toplevel
                ~info:(ok_exn (Typed.Ident.info toplevel))
            in
            Map.set acc ~key:ident ~data:fresh)
      in
      let rooted_vals =
        List.map p_idents ~f:(fun ident ->
          let fresh = Map.find_exn persist_map ident in
          let v =
            Or_error.ok_exn
              (Runtime_eval.find
                 rt
                 ~ident:(Typed.Toplevel_ident.to_ident ident))
          in
          let snap = Runtime_eval.Value.snapshot v in
          Runtime_eval.Lower.add_persistent
            lower
            ~ident:fresh
            ~entry:
              (Value
                 { snap
                 ; capture_ty = snap.ty
                 ; capture_modes = Stag_eval.Captures.Modes.compile_time
                 });
          v)
      in
      let rec rewrite_expr (e : Typed.Expr.t) : Typed.Expr.t =
        let e =
          match e.desc with
          | Var (Bound (Toplevel ident), views)
          | Var (Persistent (Toplevel ident), views)
          | Var (By_symbol ident, views) ->
            (match Map.find persist_map ident with
             | Some fresh ->
               { e with desc = Var (Persistent (Local fresh), views) }
             | None -> e)
          | _ -> e
        in
        Typed.Expr.map_children e ~f:(fun _ child -> rewrite_expr child)
      in
      let extra_exprs =
        List.mapi checked.program.expect_tests ~f:(fun i t ->
          sprintf "expect_%d" i, rewrite_expr t.body)
      in
      let toplevels = if eval_non_p_toplevels then non_p_idents else [] in
      let result = f ~rt ~lower ~toplevels ~extra_exprs in
      (* Keep rooted values alive until lowering completes. *)
      ignore (Sys.opaque_identity rooted_vals : Runtime_eval.Value.t list);
      result)
;;

let run_persisted_differential
  ?(run_treewalk = true)
  ?(eval_non_p_toplevels = false)
  source
  =
  let tw_out, tw_err =
    if run_treewalk then run_treewalk_source source else "", None
  in
  let prog =
    with_persisted
      ~eval_non_p_toplevels
      source
      ~f:(fun ~rt ~lower ~toplevels ~extra_exprs ->
        let prog =
          Core_ir.Lower.of_lower
            lower
            ~state:(Runtime_eval.runtime_state rt)
            ~toplevels
            ~extra_exprs
            ()
          |> Or_error.ok_exn
        in
        (* Sanity-check: every persisted [p_*] binding must have been lowered
           via [Persistent_lift] ([init_persistent_p_*]), never
           [init_global_p_*]. *)
        Map.iter prog.functions ~f:(fun fn ->
          if String.is_prefix fn.name ~prefix:"init_global_p_"
          then
            raise_s
              [%message
                "Expected persistent global, got non-persistent init_global"
                  (fn.name : string)]);
        Or_error.ok_exn (Core_ir.Verify.check_program prog);
        prog)
  in
  let native = compile_and_run_both_programs prog in
  tw_out, tw_err, native
;;

let%expect_test "native parity: Explicit splice with duplicate keys \
                 (first-key-wins + Let wrapping)"
  =
  let source =
    stag_ast_printer
    ^ {|
let show_code label c =
  print_string label;
  print_string ": ";
  print_endline (show_expr (Stag.Code.erase c))

let%expect_test "dup_keys" =
  let base = .< Int.add x 10 >. in
  let c_var = .< fun a b -> .~base.{x = a; dup_x = b} >. in
  let c_expr = .< fun a b -> .~base.{x = Int.add a 1; dup_x = Int.mul b 2} >. in
  show_code "dup_var" c_var;
  show_code "dup_expr" c_expr
|}
  in
  let rec rename_dup_x (e : Typed.Expr.t) : Typed.Expr.t =
    let e =
      match e.desc with
      | Splice { code; subs = Explicit entries } ->
        let entries =
          List.map entries ~f:(fun (k, v) ->
            (if String.equal k "dup_x" then "x" else k), v)
        in
        { e with desc = Splice { code; subs = Explicit entries } }
      | _ -> e
    in
    Typed.Expr.map_children e ~f:(fun _ child -> rename_dup_x child)
  in
  let program =
    Parser.program ~file:"test.stag" source |> Result.ok |> Option.value_exn
  in
  let tw_out = Buffer.create 128 in
  let tw_driver =
    Driver.check
      ~interpreter:Treewalk.interpreter
      ~output:(Buffer.add_string tw_out)
      program
    |> Result.ok
    |> Option.value_exn
  in
  Buffer.clear tw_out;
  Or_error.ok_exn (Driver.eval tw_driver);
  let tw_tests = (Driver.checked tw_driver).program.expect_tests in
  List.iter tw_tests ~f:(fun t ->
    Or_error.ok_exn
      (Interpreter.run_expect_test
         (Driver.interpreter tw_driver)
         { t with body = rename_dup_x t.body }
         ~on_expect:(fun _ -> ())));
  let tw_stdout = Buffer.contents tw_out in
  let rt_driver =
    Driver.check ~interpreter:Runtime_eval.interpreter program
    |> Result.ok
    |> Option.value_exn
  in
  let rt = Runtime_eval.of_interpreter (Driver.interpreter rt_driver) in
  let prog =
    Exn.protect
      ~finally:(fun () -> Runtime_eval.destroy rt)
      ~f:(fun () ->
        let checked = Driver.checked rt_driver in
        let toplevels = Driver.eval_order rt_driver in
        let extra_exprs =
          List.mapi checked.program.expect_tests ~f:(fun i t ->
            sprintf "expect_%d" i, rename_dup_x t.body)
        in
        let prog =
          Core_ir.Lower.of_lower
            (Runtime_eval.lower rt)
            ~state:(Runtime_eval.runtime_state rt)
            ~toplevels
            ~extra_exprs
            ()
          |> Or_error.ok_exn
        in
        Or_error.ok_exn (Core_ir.Verify.check_program prog);
        prog)
  in
  let native = compile_and_run_both_programs prog in
  let exact_stdout_match = String.equal tw_stdout native.stdout in
  print_s [%message (exact_stdout_match : bool) (native : Run_result.t)];
  [%expect
    {|
    ((exact_stdout_match true)
     (native
      ((exit_code 0)
       (stdout
         "dup_var: Fun([a,b],App(App(Var(Ref(add)),Var(Name(a))),Int(10)))\
        \ndup_expr: Fun([a,b],Let(x[]=App(App(Var(Ref(add)),Var(Name(a))),Int(1));Let(x_1[]=App(App(Var(Ref(mul)),Var(Name(b))),Int(2));App(App(Var(Ref(add)),Var(Name(x))),Int(10)))))\
        \n")
       (stderr ""))))
    |}]
;;

let%expect_test "native parity: cross-global shared dynamic & mutable \
                 persistent aliasing (ptr, let-mut cell, array, Code)"
  =
  (* 1. Mutable ptr, let-mut cell, and array aliased across distinct persistent
        globals (directly exercises Bug #1 cross-global dyn_nodes sharing!). *)
  let source =
    {|
let mut ptr_pair =
  let cell = Ptr.make 10 in
  ((fun (_ : unit) -> cell.* <- Int.add cell.* 1), (fun (_ : unit) -> cell.*))

let p_inc_p = match ptr_pair with (f, _) -> f
let p_get_p = match ptr_pair with (_, g) -> g

let mut mut_pair =
  let mut n = 100 in
  ((fun (k : int) -> n <- Int.add n k), (fun (_ : unit) -> n))

let p_add_n = match mut_pair with (f, _) -> f
let p_get_n = match mut_pair with (_, g) -> g

let mut arr_triple =
  let a = [| 1; 2; 3 |] in
  (a, a, (fun (x : int) -> Array.push a x))

let p_arr1 = match arr_triple with (a, _, _) -> a
let p_arr2 = match arr_triple with (_, b, _) -> b
let p_push_arr = match arr_triple with (_, _, f) -> f

let%expect_test "cross_global_mutable_aliasing" =
  p_inc_p ();
  p_inc_p ();
  p_inc_p ();
  print_string "ptr=";
  print_int (p_get_p ());
  print_string " mut=";
  p_add_n 5;
  p_add_n 7;
  print_int (p_get_n ());
  print_string " arr=";
  p_arr1.[1] <- 99;
  print_int p_arr2.[1];
  p_push_arr 44;
  print_string " len=";
  print_int (Array.length p_arr2);
  print_string " last=";
  print_int p_arr2.[3];
  print_endline ""
|}
  in
  let tw_out, tw_err, native = run_persisted_differential source in
  let tw_err = Option.is_some tw_err in
  let exact_stdout_match = String.equal tw_out native.stdout in
  print_s
    [%message
      (tw_err : bool) (exact_stdout_match : bool) (native : Run_result.t)];
  [%expect
    {|
    ((tw_err false) (exact_stdout_match true)
     (native
      ((exit_code 0) (stdout "ptr=13 mut=112 arr=99 len=4 last=44\n")
       (stderr ""))))
    |}];
  (* 2. Surface-language cross-global shared dynamic Code handle across distinct
     persistent Box bindings (box1 and box2 share a single deserialized
     [shared_code] = 5 AST nodes, while [wrap1]/[wrap2] are generalized Poly_fns
     each embedding [shared_code] -> 15 total rather than 20). *)
  let code_share_source =
    stag_ast_printer
    ^ {|
external gc_collect : unit -> unit = "stag_gc_collect"
external live_ast_count : unit -> C.uint64 = "stag_quote_live_ast_count"

let _ =
  .~(
    let shared_code = .< Int.add x 5 >. in
    let wrap1 (y : <int>{}) = .< Int.add .~shared_code.{x = .~y} 1 >. in
    let wrap2 (y : <int>{}) = .< Int.mul .~shared_code.{x = .~y} 2 >. in
    let box1 : box[<int>{x : int}] = Box.make shared_code in
    let box2 = box1 in
    .<
      let run (_ : unit) =
        print_endline (show_expr (Stag.Code.erase (wrap1 .< 3 >.)));
        print_endline (show_expr (Stag.Code.erase (wrap2 .< 4 >.)));
        print_endline (show_expr (Stag.Code.erase box1.*));
        print_endline (show_expr (Stag.Code.erase box2.*))
      in
      run ();
      gc_collect ();
      print_string "live_asts=";
      print_int (live_ast_count ());
      print_endline ""
    >.)
|}
  in
  let native_code = compile_and_run_both_sources code_share_source in
  print_s [%message (native_code : Run_result.t)];
  [%expect
    {|
    (native_code
     ((exit_code 0)
      (stdout
        "App(App(Var(Ref(add)),Let(x[]=Int(3);App(App(Var(Ref(add)),Var(Name(x))),Int(5)))),Int(1))\
       \nApp(App(Var(Ref(mul)),Let(x[]=Int(4);App(App(Var(Ref(add)),Var(Name(x))),Int(5)))),Int(2))\
       \nApp(App(Var(Ref(add)),Var(Name(x))),Int(5))\
       \nApp(App(Var(Ref(add)),Var(Name(x))),Int(5))\
       \nlive_asts=15\
       \n")
      (stderr "")))
    |}]
;;

let%expect_test "native parity: persistent ptr & array edge cases (empty, \
                 unit, cap>len, ptr/string elems, cyclic ptr)"
  =
  let source =
    {|
type cycle_node = { value : int; next : ptr[option[cycle_node]] }

let p_empty_a : array[int] = Array.empty ()
let p_unit_a = [| (); (); () |]

let p_cap_a =
  let a = [| 10; 20 |] in
  Array.push a 30;
  Array.push a 40;
  Array.push a 50;
  let _ = Array.pop a in
  let _ = Array.pop a in
  a

let p_str_a = [| "one"; "two"; "three" |]
let mut ptr_a_box = [| Ptr.make "pa"; Ptr.make "pb" |]
let p_ptr_a = ptr_a_box
let p_shared_elem = ptr_a_box.[0]

let p_cyc_node =
  let cp = Ptr.make None in
  let node = { value = 77; next = cp } in
  cp.* <- Some node;
  node

let%expect_test "ptr_array_edge_cases" =
  print_string "empty_len=";
  print_int (Array.length p_empty_a);
  Array.push p_empty_a 55;
  print_string " after_push=";
  print_int p_empty_a.[0];
  print_string " unit_len=";
  print_int (Array.length p_unit_a);
  Array.push p_unit_a ();
  print_string "->";
  print_int (Array.length p_unit_a);
  print_string " cap_len=";
  print_int (Array.length p_cap_a);
  print_string " cap_elems=";
  print_int p_cap_a.[0];
  print_string ",";
  print_int p_cap_a.[1];
  print_string ",";
  print_int p_cap_a.[2];
  print_string " strs=";
  print_string p_str_a.[0];
  print_string ",";
  print_string p_str_a.[2];
  p_shared_elem.* <- "mutated";
  print_string " ptr_a0=";
  print_string p_ptr_a.[0].*;
  print_string " ptr_a1=";
  print_string p_ptr_a.[1].*;
  (match p_cyc_node.next.* with
   | Some n1 ->
     (match n1.next.* with
      | Some n2 ->
        print_string " cyc=";
        print_int n2.value
      | None -> print_string " cyc=none2")
   | None -> print_string " cyc=none1");
  print_endline ""
|}
  in
  let tw_out, tw_err, native = run_persisted_differential source in
  let tw_err = Option.is_some tw_err in
  let exact_stdout_match = String.equal tw_out native.stdout in
  print_s
    [%message
      (tw_err : bool) (exact_stdout_match : bool) (native : Run_result.t)];
  [%expect
    {|
    ((tw_err false) (exact_stdout_match true)
     (native
      ((exit_code 0)
       (stdout
        "empty_len=0 after_push=55 unit_len=3->4 cap_len=3 cap_elems=10,20,30 strs=one,three ptr_a0=mutated ptr_a1=pb cyc=77\n")
       (stderr ""))))
    |}]
;;

let%expect_test "native parity: persistent Intrinsic_val / Intrinsic_partial \
                 and External_val / External partial"
  =
  let source =
    {|
external c_abs : C.int -> C.int = "abs"
external c_strcmp : string -> string -> C.int = "strcmp"

let p_arr = [| 10; 20; 30 |]
let p_i_len : array[int] -> int = Array.length
let p_i_get = Array.get p_arr
let p_i_set1 = Array.set p_arr
let p_i_set2 = Array.set p_arr 1
let p_i_make : int -> array[int] = Array.make 3
let p_i_push = Array.push p_arr
let p_ext_abs = c_abs
let p_ext_cmp_hi = c_strcmp "hi"

let show_bool b = match b with | true -> "true" | false -> "false"

let%expect_test "intrinsic_and_external_persistent" =
  p_i_set1 0 11;
  p_i_set2 22;
  p_i_push 44;
  let made = p_i_make 9 in
  print_string "len=";
  print_int (p_i_len p_arr);
  print_string " g0=";
  print_int (p_i_get 0);
  print_string " g1=";
  print_int (p_i_get 1);
  print_string " g3=";
  print_int (p_i_get 3);
  print_string " made=";
  print_int (Array.length made);
  print_string ":";
  print_int made.[2];
  print_string " abs=";
  print_int (p_ext_abs (Int.neg 42));
  print_string " cmp_eq=";
  print_string (show_bool (Int.equal (p_ext_cmp_hi "hi") 0));
  print_string " cmp_lt=";
  print_string (show_bool (Int.lt (p_ext_cmp_hi "zz") 0));
  print_endline ""
|}
  in
  let tw_out, tw_err, native = run_persisted_differential source in
  let tw_err = Option.is_some tw_err in
  let exact_stdout_match = String.equal tw_out native.stdout in
  print_s
    [%message
      (tw_err : bool) (exact_stdout_match : bool) (native : Run_result.t)];
  [%expect
    {|
    ((tw_err false) (exact_stdout_match true)
     (native
      ((exit_code 0)
       (stdout
        "len=4 g0=11 g1=22 g3=44 made=3:9 abs=42 cmp_eq=true cmp_lt=true\n")
       (stderr ""))))
    |}]
;;

let%expect_test "native parity: persistent Poly_variant, Poly_record, \
                 Decl_ref, and widening a generalized variant"
  =
  (* 1. Surface-language splice testing persistent Poly_variant, Poly_record,
        and widening a generalized variant across the splice boundary. *)
  let surface_source =
    {|
let show_bool b = match b with | true -> "true" | false -> "false"

let _ =
  .~(
    let pv_narrow = `A "hello" in
    let pr_val = { `k = 42; `s = "world"; `b = true } in
    let i_make = Array.make 3 in
    .<
      let widen flag =
        match flag with
        | true -> pv_narrow
        | false -> `B 99
      in
      (match widen true with
       | `A s -> print_string s
       | `B n -> print_int n);
      print_string " ";
      (match widen false with
       | `A s -> print_string s
       | `B n -> print_int n);
      print_string " pr=";
      print_int pr_val.`k;
      print_string ":";
      print_string pr_val.`s;
      print_string ":";
      print_string (show_bool pr_val.`b);
      let m = i_make 7 in
      print_string " m=";
      print_int (Array.length m);
      print_string ":";
      print_int m.[1];
      print_endline ""
    >.)
|}
  in
  let tw_out, tw_err = run_treewalk_source surface_source in
  let native = compile_and_run_both_sources surface_source in
  let tw_err = Option.is_some tw_err in
  let exact_stdout_match = String.equal tw_out native.stdout in
  print_s
    [%message
      "surface_poly_and_widening"
        (tw_err : bool)
        (exact_stdout_match : bool)
        (native : Run_result.t)];
  [%expect
    {|
    (surface_poly_and_widening (tw_err false) (exact_stdout_match true)
     (native
      ((exit_code 0) (stdout "hello 99 pr=42:world:true m=3:7\n") (stderr ""))))
    |}];
  (* 2. Persisted Decl_ref values (Type_ref, Constructor_ref, Field_ref,
     Value_ref) lowered through Persistent_lift. *)
  let decl_ref_source =
    {|
module M = struct
  type r = { fx : int; fy : string }
  type v = CtorA of int | CtorB
  let helper x = Int.add x 1
end

let p_tr =
  match Stag.Type.expr (type M.r) with
  | Stag.Type_expr.Con (Stag.Path.Ref r, []) -> r
  | _ -> raise (Failure "no tref")

let p_cr =
  match Stag.Code.erase .< M.CtorA 1 >. with
  | Stag.Expr.Construct (Stag.Path.Ref c, _) -> c
  | _ -> raise (Failure "no cref")

let p_fr =
  match Stag.Code.erase .< { M.fx = 1; fy = "a" } >. with
  | Stag.Expr.Record (Cons b) ->
    (match b.* with
     | ((Stag.Path.Ref f, _), _) -> f
     | _ -> raise (Failure "no fref1"))
  | _ -> raise (Failure "no fref2")

let p_vr =
  match Stag.Code.erase .< M.helper >. with
  | Stag.Expr.Var (Stag.Path.Ref v, _) -> v
  | _ -> raise (Failure "no vref")

let%expect_test "persisted_decl_refs" =
  print_string (Stag.Type_ref.name p_tr);
  print_string ",";
  print_string (Stag.Constructor_ref.name p_cr);
  print_string ",";
  print_string (Stag.Field_ref.name p_fr);
  print_string ",";
  print_string (Stag.Value_ref.name p_vr);
  print_endline ""
|}
  in
  let tw_out, tw_err, native = run_persisted_differential decl_ref_source in
  let tw_err = Option.is_some tw_err in
  let exact_stdout_match = String.equal tw_out native.stdout in
  print_s
    [%message
      "decl_refs"
        (tw_err : bool)
        (exact_stdout_match : bool)
        (native : Run_result.t)];
  [%expect
    {|
    (decl_refs (tw_err false) (exact_stdout_match true)
     (native ((exit_code 0) (stdout "r,CtorA,fx,helper\n") (stderr ""))))
    |}]
;;

let%expect_test "native parity: Quote inside match ... | exception ... \
                 (exn_slots > 0 / volatile) and GC stress during \
                 init_persistent_*"
  =
  let source =
    stag_ast_printer
    ^ {|
exception Quote_exn of int

let quote_in_try should_raise x =
  match
    let c1 = .< Int.add .~x 1 >. in
    match should_raise with
    | true -> raise (Quote_exn 42)
    | false -> .< Int.mul .~c1 2 >.
  with
  | c -> c
  | exception Quote_exn n ->
    let rhs =
      match Int.equal n 42 with
      | true -> .< 100 >.
      | false -> .< 0 >.
    in
    .< Int.add .~x .~rhs >.

let _ =
  print_endline (show_expr (Stag.Code.erase (quote_in_try false .< a >.)));
  print_endline (show_expr (Stag.Code.erase (quote_in_try true .< a >.)))
|}
  in
  let tw_out, tw_err = run_treewalk_source source in
  let native = compile_and_run_both_sources source in
  let tw_err = Option.is_some tw_err in
  let exact_stdout_match = String.equal tw_out native.stdout in
  print_s
    [%message
      (tw_err : bool) (exact_stdout_match : bool) (native : Run_result.t)];
  [%expect
    {|
    ((tw_err false) (exact_stdout_match true)
     (native
      ((exit_code 0)
       (stdout
         "App(App(Var(Ref(mul)),App(App(Var(Ref(add)),Var(Name(a))),Int(1))),Int(2))\
        \nApp(App(Var(Ref(add)),Var(Name(a))),Int(100))\
        \n")
       (stderr ""))))
    |}];
  (* Aggressive GC stress (stag_gc_set_config 0 0) active BEFORE dynamic
     init_persistent_* / ensure_persistent_node_* execute for shared ptrs,
     arrays, cyclic ptrs, closures, and Code handles. *)
  let gc_stress_source =
    stag_ast_printer
    ^ {|
external gc_set_config : C.size_t -> C.size_t -> unit = "stag_gc_set_config"
external gc_collect : unit -> unit = "stag_gc_collect"
external live_ast_count : unit -> C.uint64 = "stag_quote_live_ast_count"

type gc_cycle = { id : int; link : ptr[option[gc_cycle]] }

let mut shared_pair =
  let sp = Ptr.make 1 in
  ((fun (_ : unit) -> sp.* <- Int.add sp.* 10), (fun (_ : unit) -> sp.*))

let p_inc = match shared_pair with (f, _) -> f
let p_get = match shared_pair with (_, g) -> g
let p_arr = [| Ptr.make "x"; Ptr.make "y"; Ptr.make "z" |]
let p_codes = [.< Int.add a 1 >.; .< Int.mul a 2 >.]

let p_cyc =
  let cp = Ptr.make None in
  let c = { id = 88; link = cp } in
  cp.* <- Some c;
  c

let%expect_test "gc_stress_init_persistent" =
  (* Enable aggressive GC BEFORE first touch of any persistent global so
     every Gc_alloc inside init_persistent_* and ensure_persistent_node_*
     triggers a full GC cycle. *)
  gc_set_config 0 0;
  p_inc ();
  p_inc ();
  p_arr.[1].* <- "Y";
  print_string "p=";
  print_int (p_get ());
  print_string " arr1=";
  print_string p_arr.[1].*;
  print_string " codes=";
  print_string (join_list "|" (fun c -> show_expr (Stag.Code.erase c)) p_codes);
  (match p_cyc.link.* with
   | Some c ->
     print_string " cyc=";
     print_int c.id
   | None -> print_string " cyc=none");
  gc_collect ();
  print_string " live_asts=";
  print_int (live_ast_count ());
  print_endline ""
|}
  in
  let _tw_out, _tw_err, native_gc =
    run_persisted_differential ~run_treewalk:false gc_stress_source
  in
  print_s [%message (native_gc : Run_result.t)];
  [%expect
    {|
    (native_gc
     ((exit_code 0)
      (stdout
       "p=21 arr1=Y codes=App(App(Var(Ref(add)),Var(Name(a))),Int(1))|App(App(Var(Ref(mul)),Var(Name(a))),Int(2)) cyc=88 live_asts=10\n")
      (stderr "")))
    |}]
;;

let%expect_test "differential: bitwise, unsigned, and unchecked 64-bit int ops" =
  let source =
    {|
let print_bool b =
  match b with
  | true -> print_string "true"
  | false -> print_string "false"

let show_cmp a b =
  print_bool (Int.ult a b);
  print_string ",";
  print_bool (Int.ule a b);
  print_string ",";
  print_bool (Int.ugt a b);
  print_string ",";
  print_bool (Int.uge a b);
  print_endline ""

let _ =
  print_int (Int.band 255 15);
  print_string " ";
  print_int (Int.bor 240 15);
  print_string " ";
  print_int (Int.bxor 255 170);
  print_string " ";
  print_int (Int.bnot 0);
  print_string " ";
  print_int (Int.bnot (Int.neg 1));
  print_string " ";
  print_int (Core.Int.band Core.Int.max_value Core.Int.min_value);
  print_string " ";
  print_int (Core.Int.bor Core.Int.max_value Core.Int.min_value);
  print_endline "";
  show_cmp 0 0;
  show_cmp 0 1;
  show_cmp 0 (Int.neg 1);
  show_cmp (Int.neg 1) 0;
  show_cmp Core.Int.max_value Core.Int.min_value;
  show_cmp Core.Int.min_value Core.Int.max_value;
  show_cmp Core.Int.min_value (Int.neg 1);
  show_cmp (Int.neg 1) (Int.neg 1);
  print_int (Unsafe.Int.lsl 1 10);
  print_string " ";
  print_int (Unsafe.Int.lsl 1 60);
  print_string " ";
  print_int (Unsafe.Int.lsr 1024 3);
  print_string " ";
  print_int (Unsafe.Int.lsr (Int.neg 1) 4);
  print_string " ";
  print_int (Unsafe.Int.asr (Int.neg 64) 3);
  print_string " ";
  print_int (Unsafe.Int.asr 64 3);
  print_endline "";
  print_int (Unsafe.Int.udiv 100 7);
  print_string " ";
  print_int (Unsafe.Int.urem 100 7);
  print_string " ";
  print_int (Unsafe.Int.udiv (Int.neg 1) 16);
  print_string " ";
  print_int (Unsafe.Int.urem (Int.neg 1) 10);
  print_string " ";
  print_int (Unsafe.Int.sdiv (Int.neg 100) 7);
  print_string " ";
  print_int (Unsafe.Int.srem (Int.neg 100) 7);
  print_string " ";
  print_int (Unsafe.Int.sdiv 100 (Int.neg 7));
  print_string " ";
  print_int (Unsafe.Int.srem 100 (Int.neg 7));
  print_endline "";
  let q = .< Unsafe.Int.lsl 3 2 >. in
  match Stag.Code.erase q with
  | Stag.Expr.App _ -> print_endline "erased_ok"
  | _ -> print_endline "erased_other"
|}
  in
  let tw_out, tw_err = run_treewalk_source source in
  let native_res = compile_and_run_both_sources source in
  let matches =
    Option.is_none tw_err && String.equal tw_out native_res.stdout
  in
  print_s
    [%message
      (matches : bool) (native_res.exit_code : int) (native_res.stdout : string)];
  [%expect
    {|
    ((matches true) (native_res.exit_code 0)
     (native_res.stdout
       "15 255 85 -1 0 0 -1\
      \nfalse,true,false,true\
      \ntrue,true,false,false\
      \ntrue,true,false,false\
      \nfalse,false,true,true\
      \ntrue,true,false,false\
      \nfalse,false,true,true\
      \ntrue,true,false,false\
      \nfalse,true,false,true\
      \n1024 1152921504606846976 128 1152921504606846975 -8 8\
      \n14 2 1152921504606846975 5 -14 -2 -14 2\
      \nerased_ok\
      \n"))
    |}]
;;

let%expect_test "differential: constant-scalar toplevel let and let mut globals"
  =
  let source =
    {|
type cfg = { base : int; active : bool; tag : char }
type state = Idle | Running of int

let c_int = 42
let c_neg = Int.neg 99
let c_mask = Int.bnot 7
let c_pair = (10, true)
let c_cfg = { base = 100; active = true; tag = 'Z' }
let mut m_count = 7
let mut m_state = Running 5
let mut m_flag = false

let step n =
  m_count <- Int.add m_count n;
  m_flag <- Bool.not m_flag;
  m_state <-
    (match m_state with
     | Idle -> Running m_count
     | Running k -> Running (Int.add k m_count))

let _ =
  print_int c_int;
  print_string " ";
  print_int c_neg;
  print_string " ";
  print_int c_mask;
  print_string " ";
  (match c_pair with (a, b) ->
    print_int a;
    print_string " ";
    print_string (match b with true -> "T" | false -> "F"));
  print_string " ";
  print_int c_cfg.base;
  print_string " ";
  print_int (Char.code c_cfg.tag);
  print_endline "";
  step 3;
  step 4;
  print_int m_count;
  print_string " ";
  print_string (match m_flag with true -> "T" | false -> "F");
  print_string " ";
  (match m_state with
   | Idle -> print_int 0
   | Running k -> print_int k);
  print_endline ""
|}
  in
  let prog = lower_source_exn source in
  let init_fn_names =
    List.map prog.init_fns ~f:(fun fid ->
      (Map.find_exn prog.functions fid).name)
  in
  let init_state_globals =
    Map.data prog.globals
    |> List.filter_map ~f:(fun (g : Core_ir.Global.t) ->
      if String.is_suffix g.name ~suffix:"__init_state"
      then Some g.name
      else None)
  in
  let tw_out, tw_err = run_treewalk_source source in
  let native_res = compile_and_run_both_programs prog in
  let matches =
    Option.is_none tw_err && String.equal tw_out native_res.stdout
  in
  print_s
    [%message
      (matches : bool)
        (init_fn_names : string list)
        (init_state_globals : string list)
        (native_res.stdout : string)];
  [%expect
    {|
    ((matches true)
     (init_fn_names
      (init_global_m_count_5 init_global_m_state_6 init_global_m_flag_7
       init_global___9))
     (init_state_globals
      (m_count__init_state m_state__init_state m_flag__init_state ___init_state))
     (native_res.stdout  "42 -99 -8 10 T 100 90\
                        \n14 F 29\
                        \n"))
    |}]
;;

let%expect_test "native parity: nested exception handlers unwinding across \
                 regions, shadow frames, and aggressive GC"
  =
  let source =
    {|
external gc_set_config : C.size_t -> C.size_t -> unit = "stag_gc_set_config"
external gc_collect : unit -> unit = "stag_gc_collect"
external gc_check_invariants : unit -> C.ptr = "stag_gc_check_invariants"
external shadow_depth : unit -> C.size_t = "stag_shadow_depth"

exception Inner of string * int
exception Outer of string

let assert_invariants label =
  let err = gc_check_invariants () in
  match Unsafe.Raw_ptr.is_null err with
  | true -> ()
  | false -> raise (Failure (String.append "invariant failed at " label))

let build_list n acc =
  match Int.le n 0 with
  | true -> acc
  | false ->
    build_list
      (Int.sub n 1)
      (Cons (Box.make (String.append "s" (Int.to_string n), acc)))

let deep_raise depth payload =
  region_ (
    let local_xs = build_list 12 [] in
    let local_arr = [| payload; "keep"; String.concat "," local_xs |] in
    let reg_len = stack_ (Box.make (Int.add (Array.length local_arr) 10)) in
    let reg_str = stack_ (Box.make local_arr.[2]) in
    match Int.le depth 0 with
    | true -> raise (Inner (local_arr.[2], reg_len.*))
    | false ->
      let n = deep_raise (Int.sub depth 1) (String.append payload "!") in
      Int.add n (Int.add reg_len.* (String.length reg_str.*)))

let nested_unwind mode =
  let outer_box = Box.make (build_list 8 []) in
  region_ (
    let outer_reg = stack_ (Box.make (Core.List.length outer_box.*)) in
    match
      match
        match mode with
        | 0 -> deep_raise 6 "go"
        | 1 ->
          let _ = build_list 10 [] in
          Int.div 100 0
        | _ ->
          let a = [| 1; 2; 3 |] in
          a.[99]
      with
      | n -> n
      | exception Inner (s, n) ->
        gc_collect ();
        assert_invariants "inner_catch";
        raise (Outer (String.append s (String.append ":" (Int.to_string n))))
      | exception Division_by_zero ->
        gc_collect ();
        assert_invariants "div0_catch";
        Int.add outer_reg.* 1000
    with
    | n -> n
    | exception Outer msg ->
      gc_collect ();
      assert_invariants "outer_catch";
      Int.add (String.length msg) outer_reg.*
    | exception Invalid_argument _ ->
      gc_collect ();
      assert_invariants "invalid_arg_catch";
      2000)

let run_round mode =
  let d_before = shadow_depth () in
  let res = nested_unwind mode in
  let d_after = shadow_depth () in
  gc_collect ();
  assert_invariants "after_round";
  print_int res;
  print_string " depth_eq=";
  print_string (match Int.equal d_before d_after with true -> "true" | false -> "false");
  print_endline ""

let _ =
  run_round 0;
  run_round 1;
  run_round 2;
  gc_set_config 0 0;
  run_round 0;
  run_round 1;
  run_round 2
|}
  in
  let native = compile_and_run_both_sources source in
  print_s [%message (native : Run_result.t)];
  [%expect
    {|
    (native
     ((exit_code 0)
      (stdout
        "49 depth_eq=true\
       \n1008 depth_eq=true\
       \n2000 depth_eq=true\
       \n49 depth_eq=true\
       \n1008 depth_eq=true\
       \n2000 depth_eq=true\
       \n")
      (stderr "")))
    |}]
;;

let%expect_test "native parity: getenv and filesystem prims \
                 (read/write/exists/remove/rename/mkdir/readdir)"
  =
  let env = [ "STAG_TEST_ENV_VAR", "hello_stag_env" ] in
  let source =
    {|
external gc_set_config : C.size_t -> C.size_t -> unit = "stag_gc_set_config"
external gc_collect : unit -> unit = "stag_gc_collect"
external gc_check_invariants : unit -> C.ptr = "stag_gc_check_invariants"
external shadow_push : C.size_t -> C.ptr = "test_shadow_push"
external shadow_pop : C.size_t -> unit = "test_shadow_pop"
external rt_string_alloc : string -> C.size_t -> C.ptr = "test_string_alloc"
external rt_string_compare : C.ptr -> C.ptr -> C.int64 = "test_string_compare"
external rt_print_string : C.ptr -> unit = "test_print_string"
external rt_file_exists : C.ptr -> C.uint8 = "test_file_exists"
external rt_remove_file : C.ptr -> unit = "test_remove_file"
external rt_rename_file : C.ptr -> C.ptr -> unit = "test_rename_file"
external rt_mkdir : C.ptr -> C.int64 -> unit = "test_mkdir"
external rt_readdir : C.ptr -> C.ptr = "test_readdir"
external rt_getenv : C.ptr -> C.ptr = "test_getenv"

let assert_invariants label =
  let err = gc_check_invariants () in
  match Unsafe.Raw_ptr.is_null err with
  | true -> ()
  | false -> raise (Failure (String.append "invariant failed at " label))

let mk_rt_str s = rt_string_alloc s (String.length s)

let rename_rooted a b =
  let slot = shadow_push 1 in
  let pa = mk_rt_str a in
  Unsafe.Raw_ptr.store_ptr slot 0 pa;
  let pb = mk_rt_str b in
  rt_rename_file (Unsafe.Raw_ptr.load_ptr slot 0) pb;
  shadow_pop 1

let print_raw_str p =
  match Unsafe.Raw_ptr.is_null p with
  | true -> print_string "<null>"
  | false -> rt_print_string p

let collect_raw_list head acc =
  match Unsafe.Raw_ptr.is_null head with
  | true -> acc
  | false ->
    let s = Unsafe.Raw_ptr.load_ptr head 0 in
    let next = Unsafe.Raw_ptr.load_ptr head 8 in
    collect_raw_list next (Cons (Box.make (s, acc)))

let insert_sorted x xs =
  match xs with
  | [] -> [x]
  | Cons b ->
    (match b.* with
     | (h, tl) ->
       (match Int.le (rt_string_compare x h) 0 with
        | true -> Cons (Box.make (x, xs))
        | false -> Cons (Box.make (h, insert_sorted x tl))))

let sort_raw_strs xs =
  let go rem acc =
    match rem with
    | [] -> acc
    | Cons b ->
      (match b.* with
       | (h, tl) -> go tl (insert_sorted h acc))
  in
  go xs []

let print_raw_list xs =
  let go first rem =
    match rem with
    | [] -> ()
    | Cons b ->
      (match b.* with
       | (h, tl) ->
         (match first with true -> () | false -> print_string ",");
         rt_print_string h;
         go false tl)
  in
  go true xs

let check_sys_error label f =
  match f () with
  | () -> print_endline (String.append label ":unexpected_ok")
  | exception Sys_error msg ->
    print_string label;
    print_string ":sys_error_nonempty=";
    print_string (match Int.gt (String.length msg) 0 with true -> "true" | false -> "false");
    print_endline ""

let _ =
  let base =
    match argv () with
    | Cons b -> (match b.* with (dir, _) -> dir)
    | Nil -> raise (Failure "missing temp dir argv")
  in
  (* 1. getenv hit & miss *)
  print_string "env_hit=";
  print_raw_str (rt_getenv (mk_rt_str "STAG_TEST_ENV_VAR"));
  print_endline "";
  print_string "env_miss=";
  print_raw_str (rt_getenv (mk_rt_str "STAG_DEFINITELY_UNSET_987654321"));
  print_endline "";

  (* 2. mkdir, file_exists, write_file, read_file, rename_file, readdir, remove_file *)
  let sub = String.append base "/sub" in
  let f1 = String.append sub "/alpha.txt" in
  let f2 = String.append sub "/beta.txt" in
  let f3 = String.append sub "/gamma.txt" in

  print_string "exists_sub_before=";
  print_int (rt_file_exists (mk_rt_str sub));
  print_endline "";
  rt_mkdir (mk_rt_str sub) 493;
  print_string "exists_sub_after=";
  print_int (rt_file_exists (mk_rt_str sub));
  print_endline "";

  write_file f1 "hello\nworld\n";
  print_string "exists_f1=";
  print_int (rt_file_exists (mk_rt_str f1));
  print_endline "";
  print_string "read_f1=[";
  print_string (read_file f1);
  print_endline "]";

  rename_rooted f1 f2;
  print_string "after_rename_f1=";
  print_int (rt_file_exists (mk_rt_str f1));
  print_string " f2=";
  print_int (rt_file_exists (mk_rt_str f2));
  print_endline "";

  write_file f3 "second";
  (* Trigger aggressive GC across readdir list construction, sorting, and printing *)
  let dir_slot = shadow_push 1 in
  let r_sub = mk_rt_str sub in
  Unsafe.Raw_ptr.store_ptr dir_slot 0 r_sub;
  gc_set_config 0 0;
  let entries_head = rt_readdir r_sub in
  Unsafe.Raw_ptr.store_ptr dir_slot 0 entries_head;
  let sorted = sort_raw_strs (collect_raw_list entries_head []) in
  print_string "readdir=";
  print_raw_list sorted;
  print_endline "";
  shadow_pop 1;
  gc_set_config 120 32768;
  assert_invariants "after_readdir";

  rt_remove_file (mk_rt_str f2);
  print_string "after_remove_f2=";
  print_int (rt_file_exists (mk_rt_str f2));
  print_endline "";

  (* 3. Sys_error paths *)
  let missing = String.append sub "/does_not_exist" in
  check_sys_error "read_missing" (fun (_ : unit) -> let _ = read_file missing in ());
  check_sys_error "remove_missing" (fun (_ : unit) -> rt_remove_file (mk_rt_str missing));
  check_sys_error "rename_missing" (fun (_ : unit) -> rename_rooted missing f2);
  check_sys_error "mkdir_exists" (fun (_ : unit) -> rt_mkdir (mk_rt_str sub) 493);
  check_sys_error "readdir_missing" (fun (_ : unit) -> let _ = rt_readdir (mk_rt_str missing) in ());

  gc_collect ();
  assert_invariants "end"
|}
  in
  let prog = lower_source_exn source in
  let c_res, stag_res =
    with_temp_dir ~f:(fun shim_dir ->
      let shim_c = Filename.concat shim_dir "shadow_shim.c" in
      let shim_o = Filename.concat shim_dir "shadow_shim.o" in
      Out_channel.write_all
        shim_c
        ~data:
          {|
#include <stddef.h>
#include <stdint.h>
extern void *stag_shadow_push_frame(uint64_t frame_desc);
extern void stag_shadow_pop_frame(void);
extern void *stag_string_alloc(const char *bytes, size_t len);
extern int64_t stag_string_compare(const void *a, const void *b);
extern void stag_print_string(const void *s);
extern uint8_t stag_file_exists(const void *path);
extern void stag_remove_file(const void *path);
extern void stag_rename_file(const void *old_path, const void *new_path);
extern void stag_mkdir(const void *path, int64_t mode);
extern void *stag_readdir(const void *path);
extern void *stag_getenv(const void *name);
void **test_shadow_push(size_t n_slots) {
  return (void **)stag_shadow_push_frame((uint64_t)n_slots << 8);
}
void test_shadow_pop(size_t n_slots) {
  (void)n_slots;
  stag_shadow_pop_frame();
}
void *test_string_alloc(const char *bytes, size_t len) { return stag_string_alloc(bytes, len); }
int64_t test_string_compare(const void *a, const void *b) { return stag_string_compare(a, b); }
void test_print_string(const void *s) { stag_print_string(s); }
uint8_t test_file_exists(const void *path) { return stag_file_exists(path); }
void test_remove_file(const void *path) { stag_remove_file(path); }
void test_rename_file(const void *old_path, const void *new_path) { stag_rename_file(old_path, new_path); }
void test_mkdir(const void *path, int64_t mode) { stag_mkdir(path, mode); }
void *test_readdir(const void *path) { return stag_readdir(path); }
void *test_getenv(const void *name) { return stag_getenv(name); }
|};
      let cc_res =
        run_process
          ~dir:shim_dir
          ~prog:"clang"
          ~args:[ "-O2"; "-c"; shim_c; "-o"; shim_o ]
      in
      if cc_res.exit_code <> 0
      then
        raise_s
          [%message "Failed to compile shadow_shim.c" (cc_res : Run_result.t)];
      let extra_objects = [ shim_o ] in
      let c_res =
        with_temp_dir ~f:(fun dir ->
          compile_and_run_program ~extra_objects ~argv:[ dir ] ~env prog)
      in
      let stag_res =
        with_temp_dir ~f:(fun dir ->
          compile_and_run_program
            ~rt_archive:Stag_runtime_archive.content
            ~extra_objects
            ~argv:[ dir ]
            ~env
            prog)
      in
      c_res, stag_res)
  in
  let exact_match = Run_result.equal c_res stag_res in
  print_s [%message (exact_match : bool) (c_res : Run_result.t)];
  [%expect
    {|
    ((exact_match true)
     (c_res
      ((exit_code 0)
       (stdout
         "env_hit=hello_stag_env\
        \nenv_miss=<null>\
        \nexists_sub_before=0\
        \nexists_sub_after=1\
        \nexists_f1=1\
        \nread_f1=[hello\
        \nworld\
        \n]\
        \nafter_rename_f1=0 f2=1\
        \nreaddir=beta.txt,gamma.txt\
        \nafter_remove_f2=0\
        \nread_missing:sys_error_nonempty=true\
        \nremove_missing:sys_error_nonempty=true\
        \nrename_missing:sys_error_nonempty=true\
        \nmkdir_exists:sys_error_nonempty=true\
        \nreaddir_missing:sys_error_nonempty=true\
        \n")
       (stderr ""))))
    |}]
;;

let%expect_test "native parity: aggressive GC stress, invariants, large \
                 blocks, and O(1) closure tail calls"
  =
  let source =
    {|
external gc_set_config : C.size_t -> C.size_t -> unit = "stag_gc_set_config"
external gc_collect : unit -> unit = "stag_gc_collect"
external gc_check_invariants : unit -> C.ptr = "stag_gc_check_invariants"
external shadow_depth : unit -> C.size_t = "stag_shadow_depth"

let assert_invariants label =
  let err = gc_check_invariants () in
  match Unsafe.Raw_ptr.is_null err with
  | true -> ()
  | false -> raise (Failure (String.append "invariant failed at " label))

let repeat_double s n =
  match Int.le n 0 with
  | true -> s
  | false -> repeat_double (String.append s s) (Int.sub n 1)

let sum_array a i acc =
  match Int.ge i (Array.length a) with
  | true -> acc
  | false -> sum_array a (Int.add i 1) (Int.add acc a.[i])

let fill_int_array a i =
  match Int.ge i (Array.length a) with
  | true -> ()
  | false ->
    a.[i] <- Int.mul i 3;
    fill_int_array a (Int.add i 1)

let fill_str_array a i =
  match Int.ge i (Array.length a) with
  | true -> ()
  | false ->
    a.[i] <- Int.to_string i;
    fill_str_array a (Int.add i 1)

let stress_large_blocks (_ : unit) =
  (* 64 KiB int array, 64 KiB bytes string, and scanned pointer array *)
  let big_ints = Array.make 8192 0 in
  fill_int_array big_ints 0;
  let big_str = repeat_double "abcd" 14 in
  let big_strs = Array.make 512 "" in
  fill_str_array big_strs 0;
  gc_collect ();
  assert_invariants "large_live";
  let s1 = sum_array big_ints 0 0 in
  let s2 = String.length big_str in
  let s3 = String.length big_strs.[511] in
  Int.add s1 (Int.add s2 s3)

(* Indirect closure tail calls with live heap allocations & GC *)
let make_tail_loop base =
  let tag = Box.make base in
  let mut d_early = 0 in
  let mut d_late = 0 in
  let apply_step f n acc = f n acc in
  let step n acc =
    let pair = (tag.*, n) in
    let bx = Box.make n in
    (match Int.equal n 199990 with true -> d_early <- shadow_depth () | false -> ());
    (match Int.equal n 10 with true -> d_late <- shadow_depth () | false -> ());
    match Int.le n 0 with
    | true -> (acc, Int.equal d_early d_late)
    | false ->
      let next_acc =
        match pair with
        | (t, k) -> Int.add acc (Int.add t (Int.add k bx.*))
      in
      apply_step step (Int.sub n 1) next_acc
  in
  step

let _ =
  (* 1. Large blocks under aggressive GC (0, 0) + sweep + re-alloc *)
  gc_set_config 0 0;
  let r1 = stress_large_blocks () in
  gc_collect ();
  assert_invariants "after_large_sweep_1";
  let r2 = stress_large_blocks () in
  gc_collect ();
  assert_invariants "after_large_sweep_2";

  (* 2. 200,000 O(1) closure tail calls with live heap allocations & GC *)
  gc_set_config 120 32768;
  let loop_fn = make_tail_loop 1 in
  let tail_res = loop_fn 200000 0 in
  gc_collect ();
  assert_invariants "after_tail_calls";
  match tail_res with
  | (total, o1_depth) ->
    print_string "large=";
    print_int r1;
    print_string " eq=";
    print_string (match Int.equal r1 r2 with true -> "true" | false -> "false");
    print_string " tail=";
    print_int total;
    print_string " o1_shadow=";
    print_string (match o1_depth with true -> "true" | false -> "false");
    print_endline ""
|}
  in
  let native = compile_and_run_both_sources ~opt_level:O2 source in
  print_s [%message (native : Run_result.t)];
  [%expect
    {|
    (native
     ((exit_code 0)
      (stdout "large=100716547 eq=true tail=40000400000 o1_shadow=true\n")
      (stderr "")))
    |}]
;;

let%expect_test "native parity: persistent interior pointers alias their block" =
  let source =
    {|
type r = { a : int; b : int }
let p_p = Ptr.make { a = 1; b = 2 }
let p_q = &p_p.*.b
let p_z = &p_p.*.a

let%expect_test "interior" =
  p_q.* <- 50;
  p_z.* <- 10;
  print_int p_p.*.b;
  print_string " ";
  print_int p_p.*.a;
  print_string " ";
  print_int p_q.*;
  print_endline ""
|}
  in
  let tw_out, tw_err, native = run_persisted_differential source in
  let tw_err = Option.is_some tw_err in
  let exact_stdout_match = String.equal tw_out native.stdout in
  print_s
    [%message
      (tw_err : bool) (exact_stdout_match : bool) (native : Run_result.t)];
  [%expect
    {|
    ((tw_err false) (exact_stdout_match true)
     (native ((exit_code 0) (stdout "50 10 50\n") (stderr ""))))
    |}]
;;

let print_persisted_differential source =
  let tw_out, tw_err, native = run_persisted_differential source in
  let tw_err = Option.is_some tw_err in
  let exact_stdout_match = String.equal tw_out native.stdout in
  print_s
    [%message
      (tw_err : bool) (exact_stdout_match : bool) (native : Run_result.t)]
;;

let%expect_test "native parity: persistent interior pointers lift the whole \
                 block"
  =
  (* Only interior pointers into [q]'s block are persisted, the largest at its
     start being a [ptr[int]]. *)
  print_persisted_differential
    {|
type r =
  { a : int; b : int; c : int; d : int; e : int; f : int; g : int; h : int
  ; i : int; j : int; k : int; l : int; m : int; n : int; o : int; y : int
  ; z : int }
let q =
  Ptr.make
    { a = 1; b = 0; c = 0; d = 0; e = 0; f = 0; g = 0; h = 0; i = 0; j = 0
    ; k = 0; l = 0; m = 0; n = 0; o = 0; y = 2; z = 3 }
let p_a = &q.*.a
let p_z = &q.*.z
let p_y = &q.*.y

let%expect_test "past the start" =
  print_int p_z.*;
  print_string " ";
  p_z.* <- 30;
  p_y.* <- 20;
  p_a.* <- 10;
  let junk = Ptr.make (Ptr.make 7) in
  print_int p_a.*;
  print_string " ";
  print_int p_y.*;
  print_string " ";
  print_int p_z.*;
  print_string " ";
  print_int junk.*.*;
  print_endline ""
|};
  [%expect
    {|
    ((tw_err false) (exact_stdout_match true)
     (native ((exit_code 0) (stdout "3 10 20 30 7\n") (stderr ""))))
    |}]
;;

let%expect_test "native parity: persistent overlapping interior pointers alias" =
  print_persisted_differential
    {|
type s = { a : int; b : int }
type r = { x : int; t : s }
let q = Ptr.make { x = 0; t = { a = 1; b = 2 } }
let p_t = &q.*.t
let p_b = &q.*.t.b

let%expect_test "overlap" =
  p_b.* <- 50;
  print_int p_t.*.b;
  print_string " ";
  p_t.* <- { a = 3; b = 4 };
  print_int p_b.*;
  print_endline ""
|};
  [%expect
    {|
    ((tw_err false) (exact_stdout_match true)
     (native ((exit_code 0) (stdout "50 4\n") (stderr ""))))
    |}]
;;

let%expect_test "native parity: persistent pointers into array elements alias" =
  print_persisted_differential
    {|
let p_arr = [| 1; 2; 3 |]
let p_e = &p_arr.[1]
let only = [| 4; 5; 6 |]
let p_f = &only.[0]
let p_g = &only.[2]
let p_g2 = &only.[2]

let%expect_test "elements" =
  p_e.* <- 50;
  print_int p_arr.[1];
  print_string " ";
  p_arr.[1] <- 60;
  print_int p_e.*;
  print_string " ";
  p_g.* <- 70;
  print_int p_g2.*;
  print_string " ";
  print_int p_f.*;
  print_endline ""
|};
  [%expect
    {|
    ((tw_err false) (exact_stdout_match true)
     (native ((exit_code 0) (stdout "50 60 70 4\n") (stderr ""))))
    |}]
;;

let%expect_test "native parity: persistent interior pointers to pointer fields" =
  (* [q]'s block holds pointers reached only through interior pointers, some
     into another block. *)
  print_persisted_differential
    {|
type r = { n : int; s : string; inner : ptr[int]; other : ptr[{ `u : int; `v : int }] }
let o = Ptr.make { `u = 5; `v = 6 }
let q = Ptr.make { n = 1; s = "hello"; inner = Ptr.make 4; other = o }
let p_s = &q.*.s
let p_inner = &q.*.inner
let p_v = &o.*.`v
let p_i = q.*.inner

let%expect_test "pointer fields" =
  print_string p_s.*;
  print_string " ";
  p_inner.*.* <- 40;
  print_int p_i.*;
  print_string " ";
  p_v.* <- 60;
  print_int p_v.*;
  print_string " ";
  p_s.* <- "bye";
  print_string p_s.*;
  print_endline ""
|};
  [%expect
    {|
    ((tw_err false) (exact_stdout_match true)
     (native ((exit_code 0) (stdout "hello 40 60 bye\n") (stderr ""))))
    |}]
;;

let%expect_test "native parity: persistent pointers into stale and popped \
                 array slots"
  =
  (* [p_stale] points into a buffer [p_grown] no longer uses; [p_popped] past
     [p_shrunk]'s length, which a push writes again. *)
  print_persisted_differential
    {|
let p_grown = [| 1 |]
let p_stale = &p_grown.[0]
let grow1 = Array.push p_grown 2
let grow2 = Array.push p_grown 3
let p_shrunk = [| 1; 2 |]
let p_popped = &p_shrunk.[1]
let shrink = Array.pop p_shrunk

let%expect_test "slots" =
  p_stale.* <- 10;
  print_int p_grown.[0];
  print_string " ";
  print_int p_stale.*;
  print_string " ";
  print_int p_popped.*;
  Array.push p_shrunk 7;
  print_string " ";
  print_int p_popped.*;
  print_endline ""
|};
  [%expect
    {|
    ((tw_err false) (exact_stdout_match true)
     (native ((exit_code 0) (stdout "1 10 2 7\n") (stderr ""))))
    |}]
;;

let%expect_test "native parity: persistent blocks: cycles, pointer elements, \
                 cells, boxes and zero-size pointees"
  =
  print_persisted_differential
    {|
type node = { v : int; next : option[ptr[node]] }
let n1 = Ptr.make { v = 1; next = None }
let n2 = Ptr.make { v = 2; next = Some n1 }
let _ = n1.* <- { v = 1; next = Some n2 }
let p_v1 = &n1.*.v
let p_n2 = n2
let p_ptrs = [| n1; n2 |]
let p_unit = Ptr.make ()
let p_box = Box.make { `a = 1; `b = Ptr.make 5 }
let p_box_b = &p_box.*.`b
let p_counter =
  let mut c = 0 in
  fun (u : unit) -> c <- Int.add c 1; c
let p_counter2 = p_counter

let%expect_test "graph" =
  p_v1.* <- 100;
  (match p_n2.*.next with
   | Some n -> print_int n.*.v
   | None -> print_string "none");
  print_string " ";
  print_int p_ptrs.[0].*.v;
  print_string " ";
  p_ptrs.[1].* <- { v = 20; next = None };
  print_int p_n2.*.v;
  print_string " ";
  p_box_b.*.* <- 50;
  print_int p_box.*.`b.*;
  print_string " ";
  let _ = p_counter () in
  print_int (p_counter2 ());
  print_string " ";
  p_unit.* <- ();
  print_endline "unit"
|};
  [%expect
    {|
    ((tw_err false) (exact_stdout_match true)
     (native ((exit_code 0) (stdout "100 100 20 50 2 unit\n") (stderr ""))))
    |}]
;;

let%expect_test "native parity: a value polymorphic only in modes is \
                 specialized per mode instance"
  =
  (* [k]'s closure, at a local argument, must box it in its caller's region, not
     on the heap. *)
  let source =
    {|
external gc_check_invariants : unit -> C.ptr = "stag_gc_check_invariants"

let check (u : unit) =
  match Unsafe.Raw_ptr.is_null (gc_check_invariants ()) with
  | true -> print_string "ok "
  | false -> print_string "broken "

let k = Some (fun (x : ptr[int]) -> exclave_ (Box.make x))

let local_use (u : unit) =
  match k with
  | Some f ->
    let b = f (stack_ (Ptr.make 1)) in
    check ();
    b.*.*
  | None -> 0

let global_box =
  match k with
  | Some f -> f (Ptr.make 2)
  | None -> Box.make (Ptr.make 0)

let _ =
  print_int (local_use ());
  print_string " ";
  print_int global_box.*.*;
  print_endline ""
|}
  in
  let native = compile_and_run_both_sources source in
  print_s [%message (native : Run_result.t)];
  [%expect {| (native ((exit_code 0) (stdout "ok 1 2\n") (stderr ""))) |}]
;;

let%expect_test "native parity: a persisted value polymorphic only in modes" =
  let source =
    {|
external gc_check_invariants : unit -> C.ptr = "stag_gc_check_invariants"

let k = Some (fun (x : ptr[int]) -> exclave_ (Box.make x))

let%expect_test "local and global uses" =
  let local_result =
    match k with
    | Some f ->
      let b = f (stack_ (Ptr.make 1)) in
      (match Unsafe.Raw_ptr.is_null (gc_check_invariants ()) with
       | true -> print_string "ok "
       | false -> print_string "broken ");
      b.*.*
    | None -> 0
  in
  let global_box =
    match k with
    | Some f -> f (Ptr.make 2)
    | None -> Box.make (Ptr.make 0)
  in
  print_int local_result;
  print_string " ";
  print_int global_box.*.*;
  print_endline ""
|}
  in
  (* The invariant check is native's: the treewalk has no such heap. *)
  let _, _, native = run_persisted_differential ~run_treewalk:false source in
  print_s [%message (native : Run_result.t)];
  [%expect {| (native ((exit_code 0) (stdout "ok 1 2\n") (stderr ""))) |}]
;;

let%expect_test "[Jit.add] reaching a lifted block at a new word emits an \
                 extension node"
  =
  (* The program reaches only [p_a]: the code added later reaches another word
     of its block, through [p_b]. *)
  let source =
    {|
type r = { a : string; b : string }
let p_q = Ptr.make { a = "a"; b = "b" }
let p_a = &p_q.*.a
let p_b = &p_q.*.b

let%expect_test "a" = print_string p_a.*

let%expect_test "b" = print_string p_b.*
|}
  in
  with_persisted source ~f:(fun ~rt ~lower ~toplevels ~extra_exprs ->
    let program_exprs, added =
      List.partition_tf extra_exprs ~f:(fun (name, _) ->
        String.equal name "expect_0")
    in
    let jit =
      Core_ir.Lower.Jit.create
        lower
        ~state:(Runtime_eval.runtime_state rt)
        ~toplevels
        ~extra_exprs:program_exprs
        { program = ""; lib = "" }
      |> Or_error.ok_exn
    in
    let _, expr = List.hd_exn added in
    let run, () =
      Core_ir.Lower.Jit.add
        jit
        expr
        ~num_refs:0
        ~load:(fun _ -> Ok ())
        ~static_bufs:(Core_ir.Lower.Jit.Static_bufs.create ())
      |> Or_error.ok_exn
    in
    let m = Core_ir.Lower.Jit.Run.module_ run in
    let has_ext_node_in_program_object =
      match m.program_object with
      | None -> false
      | Some obj ->
        Set.exists obj.fns ~f:(fun fid ->
          match Map.find obj.program.functions fid with
          | Some fn ->
            String.is_prefix fn.name ~prefix:"ensure_persistent_node_"
          | None -> false)
        && Set.exists obj.globals ~f:(fun gid ->
          match Map.find obj.program.globals gid with
          | Some g -> String.is_prefix g.name ~prefix:"persistent_node_"
          | None -> false)
    in
    let has_node_in_run_object =
      Set.exists m.run_object.fns ~f:(fun fid ->
        match Map.find m.run_object.program.functions fid with
        | Some fn -> String.is_prefix fn.name ~prefix:"ensure_persistent_node_"
        | None -> false)
      || Set.exists m.run_object.globals ~f:(fun gid ->
        match Map.find m.run_object.program.globals gid with
        | Some g -> String.is_prefix g.name ~prefix:"persistent_node_"
        | None -> false)
    in
    print_s
      [%message
        (has_ext_node_in_program_object : bool) (has_node_in_run_object : bool)]);
  [%expect
    {| ((has_ext_node_in_program_object true) (has_node_in_run_object false)) |}]
;;

let%expect_test "native parity: a persisted block's words seen through \
                 modalities"
  =
  let source =
    {|
type g = { x : string @@ gc; s : string @@ static; n : int }
type h = { g : g @@ portable; k : int }
let p_h = Ptr.make { g = { x = "x"; s = "s"; n = 1 }; k = 2 }
let p_x = Ptr.at p_h (.g.x)
let p_s = &p_h.*.g.s

let%expect_test "views" =
  print_string p_x.*;
  print_string p_s.*;
  print_string p_h.*.g.s;
  print_endline ""
|}
  in
  let tw_out, tw_err, native = run_persisted_differential source in
  let tw_err = Option.is_some tw_err in
  let exact_stdout_match = String.equal tw_out native.stdout in
  print_s
    [%message
      (tw_err : bool) (exact_stdout_match : bool) (native : Run_result.t)];
  [%expect
    {|
    ((tw_err false) (exact_stdout_match true)
     (native ((exit_code 0) (stdout "xss\n") (stderr ""))))
    |}]
;;

let%expect_test "native parity: a persisted array of elements mixing scalars \
                 and pointers, with spare capacity"
  =
  let source =
    {|
type e = { s : string; n : int; m : int }
let p_arr = [| { s = "a"; n = 1; m = 2 }; { s = "b"; n = 3; m = 4 } |]
let p_grow = Array.push p_arr { s = "c"; n = 5; m = 6 }
let p_shrink = Array.pop p_arr

(* [&] into these elements is refused: a pop or clear zeroes their pointers. *)
let%expect_test "elements" =
  p_arr.[1] <- { s = "b"; n = 30; m = 4 };
  p_arr.[0] <- { s = "a"; n = 1; m = 20 };
  Array.push p_arr { s = "d"; n = 7; m = 8 };
  print_string p_arr.[2].s;
  print_string p_arr.[1].s;
  print_int p_arr.[1].n;
  print_string p_arr.[0].s;
  print_int p_arr.[0].m;
  print_int p_arr.[1].m;
  print_endline ""
|}
  in
  let tw_out, tw_err, native = run_persisted_differential source in
  let tw_err = Option.is_some tw_err in
  let exact_stdout_match = String.equal tw_out native.stdout in
  print_s
    [%message
      (tw_err : bool) (exact_stdout_match : bool) (native : Run_result.t)];
  [%expect
    {|
    ((tw_err false) (exact_stdout_match true)
     (native ((exit_code 0) (stdout "db30a204\n") (stderr ""))))
    |}]
;;

let%expect_test "native parity: 64-bit C FFI values and exit min64" =
  let c_ffi_source =
    {|
external atoll : string -> C.int64 = "atoll"
external labs : int -> int = "labs"
external strtoull : string -> C.ptr -> C.int -> C.uint64 = "strtoull"

let _ =
  let null = Unsafe.Raw_ptr.of_int 0 in
  let v1 = atoll "4611686018427387904" in
  let v2 = atoll "9223372036854775807" in
  let v3 = atoll "-9223372036854775808" in
  let v4 = atoll "-4611686018427387905" in
  let v5 = labs (-9223372036854775807) in
  let v6 = labs (-4611686018427387904) in
  let v7 = strtoull "9223372036854775807" null 10 in
  print_int v1; print_endline "";
  print_int v2; print_endline "";
  print_int v3; print_endline "";
  print_int v4; print_endline "";
  print_int v5; print_endline "";
  print_int v6; print_endline "";
  print_int v7; print_endline ""
|}
  in
  let tw_out, tw_err = run_treewalk_source c_ffi_source in
  let rt_out = Buffer.create 64 in
  let rt_ok =
    let program =
      match Parser.program ~file:"c_ffi64.stag" c_ffi_source with
      | Ok p -> p
      | Error err -> raise_s [%message "Parse error" (err : Parser.Error.t)]
    in
    let driver =
      match
        Driver.check
          ~interpreter:Runtime_eval.interpreter
          ~output:(Buffer.add_string rt_out)
          program
      with
      | Ok d -> d
      | Error failed ->
        raise_s
          [%message
            "Typecheck error"
              (failed.errors : Stag_typecheck.Typecheck_error.t list)]
    in
    let rt = Runtime_eval.of_interpreter (Driver.interpreter driver) in
    Exn.protect
      ~finally:(fun () -> Runtime_eval.destroy rt)
      ~f:(fun () ->
        Or_error.ok_exn (Driver.eval driver);
        true)
  in
  let native = compile_and_run_both_sources ~opt_level:O2 c_ffi_source in
  let tw_matches_native = String.equal tw_out native.stdout in
  let rt_matches_native = String.equal (Buffer.contents rt_out) native.stdout in
  let exit_min64_native =
    compile_and_run_both_sources
      ~opt_level:O2
      {|let main = exit (Unsafe.Int.lsl 1 63)|}
  in
  print_s
    [%message
      (tw_err : Error.t option)
        (rt_ok : bool)
        (tw_matches_native : bool)
        (rt_matches_native : bool)
        (native : Run_result.t)
        (exit_min64_native : Run_result.t)];
  [%expect
    {|
    ((tw_err ()) (rt_ok true) (tw_matches_native true) (rt_matches_native true)
     (native
      ((exit_code 0)
       (stdout
         "4611686018427387904\
        \n9223372036854775807\
        \n-9223372036854775808\
        \n-4611686018427387905\
        \n9223372036854775807\
        \n4611686018427387904\
        \n9223372036854775807\
        \n")
       (stderr "")))
     (exit_min64_native
      ((exit_code 1) (stdout "")
       (stderr
        "Error: exit -9223372036854775808: the exit code must be in 0..255\n"))))
    |}]
;;

let%expect_test "native parity: runtime shutdown/re-init resets counters, \
                 capture roots, and append-only registrations"
  =
  (* The code [x], embedding one capture, a string. *)
  let captured_x_template =
    let x =
      Typed.Ident.fresh
        ~info:{ ty = Type.string; level = 0; mode = None; polymorphic = false }
        (Stamp_counter.create ())
        "x"
    in
    let written =
      Code_wire.Writer.write
        ~statics:
          { decl_ref = (fun _ -> assert false)
          ; annot = (fun _ -> assert false)
          ; type_expr = (fun _ -> assert false)
          ; viewpoint = (fun _ -> assert false)
          ; sealed_ty = (fun _ -> assert false)
          }
        ~holes:None_
        ~types:Code_wire.Writer.Types.as_they_are
        ~captures:
          [ { ident = x
            ; direct = true
            ; kind =
                Plain
                  { ty = Type.string, Int.Map.empty
                  ; binding = Mode.Const.min
                  ; box = { bytes = 8; ptr_bitmap = [| 1L |] }
                  }
            }
          ]
        ~viewpoint:None
        { desc = Var (Persistent (Local x), [])
        ; ty = Type.string
        ; loc = Loc.none
        ; made = Typed.Expr.Made.none
        }
      |> ok_exn
    in
    sprintf
      "  uint8_t tmpl[] = {%s};\n"
      (String.to_list written.bytes
       |> List.map ~f:(fun c -> Int.to_string (Char.to_int c))
       |> String.concat ~sep:", ")
  in
  let c_driver =
    {|
#include <stdint.h>
#include <stdio.h>
#include <string.h>

extern void stag_rt_init(int argc, char **argv);
extern void stag_rt_shutdown(void);
extern void stag_alloc_counters(int64_t *out);
extern void *stag_gc_alloc(uint64_t header);
extern void stag_gc_collect(void);
extern const char *stag_gc_check_invariants(void);
extern uint64_t stag_region_enter(void);
extern void stag_region_exit(uint64_t mark);
extern void *stag_region_alloc(uint64_t header);
extern void *stag_shadow_push_frame(uint64_t frame_desc);
extern void stag_shadow_pop_frame(void);
extern void *stag_string_alloc(const char *bytes, size_t len);
extern size_t stag_string_len(const void *str);
extern const char *stag_string_data(const void *str);
extern void stag_register_exn_names(size_t first_id, const char *const *names, size_t count);
extern void stag_register_static_blocks(const void *const *blocks, size_t count);
extern void *stag_alloc_exn_unit(int64_t exn_id);
extern void stag_fprint_uncaught_exn(void *out, void *exn_block);
extern void *stag_quote_build_captured(const void *tmpl_bytes, uint64_t tmpl_len,
                                       const void *static_ptrs,
                                       void *const *splices, uint64_t num_splices,
                                       int64_t level,
                                       void *const *capture_srcs,
                                       uint64_t num_captures);
extern void *stag_code_erase_run(void *code_handle, const char *loc, void **dst_ast_bytes_p);

static uint64_t hdr_ptr_only(uint64_t size_words) {
  return size_words << 8;
}

static uint64_t hdr_inline_bitmap(uint32_t size_words, uint64_t bitmap) {
  return (((uint64_t)size_words & 0x3FU) << 8) |
         ((bitmap & ((UINT64_C(1) << 50) - 1U)) << 14) |
         (UINT64_C(4) << 2);
}

static uint64_t hdr_bytes(uint64_t len, uint8_t color) {
  return (len << 8) | (UINT64_C(1) << 2) | (uint64_t)color;
}

int main(void) {
  /* 1. Counters reset across shutdown + re-init */
  stag_rt_init(0, NULL);
  (void)stag_gc_alloc(hdr_bytes(32ULL, 0U));
  uint64_t mark = stag_region_enter();
  (void)stag_region_alloc(hdr_bytes(24ULL, 0U));
  stag_region_exit(mark);
  stag_gc_collect();
  int64_t c1[3] = {0, 0, 0};
  stag_alloc_counters(c1);
  printf("before_reset: heap_gt0=%d stack_gt0=%d gc_gt0=%d\n",
         c1[0] > 0, c1[1] > 0, c1[2] > 0);

  /* Also build & drop a captured quote in run 1 to populate free list */
|}
    ^ captured_x_template
    ^ {|
  void **r1 = (void **)stag_shadow_push_frame(hdr_ptr_only(2U));
  r1[0] = stag_string_alloc("first", 5U);
  void *srcs1[1] = {&r1[0]};
  r1[1] = stag_quote_build_captured(tmpl, sizeof(tmpl), NULL, NULL, 0U, 0,
                                    srcs1, 1U);
  r1[0] = NULL;
  stag_shadow_pop_frame();
  stag_gc_collect();
  stag_rt_shutdown();

  stag_rt_init(0, NULL);
  int64_t c2[3] = {-1, -1, -1};
  stag_alloc_counters(c2);
  printf("after_reset: heap=%lld stack=%lld gc=%lld\n",
         (long long)c2[0], (long long)c2[1], (long long)c2[2]);

  /* 2. Capture root pool after re-init keeps captured string alive across GC */
  void **r2 = (void **)stag_shadow_push_frame(hdr_ptr_only(3U));
  r2[0] = stag_string_alloc("reinit-ok", 9U);
  void *srcs2[1] = {&r2[0]};
  r2[1] = stag_quote_build_captured(tmpl, sizeof(tmpl), NULL, NULL, 0U, 0,
                                    srcs2, 1U);
  r2[0] = NULL;
  for (int i = 0; i < 3; i++) {
    (void)stag_string_alloc("garbage", 7U);
    stag_gc_collect();
  }
  const char *inv = stag_gc_check_invariants();
  void *caps = stag_code_erase_run(r2[1], "t.stag:1", &r2[2]);
  void *box = ((void **)caps)[1];
  void *str = ((void **)box)[0];
  printf("capture_after_reinit: inv=%s str=%.*s\n",
         inv == NULL ? "ok" : inv,
         (int)stag_string_len(str), stag_string_data(str));
  stag_shadow_pop_frame();

  /* 3. Out-of-order exn names & append-only static blocks */
  static const char *const base[] = {"Division_by_zero", "Invalid_argument", "Failure", "Sys_error"};
  static const char *const late[] = {"Late_exn"};
  static const char *const early[] = {"Early_exn"};
  stag_register_exn_names(0U, base, 4U);
  stag_register_exn_names(5U, late, 1U);
  stag_register_exn_names(4U, early, 1U);

  uint64_t s1[2] = {hdr_bytes(5ULL, 2U), 0};
  uint64_t s2[2] = {hdr_bytes(5ULL, 2U), 0};
  memcpy(&s1[1], "msg-1", 5U);
  memcpy(&s2[1], "msg-2", 5U);
  const void *b1[1] = {&s1[1]};
  const void *b2[1] = {&s2[1]};
  stag_register_static_blocks(b1, 1U);
  stag_register_static_blocks(b2, 1U);

  void **exn_roots = (void **)stag_shadow_push_frame(hdr_ptr_only(2U));
  exn_roots[0] = stag_gc_alloc(hdr_inline_bitmap(2U, UINT64_C(0x2)));
  ((int64_t *)exn_roots[0])[0] = 4;
  ((void **)exn_roots[0])[1] = &s1[1];
  exn_roots[1] = stag_gc_alloc(hdr_inline_bitmap(2U, UINT64_C(0x2)));
  ((int64_t *)exn_roots[1])[0] = 5;
  ((void **)exn_roots[1])[1] = &s2[1];
  stag_fprint_uncaught_exn(stdout, exn_roots[0]);
  stag_fprint_uncaught_exn(stdout, exn_roots[1]);
  stag_shadow_pop_frame();
  stag_rt_shutdown();
  return 0;
}
|}
  in
  let run_with_archive ~rt_archive =
    with_temp_dir ~f:(fun dir ->
      let main_c = Filename.concat dir "driver.c" in
      let rt_a = Filename.concat dir "libstag_rt.a" in
      let exe = Filename.concat dir "driver" in
      Out_channel.write_all main_c ~data:c_driver;
      Out_channel.write_all rt_a ~data:rt_archive;
      let cc_res =
        run_process
          ~dir
          ~prog:"clang"
          ~args:[ "-std=c11"; "-O2"; main_c; rt_a; "-o"; exe ]
      in
      if cc_res.exit_code <> 0
      then
        raise_s [%message "Failed to compile C driver" (cc_res : Run_result.t)];
      run_process ~dir ~prog:exe ~args:[])
  in
  let c_res =
    run_with_archive ~rt_archive:(Llvm.Compile.embedded_rt_archive ())
  in
  let stag_res = run_with_archive ~rt_archive:Stag_runtime_archive.content in
  let exact_match = Run_result.equal c_res stag_res in
  print_s [%message (exact_match : bool) (c_res : Run_result.t)];
  [%expect
    {|
    ((exact_match true)
     (c_res
      ((exit_code 0)
       (stdout
         "before_reset: heap_gt0=1 stack_gt0=1 gc_gt0=1\
        \nafter_reset: heap=0 stack=0 gc=0\
        \ncapture_after_reinit: inv=ok str=reinit-ok\
        \nUncaught exception Early_exn \"msg-1\"\
        \nUncaught exception Late_exn \"msg-2\"\
        \n")
       (stderr ""))))
    |}]
;;

let%expect_test "native parity: global init cycles, assign-during-init, and \
                 failed initializers across treewalk, runtime_eval, C and Stag \
                 runtimes"
  =
  let format_err = function
    | None -> "Ok"
    | Some err ->
      (match Runtime_error.of_error err with
       | Some re ->
         let kind =
           match re.kind with
           | Message _ -> "Fatal"
           | Raised _ -> "Raised"
           | Reached_error -> "Reached_error"
           | Exited code -> sprintf "Exited(%d)" code
           | Abstract_type { name; _ } ->
             sprintf "Abstract_type(%s)" (Canonical_name.to_string name)
         in
         sprintf "%s: %s" kind (Runtime_error.message re)
       | None -> sprintf "Other: %s" (Error.to_string_hum err))
  in
  let run_interp ~interpreter ~destroy source =
    let program =
      match Parser.program ~file:"test.stag" source with
      | Ok p -> p
      | Error err -> raise_s [%message "Parse error" (err : Parser.Error.t)]
    in
    let out = Buffer.create 128 in
    let driver =
      match
        Driver.check ~interpreter ~output:(Buffer.add_string out) program
      with
      | Ok d -> d
      | Error failed ->
        raise_s
          [%message
            "Typecheck error"
              (failed.errors : Stag_typecheck.Typecheck_error.t list)]
    in
    Buffer.clear out;
    Exn.protect
      ~finally:(fun () -> destroy (Driver.interpreter driver))
      ~f:(fun () ->
        let err = Result.error (Driver.eval driver) in
        Buffer.contents out, format_err err)
  in
  let check_all label source =
    let tw_out, tw_s =
      run_interp ~interpreter:Treewalk.interpreter ~destroy:ignore source
    in
    let rt_out, rt_s =
      run_interp
        ~interpreter:Runtime_eval.interpreter
        ~destroy:(fun interp ->
          Runtime_eval.destroy (Runtime_eval.of_interpreter interp))
        source
    in
    let native = compile_and_run_both_sources ~opt_level:O2 source in
    let interp_match = String.equal tw_s rt_s && String.equal tw_out rt_out in
    let stdout_match = String.equal tw_out native.stdout in
    print_s
      [%message
        label
          (interp_match : bool)
          (stdout_match : bool)
          (rt_s : string)
          (native : Run_result.t)]
  in
  (* 1. Reading a global during its own init inside exception Failure _ handler *)
  check_all
    "read_during_init_caught_handler"
    {|
let hook : ptr[unit -> int] = Ptr.make (fun (_ : unit) -> 0)
let read_g (_ : unit) =
  match g with
  | n -> n
  | exception Failure _ -> 99
let install : unit = hook.* <- read_g
let g : int = hook.* ()
|};
  (* 2. Assigning to a mutable global during its own init (bare + caught
     handler) *)
  check_all
    "assign_during_init_bare"
    {|
let hook : ptr[unit -> unit] = Ptr.make (fun (_ : unit) -> ())
let write_g (_ : unit) = g <- 10
let install : unit = hook.* <- write_g
let mut g : int = hook.* (); 20
|};
  check_all
    "assign_during_init_caught_handler"
    {|
let hook : ptr[unit -> unit] = Ptr.make (fun (_ : unit) -> ())
let write_g (_ : unit) =
  match g <- "early" with
  | () -> ()
  | exception Failure _ -> ()
let install : unit = hook.* <- write_g
let mut g : string = hook.* (); "final"
|};
  (* 3. Taking &g.* on a ptr global during g's own init *)
  check_all
    "addr_deref_during_init"
    {|
let hook : ptr[unit -> int] = Ptr.make (fun (_ : unit) -> 0)
let read_g_addr (_ : unit) =
  match (&g.*).* with
  | n -> n
  | exception Failure _ -> 99
let install : unit = hook.* <- read_g_addr
let g : ptr[int] = let _ = hook.* () in Ptr.make 1
|};
  (* 4a. Top-level global initializer raising Failure "boom" *)
  check_all
    "toplevel_init_raises"
    {|
let mut bad : string = raise (Failure "boom")
|};
  (* 4b. User read / assign forcing a global whose initializer raises:
     uncatchable *)
  check_all
    "user_read_forces_raising_global"
    {|
let caller : int =
  match bad with
  | n -> n
  | exception Failure _ -> 99
let bad : int = raise (Failure "boom")
|};
  check_all
    "user_assign_forces_raising_global"
    {|
let caller : int =
  match bad <- "ok" with
  | () -> 0
  | exception Failure _ -> 99
let mut bad : string = raise (Failure "boom")
|};
  (* 4c. Directly test native Failed (state = 3) transition when init_bad ()
     raises and is caught by an outer Core IR frame, followed by GC and
     subsequent read or assignment inside a catch-all exception handler. *)
  let test_native_failed_state ~second_action =
    let source =
      {|
external gc_collect : unit -> unit = "stag_gc_collect"
let mut bad : string = raise (Failure "boom")
let after_read (_ : unit) =
  match bad with
  | s -> print_endline s
  | exception _ -> print_endline "caught-read"
let after_assign (_ : unit) =
  match bad <- "x" with
  | () -> print_endline "assigned"
  | exception _ -> print_endline "caught-assign"
let call_gc (_ : unit) = gc_collect (); print_endline "caught-init"
let _ =
  match false with
  | true -> after_read (); after_assign (); call_gc ()
  | false -> ()
|}
    in
    let base = lower_source_exn source in
    let find_fn prefix =
      List.find_exn (Map.data base.functions) ~f:(fun (fn : Core_ir.Fn.t) ->
        String.is_prefix fn.name ~prefix)
    in
    let init_bad = find_fn "init_global_bad_" in
    let call_gc = find_fn "call_gc" in
    let second_fn = find_fn second_action in
    let new_entry_id = Core_ir.Fn_id.of_int (Map.length base.functions) in
    let b =
      Core_ir.Builder.create ~id:new_entry_id ~name:"test_failed_main" ~ret:None
    in
    let exn_slot = Core_ir.Builder.alloc_exn_slot b in
    let entry_bb, _ = Core_ir.Builder.new_block b () in
    let try_bb, _ = Core_ir.Builder.new_block b () in
    let catch_bb, _ = Core_ir.Builder.new_block b () in
    Core_ir.Builder.switch_to b entry_bb;
    Core_ir.Builder.emit_void b (Exn_push exn_slot);
    let sj = Core_ir.Builder.emit_val b I32 (Exn_setjmp exn_slot) in
    let is_normal =
      Core_ir.Builder.icmp b Eq sj (Core_ir.Builder.const_i32 b 0l)
    in
    Core_ir.Builder.terminate
      b
      (Branch
         { cond = is_normal
         ; then_ = try_bb
         ; then_args = []
         ; else_ = catch_bb
         ; else_args = []
         });
    Core_ir.Builder.switch_to b try_bb;
    Core_ir.Builder.emit_void
      b
      (Direct_call { callee = init_bad.id; args = [] });
    Core_ir.Builder.emit_void b (Exn_pop exn_slot);
    Core_ir.Builder.terminate b (Return None);
    Core_ir.Builder.switch_to b catch_bb;
    let (_ : Core_ir.Vreg.t) =
      Core_ir.Builder.emit_val
        b
        (Ptr Gc)
        (Runtime_call { fn = Take_pending_exn; args = [] })
    in
    Core_ir.Builder.emit_void b (Direct_call { callee = call_gc.id; args = [] });
    Core_ir.Builder.emit_void
      b
      (Direct_call { callee = second_fn.id; args = [] });
    Core_ir.Builder.terminate b (Return None);
    let main_fn = Core_ir.Builder.finalize b ~entry:entry_bb in
    let prog : Core_ir.Program.t =
      { base with
        functions = Map.add_exn base.functions ~key:main_fn.id ~data:main_fn
      ; entry_fn = Some new_entry_id
      }
    in
    Or_error.ok_exn (Core_ir.Verify.check_program prog);
    let res = compile_and_run_both_programs ~opt_level:O2 prog in
    print_s [%message second_action (res : Run_result.t)]
  in
  test_native_failed_state ~second_action:"after_read";
  test_native_failed_state ~second_action:"after_assign";
  [%expect
    {|
    (read_during_init_caught_handler (interp_match true) (stdout_match true)
     (rt_s
      "Fatal: g is used before its value is defined (a value may not depend on itself)")
     (native
      ((exit_code 2) (stdout "")
       (stderr
        "Fatal error: test.stag:4:8-9: g is used before its value is defined (a value may not depend on itself)\n"))))
    (assign_during_init_bare (interp_match true) (stdout_match true)
     (rt_s
      "Fatal: g is used before its value is defined (a value may not depend on itself)")
     (native
      ((exit_code 2) (stdout "")
       (stderr
        "Fatal error: test.stag:3:25-32: g is used before its value is defined (a value may not depend on itself)\n"))))
    (assign_during_init_caught_handler (interp_match true) (stdout_match true)
     (rt_s
      "Fatal: g is used before its value is defined (a value may not depend on itself)")
     (native
      ((exit_code 2) (stdout "")
       (stderr
        "Fatal error: test.stag:4:8-20: g is used before its value is defined (a value may not depend on itself)\n"))))
    (addr_deref_during_init (interp_match true) (stdout_match true)
     (rt_s
      "Fatal: g is used before its value is defined (a value may not depend on itself)")
     (native
      ((exit_code 2) (stdout "")
       (stderr
        "Fatal error: test.stag:4:10-11: g is used before its value is defined (a value may not depend on itself)\n"))))
    (toplevel_init_raises (interp_match true) (stdout_match true)
     (rt_s "Raised: Uncaught exception Failure \"boom\"")
     (native
      ((exit_code 2) (stdout "")
       (stderr "Uncaught exception Failure \"boom\"\n"))))
    (user_read_forces_raising_global (interp_match true) (stdout_match true)
     (rt_s "Fatal: Initialization of bad raised Failure \"boom\"")
     (native
      ((exit_code 2) (stdout "")
       (stderr "Fatal error: test.stag:6:16-38: Initialization of bad failed\n"))))
    (user_assign_forces_raising_global (interp_match true) (stdout_match true)
     (rt_s "Fatal: Initialization of bad raised Failure \"boom\"")
     (native
      ((exit_code 2) (stdout "")
       (stderr "Fatal error: test.stag:6:23-45: Initialization of bad failed\n"))))
    (after_read
     (res
      ((exit_code 2) (stdout "caught-init\n")
       (stderr "Fatal error: test.stag:3:23-45: Initialization of bad failed\n"))))
    (after_assign
     (res
      ((exit_code 2) (stdout "caught-init\n")
       (stderr "Fatal error: test.stag:3:23-45: Initialization of bad failed\n"))))
    |}]
;;

let%expect_test "native parity: C FFI marshalling errors raise catchable \
                 Failure across Treewalk, Runtime_eval, and native (C + Stag \
                 runtimes)"
  =
  let run_rt_source source =
    let out = Buffer.create 64 in
    let program =
      match Parser.program ~file:"ffi_parity.stag" source with
      | Ok p -> p
      | Error err -> raise_s [%message "Parse error" (err : Parser.Error.t)]
    in
    let driver =
      match
        Driver.check
          ~interpreter:Runtime_eval.interpreter
          ~output:(Buffer.add_string out)
          program
      with
      | Ok d -> d
      | Error failed ->
        raise_s
          [%message
            "RT typecheck error"
              (failed.errors : Stag_typecheck.Typecheck_error.t list)]
    in
    let rt = Runtime_eval.of_interpreter (Driver.interpreter driver) in
    Exn.protect
      ~finally:(fun () -> Runtime_eval.destroy rt)
      ~f:(fun () ->
        let err_msg =
          match Driver.eval driver with
          | Ok () -> None
          | Error err ->
            Some
              (Stag_eval.Runtime_error.of_error err
               |> Option.value_exn
               |> Stag_eval.Runtime_error.message)
        in
        Buffer.contents out, err_msg)
  in
  let caught_source =
    {|
external c_strlen : string -> C.size_t = "strlen"
external c_strnlen : string -> C.size_t -> C.size_t = "strnlen"
external c_strcmp : string -> string -> C.int = "strcmp"
external c_i8 : C.int8 -> C.int = "toupper"
external c_u8 : C.uint8 -> C.int = "tolower"
external c_i16 : C.int16 -> C.int = "isdigit"
external c_u16 : C.uint16 -> C.int = "isalpha"
external c_abs : C.int -> C.int = "abs"
external c_u32 : C.uint32 -> C.int = "isspace"
external c_ffsll_u64 : C.uint64 -> C.int = "ffsll"
external c_strtoull : string -> C.ptr -> C.int -> C.uint64 = "strtoull"

let report label f =
  let res =
    match f () with
    | n -> Int.to_string n
    | exception Failure msg -> String.append "CAUGHT: " msg
  in
  print_string label;
  print_string " => ";
  print_endline res

let _ =
  let null = Unsafe.Raw_ptr.of_int 0 in
  report "strlen_nul" (fun _ -> c_strlen "a\000b");
  report "int8_hi" (fun _ -> c_i8 128);
  report "int8_lo" (fun _ -> c_i8 (-129));
  report "uint8_neg" (fun _ -> c_u8 (-1));
  report "uint8_hi" (fun _ -> c_u8 256);
  report "int16_hi" (fun _ -> c_i16 32768);
  report "uint16_neg" (fun _ -> c_u16 (-1));
  report "int_hi" (fun _ -> c_abs 2147483648);
  report "uint32_neg" (fun _ -> c_u32 (-1));
  report "uint64_neg" (fun _ -> c_ffsll_u64 (-1));
  report "size_t_neg" (fun _ -> c_strnlen "abc" (-1));
  report "uint64_ret_min_oob" (fun _ -> c_strtoull "9223372036854775808" null 10);
  report "uint64_ret_max_oob" (fun _ -> c_strtoull "18446744073709551615" null 10);
  let partial_strnlen = c_strnlen "abc" in
  report "curried_size_t_neg" (fun _ -> partial_strnlen (-1));
  let partial_strcmp = c_strcmp "ok" in
  report "curried_strcmp_nul" (fun _ -> partial_strcmp "bad\000str");
  report "left_to_right_arg_order" (fun _ -> c_strnlen "a\000b" (-1))
|}
  in
  let tw_out, tw_err = run_treewalk_source caught_source in
  let rt_out, rt_err = run_rt_source caught_source in
  let native_o0 = compile_and_run_both_sources ~opt_level:O0 caught_source in
  let native_o2 = compile_and_run_both_sources ~opt_level:O2 caught_source in
  let all_match =
    Option.is_none tw_err
    && Option.is_none rt_err
    && native_o0.exit_code = 0
    && Run_result.equal native_o0 native_o2
    && String.equal tw_out native_o0.stdout
    && String.equal rt_out native_o0.stdout
  in
  print_s [%message (all_match : bool)];
  print_string native_o0.stdout;
  (* Uncaught FFI Failure at top level across all three engines. *)
  let uncaught_cases =
    [ ( "uncaught_nul"
      , {|
external c_strlen : string -> C.size_t = "strlen"
let _ = c_strlen "a\000b"
|}
      )
    ; ( "uncaught_u64_ret"
      , {|
external c_strtoull : string -> C.ptr -> C.int -> C.uint64 = "strtoull"
let _ = c_strtoull "9223372036854775808" (Unsafe.Raw_ptr.of_int 0) 10
|}
      )
    ]
  in
  List.iter uncaught_cases ~f:(fun (name, source) ->
    let _, tw_err = run_treewalk_source source in
    let _, rt_msg = run_rt_source source in
    let native = compile_and_run_both_sources ~opt_level:O2 source in
    let tw_msg =
      Option.map tw_err ~f:(fun e ->
        Stag_eval.Runtime_error.of_error e
        |> Option.value_exn
        |> Stag_eval.Runtime_error.message)
    in
    let interp_match = Option.equal String.equal tw_msg rt_msg in
    let native_matches =
      match tw_msg with
      | Some m -> String.equal native.stderr (m ^ "\n")
      | None -> false
    in
    print_s
      [%message
        name
          (interp_match : bool)
          (native_matches : bool)
          (native : Run_result.t)]);
  [%expect
    {|
    (all_match true)
    strlen_nul => CAUGHT: The external strlen: argument 1 contains a NUL byte
    int8_hi => CAUGHT: The external toupper: argument 1 is out of range of C.int8
    int8_lo => CAUGHT: The external toupper: argument 1 is out of range of C.int8
    uint8_neg => CAUGHT: The external tolower: argument 1 is out of range of C.uint8
    uint8_hi => CAUGHT: The external tolower: argument 1 is out of range of C.uint8
    int16_hi => CAUGHT: The external isdigit: argument 1 is out of range of C.int16
    uint16_neg => CAUGHT: The external isalpha: argument 1 is out of range of C.uint16
    int_hi => CAUGHT: The external abs: argument 1 is out of range of C.int
    uint32_neg => CAUGHT: The external isspace: argument 1 is out of range of C.uint32
    uint64_neg => CAUGHT: The external ffsll: argument 1 is out of range of C.uint64
    size_t_neg => CAUGHT: The external strnlen: argument 2 is out of range of C.size_t
    uint64_ret_min_oob => CAUGHT: The external strtoull: returned value out of signed 64-bit int range
    uint64_ret_max_oob => CAUGHT: The external strtoull: returned value out of signed 64-bit int range
    curried_size_t_neg => CAUGHT: The external strnlen: argument 2 is out of range of C.size_t
    curried_strcmp_nul => CAUGHT: The external strcmp: argument 2 contains a NUL byte
    left_to_right_arg_order => CAUGHT: The external strnlen: argument 1 contains a NUL byte
    (uncaught_nul (interp_match true) (native_matches true)
     (native
      ((exit_code 2) (stdout "")
       (stderr
        "Uncaught exception Failure \"The external strlen: argument 1 contains a NUL byte\"\n"))))
    (uncaught_u64_ret (interp_match true) (native_matches true)
     (native
      ((exit_code 2) (stdout "")
       (stderr
        "Uncaught exception Failure \"The external strtoull: returned value out of signed 64-bit int range\"\n"))))
    |}]
;;

let%expect_test "native parity: Stag.Code.erase preserves In_viewpoint opaquely"
  =
  let run_rt_source source =
    let out = Buffer.create 64 in
    let program =
      match Parser.program ~file:"viewpoint_parity.stag" source with
      | Ok p -> p
      | Error err -> raise_s [%message "Parse error" (err : Parser.Error.t)]
    in
    let driver =
      match
        Driver.check
          ~interpreter:Runtime_eval.interpreter
          ~output:(Buffer.add_string out)
          program
      with
      | Ok d -> d
      | Error failed ->
        raise_s
          [%message
            "RT typecheck error"
              (failed.errors : Stag_typecheck.Typecheck_error.t list)]
    in
    let rt = Runtime_eval.of_interpreter (Driver.interpreter driver) in
    Exn.protect
      ~finally:(fun () -> Runtime_eval.destroy rt)
      ~f:(fun () ->
        let err_msg =
          match Driver.eval driver with
          | Ok () -> None
          | Error err ->
            Some
              (Stag_eval.Runtime_error.of_error err
               |> Option.value_exn
               |> Stag_eval.Runtime_error.message)
        in
        Buffer.contents out, err_msg)
  in
  let source =
    {|
let show_expr (e : Stag.Expr.t) : string =
  let show_list xs =
    let go xs =
      match xs with
      | Nil -> ""
      | Cons b ->
        (match b.* with
         | x, Nil -> show_expr x
         | x, rest -> String.concat "," [show_expr x; go rest])
    in
    go xs
  in
  match e with
  | Stag.Expr.Lit (Stag.Lit.Int n) -> String.concat "" ["Int("; Int.to_string n; ")"]
  | Stag.Expr.Var (Stag.Path.Name s, _) -> String.concat "" ["Var(Name("; s; "))"]
  | Stag.Expr.Var (Stag.Path.Ref v, _) -> String.concat "" ["Var(Ref("; Stag.Value_ref.name v; "))"]
  | Stag.Expr.App p ->
    (match p.* with
     | f, a -> String.concat "" ["App("; show_expr f; ","; show_expr a; ")"])
  | Stag.Expr.Tuple xs -> String.concat "" ["Tuple("; show_list xs; ")"]
  | Stag.Expr.Sealed _ -> "Sealed"
  | _ -> "<other>"

module Secret : sig
  type t
  val c : <t>{} @@ const
  val erased_inside : unit -> Stag.Expr.t
  val erased_pair_inside : unit -> Stag.Expr.t
  val eraser : <t>{} -> Stag.Expr.t
  val eraser_eta : <t>{} -> Stag.Expr.t
  val get_eraser : unit -> (<t>{} -> Stag.Expr.t)
end = struct
  type t = int
  let c = .< 42 >.
  let pair : <int * t>{} = .< (1, .~c) >.
  let erased_inside _ = Stag.Code.erase c
  let erased_pair_inside _ = Stag.Code.erase pair
  let eraser = Stag.Code.erase
  let eraser_eta x = Stag.Code.erase x
  let get_eraser _ = Stag.Code.erase
end

module M = struct
  type t = int
  let c = .< 7 >.
  let pair : <int * t>{} = .< (1, .~c) >.
  let erase_inside _ = Stag.Code.erase pair
  module Sub = struct
    type t = int
    let c = .< 99 >.
  end
end

module Secret_view : sig
  type t
  val c : <t>{} @@ const
  module Sub : sig
    type t
    val c : <t>{} @@ const
  end
end = M

type alias_view = Secret_view.t
let c_alias_view : <alias_view>{} = Secret_view.c

let wrap (x : <'a>{}) : <int * 'a>{} = .< (1, .~(x)) >.

let pair_code = .< (10, .~(Secret.c)) >.

module Unsealed_sub = struct
  let erase_pair _ = Stag.Code.erase pair_code
end

let ext_eraser = Stag.Code.erase

module type S = sig type t end

module F (X : S) : sig
  val c : <int>{} @@ const
end = struct
  let secret = 123
  let c = .< secret >.
end

module A = F(struct type t = int end)

include .~([ Stag.Toplevel.let_ "spliced_a" [] (Stag.Code.erase A.c) ])
include .~([ Stag.Toplevel.let_ "spliced_nested" [] (Stag.Code.erase .< Int.add 1 .~(A.c) >.) ])

let persisted_sealed =
  .~(let c = Secret.c in .< Stag.Code.erase c >.)

let persisted_view =
  .~(let c = Secret_view.c in .< Stag.Code.erase c >.)

let persisted_functor =
  .~(let c = A.c in .< Stag.Code.erase c >.)

let main =
  print_endline (show_expr (Stag.Code.erase Secret.c));
  print_endline (show_expr (Secret.erased_inside ()));
  print_endline (show_expr (Secret.erased_pair_inside ()));
  print_endline (show_expr (M.erase_inside ()));
  print_endline (show_expr (Unsealed_sub.erase_pair ()));
  print_endline (show_expr (Stag.Code.erase M.c));
  print_endline (show_expr (Stag.Code.erase Secret_view.c));
  print_endline (show_expr (Stag.Code.erase c_alias_view));
  print_endline (show_expr (Stag.Code.erase .< (1, .~(Secret_view.c)) >.));
  print_endline (show_expr (Stag.Code.erase .< .~(Secret_view.c) >.));
  print_endline (show_expr (Stag.Code.erase (wrap Secret_view.c)));
  print_endline (show_expr (Stag.Code.erase Secret_view.Sub.c));
  print_endline (show_expr (Stag.Code.erase .< (1, .~(Secret_view.Sub.c)) >.));
  print_endline (show_expr (Secret.eraser Secret.c));
  print_endline (show_expr (Secret.eraser_eta Secret.c));
  print_endline (show_expr ((Secret.get_eraser ()) Secret.c));
  print_endline (show_expr (ext_eraser Secret.c));
  print_endline (show_expr (Stag.Code.erase A.c));
  print_endline (show_expr (Stag.Code.erase .< Int.add 1 .~(A.c) >.));
  print_endline (show_expr (Stag.Code.erase .< Int.add 1 2 >.));
  print_endline (show_expr persisted_sealed);
  print_endline (show_expr persisted_view);
  print_endline (show_expr persisted_functor);
  print_int spliced_a;
  print_string " ";
  print_int spliced_nested;
  print_endline ""
|}
  in
  let tw_out, tw_err = run_treewalk_source source in
  let rt_out, rt_err = run_rt_source source in
  let native_o0 = compile_and_run_both_sources ~opt_level:O0 source in
  let native_o2 = compile_and_run_both_sources ~opt_level:O2 source in
  let all_match =
    Option.is_none tw_err
    && Option.is_none rt_err
    && native_o0.exit_code = 0
    && Run_result.equal native_o0 native_o2
    && String.equal tw_out native_o0.stdout
    && String.equal rt_out native_o0.stdout
  in
  print_s [%message (all_match : bool)];
  print_string native_o0.stdout;
  [%expect
    {|
    (all_match true)
    Sealed
    Int(42)
    Tuple(Int(1),Int(42))
    Tuple(Int(1),Int(7))
    Tuple(Int(10),Sealed)
    Int(7)
    Sealed
    Sealed
    Tuple(Int(1),Sealed)
    Sealed
    Tuple(Int(1),Sealed)
    Sealed
    Tuple(Int(1),Sealed)
    Int(42)
    Int(42)
    Int(42)
    Sealed
    Sealed
    App(App(Var(Ref(add)),Int(1)),Sealed)
    App(App(Var(Ref(add)),Int(1)),Int(2))
    Sealed
    Sealed
    Sealed
    123 124
    |}]
;;

let%expect_test "native parity: constructor-only equi-recursive cycles and \
                 persistent lifting"
  =
  let source =
    {|
let depth (l : (list['a] as 'a)) =
  match l with
  | [] -> 0
  | Cons * (x, _) -> Int.add 1 (depth x)

let nested_list x =
  let _ = [x; [x]] in
  1

let poly_id y = y

type rec_fn = int -> ptr[rec_fn]

let persisted =
  .~(
    let e : (list['a] as 'a) = [] in
    let l : (list['a] as 'a) = [[e]; e] in
    .< Int.add (depth l) (depth (poly_id [l])) >.)

let main =
  let e : (list['a] as 'a) = [] in
  let l1 : (list['a] as 'a) = [e] in
  let l2 : (list['a] as 'a) = [l1; e] in
  print_int (depth e);
  print_string " ";
  print_int (depth l2);
  print_string " ";
  print_int (nested_list e);
  print_string " ";
  print_int (depth (poly_id [l2]));
  print_string " ";
  print_int persisted;
  print_string " ";
  let rf : rec_fn =
    let go (n : int) : ptr[rec_fn] =
      print_int n;
      print_string " ";
      Ptr.make go
    in
    go
  in
  let _ = (rf 7).* 8 in
  print_endline ""
|}
  in
  let tw_out, tw_err = run_treewalk_source source in
  let native_o0 = compile_and_run_both_sources ~opt_level:O0 source in
  let native_o2 = compile_and_run_both_sources ~opt_level:O2 source in
  let all_match =
    Option.is_none tw_err
    && native_o0.exit_code = 0
    && Run_result.equal native_o0 native_o2
    && String.equal tw_out native_o0.stdout
  in
  print_s [%message (all_match : bool)];
  print_string native_o0.stdout;
  [%expect {|
    (all_match true)
    0 2 1 3 5 7 8
    |}]
;;

let%expect_test "native parity: dynamic Persistent_lift (ensure_block) of \
                 mixed ptr, Desc_fixed ptr, Desc_array, and local generative \
                 Exn_tag closures"
  =
  let n = 56 in
  let fields =
    List.init n ~f:(fun i ->
      if i % 2 = 0 then sprintf "f%02d : int" i else sprintf "f%02d : string" i)
    |> String.concat ~sep:"; "
  in
  let make_fields =
    List.init n ~f:(fun i ->
      if i % 2 = 0
      then sprintf "f%02d = Int.add seed %d" i i
      else
        sprintf
          "f%02d = String.append prefix (Int.to_string (Int.add seed %d))"
          i
          i)
    |> String.concat ~sep:"; "
  in
  let check_expr =
    List.fold_right
      (List.init n ~f:(fun i ->
         if i % 2 = 0
         then sprintf "Int.equal r.f%02d (Int.add seed %d)" i i
         else
           sprintf
             "String.equal r.f%02d (String.append prefix (Int.to_string \
              (Int.add seed %d)))"
             i
             i))
      ~init:"true"
      ~f:(fun cond rest -> sprintf "band (%s) (%s)" cond rest)
  in
  let source =
    sprintf
      {|
let band (a : bool) (b : bool) : bool =
  match a with
  | true -> b
  | false -> false

let print_bool (b : bool) =
  match b with
  | true -> print_string "true"
  | false -> print_string "false"

type mixed = { a : int; b : string; c : int }

type big_mixed = { %s }

let make_big (prefix : string) (seed : int) : big_mixed =
  { %s }

let check_big (prefix : string) (seed : int) (r : big_mixed) : bool =
  %s

let p_ptr_mixed : ptr[mixed] =
  Ptr.make { a = 11; b = String.append "pm" "ix"; c = 22 }

let p_ptr_big : ptr[big_mixed] =
  Ptr.make (make_big "pbig_" 300)

let p_arr_mixed : array[int * string] =
  [| (1, String.append "a" "1"); (2, String.append "a" "2") |]

let p_arr_big : array[big_mixed] =
  [| make_big "ab0_" 400; make_big "ab1_" 500 |]

let make_exn_closure (label : string) (init_n : int) : int -> (int * string) =
  let module Local = struct
    exception Local_boom of (int * string)
  end in
  let mut state = { a = init_n; b = label; c = 1 } in
  fun (delta : int) ->
    state <- { a = Int.add state.a delta; b = String.append state.b "!"; c = Int.add state.c 1 };
    match raise (Local.Local_boom (state.a, state.b)) with
    | () -> (0, "")
    | exception Local.Local_boom res -> res

let p_ptr_closure : ptr[int -> (int * string)] =
  Ptr.make (make_exn_closure (String.append "pc" "_") 10)

let p_arr_closure : array[int * (int -> (int * string))] =
  [| (7, make_exn_closure (String.append "ac" "_") 20) |]

let%%expect_test "dynamic_persistent_mixed_blocks" =
  print_int p_ptr_mixed.*.a; print_string ":";
  print_string p_ptr_mixed.*.b; print_string ":";
  print_int p_ptr_mixed.*.c; print_string " ";
  p_ptr_mixed.* <- { a = 99; b = String.append "upd" "!"; c = 88 };
  print_int p_ptr_mixed.*.a; print_string ":";
  print_string p_ptr_mixed.*.b; print_string " ";
  print_bool (check_big "pbig_" 300 p_ptr_big.*); print_string " ";
  p_ptr_big.* <- make_big "pbig2_" 350;
  print_bool (check_big "pbig2_" 350 p_ptr_big.*); print_string " ";
  (match p_arr_mixed.[1] with
   | (n, s) -> print_int n; print_string ":"; print_string s);
  print_string " ";
  Array.push p_arr_mixed (3, String.append "a" "3");
  (match p_arr_mixed.[2] with
   | (n, s) -> print_int n; print_string ":"; print_string s);
  print_string " ";
  print_bool (band (check_big "ab0_" 400 p_arr_big.[0]) (check_big "ab1_" 500 p_arr_big.[1]));
  print_string " ";
  (match p_ptr_closure.* 5 with
   | (n, s) -> print_int n; print_string ":"; print_string s);
  print_string " ";
  (match p_arr_closure.[0] with
   | (k, f) ->
     match f k with
     | (n, s) -> print_int n; print_string ":"; print_string s);
  print_endline ""
|}
      fields
      make_fields
      check_expr
  in
  let tw_out, tw_err, native = run_persisted_differential source in
  let tw_err = Option.is_some tw_err in
  let exact_stdout_match = String.equal tw_out native.stdout in
  print_s
    [%message
      (tw_err : bool) (exact_stdout_match : bool) (native : Run_result.t)];
  [%expect
    {|
    ((tw_err false) (exact_stdout_match true)
     (native
      ((exit_code 0)
       (stdout "11:pmix:22 99:upd! true true 2:a2 3:a3 true 15:pc_! 27:ac_!\n")
       (stderr ""))))
    |}]
;;

let%expect_test "differential: read-only &x on immutable locals across all \
                 backends"
  =
  let source =
    {|
type inner = { a : int; b : int }
type nested = { tag : int; inner : inner }
type mixed = { n : int; s : string; m : int }
type big = { f1 : int; f2 : string; f3 : int; f4 : string; f5 : int; f6 : int }
type ab = A of int | B of int
exception Boom of (int * string)
module type EXN = sig
  exception Local_e of int
end

module type VAL_S = sig
  val x : int
end

let top_init_addr : int =
  let x = Int.add 40 2 in
  (&x).*

let partial_add_addr (a : int) (b : int) = Int.add (&a).* (&b).*

(* Regression test for Finding #1: let mut holding a polymorphic function inside
   a polymorphic function must never detach its Env.Slot.t when addressed. *)
let test_mut_fn_in_poly (x : 'a) (alt : 'a -> 'a) =
  let id y = y in
  let mut f = id in
  let p = &f in
  p.* <- alt;
  let r1 = f x in
  let mut f2 = id in
  let p2 = &f2 in
  f2 <- alt;
  let r2 = p2.* x in
  (r1, r2)

let read_int (p : ptr[int] @ local read_only) = p.*
let read_str (p : ptr[string] @ local read_only) = p.*
let read_unit (p : ptr[unit] @ local read_only) = p.*
let read_mixed (p : ptr[mixed] @ local read_only) = p.*

let test_lets (u : unit) =
  let x = 42 in
  let mix = { n = 10; s = String.append "he" "llo"; m = 20 } in
  let z = () in
  let nest = { tag = 7; inner = { a = 3; b = 4 } } in
  let poly_rec = { `k = 99; `v = "ok" } in
  let _ = read_unit (&z) [@nontail] in
  let r_mix = read_mixed (&mix) [@nontail] in
  let v1 = read_int (&x) [@nontail] in
  let v2 = read_int (&nest.inner.b) [@nontail] in
  let v3 = nest.@(.inner.a) in
  let v4 = read_int (&nest.@(.inner.b)) [@nontail] in
  let v5 = read_int (&poly_rec.`k) [@nontail] in
  let v6 = read_str (&mix.s) [@nontail] in
  print_int v1; print_string " ";
  print_int r_mix.n; print_string ":"; print_string v6; print_string ":"; print_int r_mix.m; print_string " ";
  print_int v2; print_string " ";
  print_int v3; print_string " ";
  print_int v4; print_string " ";
  print_int v5; print_endline ""

let test_params (x : int) (b : big) =
  let p1 = &x in
  let p2 = &b.f4 in
  let p3 = &b.f6 in
  print_int p1.*; print_string ":";
  print_string p2.*; print_string ":";
  print_int p3.*; print_endline ""

let tail_loop (n : int) (acc : int) : int =
  match Int.le n 0 with
  | true -> acc
  | false ->
    let p = &n in
    let v = p.* in
    tail_loop (Int.sub v 1) (Int.add acc 1)

let test_patterns (v : ab) =
  let r1 =
    match (11, String.append "p" "at") with
    | (k, s) ->
      let pk = &k in
      let ps = &s in
      Int.add pk.* (String.length ps.*)
  in
  let r2 =
    match v with
    | A x | B x ->
      let px = &x in
      px.*
  in
  let r3 =
    match raise (Boom (55, String.append "ex" "n")) with
    | () -> 0
    | exception Boom pair ->
      let pp = &pair in
      match pp.* with
      | (n, s) -> Int.add n (String.length s)
  in
  let r4 =
    match (`Tag 66 : [ `Tag of int | `Other ]) with
    | `Tag n -> (&n).*
    | `Other -> 0
  in
  (* Dynamic exception matched inside a closure that also takes &pkg *)
  let r5 =
    let pkg = (module struct exception Local_e of int end : EXN) in
    let module E = (val pkg : EXN) in
    let h_exn (u : unit) =
      let _ = &pkg in
      match raise (E.Local_e 91) with
      | () -> 0
      | exception E.Local_e k -> (&k).*
    in
    h_exn () [@nontail]
  in
  print_int r1; print_string " ";
  print_int r2; print_string " ";
  print_int r3; print_string " ";
  print_int r4; print_string " ";
  print_int r5; print_endline ""

let make_exclave_ptr (u : unit) : ptr[int] @ local read_only =
  exclave_ (let x = Int.add 100 23 in &x)

let test_closures (u : unit) =
  (* Local closure capturing &x *)
  let x = Int.add 30 5 in
  let get_p (u : unit) = &x in
  let c1 = (get_p ()).* in
  (* Global closure reading x while outer scope takes &x *)
  let y = { n = 1; s = String.append "gl" "ob"; m = 2 } in
  let py = &y.n in
  let g_outer (u : unit) = y.s in
  let c2 = py.* in
  (* Nested global closure reading z inside a local closure that also takes &z *)
  let z = { n = 8; s = String.append "ne" "st"; m = 9 } in
  let h1 (u : unit) =
    let pz = &z.n in
    let zn = pz.* in
    let g_inner (u : unit) = (zn, z.s) in
    g_inner
  in
  let g_inner = h1 () [@nontail] in
  match g_inner () with
  | (c3, c3s) ->
    (* Captureless Known_fn addressed both directly and inside a closure *)
    let inc (k : int) = Int.add k 1 in
    let p_inc = &inc in
    let h_inc (u : unit) = (&inc).* 10 in
    let c4 = Int.add (p_inc.* 4) (h_inc () [@nontail]) in
    (* Capturing monomorphic let function addressed *)
    let offset = 7 in
    let add_off (k : int) = Int.add k offset in
    let p_add = &add_off in
    let c5 = p_add.* 3 in
    (* exclave_ binding & region_ (exclave_ (&x)) *)
    let p_exc = make_exclave_ptr () in
    let c6 = p_exc.* in
    let p_reg = region_ (exclave_ (&x)) in
    let c7 = p_reg.* in
    (* Local module and sealed let mut as val *)
    let module M = struct
      let a = 6
    end in
    let module N : sig
      val v : int
      val bump : unit -> unit
    end = struct
      let mut v = 10
      let bump (u : unit) = v <- Int.add v 5
    end in
    let pa = &M.a in
    let pv = &N.v in
    let before = pv.* in
    N.bump ();
    let after = pv.* in
    print_int c1; print_string " ";
    print_int c2; print_string ":"; print_string (g_outer ()); print_string " ";
    print_int c3; print_string ":"; print_string c3s; print_string " ";
    print_int c4; print_string " ";
    print_int c5; print_string " ";
    print_int c6; print_string " ";
    print_int c7; print_string " ";
    print_int pa.*; print_string " ";
    print_int before; print_string "->"; print_int after; print_endline ""

let test_poly_and_jit (u : unit) =
  (* Polymorphic local function addressed at two types and via closure *)
  let id y = y in
  let pi = &id in
  let ps = &id in
  let get_id (u : unit) = &id in
  let r1 = pi.* 77 in
  let r2 = ps.* (String.append "po" "ly") in
  let r3 = (get_id ()).* 88 in
  (* Polymorphic empty list value addressed *)
  let empty = [] in
  let pe = &empty in
  let r4 =
    match pe.* with
    | [] -> 1
    | _ -> 0
  in
  (* Mode-polymorphic local function addressed *)
  let echo (s : string) = s in
  let pf = &echo in
  let r5 = pf.* "mode" in
  (* Outer polymorphic function addressing x, called from a closure *)
  let x = Int.add 12 3 in
  let poly_addr y = ((&x).*, y) in
  let call_poly (u : unit) = poly_addr 4 in
  match call_poly () [@nontail] with
  | (r6a, r6b) ->
    (* Outer polymorphic function reading x, called inside nested global closure *)
    let poly_read y = (x, y) in
    let h_poly (u : unit) =
      let _ = (&x).* in
      let g_poly (u : unit) = poly_read 5 in
      g_poly
    in
    let g_poly = h_poly () [@nontail] in
    match g_poly () with
    | (r7a, r7b) ->
      (* Quote lifting immutable x inside a local closure that also takes &x *)
      let q = 42 in
      let h_quote (u : unit) =
        let _ = (&q).* in
        .< q >.
      in
      let r8 = Stag.Code.run (h_quote () [@nontail]) in
      (* JIT code taking &x of immutable local *)
      let r9 =
        Stag.Code.run .<
          let a = 123 in
          let pa = &a in
          pa.*
        >.
      in
      (* Same-stage splice inside a quote taking &x *)
      let sp = 19 in
      let r10 = Stag.Code.run .< .~(let v = (&sp).* in .< Int.add 2 1 >.) >. in
      (* Pointer-free local crossing to global *)
      let pfree @ local = { a = 1; b = 22 } in
      let r11 = (&pfree.b).* in
      (* Partial application of multi-arg function addressing both params *)
      let g_part = partial_add_addr 10 in
      let r12 = g_part 20 in
      (* Known_fn addressed in outer scope and in closure h, with nested global closure g calling Known_fn *)
      let inc2 (k : int) = Int.add k 2 in
      let _ = (&inc2).* 1 in
      let h_kf (u : unit) =
        let _ = (&inc2).* 3 in
        let g_kf (u : unit) = inc2 40 in
        g_kf
      in
      let g_kf = h_kf () [@nontail] in
      let r13 = g_kf () in
      (* Packing a local module whose immutable val is addressed inside a closure *)
      let module PM = struct let x = 67 end in
      let h_pack (u : unit) =
        let _ = (&PM.x).* in
        (module PM : VAL_S)
      in
      let packed = h_pack () [@nontail] in
      let module UP = (val packed : VAL_S) in
      let r14 = UP.x in
      (* Regression for Finding #1: let mut fn inside polymorphic function *)
      match test_mut_fn_in_poly 10 (fun n -> Int.add n 5) with
      | (m1, m2) ->
        print_int r1; print_string ":"; print_string r2; print_string ":"; print_int r3; print_string " ";
        print_int r4; print_string ":"; print_string r5; print_string " ";
        print_int r6a; print_string ":"; print_int r6b; print_string " ";
        print_int r7a; print_string ":"; print_int r7b; print_string " ";
        print_int r8; print_string " ";
        print_int r9; print_string " ";
        print_int top_init_addr; print_string " ";
        print_int r10; print_string " ";
        print_int r11; print_string " ";
        print_int r12; print_string " ";
        print_int r13; print_string " ";
        print_int r14; print_string " ";
        print_int m1; print_string ":"; print_int m2; print_endline ""

let%expect_test "readonly_addr_local" =
  test_lets ();
  test_params 9 { f1 = 1; f2 = "two"; f3 = 3; f4 = String.append "fo" "ur"; f5 = 5; f6 = 6 };
  print_int (tail_loop 50000 0); print_endline "";
  test_patterns (A 21);
  test_patterns (B 34);
  test_closures ();
  test_poly_and_jit ()
|}
  in
  let source_file =
    { Source_file.path = "readonly_addr.stag"; contents = source }
  in
  let jit_src =
    Stag_jit.Program_source.create ~expect_tests:true [ source_file ]
  in
  let runtime_codegen =
    { Core_ir.Runtime_codegen.program =
        Stag_jit.Program_source.to_string jit_src
    ; lib = Filename_unix.realpath jit_lib
    }
  in
  (* 1. Treewalk *)
  let tw_out = Buffer.create 256 in
  let tw_driver =
    match
      Driver.check_files
        ~interpreter:Treewalk.interpreter
        ~limits:corpus_limits
        ~output:(Buffer.add_string tw_out)
        [ source_file ]
    with
    | Ok d -> d
    | Error err ->
      raise_s
        [%message "Treewalk check_files failed" (err : Driver.Error.t list)]
  in
  Buffer.clear tw_out;
  Or_error.ok_exn (Driver.eval ~limits:corpus_limits tw_driver);
  List.iter (Driver.checked tw_driver).program.expect_tests ~f:(fun t ->
    Or_error.ok_exn
      (Interpreter.run_expect_test
         (Driver.interpreter tw_driver)
         t
         ~on_expect:(fun _ -> ())));
  let tw_stdout = Buffer.contents tw_out in
  (* 2. Runtime_eval (direct execution) + Core IR lowering *)
  let rt_out = Buffer.create 256 in
  let rt_driver =
    Driver.check_files
      ~interpreter:Runtime_eval.interpreter
      ~limits:corpus_limits
      ~output:(Buffer.add_string rt_out)
      [ source_file ]
    |> Result.ok
    |> Option.value_exn
  in
  Buffer.clear rt_out;
  Or_error.ok_exn (Driver.eval ~limits:corpus_limits rt_driver);
  List.iter (Driver.checked rt_driver).program.expect_tests ~f:(fun t ->
    Or_error.ok_exn
      (Interpreter.run_expect_test
         (Driver.interpreter rt_driver)
         t
         ~on_expect:(fun _ -> ())));
  let rt_stdout = Buffer.contents rt_out in
  let rt = Runtime_eval.of_interpreter (Driver.interpreter rt_driver) in
  let prog =
    Exn.protect
      ~finally:(fun () -> Runtime_eval.destroy rt)
      ~f:(fun () ->
        Core_ir.Lower.of_lower
          (Runtime_eval.lower rt)
          ~state:(Runtime_eval.runtime_state rt)
          ~toplevels:(Driver.eval_order rt_driver)
          ~extra_exprs:(Stag_jit.Program_source.extra_exprs jit_src rt_driver)
          ~runtime_codegen
          ()
        |> Or_error.ok_exn)
  in
  Or_error.ok_exn (Core_ir.Verify.check_program prog);
  (* 3. Native C runtime + Stag runtime at O0 and O2 with JIT *)
  let o0 =
    compile_and_run_both_programs
      ~opt_level:Llvm.Opt_level.O0
      ~runtime_codegen:true
      prog
  in
  let o2 =
    compile_and_run_both_programs
      ~opt_level:Llvm.Opt_level.O2
      ~runtime_codegen:true
      prog
  in
  let tw_matches_rt = String.equal tw_stdout rt_stdout in
  let tw_matches_o0 = String.equal tw_stdout o0.stdout in
  let o0_matches_o2 = Run_result.equal o0 o2 in
  print_s
    [%message
      (tw_matches_rt : bool)
        (tw_matches_o0 : bool)
        (o0_matches_o2 : bool)
        (o0 : Run_result.t)];
  [%expect
    {|
    ((tw_matches_rt true) (tw_matches_o0 true) (o0_matches_o2 true)
     (o0
      ((exit_code 0)
       (stdout
         "42 10:hello:20 4 3 4 99\
        \n9:four:6\
        \n50000\
        \n14 21 58 66 91\
        \n14 34 58 66 91\
        \n35 1:glob 8:nest 16 10 123 35 6 10->15\
        \n77:poly:88 1:mode 15:4 15:5 42 123 42 3 22 30 42 67 15:15\
        \n")
       (stderr ""))))
    |}]
;;

let%expect_test "native parity: deferred closures and polymorphic values \
                 materialized across regions"
  =
  let source =
    {|
let apply2 fn = fn 1 2

let call_with fn x =
  let _ = apply2 (fun a b -> "dummy") [@nontail] in
  fn x

let known_fn_nested (x : int) : string =
  let g (v : int) : string = String.append "known-" (Int.to_string v) in
  let h (y : int) : string = call_with g y in
  let e = h x in
  e

let self_fn_tail (x : int) : string =
  let g (v : int) : string =
    match Int.equal v 0 with
    | true -> "self-ok"
    | false -> call_with g 0
  in
  let e = g x in
  e

let known_fn_inner_region (x : int) : string =
  let g (v : int) : string = String.append "g1-" (Int.to_string v) in
  let g2 (v : int) : string = String.append "g2-" (Int.to_string v) in
  let mut k @ local = g in
  region_ (
    k <- g2
  );
  let _ = apply2 (fun a b -> "dummy") [@nontail] in
  k x [@nontail]

let generic_fn_heap_cap (x : int) (msg : string) : string =
  let g (v : 'a) : string = msg in
  let h (y : int) : string = call_with g y in
  let e = h x in
  e

let generic_fn_local_cap (x : int) : string =
  let local_box @ local = Box.make 42 in
  let g (v : 'a) : string =
    String.append "local-" (Int.to_string local_box.*)
  in
  let h (y : int) : string = call_with g y in
  let e = h x in
  e

let generic_value_nested (x : int) : string =
  let g = fun (v : 'a) -> "gval-ok" in
  let h (y : int) : string = call_with g y in
  let e = h x in
  e

let generic_fn_local_inner_region (x : int) : string =
  let local_box @ local = Box.make x in
  let g1 (v : 'a) : string = String.append "r1-" (Int.to_string local_box.*) in
  let g2 (v : 'a) : string = String.append "r2-" (Int.to_string local_box.*) in
  let mut k @ local = g1 in
  region_ (
    k <- g2
  );
  let _ = apply2 (fun a b -> "dummy") [@nontail] in
  k x [@nontail]

let main =
  print_endline (known_fn_nested 7);
  print_endline (self_fn_tail 1);
  print_endline (known_fn_inner_region 9);
  print_endline (generic_fn_heap_cap 42 "heap-cap");
  print_endline (generic_fn_local_cap 42);
  print_endline (generic_value_nested 42);
  print_endline (generic_fn_local_inner_region 11)
|}
  in
  let tw_out, tw_err = run_treewalk_source source in
  let native = compile_and_run_both_sources source in
  let tw_err = Option.is_some tw_err in
  let exact_stdout_match = String.equal tw_out native.stdout in
  print_s
    [%message
      (tw_err : bool) (exact_stdout_match : bool) (native : Run_result.t)];
  [%expect
    {|
    ((tw_err false) (exact_stdout_match true)
     (native
      ((exit_code 0)
       (stdout
         "known-7\
        \nself-ok\
        \ng2-9\
        \nheap-cap\
        \nlocal-42\
        \ngval-ok\
        \nr2-11\
        \n")
       (stderr ""))))
    |}]
;;
