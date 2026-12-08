open! Import
module Program_env = Stag_typecheck.Program_env
module Type_env = Stag_typecheck.Type_env

let program () =
  let stamps = Stamp_counter.create () in
  let fresh = Fresh.create () in
  Program_env.create
    ~type_env:(fun program ->
      Type_env.create
        fresh
        ~report:(fun error ->
          Program_env.report_declaration (force program) error)
        ~evaluate_splice:(fun _ _ ~loc:_ -> assert false)
        ~on_type_decl:(fun ~name:_ ~decl:_ -> ()))
    ~stamps
    ~modes:(Fresh.modes fresh)
    ~const_toplevels:false
    ~compile_time_c_calls:Compile_time_c_calls.none
    (Interpreter.create Stag_runtime_eval.interpreter ~stamps)
;;

let error name = Typecheck_error.create ~loc:Loc.none (Duplicate_toplevel name)

let%expect_test "[retract] drops only errors reported or muted since the mark" =
  let program = program () in
  let muted name =
    Program_env.with_muted program true ~f:(fun () ->
      Program_env.report program (error name))
  in
  Program_env.report program (error "reported before");
  muted "muted before";
  let since = Program_env.mark program in
  muted "muted after";
  Program_env.report program (error "reported after");
  Program_env.retract program ~since ~f:(fun _ -> true);
  print_s
    [%sexp
      { reported : Typecheck_error.t list = Program_env.errors program
      ; muted : Typecheck_error.t list = Program_env.muted_errors program
      }];
  [%expect
    {|
    ((reported ((Duplicate_toplevel "reported before")))
     (muted ((Duplicate_toplevel "muted before"))))
    |}]
;;

let%expect_test "reporting gives a witness, which [Already_reported] carries" =
  let program = program () in
  let mark = Program_env.mark program in
  let nothing = Program_env.reported_since program ~since:mark in
  let muted =
    Program_env.with_muted program true ~f:(fun () ->
      Program_env.report_reported program (error "muted"))
  in
  let after_muted = Program_env.reported_since program ~since:mark in
  let reported = Program_env.report_reported program (error "reported") in
  let already = Typecheck_error.already_reported reported in
  Program_env.report program already;
  print_s
    [%sexp
      { nothing : Stag_typecheck.Error_sink.Reported.t option
      ; muted : Stag_typecheck.Error_sink.Reported.t
      ; after_muted : Stag_typecheck.Error_sink.Reported.t option
      ; since : Stag_typecheck.Error_sink.Reported.t option =
          Program_env.reported_since program ~since:mark
      ; already : Typecheck_error.t
      ; shown : Typecheck_error.t list = Program_env.errors program
      ; muted_shown : Typecheck_error.t list = Program_env.muted_errors program
      }];
  [%expect {|
    ((nothing ()) (muted Reported) (after_muted ()) (since (Reported))
     (already (Already_reported Reported))
     (shown ((Duplicate_toplevel reported)))
     (muted_shown ((Duplicate_toplevel muted))))
    |}]
;;
