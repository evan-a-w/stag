open! Import
module Error_sink = Stag_typecheck.Error_sink
module Component = Stag_typecheck.Component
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

let error name =
  Typecheck_error.create
    ~loc:Loc.none
    (Duplicate_toplevel (Canonical_name.toplevel name))
;;

let%expect_test "[retract] drops only errors reported or muted since the mark" =
  let program = program () in
  let muted name =
    Program_env.with_muted program true ~f:(fun () ->
      Program_env.report program (error name))
  in
  ignore
    (Program_env.report program (error "reported before")
     : Error_sink.Reported.t);
  ignore (muted "muted before" : Error_sink.Reported.t);
  let since = Program_env.mark program in
  ignore (muted "muted after" : Error_sink.Reported.t);
  ignore
    (Program_env.report program (error "reported after")
     : Error_sink.Reported.t);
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
      Program_env.report program (error "muted"))
  in
  let after_muted = Program_env.reported_since program ~since:mark in
  let reported = Program_env.report program (error "reported") in
  let already = Typecheck_error.already_reported reported in
  let explained = Program_env.report program already in
  let alias =
    Program_env.report
      program
      (Typecheck_error.create
         ~loc:Loc.none
         (Alias_unresolvable (Stag_types.Module_path.program [ Name "M" ])))
  in
  print_s
    [%sexp
      { nothing : Error_sink.Reported.t option
      ; muted : Error_sink.Reported.t
      ; after_muted : Error_sink.Reported.t option
      ; reported : Error_sink.Reported.t
      ; explained : Error_sink.Reported.t
      ; alias : Error_sink.Reported.t
      ; since : Error_sink.Reported.t option =
          Program_env.reported_since program ~since:mark
      ; shown : Typecheck_error.t list = Program_env.errors program
      ; muted_shown : Typecheck_error.t list = Program_env.muted_errors program
      ; dangling : Error_sink.Reported.t list =
          List.map (Program_env.dangling_explanations program) ~f:snd
      }];
  [%expect
    {|
    ((nothing ()) (muted (Assumed Instance_code)) (after_muted ())
     (reported (Report 1)) (explained (Report 1)) (alias (Assumed Alias_check))
     (since ((Assumed Alias_check))) (shown ((Duplicate_toplevel reported)))
     (muted_shown ((Duplicate_toplevel muted))) (dangling ()))
    |}]
;;

let%expect_test "an error explained by a report dropped since is dangling" =
  let program = program () in
  let explain reported =
    ignore
      (Program_env.report program (Typecheck_error.already_reported reported)
       : Error_sink.Reported.t)
  in
  (* Retracted. *)
  let since = Program_env.mark program in
  let retracted = Program_env.report program (error "retracted") in
  Program_env.retract program ~since ~f:(fun _ -> true);
  explain retracted;
  (* Forgotten by [isolated]. *)
  let isolated, returned =
    Program_env.isolated program ~f:(fun () ->
      Program_env.report program (error "isolated"))
  in
  explain isolated;
  (* Of a component abandoned. *)
  let component = Component.create () in
  let abandoned = Program_env.report program ~component (error "abandoned") in
  Component.abandon component;
  explain abandoned;
  (* Kept: not dangling. *)
  explain (Program_env.report program (error "kept"));
  print_s
    [%sexp
      { retracted : Error_sink.Reported.t
      ; isolated : Error_sink.Reported.t
      ; returned : Typecheck_error.t list
      ; abandoned : Error_sink.Reported.t
      ; shown : Typecheck_error.t list = Program_env.errors program
      ; dangling : Error_sink.Reported.t list =
          List.map (Program_env.dangling_explanations program) ~f:snd
      }];
  [%expect
    {|
    ((retracted (Report 1)) (isolated (Report 3))
     (returned ((Duplicate_toplevel isolated))) (abandoned (Report 5))
     (shown ((Duplicate_toplevel kept)))
     (dangling ((Report 1) (Report 3) (Report 5))))
    |}]
;;

let%expect_test "a witness of another program's check is foreign to this one's" =
  let unit_program = program ()
  and program = program () in
  let of_unit = Program_env.report unit_program (error "of the unit") in
  (* Numbered as this program's first report, but not of it. *)
  let explained =
    Program_env.report program (Typecheck_error.already_reported of_unit)
  in
  Program_env.note_explained program ~loc:Loc.none of_unit;
  print_s
    [%sexp
      { of_unit : Error_sink.Reported.t
      ; explained : Error_sink.Reported.t
      ; dangling : Error_sink.Reported.t list =
          List.map (Program_env.dangling_explanations program) ~f:snd
      }];
  [%expect
    {| ((of_unit (Report 1)) (explained (Assumed Imported_unit)) (dangling ())) |}]
;;

let%expect_test "a witness noted is checked" =
  let program = program () in
  let component = Component.create () in
  let abandoned = Program_env.report program ~component (error "abandoned") in
  Component.abandon component;
  Program_env.note_explained program ~loc:Loc.none abandoned;
  let dangling () =
    List.map (Program_env.dangling_explanations program) ~f:snd
  in
  print_s [%sexp (dangling () : Error_sink.Reported.t list)];
  [%expect {| ((Report 1)) |}]
;;

let%expect_test "a witness dropped, then replaced by a report again, is not" =
  let sink = Error_sink.create () in
  let since = Error_sink.mark sink in
  let first = Error_sink.report sink "first" in
  Error_sink.retain sink ~since ~f:(fun _ -> false);
  let dropped = Error_sink.dropped sink first in
  (* As a splice of a functor's body failing again, once checked again. *)
  let again = Error_sink.report sink "again" in
  Error_sink.replace sink ~old:first ~by:again;
  print_s
    [%sexp
      { dropped : bool
      ; resolved : Error_sink.Reported.t = Error_sink.resolve sink first
      ; dropped_after : bool = Error_sink.dropped sink first
      }];
  [%expect {| ((dropped true) (resolved (Report 2)) (dropped_after false)) |}]
;;

let%expect_test "replacing in both directions forms no cycle" =
  let sink = Error_sink.create () in
  let x = Error_sink.report sink "x" in
  let y = Error_sink.report sink "y" in
  Error_sink.replace sink ~old:x ~by:y;
  Error_sink.replace sink ~old:y ~by:x;
  print_s
    [%sexp
      { x : Error_sink.Reported.t = Error_sink.resolve sink x
      ; y : Error_sink.Reported.t = Error_sink.resolve sink y
      }];
  [%expect {| ((x (Report 2)) (y (Report 2))) |}]
;;
