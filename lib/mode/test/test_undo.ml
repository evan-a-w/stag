open! Import
module Undo = Private.Undo

let%expect_test "undo" =
  let r = ref 0 in
  let set x =
    let old = !r in
    Undo.record (fun () -> r := old);
    r := x
  in
  let run f =
    let result = Undo.atomically f in
    print_s [%message "" (result : (unit, string) Result.t) ~r:(!r : int)]
  in
  run (fun () ->
    set 1;
    Ok ());
  run (fun () ->
    set 2;
    Error "failed");
  (* Only the inner, failing, part is undone. *)
  run (fun () ->
    set 3;
    let (_ : (unit, string) Result.t) =
      Undo.atomically (fun () ->
        set 4;
        Error "inner failed")
    in
    Ok ());
  [%expect
    {|
    ((result (Ok ())) (r 1))
    ((result (Error failed)) (r 1))
    ((result (Ok ())) (r 3))
    |}];
  (match
     Undo.atomically (fun () ->
       set 5;
       let (_ : (unit, string) Result.t) =
         Undo.atomically (fun () ->
           set 6;
           failwith "raised")
       in
       Ok ())
   with
   | (_ : (unit, string) Result.t) -> print_endline "no exception"
   | exception exn -> print_s [%message "" (exn : exn) ~r:(!r : int)]);
  (* Outside [atomically] again. *)
  Expect_test_helpers_core.require_does_raise (fun () -> set 7);
  [%expect
    {|
    ((exn (Failure raised)) (r 3))
    "Assert_failure lib/mode/src/undo.ml:63:2"
    |}]
;;

let%expect_test "atomically_exn" =
  let r = ref 0 in
  let set x =
    let old = !r in
    Undo.record (fun () -> r := old);
    r := x
  in
  let returned =
    Undo.atomically_exn (fun () ->
      set 1;
      "returned")
  in
  print_s [%message returned ~r:(!r : int)];
  (match
     Undo.atomically_exn (fun () ->
       set 2;
       failwith "raised")
   with
   | () -> print_endline "no exception"
   | exception exn -> print_s [%message "" (exn : exn) ~r:(!r : int)]);
  (* Its changes are undone with a failing [atomically] around it. *)
  let result =
    Undo.atomically (fun () ->
      Undo.atomically_exn (fun () -> set 3);
      Error "outer failed")
  in
  print_s [%message "" (result : (unit, string) Result.t) ~r:(!r : int)];
  [%expect
    {|
    (returned (r 1))
    ((exn (Failure raised)) (r 1))
    ((result (Error "outer failed")) (r 1))
    |}]
;;

let%expect_test "permanent and when_settled" =
  let r = ref 0 in
  let cached = ref 0 in
  let change cell x =
    Undo.change
      ~undo:
        (let old = !cell in
         fun () -> cell := old)
      (fun () -> cell := x)
  in
  let show what =
    print_s [%message what ~r:(!r : int) ~cached:(!cached : int)]
  in
  let result =
    Undo.atomically (fun () ->
      change r 1;
      Undo.permanent (fun () ->
        change cached 1;
        (* Its own groups still undo their changes. *)
        ignore
          (Undo.atomically (fun () ->
             change cached 2;
             Error ())
           : (unit, unit) Result.t);
        Undo.when_settled (fun () -> show "settled");
        (* Not under [atomically] here, but within one. *)
        Undo.assert_not_atomic "in permanent");
      show "after permanent";
      Error ())
  in
  print_s [%message (result : (unit, unit) Result.t)];
  show "rolled back";
  Undo.when_settled (fun () -> show "settled at once");
  [%expect
    {|
    ("after permanent" (r 1) (cached 1))
    (settled (r 0) (cached 1))
    (result (Error ()))
    ("rolled back" (r 0) (cached 1))
    ("settled at once" (r 0) (cached 1))
    |}]
;;

let%expect_test "what is queued until settled all runs, even if one raises" =
  let result =
    Or_error.try_with (fun () ->
      Undo.atomically_exn (fun () ->
        Undo.when_settled (fun () -> print_endline "first");
        Undo.when_settled (fun () -> failwith "second raises");
        Undo.when_settled (fun () -> print_endline "third")))
  in
  print_s [%message (result : unit Or_error.t)];
  Undo.when_settled (fun () -> print_endline "nothing left queued");
  [%expect
    {|
    first
    third
    (result (Error (Failure "second raises")))
    nothing left queued
    |}]
;;

let%expect_test "Scoped.with_value restores on exception and permanent raising \
                 leaves the enclosing group intact"
  =
  let cell = Undo.Scoped.create ~name:"test.exn_cell" ~default:"default" in
  let r = ref 0 in
  let set x =
    let old = !r in
    Undo.record (fun () -> r := old);
    r := x
  in
  let result =
    Undo.atomically (fun () ->
      set 1;
      Undo.Scoped.with_value cell "outer" (fun () ->
        let inner =
          Or_error.try_with (fun () ->
            Undo.Scoped.with_value cell "inner" (fun () ->
              print_s [%message "in inner" ~value:(Undo.Scoped.get cell)];
              failwith "inner raises"))
        in
        print_s
          [%message
            "after inner"
              (inner : unit Or_error.t)
              ~value:(Undo.Scoped.get cell)];
        let permanent =
          Or_error.try_with (fun () ->
            Undo.permanent (fun () ->
              print_s [%message "in permanent" ~value:(Undo.Scoped.get cell)];
              failwith "permanent raises"))
        in
        print_s
          [%message
            "after permanent"
              (permanent : unit Or_error.t)
              ~value:(Undo.Scoped.get cell)];
        (* Still within the group, so its changes are still undone. *)
        set 3;
        Error ()))
  in
  print_s
    [%message
      (result : (unit, unit) Result.t)
        ~r:(!r : int)
        ~value:(Undo.Scoped.get cell)];
  [%expect
    {|
    ("in inner" (value inner))
    ("after inner" (inner (Error (Failure "inner raises"))) (value outer))
    ("in permanent" (value default))
    ("after permanent" (permanent (Error (Failure "permanent raises")))
     (value outer))
    ((result (Error ())) (r 0) (value default))
    |}]
;;

let%expect_test "Scoped values are set aside by permanent and isolated" =
  let cell = Undo.Scoped.create ~name:"test.cell" ~default:"default" in
  let show where = print_s [%message where ~value:(Undo.Scoped.get cell)] in
  show "outside";
  Undo.Scoped.with_value cell "outer" (fun () ->
    show "in outer";
    Undo.permanent (fun () ->
      show "in permanent";
      Undo.Scoped.with_value cell "permanent-inner" (fun () ->
        show "in permanent inner"));
    show "after permanent";
    Undo.isolated (fun () ->
      show "in isolated";
      Undo.Scoped.with_value cell "isolated-inner" (fun () ->
        show "in isolated inner"));
    show "after isolated");
  show "restored";
  [%expect
    {|
    (outside (value default))
    ("in outer" (value outer))
    ("in permanent" (value default))
    ("in permanent inner" (value permanent-inner))
    ("after permanent" (value outer))
    ("in isolated" (value default))
    ("in isolated inner" (value isolated-inner))
    ("after isolated" (value outer))
    (restored (value default))
    |}]
;;

let%expect_test "independent Undo.Session instances do not interfere when \
                 interleaved"
  =
  let s1 = Undo.Session.create () in
  let s2 = Undo.Session.create () in
  let tag = Undo.Scoped.create ~name:"test.session_tag" ~default:"none" in
  let r1 = ref 0 in
  let r2 = ref 0 in
  let set cell x =
    let old = !cell in
    Undo.change ~undo:(fun () -> cell := old) (fun () -> cell := x)
  in
  let res1 =
    Undo.Session.with_session s1 (fun () ->
      Undo.Scoped.with_value tag "s1" (fun () ->
        Undo.atomically (fun () ->
          set r1 10;
          Undo.when_settled (fun () -> print_endline "s1 settled");
          (* Interleave an independent session [s2] right inside [s1]'s atomic
             transaction. *)
          let res2 =
            Undo.Session.with_session s2 (fun () ->
              let seen_tag = Undo.Scoped.get tag in
              Undo.Scoped.with_value tag "s2" (fun () ->
                let ok2 =
                  Undo.atomically (fun () ->
                    set r2 20;
                    Undo.when_settled (fun () -> print_endline "s2 settled");
                    Ok (Undo.Scoped.get tag))
                in
                seen_tag, ok2))
          in
          print_s
            [%message
              "inside s1 after s2"
                ~s1_tag:(Undo.Scoped.get tag)
                (res2 : string * (string, unit) Result.t)
                ~r1:(!r1 : int)
                ~r2:(!r2 : int)];
          Error "s1 rolled back")))
  in
  print_s
    [%message
      "after both"
        (res1 : (unit, string) Result.t)
        ~r1:(!r1 : int)
        ~r2:(!r2 : int)];
  [%expect
    {|
    s2 settled
    ("inside s1 after s2" (s1_tag s1) (res2 (none (Ok s2))) (r1 10) (r2 20))
    s1 settled
    ("after both" (res1 (Error "s1 rolled back")) (r1 0) (r2 20))
    |}]
;;
