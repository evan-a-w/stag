Expect tests compiled to a native binary, with -compiled.

  $ cat > t.stag <<'EOF'
  > let unit = print_endline "toplevel"
  > 
  > let%expect_test "passes" =
  >   print_endline "hello";
  >   [%expect {| hello |}]
  > 
  > let%expect_test "fails" =
  >   print_endline "a";
  >   [%expect {| b |}];
  >   print_endline "trailing"
  > 
  > exception Boom of string
  > 
  > let%expect_test "raises" =
  >   print_endline "before";
  >   raise (Boom "bang")
  > 
  > let%expect_test "after raising" =
  >   print_endline "x";
  >   [%expect {| x |}]
  > EOF

The output, diagnostics and corrections are as interpreted, except that errors
are located at their tests, as the binary doesn't know where they were raised.

  $ stag test t.stag
  toplevel
  File "t.stag", line 16, characters 2-21:
  16 |   raise (Boom "bang")
         ^^^^^^^^^^^^^^^^^^^
  Error: Expect test "raises" failed: Uncaught exception T.Boom "bang"
  Output since the last [%expect]:
    before
  --- t.stag
  +++ t.stag.corrected
  @@ -6,8 +6,9 @@
   
   let%expect_test "fails" =
     print_endline "a";
  -  [%expect {| b |}];
  -  print_endline "trailing"
  +  [%expect {| a |}];
  +  print_endline "trailing";
  +  [%expect {| trailing |}]
   
   exception Boom of string
   
  2 of 4 test(s) failed
  [1]
  $ mv t.stag.corrected interpreted.corrected
  $ stag test -compiled t.stag
  toplevel
  File "t.stag", line 14, characters 16-24:
  14 | let%expect_test "raises" =
                       ^^^^^^^^
  Error: Expect test "raises" failed: Uncaught exception T.Boom "bang"
  Output since the last [%expect]:
    before
  --- t.stag
  +++ t.stag.corrected
  @@ -6,8 +6,9 @@
   
   let%expect_test "fails" =
     print_endline "a";
  -  [%expect {| b |}];
  -  print_endline "trailing"
  +  [%expect {| a |}];
  +  print_endline "trailing";
  +  [%expect {| trailing |}]
   
   exception Boom of string
   
  2 of 4 test(s) failed
  [1]
  $ cmp t.stag.corrected interpreted.corrected

The binary is cached in _stag/compiled by the digest of the program and the
options, so running again doesn't build it again, and another runtime or
optimisation level builds another.

  $ ls _stag/compiled | wc -l | tr -d ' '
  1
  $ stag test -compiled -O 0 t.stag > /dev/null 2>&1
  [1]
  $ ls _stag/compiled | wc -l | tr -d ' '
  1
  $ stag test -compiled -runtime stag -O 2 t.stag 2>&1 | tail -1
  2 of 4 test(s) failed
  $ ls _stag/compiled | wc -l | tr -d ' '
  2

Promoting corrects the file, after which the tests pass but for the exception.

  $ stag test -compiled -promote t.stag > /dev/null 2>&1
  [1]
  $ stag test -compiled t.stag
  toplevel
  File "t.stag", line 15, characters 16-24:
  15 | let%expect_test "raises" =
                       ^^^^^^^^
  Error: Expect test "raises" failed: Uncaught exception T.Boom "bang"
  Output since the last [%expect]:
    before
  1 of 4 test(s) failed
  [1]

A test that crashes the binary, exits or takes longer than -time-limit fails,
with its output up to then, and the tests after it run in a new binary. -fuel
and -max-depth don't apply to compiled tests.

  $ cat > crash.stag <<'EOF'
  > let unit = print_endline "toplevel, printed once"
  > 
  > let%expect_test "first" =
  >   print_endline "one";
  >   [%expect {| one |}]
  > 
  > let%expect_test "crashes" =
  >   print_endline "about to crash";
  >   Unsafe.Raw_ptr.store_i64 (Unsafe.Raw_ptr.of_int 8) 0 1;
  >   print_endline "unreachable"
  > 
  > let%expect_test "exits" =
  >   print_endline "bye";
  >   exit 3
  > 
  > let spin n = spin n
  > 
  > let%expect_test "loops" =
  >   print_endline "spinning";
  >   spin 0
  > 
  > let count n =
  >   let go i acc = match Int.equal i n with
  >     | true -> acc
  >     | false -> go (Int.add i 1) (Int.add acc i)
  >   in
  >   go 0 0
  > 
  > let%expect_test "last" =
  >   print_int (count 100000);
  >   [%expect {| 4999950000 |}]
  > EOF
  $ stag test -compiled -time-limit 1s -fuel 1000 crash.stag
  toplevel, printed once
  File "crash.stag", line 7, characters 16-25:
  7 | let%expect_test "crashes" =
                      ^^^^^^^^^
  Error: Expect test "crashes" failed: Crashed: killed by sigsegv
  Output since the last [%expect]:
    about to crash
  File "crash.stag", line 12, characters 16-23:
  12 | let%expect_test "exits" =
                       ^^^^^^^
  Error: Expect test "exits" failed: Exited with code 3
  Output since the last [%expect]:
    bye
  File "crash.stag", line 18, characters 16-23:
  18 | let%expect_test "loops" =
                       ^^^^^^^
  Error: Expect test "loops" failed: Time limit exceeded: evaluation took more than 1s
  Output since the last [%expect]:
    spinning
  3 of 5 test(s) failed
  [1]

The same if the host starts with stdin and stdout closed, which the runner's
descriptors then take.

  $ stag test -compiled -time-limit 1s crash.stag 2>&1 <&- >&- | grep Error
  Error: Expect test "crashes" failed: Crashed: killed by sigsegv
  Error: Expect test "exits" failed: Exited with code 3
  Error: Expect test "loops" failed: Time limit exceeded: evaluation took more than 1s

A toplevel that fails fails the run.

  $ cat > toplevel.stag <<'EOF'
  > exception Early
  > 
  > let unit = print_endline "starting"
  > 
  > let x = raise Early
  > 
  > let%expect_test "never" = [%expect {| |}]
  > EOF
  $ stag test -compiled toplevel.stag
  starting
  Error: Uncaught exception Toplevel.Early
  [1]

So does one that takes longer than -time-limit, as interpreted.

  $ cat > slow_toplevel.stag <<'EOF'
  > let spin n = spin n
  > 
  > let unit = print_endline "starting"
  > 
  > let x = spin 0
  > 
  > let%expect_test "never" = [%expect {| |}]
  > EOF
  $ stag test -time-limit 1s slow_toplevel.stag
  starting
  File "slow_toplevel.stag", line 1, characters 13-19:
  1 | let spin n = spin n
                   ^^^^^^
  Error: Time limit exceeded: evaluation took more than 1s
  [1]
  $ stag test -compiled -time-limit 1s slow_toplevel.stag
  starting
  Error: Time limit exceeded: evaluation took more than 1s
  [1]

Output without a newline is taken by the next [%expect], and an [%expect] run
several times takes each output, as interpreted.

  $ cat > points.stag <<'EOF'
  > let%expect_test "no newline" =
  >   print_string "partial";
  >   [%expect {| |}];
  >   print_string "a";
  >   print_string "b";
  >   [%expect {| ab |}]
  > 
  > let%expect_test "in a loop" =
  >   let go i = match Int.equal i 3 with
  >     | true -> ()
  >     | false ->
  >       print_int i;
  >       [%expect {| 0 |}];
  >       go (Int.add i 1)
  >   in
  >   go 0
  > 
  > let mut saved = fun (_ : unit) -> ()
  > 
  > let%expect_test "saves an [%expect]" =
  >   saved <- (fun (_ : unit) -> print_endline "saved"; [%expect {| |}])
  > 
  > let%expect_test "runs another test's [%expect]" =
  >   saved ();
  >   print_endline "after"
  > EOF
  $ stag test points.stag
  File "points.stag", line 13, characters 15-22:
  13 |       [%expect {| 0 |}];
                      ^^^^^^^
  Error: Expect test "in a loop": this [%expect] was reached with different outputs:
  Output 1:
    0
  Output 2:
    1
  Output 3:
    2
  --- points.stag
  +++ points.stag.corrected
  @@ -1,6 +1,6 @@
   let%expect_test "no newline" =
     print_string "partial";
  -  [%expect {| |}];
  +  [%expect {| partial |}];
     print_string "a";
     print_string "b";
     [%expect {| ab |}]
  @@ -18,8 +18,9 @@
   let mut saved = fun (_ : unit) -> ()
   
   let%expect_test "saves an [%expect]" =
  -  saved <- (fun (_ : unit) -> print_endline "saved"; [%expect {| |}])
  +  saved <- (fun (_ : unit) -> print_endline "saved"; [%expect {| saved |}])
   
   let%expect_test "runs another test's [%expect]" =
     saved ();
  -  print_endline "after"
  +  print_endline "after";
  +  [%expect {| after |}]
  3 of 4 test(s) failed
  [1]
  $ mv points.stag.corrected interpreted.corrected
  $ stag test -compiled points.stag
  File "points.stag", line 13, characters 15-22:
  13 |       [%expect {| 0 |}];
                      ^^^^^^^
  Error: Expect test "in a loop": this [%expect] was reached with different outputs:
  Output 1:
    0
  Output 2:
    1
  Output 3:
    2
  --- points.stag
  +++ points.stag.corrected
  @@ -1,6 +1,6 @@
   let%expect_test "no newline" =
     print_string "partial";
  -  [%expect {| |}];
  +  [%expect {| partial |}];
     print_string "a";
     print_string "b";
     [%expect {| ab |}]
  @@ -18,8 +18,9 @@
   let mut saved = fun (_ : unit) -> ()
   
   let%expect_test "saves an [%expect]" =
  -  saved <- (fun (_ : unit) -> print_endline "saved"; [%expect {| |}])
  +  saved <- (fun (_ : unit) -> print_endline "saved"; [%expect {| saved |}])
   
   let%expect_test "runs another test's [%expect]" =
     saved ();
  -  print_endline "after"
  +  print_endline "after";
  +  [%expect {| after |}]
  3 of 4 test(s) failed
  [1]
  $ cmp points.stag.corrected interpreted.corrected

With -differential, the tests run both interpreted and compiled, corrected as
interpreted, and where they differ is an error, eg. as -fuel limits only the
interpreter.

  $ stag test -differential t.stag
  toplevel
  File "t.stag", line 17, characters 2-21:
  17 |   raise (Boom "bang")
         ^^^^^^^^^^^^^^^^^^^
  Error: Expect test "raises" failed: Uncaught exception T.Boom "bang"
  Output since the last [%expect]:
    before
  1 of 4 test(s) failed
  [1]
  $ cat > fuel.stag <<'EOF'
  > let count n =
  >   let go i acc = match Int.equal i n with
  >     | true -> acc
  >     | false -> go (Int.add i 1) (Int.add acc i)
  >   in
  >   go 0 0
  > 
  > let%expect_test "counts" =
  >   print_int (count 100000);
  >   [%expect {| 4999950000 |}]
  > EOF
  $ stag test -differential fuel.stag
  $ stag test -differential -fuel 1000 fuel.stag
  File "fuel.stag", line 4, characters 15-47:
  4 |     | false -> go (Int.add i 1) (Int.add acc i)
                     ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Error: Expect test "counts" failed: Out of fuel: evaluation took more than 1000 steps
  File "fuel.stag", line 8, characters 16-24:
  8 | let%expect_test "counts" =
                      ^^^^^^^^
  Error: Expect test "counts" differs compiled:
  Interpreted:
  ((mismatches ()) (different_outputs ())
   (error ("Out of fuel: evaluation took more than 1000 steps"))
   (output_before_error ""))
  Compiled:
  ((mismatches ()) (different_outputs ()) (error ()) (output_before_error ""))
  1 of 1 test(s) failed
  1 difference(s) between compiled and interpreted
  [1]

-runtime and -O need -compiled or -differential, which are exclusive.

  $ stag test -O 1 t.stag 2>&1 | head -3
  Error parsing command line:
  
    (Failure "-runtime and -O need -compiled or -differential")
  $ stag test -compiled -differential t.stag 2>&1 | head -3
  Error parsing command line:
  
    Cannot pass more than one of these:

stag-build test takes the same flags, caching binaries in _stag/compiled.

  $ mkdir project && cd project
  $ touch stag-project
  $ mkdir lib
  $ echo '(library (name lib))' > lib/stag
  $ cat > lib/a.stag <<'EOF'
  > let%expect_test "ok" =
  >   print_endline "hi";
  >   [%expect {| hi |}]
  > 
  > let%expect_test "wrong" =
  >   print_endline "yo";
  >   [%expect {| no |}]
  > EOF
  $ stag-build test -compiled -runtime stag
  --- lib/a.stag
  +++ _stag/lib/a.stag.corrected
  @@ -4,4 +4,4 @@
   
   let%expect_test "wrong" =
     print_endline "yo";
  -  [%expect {| no |}]
  +  [%expect {| yo |}]
  lib: 1 of 2 test(s) failed
  [1]
  $ ls _stag/compiled | wc -l | tr -d ' '
  1
  $ stag-build promote 2> /dev/null
  $ stag-build test -differential
