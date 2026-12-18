Expect tests compiled to JavaScript and run by node, with -js. The output,
diagnostics and corrections are as -compiled's.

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
  $ stag test -compiled t.stag > compiled.out 2>&1
  [1]
  $ mv t.stag.corrected compiled.corrected
  $ stag test -js t.stag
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
  $ cmp t.stag.corrected compiled.corrected
  $ stag test -js t.stag > js.out 2>&1
  [1]
  $ cmp js.out compiled.out

A test that exits or takes longer than -time-limit fails, with
its output up to then, and the tests after it run in a new process, after the
toplevel again (whose output is printed once).

  $ cat > crash.stag <<'EOF'
  > let unit = print_endline "toplevel, printed once"
  > 
  > let%expect_test "first" =
  >   print_endline "one";
  >   [%expect {| one |}]
  > 
  > let%expect_test "out of bounds" =
  >   print_endline "about to fail";
  >   let a = [| 1 |] in
  >   print_int (Array.get a 5);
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
  > let%expect_test "last" =
  >   print_endline "last";
  >   [%expect {| last |}]
  > EOF
  $ stag test -js -time-limit 1s crash.stag
  toplevel, printed once
  File "crash.stag", line 7, characters 16-31:
  7 | let%expect_test "out of bounds" =
                      ^^^^^^^^^^^^^^^
  Error: Expect test "out of bounds" failed: Uncaught exception Invalid_argument "index out of bounds"
  Output since the last [%expect]:
    about to fail
  File "crash.stag", line 13, characters 16-23:
  13 | let%expect_test "exits" =
                       ^^^^^^^
  Error: Expect test "exits" failed: Exited with code 3
  Output since the last [%expect]:
    bye
  File "crash.stag", line 19, characters 16-23:
  19 | let%expect_test "loops" =
                       ^^^^^^^
  Error: Expect test "loops" failed: Time limit exceeded: evaluation took more than 1s
  Output since the last [%expect]:
    spinning
  3 of 5 test(s) failed
  [1]

Output without a newline is taken by the next [%expect], and an [%expect] run
several times takes each output, as compiled.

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
  $ stag test -compiled points.stag > compiled.out 2>&1
  [1]
  $ mv points.stag.corrected compiled.corrected
  $ stag test -js points.stag > js.out 2>&1
  [1]
  $ cmp js.out compiled.out
  $ cmp points.stag.corrected compiled.corrected

Tests run coroutines, as the program does.

  $ cat > co.stag <<'EOF'
  > let gen (n : int) : (unit =[int]=> unit)[_] =
  >   fun (_ : unit) => (yield n; yield (Int.add n 1); ())
  > 
  > let%expect_test "coroutine" =
  >   let mut co = gen 10 in
  >   let go (_ : unit) =
  >     match resume (&co) () with
  >     | Yield x -> print_endline (Int.to_string x); go ()
  >     | Return () -> print_endline "done"
  >   in
  >   go ();
  >   [%expect {|
  >     10
  >     11
  >     done
  >     |}]
  > EOF
  $ stag test -js co.stag

An engine failure in a test (here, JavaScript's stack overflowing) fails that
test, said without the engine's stack trace, and the tests after it still run.

  $ cat > so.stag <<'EOF'
  > let deep (x : int) : int =
  >   let go (n : int) : int = Int.add 1 (go (Int.add n 1)) in
  >   go x
  > 
  > let%expect_test "overflows" =
  >   print_endline "before";
  >   print_int (deep 0)
  > 
  > let%expect_test "after" =
  >   print_endline "still runs";
  >   [%expect {| still runs |}]
  > EOF
  $ stag test -js so.stag
  File "so.stag", line 5, characters 16-27:
  5 | let%expect_test "overflows" =
                      ^^^^^^^^^^^
  Error: Expect test "overflows" failed: Stack overflow (exited with code 70)
  Output since the last [%expect]:
    before
  1 of 2 test(s) failed
  [1]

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
  $ stag test -js toplevel.stag
  starting
  Error: Uncaught exception Toplevel.Early (exited with code 2)
  [1]

-runtime and -O are for native binaries only, and -js excludes -compiled.

  $ stag test -js -O 1 t.stag 2>&1 | head -3
  Error parsing command line:
  
    (Failure "-runtime and -O need -compiled or -differential")
  $ stag test -js -compiled t.stag 2>&1 | head -3
  Error parsing command line:
  
    Cannot pass more than one of these:

stag-build test takes -js too, importing the stanzas' (js_externals). A stanza
with (compiled_only) runs its tests with -js, as with -compiled.

  $ mkdir project && cd project
  $ touch stag-project
  $ mkdir lib slow
  $ echo '(library (name lib) (js_externals ext.mjs))' > lib/stag
  $ cat > lib/ext.mjs <<'EOF'
  > export function answer() { return 42; }
  > EOF
  $ cat > lib/a.stag <<'EOF'
  > external answer : unit -> int = "answer" [@@js]
  > 
  > let%expect_test "external" =
  >   print_int (answer ());
  >   [%expect {| 42 |}]
  > 
  > let%expect_test "wrong" =
  >   print_endline "yo";
  >   [%expect {| no |}]
  > EOF
  $ echo '(test (name slow) (compiled_only))' > slow/stag
  $ cat > slow/slow.stag <<'EOF'
  > let%expect_test "slow" =
  >   print_endline "ran";
  >   [%expect {| not ran |}]
  > EOF
  $ stag-build test -js
  --- lib/a.stag
  +++ _stag/lib/a.stag.corrected
  @@ -6,4 +6,4 @@
   
   let%expect_test "wrong" =
     print_endline "yo";
  -  [%expect {| no |}]
  +  [%expect {| yo |}]
  lib: 1 of 2 test(s) failed
  --- slow/slow.stag
  +++ _stag/slow/slow.stag.corrected
  @@ -1,3 +1,3 @@
   let%expect_test "slow" =
     print_endline "ran";
  -  [%expect {| not ran |}]
  +  [%expect {| ran |}]
  slow: 1 of 1 test(s) failed
  [1]
  $ stag-build test
  File "lib/a.stag", line 4, characters 12-23:
  4 |   print_int (answer ());
                  ^^^^^^^^^^^
  Error: Expect test "external" failed: JS external "answer" cannot be called outside the JS backend
  --- lib/a.stag
  +++ _stag/lib/a.stag.corrected
  @@ -6,4 +6,4 @@
   
   let%expect_test "wrong" =
     print_endline "yo";
  -  [%expect {| no |}]
  +  [%expect {| yo |}]
  lib: 2 of 2 test(s) failed
  slow: tests skipped: (compiled_only) runs them with -compiled or -js only
  [1]
