stag-build test -j N runs the tests of up to N files at once, each file's in a
process of its own, after the program's toplevel. Diagnostics, diffs and
corrections are as with -j 1, in the same order, interpreted, compiled and in
JavaScript, with failures, exceptions, time limits and crashes.

  $ touch stag-project
  $ mkdir lib
  $ echo '(library (name lib))' > lib/stag
  $ cat > lib/a.stag <<'X'
  > let unit = print_endline "toplevel, printed once"
  > 
  > let mut count = 0
  > 
  > let%expect_test "a1" =
  >   count <- Int.add count 1;
  >   print_int count;
  >   [%expect {| 1 |}]
  > 
  > let%expect_test "a2 sees what a1 did" =
  >   count <- Int.add count 1;
  >   print_int count;
  >   [%expect {| 2 |}]
  > X
  $ cat > lib/b.stag <<'X'
  > let%expect_test "b fails" =
  >   print_endline "b";
  >   [%expect {| not b |}]
  > 
  > let%expect_test "b passes" =
  >   print_endline "ok";
  >   [%expect {| ok |}]
  > X
  $ cat > lib/c.stag <<'X'
  > exception Boom of string
  > 
  > let%expect_test "c raises" =
  >   print_endline "before";
  >   raise (Boom "bang")
  > 
  > let%expect_test "c after" =
  >   print_endline "after";
  >   [%expect {| |}]
  > X
  $ cat > lib/d.stag <<'X'
  > let spin n = spin n
  > 
  > let%expect_test "d loops" =
  >   print_endline "spinning";
  >   spin 0
  > 
  > let%expect_test "d after" =
  >   print_endline "x";
  >   [%expect {| x |}]
  > X

Runs in each mode, with -j 1 and -j 4, keeping the output and the corrections
of each.

  $ run () {
  >   mode=$1; jobs=$2
  >   rm -rf _stag/lib
  >   stag-build test $mode -j $jobs -time-limit 1s > out$mode$jobs 2>&1
  >   echo "exit $?"
  >   for f in a b c d e; do
  >     if test -f _stag/lib/$f.stag.corrected; then cat _stag/lib/$f.stag.corrected; fi
  >   done > corrected$mode$jobs
  > }
  $ same () {
  >   cmp out${1}1 out${1}4 && cmp corrected${1}1 corrected${1}4 && echo same
  > }

Interpreted:

  $ run "" 1
  exit 1
  $ run "" 4
  exit 1
  $ same ""
  same
  $ cat out4
  toplevel, printed once
  File "lib/c.stag", line 5, characters 2-21:
  5 |   raise (Boom "bang")
        ^^^^^^^^^^^^^^^^^^^
  Error: Expect test "c raises" failed: Uncaught exception Lib.C.Boom "bang"
  Output since the last [%expect]:
    before
  File "lib/d.stag", line 1, characters 13-19:
  1 | let spin n = spin n
                   ^^^^^^
  Error: Expect test "d loops" failed: Time limit exceeded: evaluation took more than 1s
  Output since the last [%expect]:
    spinning
  --- lib/b.stag
  +++ _stag/lib/b.stag.corrected
  @@ -1,6 +1,6 @@
   let%expect_test "b fails" =
     print_endline "b";
  -  [%expect {| not b |}]
  +  [%expect {| b |}]
   
   let%expect_test "b passes" =
     print_endline "ok";
  --- lib/c.stag
  +++ _stag/lib/c.stag.corrected
  @@ -6,4 +6,4 @@
   
   let%expect_test "c after" =
     print_endline "after";
  -  [%expect {| |}]
  +  [%expect {| after |}]
  lib: 4 of 8 test(s) failed

Compiled, where a test can crash the binary: the tests of its file after it
run in a new one.

  $ cat > lib/e.stag <<'X'
  > let%expect_test "e crashes" =
  >   print_endline "about to crash";
  >   Unsafe.Raw_ptr.store_i64 (Unsafe.Raw_ptr.of_int 8) 0 1;
  >   print_endline "unreachable"
  > 
  > let%expect_test "e after" =
  >   print_endline "e";
  >   [%expect {| f |}]
  > X
  $ run -compiled 1
  exit 1
  $ run -compiled 4
  exit 1
  $ same -compiled
  same
  $ cat out-compiled4
  toplevel, printed once
  File "lib/c.stag", line 3, characters 16-26:
  3 | let%expect_test "c raises" =
                      ^^^^^^^^^^
  Error: Expect test "c raises" failed: Uncaught exception Lib.C.Boom "bang"
  Output since the last [%expect]:
    before
  File "lib/d.stag", line 3, characters 16-25:
  3 | let%expect_test "d loops" =
                      ^^^^^^^^^
  Error: Expect test "d loops" failed: Time limit exceeded: evaluation took more than 1s
  Output since the last [%expect]:
    spinning
  File "lib/e.stag", line 1, characters 16-27:
  1 | let%expect_test "e crashes" =
                      ^^^^^^^^^^^
  Error: Expect test "e crashes" failed: Crashed: killed by sigsegv
  Output since the last [%expect]:
    about to crash
  --- lib/b.stag
  +++ _stag/lib/b.stag.corrected
  @@ -1,6 +1,6 @@
   let%expect_test "b fails" =
     print_endline "b";
  -  [%expect {| not b |}]
  +  [%expect {| b |}]
   
   let%expect_test "b passes" =
     print_endline "ok";
  --- lib/c.stag
  +++ _stag/lib/c.stag.corrected
  @@ -6,4 +6,4 @@
   
   let%expect_test "c after" =
     print_endline "after";
  -  [%expect {| |}]
  +  [%expect {| after |}]
  --- lib/e.stag
  +++ _stag/lib/e.stag.corrected
  @@ -5,4 +5,4 @@
   
   let%expect_test "e after" =
     print_endline "e";
  -  [%expect {| f |}]
  +  [%expect {| e |}]
  lib: 6 of 10 test(s) failed

In JavaScript:

  $ run -js 1
  exit 1
  $ run -js 4
  exit 1
  $ same -js
  same

-differential runs both sides in parallel.

  $ rm lib/e.stag
  $ run -differential 1
  exit 1
  $ run -differential 4
  exit 1
  $ same -differential
  same

A toplevel that fails fails the run once, as with -j 1.

  $ cat > lib/f.stag <<'X'
  > exception Early
  > 
  > let x = raise Early
  > X
  $ stag-build test -compiled -j 4
  toplevel, printed once
  Error: Uncaught exception Lib.F.Early (exited with code 2)
  [1]

-j must be positive.

  $ stag-build test -j 0 2>&1 | head -3
  Error parsing command line:
  
    (Failure "-j must be at least 1")
