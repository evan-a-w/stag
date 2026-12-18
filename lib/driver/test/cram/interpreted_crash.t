A test crashing the interpreter (here by overflowing OCaml's stack, under a
depth limit too large to stop it first) fails, after the output it printed,
and the tests after it in its file run: the same with -j 1 and -j 4, and with
only one file.

  $ touch stag-project && mkdir lib && echo '(library (name lib))' > lib/stag
  $ cat > lib/c.stag <<'X'
  > let deep n = Int.add 1 (deep n)
  > 
  > let%expect_test "c overflows" =
  >   print_endline "before";
  >   print_int (deep 0)
  > 
  > let%expect_test "c after" =
  >   print_endline "c";
  >   [%expect {| d |}]
  > X
  $ stag-build test -j 4 -max-depth 1000000000; echo "exit $?"
  File "lib/c.stag", line 3, characters 16-29:
  3 | let%expect_test "c overflows" =
                      ^^^^^^^^^^^^^
  Error: Expect test "c overflows" failed: Stack overflow (exited with code 2)
  Output since the last [%expect]:
    before
  --- lib/c.stag
  +++ _stag/lib/c.stag.corrected
  @@ -6,4 +6,4 @@
   
   let%expect_test "c after" =
     print_endline "c";
  -  [%expect {| d |}]
  +  [%expect {| c |}]
  lib: 2 of 2 test(s) failed
  exit 1
  $ cat > lib/b.stag <<'X'
  > let%expect_test "b" = print_endline "b"; [%expect {| b |}]
  > X
  $ stag-build test -j 1 -max-depth 1000000000 > j1 2>&1; echo "exit $?"
  exit 1
  $ stag-build test -j 4 -max-depth 1000000000 > j4 2>&1; echo "exit $?"
  exit 1
  $ cmp j1 j4 && echo same
  same
  $ cat j4
  File "lib/c.stag", line 3, characters 16-29:
  3 | let%expect_test "c overflows" =
                      ^^^^^^^^^^^^^
  Error: Expect test "c overflows" failed: Stack overflow (exited with code 2)
  Output since the last [%expect]:
    before
  --- lib/c.stag
  +++ _stag/lib/c.stag.corrected
  @@ -6,4 +6,4 @@
   
   let%expect_test "c after" =
     print_endline "c";
  -  [%expect {| d |}]
  +  [%expect {| c |}]
  lib: 2 of 3 test(s) failed
