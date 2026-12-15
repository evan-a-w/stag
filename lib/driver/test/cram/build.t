stag-build builds projects of libraries, executables and tests. The example
project:

  $ cp -RL ../../../../examples/calc calc && chmod -R u+w calc && cd calc
  $ find . -type f | sort
  ./bin/main.stag
  ./bin/stag
  ./fmt/show.stag
  ./fmt/stag
  ./math/arith.stag
  ./math/power.stag
  ./math/stag
  ./stag-project
  ./test/calc_test.stag
  ./test/stag
  $ cat stag-project math/stag fmt/stag bin/stag test/stag
  (library (name math))
  (library
   (name fmt)
   (libraries math))
  (executable
   (name calc)
   (libraries math fmt))
  (test
   (name calc_test)
   (libraries fmt))

Building typechecks everything, writing nothing.

  $ stag-build build
  $ ls -A
  bin
  fmt
  math
  stag-project
  test

Executables are evaluated with exec.

  $ stag-build exec calc
  3^4 = 81
  16

Tests run the expect tests of libraries and tests.

  $ stag-build test
  $ cat > test/calc_test.stag <<'X'
  > let%expect_test "show" =
  >   print_endline (Fmt.Show.power 2 8);
  >   [%expect {| 2^8 = 255 |}]
  > 
  > let%expect_test "more" =
  >   print_endline (Fmt.Show.power 10 3)
  > X
  $ cat >> math/power.stag <<'X'
  > 
  > let%expect_test "fourth" =
  >   print_int (fourth 3);
  >   [%expect {| |}]
  > X
  $ stag-build test
  --- math/power.stag
  +++ _stag/math/power.stag.corrected
  @@ -14,4 +14,4 @@
   
   let%expect_test "fourth" =
     print_int (fourth 3);
  -  [%expect {| |}]
  +  [%expect {| 81 |}]
  math: 1 of 2 test(s) failed
  --- test/calc_test.stag
  +++ _stag/test/calc_test.stag.corrected
  @@ -1,6 +1,7 @@
   let%expect_test "show" =
     print_endline (Fmt.Show.power 2 8);
  -  [%expect {| 2^8 = 255 |}]
  +  [%expect {| 2^8 = 256 |}]
   
   let%expect_test "more" =
  -  print_endline (Fmt.Show.power 10 3)
  +  print_endline (Fmt.Show.power 10 3);
  +  [%expect {| 10^3 = 1000 |}]
  calc_test: 2 of 2 test(s) failed
  [1]
  $ find _stag -type f | sort
  _stag/math/power.stag.corrected
  _stag/math/power.stag.digest
  _stag/test/calc_test.stag.corrected
  _stag/test/calc_test.stag.digest

Testing only some stanzas, from a subdirectory:

  $ (cd test && stag-build test calc_test)
  --- test/calc_test.stag
  +++ _stag/test/calc_test.stag.corrected
  @@ -1,6 +1,7 @@
   let%expect_test "show" =
     print_endline (Fmt.Show.power 2 8);
  -  [%expect {| 2^8 = 255 |}]
  +  [%expect {| 2^8 = 256 |}]
   
   let%expect_test "more" =
  -  print_endline (Fmt.Show.power 10 3)
  +  print_endline (Fmt.Show.power 10 3);
  +  [%expect {| 10^3 = 1000 |}]
  calc_test: 2 of 2 test(s) failed
  [1]
  $ stag-build test nope calc
  Error: Unknown test or library nope
  Error: calc is an executable, whose tests are not run
  [1]
  $ stag-build test math fmt
  --- math/power.stag
  +++ _stag/math/power.stag.corrected
  @@ -14,4 +14,4 @@
   
   let%expect_test "fourth" =
     print_int (fourth 3);
  -  [%expect {| |}]
  +  [%expect {| 81 |}]
  math: 1 of 2 test(s) failed
  [1]

Promoting moves the corrections over the sources.

  $ stag-build promote
  Promoting _stag/math/power.stag.corrected to math/power.stag.
  Promoting _stag/test/calc_test.stag.corrected to test/calc_test.stag.
  $ cat test/calc_test.stag
  let%expect_test "show" =
    print_endline (Fmt.Show.power 2 8);
    [%expect {| 2^8 = 256 |}]
  
  let%expect_test "more" =
    print_endline (Fmt.Show.power 10 3);
    [%expect {| 10^3 = 1000 |}]
  $ find _stag -type f
  $ stag-build test

A correction is removed once its tests pass.

  $ cat > test/calc_test.stag <<'X'
  > let%expect_test "show" = print_endline "x"
  > X
  $ stag-build test calc_test
  --- test/calc_test.stag
  +++ _stag/test/calc_test.stag.corrected
  @@ -1,1 +1,2 @@
  -let%expect_test "show" = print_endline "x"
  +let%expect_test "show" = print_endline "x";
  +[%expect {| x |}]
  calc_test: 1 of 1 test(s) failed
  [1]
  $ find _stag -type f | sort
  _stag/test/calc_test.stag.corrected
  _stag/test/calc_test.stag.digest
  $ cat > test/calc_test.stag <<'X'
  > let%expect_test "show" = print_endline "x"; [%expect {| x |}]
  > X
  $ stag-build test calc_test
  $ find _stag -type f

exec errors:

  $ stag-build exec nope
  Error: Unknown executable nope
  [1]
  $ stag-build exec math
  Error: math is a library, not an executable
  [1]
  $ stag-build exec calc_test
  Error: calc_test is a test, not an executable
  [1]
  $ stag-build exec calc -- a b
  Error: executables cannot take arguments yet
  [1]
  $ stag-build exec calc --
  3^4 = 81
  16
