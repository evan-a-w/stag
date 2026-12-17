A stanza with (compiled_only) runs its tests only compiled: interpreted and
differential runs typecheck it but skip its tests, saying so.

  $ mkdir slow fast
  $ touch stag-project
  $ echo '(test (name slow) (compiled_only))' > slow/stag
  $ echo '(test (name fast))' > fast/stag
  $ cat > slow/slow.stag <<'EOF'
  > let%expect_test "slow" =
  >   print_endline "ran";
  >   [%expect {| ran |}]
  > EOF
  $ cp slow/slow.stag fast/fast.stag
  $ stag-build test
  slow: tests skipped: (compiled_only) runs them with -compiled or -js only
  $ stag-build test -differential
  slow: tests skipped: (compiled_only) runs them with -compiled or -js only
  $ stag-build test -compiled
  $ stag-build test slow
  slow: tests skipped: (compiled_only) runs them with -compiled or -js only

Compiled, its tests do run (here, one whose expectation is wrong):

  $ sed -e 's/{| ran |}/{| not ran |}/' slow/slow.stag > slow/slow.tmp && mv slow/slow.tmp slow/slow.stag
  $ stag-build test slow
  slow: tests skipped: (compiled_only) runs them with -compiled or -js only
  $ stag-build test slow -compiled
  --- slow/slow.stag
  +++ _stag/slow/slow.stag.corrected
  @@ -1,3 +1,3 @@
   let%expect_test "slow" =
     print_endline "ran";
  -  [%expect {| not ran |}]
  +  [%expect {| ran |}]
  slow: 1 of 1 test(s) failed
  [1]

A type error is still reported when the tests are skipped:

  $ echo 'let x : int = "s"' > slow/bad.stag
  $ stag-build test slow
  File "slow/bad.stag", line 1, characters 14-17:
  1 | let x : int = "s"
                    ^^^
  Error: This expression has type string but an expression was expected of type int
  [1]
