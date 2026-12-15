Symlinks to directories are not followed, those to files are:

  $ mkdir links && cd links && touch stag-project && mkdir a b
  $ echo '(library (name a))' > a/stag
  $ echo 'let x = 1' > a/x.stag
  $ echo '(library (name b))' > b/stag
  $ echo 'let y = 2' > y.stag.src
  $ ln -s ../y.stag.src b/y.stag
  $ ln -s .. a/loop
  $ ln -s ../b a/blink
  $ ln -s nowhere a/dangling
  $ stag-build build
  $ echo '(executable (name main) (libraries a b))' > stag
  $ echo 'let main = print_int (Int.add A.X.x B.Y.y)' > main.stag
  $ stag-build exec main
  3

Unreadable files and directories are errors:

  $ ln -s nowhere a/dangling.stag
  $ mkdir c && chmod 000 c
  $ stag-build build
  Error: a/dangling.stag: No such file or directory
  Error: c: Permission denied
  [1]
  $ chmod 755 c && rm a/dangling.stag
  $ cd ..

Promoting refuses corrections it can't apply safely, leaving them:

  $ mkdir promote && cd promote && touch stag-project && mkdir -p t/sub
  $ echo '(test (name t))' > t/stag
  $ echo 'let%expect_test "a" = print_int 1' > t/a.stag
  $ echo 'let%expect_test "b" = print_int 2' > t/b.stag
  $ stag-build test > /dev/null 2>&1
  [1]
  $ find _stag | sort
  _stag
  _stag/t
  _stag/t/a.stag.corrected
  _stag/t/a.stag.digest
  _stag/t/b.stag.corrected
  _stag/t/b.stag.digest
  $ echo 'let%expect_test "a" = print_int 10' > t/a.stag
  $ rm t/b.stag
  $ mkdir -p _stag/t/sub && echo x > _stag/t/sub/stag.corrected
  $ echo x > _stag/stag-project.corrected
  $ stag-build promote
  Error: Not promoting _stag/stag-project.corrected: stag-project is not a source of the project
  Error: Not promoting _stag/t/a.stag.corrected: t/a.stag has changed since its tests ran; run stag-build test again
  Error: Not promoting _stag/t/b.stag.corrected: t/b.stag does not exist
  Error: Not promoting _stag/t/sub/stag.corrected: t/sub/stag does not exist
  [1]
  $ cat t/a.stag
  let%expect_test "a" = print_int 10
  $ find _stag -type f | sort
  _stag/stag-project.corrected
  _stag/t/a.stag.corrected
  _stag/t/a.stag.digest
  _stag/t/b.stag.corrected
  _stag/t/b.stag.digest
  _stag/t/sub/stag.corrected
  $ rm -r _stag/stag-project.corrected _stag/t/sub _stag/t/b.*

Testing again replaces the correction, which then promotes, removing the
directories left empty:

  $ stag-build test > /dev/null 2>&1
  [1]
  $ stag-build promote
  Promoting _stag/t/a.stag.corrected to t/a.stag.
  $ cat t/a.stag
  let%expect_test "a" = print_int 10;
  [%expect {| 10 |}]
  $ find _stag
  _stag

A target that no longer checks has its corrections removed, as they are stale:

  $ echo 'let%expect_test "a" = print_int 1' > t/a.stag
  $ stag-build test > /dev/null 2>&1
  [1]
  $ find _stag -type f | sort
  _stag/t/a.stag.corrected
  _stag/t/a.stag.digest
  $ echo 'let%expect_test "a" = print_int "1"' > t/a.stag
  $ stag-build test 2>&1 | tail -1
  Error: This expression has type string but an expression was expected of type int
  $ find _stag
  _stag

A _stag that is not a directory is an error:

  $ rm -r _stag && touch _stag
  $ stag-build test
  Error: _stag is not a directory
  [1]
  $ stag-build promote
  Error: _stag is not a directory
  [1]
  $ cd ..

Formatting rewrites the sources that are not formatted, printing their diffs,
and with --check only prints them, failing if there are any. The example is
formatted:

  $ cp -RL ../../../../examples/calc calc_fmt && chmod -R u+w calc_fmt && cd calc_fmt
  $ stag-build fmt --check
  $ stag-build fmt
  $ echo 'let   triple x =   Int.mul 3 x' >> math/arith.stag
  $ cp math/arith.stag arith.before
  $ stag-build fmt --check
  --- math/arith.stag
  +++ math/arith.stag
  @@ -1,3 +1,3 @@
   let double x = Int.mul 2 x
   let square x = Int.mul x x
  -let   triple x =   Int.mul 3 x
  +let triple x = Int.mul 3 x
  [1]
  $ diff arith.before math/arith.stag && rm arith.before
  $ stag-build fmt
  --- math/arith.stag
  +++ math/arith.stag
  @@ -1,3 +1,3 @@
   let double x = Int.mul 2 x
   let square x = Int.mul x x
  -let   triple x =   Int.mul 3 x
  +let triple x = Int.mul 3 x
  $ stag-build fmt --check
  $ cat math/arith.stag
  let double x = Int.mul 2 x
  let square x = Int.mul x x
  let triple x = Int.mul 3 x

A parse error is reported, the other sources still formatted:

  $ echo 'let x =' > fmt/broken.stag
  $ echo 'let   y = 1' > math/messy.stag
  $ stag-build fmt -check
  --- math/messy.stag
  +++ math/messy.stag
  @@ -1,1 +1,1 @@
  -let   y = 1
  +let y = 1
  File "fmt/broken.stag", line 2, characters 0-0:
  2 | 
      ^
  Error: Expected an expression, found end of file
  [1]
  $ stag-build fmt
  --- math/messy.stag
  +++ math/messy.stag
  @@ -1,1 +1,1 @@
  -let   y = 1
  +let y = 1
  File "fmt/broken.stag", line 2, characters 0-0:
  2 | 
      ^
  Error: Expected an expression, found end of file
  [1]
  $ cat math/messy.stag fmt/broken.stag
  let y = 1
  let x =

A source that cannot be rewritten is reported, not shown as rewritten:

  $ rm fmt/broken.stag
  $ echo 'let   y = 1' > math/messy.stag && chmod a-w math/messy.stag
  $ stag-build fmt
  Error: math/messy.stag: Permission denied
  [1]
  $ chmod u+w math/messy.stag && cat math/messy.stag
  let   y = 1
  $ cd ..
