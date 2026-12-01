Compiled tests and benches of a target whose stanza has (runtime_codegen) may
Stag.Code.run code, compiling it at run time against the program.

  $ mkdir lib bin test
  $ touch stag-project
  $ cat > lib/stag <<'EOF'
  > (library (name mylib))
  > EOF
  $ cat > lib/arith.stag <<'EOF'
  > let double x = Int.mul x 2
  > let mut total = 0
  > let add x = total <- Int.add total x
  > EOF
  $ cat > lib/show.stag <<'EOF'
  > let show x = print_int x; print_endline ""
  > EOF
  $ cat > bin/stag <<'EOF'
  > (executable (name app) (libraries mylib))
  > EOF
  $ cat > bin/main.stag <<'EOF'
  > let base = 20
  > let%bench "run" = Stag.Code.run .< Mylib.Arith.double base >.
  > EOF
  $ cat > test/stag <<'EOF'
  > (test (name app_test) (libraries mylib))
  > EOF
  $ cat > test/app_test.stag <<'EOF'
  > let base = 20
  > 
  > let%expect_test "run" =
  >   Mylib.Show.show (Stag.Code.run .< Mylib.Arith.double (Int.add base 1) >.);
  >   [%expect {| 42 |}];
  >   Stag.Code.run .< Mylib.Arith.add 5 >.;
  >   Mylib.Arith.add 1;
  >   Mylib.Show.show (Stag.Code.run .< Mylib.Arith.total >.);
  >   [%expect {| 6 |}]
  > EOF

Interpreted, run needs nothing:

  $ stag-build test app_test

Compiled, it needs the field:

  $ stag-build test app_test -compiled
  Error: test/app_test.stag:4:18-75: Stag.Code.run can't be compiled without run-time code generation (the (runtime_codegen) stanza field, or stag compile -runtime-codegen)
  [1]
  $ stag-build bench -compiled -samples 3 -no-alloc | grep -v '^ '
  Error: bin/main.stag:2:18-61: Stag.Code.run can't be compiled without run-time code generation (the (runtime_codegen) stanza field, or stag compile -runtime-codegen)
  [1]

  $ cat > bin/stag <<'EOF'
  > (executable (name app) (libraries mylib) (runtime_codegen))
  > EOF
  $ cat > test/stag <<'EOF'
  > (test (name app_test) (libraries mylib) (runtime_codegen))
  > EOF
  $ stag-build test app_test -compiled
  $ stag-build test app_test -compiled -runtime stag
  $ stag-build bench -compiled -samples 3 -no-alloc | grep -v '^ '
  app/run

The field takes no arguments:

  $ cat > bin/stag <<'EOF'
  > (executable (name app) (runtime_codegen yes))
  > EOF
  $ stag-build build
  File "bin/stag", line 1, characters 23-44:
  1 | (executable (name app) (runtime_codegen yes))
                             ^^^^^^^^^^^^^^^^^^^^^
  Error: The field runtime_codegen takes no arguments: (runtime_codegen)
  [1]
