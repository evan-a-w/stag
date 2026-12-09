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
  > 
  > let wrap (x : 'a @ portable) = .< x >.
  > 
  > let%expect_test "C6: mode-polymorphic code run under JIT" =
  >   let f_global (p : ptr[int] @ global) = p.* in
  >   let f_local (p : ptr[int] @ local) = p.* in
  >   let c1 = .< let g = .~(wrap f_global) in let p = Ptr.make 1 in g p >. in
  >   let c2 = .< let g = .~(wrap f_local) in let p = stack_ (Ptr.make 42) in g p >. in
  >   print_endline (Int.to_string (Stag.Code.run c1));
  >   print_endline (Int.to_string (Stag.Code.run c2));
  >   [%expect {|
  >     1
  >     42 |}]
  > 
  > let read_x = .< forget x in x.* >.
  > 
  > let%expect_test "R4.5: nested splice keeps a forgotten nonportable outer local free" =
  >   let prog = .<
  >     let x = Ptr.make 1 in
  >     let c = .< forget x in .~read_x >. in
  >     Stag.Code.run .< let x = Ptr.make 99 in .~c >.
  >   >. in
  >   print_endline (Int.to_string (Stag.Code.run prog));
  >   [%expect {| 99 |}]
  > 
  > let top_cell = Ptr.make 10
  > let run_with (f : (ptr[int @@ nonportable gc] @ global -> int) @ portable) =
  >   .<
  >     (fun (g : (ptr[int @@ nonportable gc] @ global -> int) @ portable) ->
  >       let c = .< Int.add (f (Ptr.make 40)) (g (Ptr.make 2)) >. in
  >       Stag.Code.run c)
  >       (fun p -> p.*)
  >   >.
  > 
  > let%expect_test "R5.5: JIT Syntax path statically resolved refs and By_symbol" =
  >   let prog1 = run_with (fun p -> p.*) in
  >   let prog2 = .<
  >     let c = .< top_cell.* >. in
  >     Stag.Code.run c
  >   >. in
  >   print_endline (Int.to_string (Stag.Code.run prog1));
  >   print_endline (Int.to_string (Stag.Code.run prog2));
  >   [%expect {|
  >     42
  >     10 |}]
  > EOF

Interpreted, run needs nothing:

  $ stag-build test app_test

Compiled, it needs the field:

  $ stag-build test app_test -compiled
  Error: ("test/app_test.stag:4:18-75: Stag.Code.run can't be compiled without run-time code generation (the (runtime_codegen) stanza field, or stag compile -runtime-codegen)"
   "test/app_test.stag:18:31-49: Stag.Code.run can't be compiled without run-time code generation (the (runtime_codegen) stanza field, or stag compile -runtime-codegen)"
   "test/app_test.stag:32:31-51: Stag.Code.run can't be compiled without run-time code generation (the (runtime_codegen) stanza field, or stag compile -runtime-codegen)"
   "test/app_test.stag:50:31-52: Stag.Code.run can't be compiled without run-time code generation (the (runtime_codegen) stanza field, or stag compile -runtime-codegen)")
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
