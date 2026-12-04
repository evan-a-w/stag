Without -runtime-codegen, running code can't be compiled:

  $ cat > run.stag <<'EOF'
  > let double x = Int.mul x 2
  > let mut counter = 1
  > let apply f x = f x
  > let main =
  >   print_int (Stag.Code.run .< double 21 >.);
  >   print_endline "";
  >   print_int (Stag.Code.run .< counter <- Int.add counter 10; Int.add counter 1 >.);
  >   print_endline "";
  >   print_int counter;
  >   print_endline "";
  >   print_int (apply Stag.Code.run .< Int.add (double counter) 1 >.);
  >   print_endline ""
  > EOF
  $ stag compile run.stag -o run
  Error: run.stag:5:12-43: Stag.Code.run can't be compiled without run-time code generation (the (runtime_codegen) stanza field, or stag compile -runtime-codegen)
  [1]
  $ stag compile -runtime-codegen -c run.stag
  Error: -runtime-codegen can't be used with -c or --freestanding
  [2]
  $ stag compile -runtime-codegen --freestanding run.stag
  Error: -runtime-codegen can't be used with -c or --freestanding
  [2]

With it, the code is compiled when it runs, against the program's own
toplevels and globals:

  $ stag compile -runtime-codegen run.stag -o run
  $ ./run
  42
  12
  11
  23
  $ stag run run.stag
  42
  12
  11
  23

Also with the runtime written in Stag:

  $ stag compile -runtime-codegen -runtime stag run.stag -o run_stag_rt
  $ ./run_stag_rt
  42
  12
  11
  23

Running the same code again at the same site reuses its module, with the
values it captures passed anew; other code there is compiled anew:

  $ cat > loop.stag <<'EOF'
  > let mut total = 0
  > let loop n =
  >   match Int.equal n 0 with
  >   | true -> ()
  >   | false ->
  >     total <- Stag.Code.run .< Int.add total 5 >.;
  >     loop (Int.sub n 1)
  > let add_to k = Stag.Code.run .< Int.add k 100 >.
  > let times n x =
  >   match Int.equal n 0 with
  >   | true -> .< 0 >.
  >   | false -> .< Int.add .~x .~(times (Int.sub n 1) x) >.
  > let mul n x = Stag.Code.run .< .~(times n .< x >.) >.
  > let show n =
  >   print_int n;
  >   print_endline ""
  > let main =
  >   loop 3;
  >   show total;
  >   show (add_to 1);
  >   show (add_to 2);
  >   show (mul 2 5);
  >   show (mul 3 5);
  >   show (mul 2 7)
  > EOF
  $ stag compile -runtime-codegen loop.stag -o loop
  $ STAG_JIT_DEBUG=1 ./loop
  stag_jit: compiling the code of run site 3
  stag_jit: compiling the code of run site 4
  stag_jit: compiling the code of run site 5
  stag_jit: compiling the code of run site 5
  15
  101
  102
  10
  15
  14

The compiler's library is found beside stag, or at $STAG_JIT_LIB:

  $ (STAG_JIT_LIB=$PWD/missing.so ./run) 2>&1 | grep -o "fatal error: Stag.Code.run: can.t load"
  fatal error: Stag.Code.run: can't load

Values the code captures are passed to it, closures included:

  $ cat > captures.stag <<'EOF'
  > let add_to k = Stag.Code.run .< fun x -> Int.add k x >.
  > let twice (f @ portable) = Stag.Code.run .< fun x -> f (f x) >.
  > let identity (x : 'a @ portable) : 'a = Stag.Code.run .< x >.
  > let lift (x @ portable) = .< x >.
  > let main =
  >   print_int (add_to 3 4);
  >   print_endline "";
  >   print_int (twice (fun x -> Int.add x 10) 1);
  >   print_endline "";
  >   print_int (identity 7);
  >   print_endline (identity "seven");
  >   (match Stag.Code.run .< (.~(lift 7), .~(lift "seven")) >. with
  >    | n, s ->
  >      print_int n;
  >      print_endline s)
  > EOF
  $ stag compile -runtime-codegen captures.stag -o captures
  $ ./captures
  7
  21
  7seven
  7seven

The code calls the program's own runtime, even functions the program doesn't
otherwise use (here, of the test harness):

  $ cat > ext.stag <<'EOF'
  > external start_index : unit -> int = "stag_test_start_index"
  > let main =
  >   print_int (Stag.Code.run .< start_index () >.);
  >   print_endline ""
  > EOF
  $ stag compile -runtime-codegen ext.stag -o ext
  $ STAG_TEST_START=7 ./ext
  7

Code capturing a polymorphic local can't be compiled:

  $ cat > poly.stag <<'EOF'
  > let g (u @ portable) =
  >   let id (y @ portable) = y in
  >   Stag.Code.run .< id u >.
  > let main = print_int (g 5)
  > EOF
  $ stag run poly.stag
  5
  $ stag compile -runtime-codegen poly.stag -o poly
  Error: poly.stag:3:19-23: code capturing the polymorphic local id can't be compiled with run-time code generation
  [1]

The code's value must fit the mode of Stag.Code.run's result, which its type
records, so this is checked when the program is:

  $ cat > ro.stag <<'EOF'
  > let p = Ptr.make 0
  > let ro : ptr[int] @ read_only = p
  > let main = (Stag.Code.run .< ro >.).* <- 42; print_int p.*
  > EOF
  $ stag compile -runtime-codegen ro.stag -o ro
  File "ro.stag", line 3, characters 11-37:
  3 | let main = (Stag.Code.run .< ro >.).* <- 42; print_int p.*
                 ^^^^^^^^^^^^^^^^^^^^^^^^^^
  Error: This is read_only, because it is annotated read_only (at ro.stag:2:20-29), then Ro.ro is used (at ro.stag:3:29-31), then Stag.Code.run gives it, then the function returns it (at ro.stag:3:11-35), then it is read from a pointer's cell, which may hold it (at ro.stag:3:11-37), then it is dereferenced (at ro.stag:3:11-37), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at ro.stag:3:11-37)
  [1]
  $ cat > stack.stag <<'EOF'
  > let main =
  >   let b : box[int] @ global = Stag.Code.run .< stack_ (Box.make 42) >. in
  >   print_int b.*
  > EOF
  $ stag compile -runtime-codegen stack.stag -o stack
  File "stack.stag", line 2, characters 44-70:
  2 |   let b : box[int] @ global = Stag.Code.run .< stack_ (Box.make 42) >. in
                                                  ^^^^^^^^^^^^^^^^^^^^^^^^^^
  Error: This expression has type <box[int] @ local>{..'_a} but an expression was expected of type <box[int]>{}
  Their modes differ: This is local, because it is allocated by [stack_] (at stack.stag:2:47-67), then it is part of the value (at stack.stag:2:47-67), but must be at most global, because Stag.Code.run runs the code in a region of its own
  [1]
  $ cat > poly_mode.stag <<'EOF'
  > let p = Ptr.make 0
  > let ro : ptr[int] @ read_only = p
  > let get_ro _ = ro
  > let gen (f : (unit -> ptr[int] @ 'm) @ portable) = .< f () >.
  > let main = let w : ptr[int] = Stag.Code.run (gen get_ro) in w.* <- 42; print_int p.*
  > EOF
  $ stag compile -runtime-codegen poly_mode.stag -o poly_mode
  File "poly_mode.stag", line 5, characters 60-63:
  5 | let main = let w : ptr[int] = Stag.Code.run (gen get_ro) in w.* <- 42; print_int p.*
                                                                  ^^^
  Error: This is read_only, because it is annotated read_only (at poly_mode.stag:2:20-29), then Poly_mode.ro is used (at poly_mode.stag:3:15-17), then the function returns it (at poly_mode.stag:3:15-17), then the function returns it (at poly_mode.stag:4:54-58), then Stag.Code.run gives it, then the function returns it (at poly_mode.stag:5:30-56), then w is used (at poly_mode.stag:5:60-61), then it is read from a pointer's cell, which may hold it (at poly_mode.stag:5:60-63), then it is dereferenced (at poly_mode.stag:5:60-63), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at poly_mode.stag:5:60-63)
  [1]
