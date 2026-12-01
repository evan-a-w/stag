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

Each run compiles a new module, here in a loop:

  $ cat > loop.stag <<'EOF'
  > let mut total = 0
  > let loop n =
  >   match Int.equal n 0 with
  >   | true -> ()
  >   | false ->
  >     total <- Stag.Code.run .< Int.add total 5 >.;
  >     loop (Int.sub n 1)
  > let main =
  >   loop 3;
  >   print_int total;
  >   print_endline ""
  > EOF
  $ stag compile -runtime-codegen loop.stag -o loop
  $ ./loop
  15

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
