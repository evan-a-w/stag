Compile and run a simple Stag program with arguments:

  $ cat > hello.stag <<'EOF'
  > let print_args xs =
  >   match xs with
  >   | Nil -> ()
  >   | Cons b ->
  >     match b.* with
  >     | (x, rest) ->
  >       print_endline x;
  >       print_args rest
  > 
  > let _ =
  >   print_endline "hello native";
  >   print_args (argv ())
  > EOF
  $ stag compile hello.stag -o hello
  $ ./hello foo "bar baz"
  hello native
  foo
  bar baz

Compile with -O 0 and --emit-llvm:

  $ stag compile hello.stag -O 0 -o hello_o0 --emit-llvm hello.ll
  $ ./hello_o0 one
  hello native
  one
  $ grep -q "define.*@main" hello.ll && echo "has main"
  has main

Multi-file compilation:

  $ cat > math.stag <<'EOF'
  > let square x = Int.mul x x
  > EOF
  $ cat > app.stag <<'EOF'
  > let _ =
  >   print_int (Math.square 12);
  >   print_endline ""
  > EOF
  $ stag compile math.stag app.stag -o app
  $ ./app
  144

Runtime quotes fail cleanly with exit code 1:

  $ cat > quote.stag <<'EOF'
  > let f (x : int) = .< 1 >.
  > EOF
  $ stag compile quote.stag -o quote
  Error: ("Core_ir.Lower: runtime quotes and reflection are not yet supported in compiled mode"
   (what Quote))
  [1]

Invalid optimization level fails with exit code 2:

  $ stag compile hello.stag -O 9 -o bad
  Error: ("Invalid optimization level (expected 0..3)" (n 9))
  [2]
