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

Runtime quotes compile and run natively:

  $ cat > quote.stag <<'EOF'
  > let mk x = .< Int.add .~x 1 >.
  > let _ =
  >   match Stag.Code.erase (mk .< 41 >.) with
  >   | Stag.Expr.App _ -> print_endline "erased app"
  >   | _ -> print_endline "other"
  > EOF
  $ stag compile quote.stag -o quote
  $ ./quote
  erased app

Invalid optimization level fails with exit code 2:

  $ stag compile hello.stag -O 9 -o bad
  Error: ("Invalid optimization level (expected 0..3)" (n 9))
  [2]
