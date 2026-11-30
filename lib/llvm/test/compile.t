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

Freestanding compilation to object file, linked with C without libstag_rt.a:

  $ cat > fs_mod.stag <<'EOF'
  > external c_malloc : C.size_t -> C.ptr = "malloc"
  > external c_free : C.ptr -> unit = "free"
  > 
  > let g_buf = Unsafe.Raw_ptr.static_buf 32
  > let mut g_acc = 100
  > 
  > let stag_rt_probe (x : C.int32) (y : C.uint8) : C.int16 =
  >   g_acc <- Int.add g_acc (Int.add x y);
  >   g_acc
  > [@@export "stag_rt_probe"]
  > 
  > let make_and_sum (n : C.size_t) : int =
  >   let p = c_malloc n in
  >   Unsafe.Raw_ptr.memzero p n;
  >   Unsafe.Raw_ptr.store_i64 p 0 1234;
  >   Unsafe.Raw_ptr.store_u32 p 8 56;
  >   Unsafe.Raw_ptr.memcpy g_buf p 16;
  >   let a = Unsafe.Raw_ptr.load_i64 g_buf 0 in
  >   let b = Unsafe.Raw_ptr.load_u32 g_buf 8 in
  >   c_free p;
  >   Int.add a b
  > [@@export "make_and_sum"]
  > EOF
  $ stag compile --freestanding -c --emit-llvm fs_mod.ll -o fs_mod.o fs_mod.stag
  $ grep -E '^(declare .*@stag_|define .*@main\()' fs_mod.ll || echo "no runtime refs"
  no runtime refs
  $ cat > harness.c <<'EOF'
  > #include <stdint.h>
  > #include <stddef.h>
  > #include <stdio.h>
  > extern int16_t stag_rt_probe(int32_t x, uint8_t y);
  > extern int64_t make_and_sum(size_t n);
  > int main(void) {
  >   int16_t r1 = stag_rt_probe(-10, 5);
  >   int64_t r2 = make_and_sum(32);
  >   printf("r1=%d r2=%lld\n", (int)r1, (long long)r2);
  >   return 0;
  > }
  > EOF
  $ clang -O2 harness.c fs_mod.o -o fs_test
  $ ./fs_test
  r1=95 r2=1290

Freestanding rejects GC-allocating code cleanly:

  $ cat > fs_bad.stag <<'EOF'
  > let f (x : int) : int = (Box.make x).* [@@export "f"]
  > EOF
  $ stag compile --freestanding -c -o fs_bad.o fs_bad.stag
  Error: ("Freestanding verification failed: function uses shadow stack" (fn Fs_bad.f)
   (shadow_slots 1))
  [1]
