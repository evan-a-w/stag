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
   (frame ((bytes 32) (ptr_bitmap (2)))))
  [1]

Compile and run with --runtime=stag (GC, exceptions, strings, and runtime quotes):

  $ cat > stag_rt_app.stag <<'EOF'
  > external gc_set_config : C.size_t -> C.size_t -> unit = "stag_gc_set_config"
  > external gc_collect : unit -> unit = "stag_gc_collect"
  > external gc_check_invariants : unit -> C.ptr = "stag_gc_check_invariants"
  > external live_ast_count : unit -> C.uint64 = "stag_quote_live_ast_count"
  > 
  > exception Custom of string
  > 
  > let build_strs n acc =
  >   match Int.le n 0 with
  >   | true -> acc
  >   | false ->
  >     build_strs
  >       (Int.sub n 1)
  >       (Cons (Box.make (String.append "item_" (Int.to_string n), acc)))
  > 
  > let mk x = .< Int.add .~x 1 >.
  > 
  > let run_quote (_ : unit) =
  >   match Stag.Code.erase (mk .< 41 >.) with
  >   | Stag.Expr.App _ -> print_endline "quote_ok"
  >   | _ -> print_endline "quote_other"
  > 
  > let _ =
  >   gc_set_config 0 0;
  >   let xs = build_strs 5 [] in
  >   print_endline (String.concat "," xs);
  >   (match raise (Custom "caught_ok") with
  >    | () -> ()
  >    | exception Custom msg -> print_endline msg);
  >   (match Int.div 1 0 with
  >    | _ -> ()
  >    | exception Division_by_zero -> print_endline "div0_ok");
  >   run_quote ();
  >   gc_collect ();
  >   print_string "inv_ok=";
  >   print_string (match Unsafe.Raw_ptr.is_null (gc_check_invariants ()) with true -> "true" | false -> "false");
  >   print_string " live_asts=";
  >   print_int (live_ast_count ());
  >   print_endline ""
  > EOF
  $ stag compile --runtime=stag stag_rt_app.stag -o stag_rt_app
  $ ./stag_rt_app
  item_1,item_2,item_3,item_4,item_5
  caught_ok
  div0_ok
  quote_ok
  inv_ok=true live_asts=0
  $ stag compile --runtime=c stag_rt_app.stag -o c_rt_app
  $ ./c_rt_app
  item_1,item_2,item_3,item_4,item_5
  caught_ok
  div0_ok
  quote_ok
  inv_ok=true live_asts=0

Invalid --runtime fails cleanly with exit code 2:

  $ stag compile hello.stag --runtime=bogus -o bad_rt
  Error: ("Invalid runtime (expected \"c\" or \"stag\")" (runtime bogus))
  [2]

--runtime is ignored harmlessly with --freestanding/-c:

  $ stag compile --freestanding -c --runtime=stag -o fs_mod_rt.o fs_mod.stag

Sys.opaque_identity is the identity, which the optimiser can't see through: it
passes the value to an empty inline asm.

  $ cat > opaque.stag <<'EOF'
  > let _ =
  >   print_int (Int.add (Sys.opaque_identity 40) 2);
  >   print_endline (Sys.opaque_identity "!")
  > EOF
  $ stag run opaque.stag
  42!
  $ stag compile opaque.stag -o opaque --emit-llvm opaque.ll
  $ ./opaque
  42!
  $ grep -c 'asm sideeffect ""' opaque.ll
  2

Running generated code is only supported by the interpreters:

  $ cat > run.stag <<'EOF'
  > let _ = print_int (Stag.Code.run .< Int.add 1 2 >.)
  > EOF
  $ stag run run.stag
  3
  $ stag compile run.stag -o run
  Error: run.stag:1:18-51: Stag.Code.run can't be compiled without run-time code generation (the (runtime_codegen) stanza field, or stag compile -runtime-codegen)
  [1]

Also when it is used first-class:

  $ cat > run_first_class.stag <<'EOF'
  > let apply f x = f x
  > let _ = print_int (apply Stag.Code.run .< 3 >.)
  > EOF
  $ stag compile run_first_class.stag -o run_first_class
  Error: run_first_class.stag:2:25-38: Stag.Code.run can't be compiled without run-time code generation (the (runtime_codegen) stanza field, or stag compile -runtime-codegen)
  [1]

Copying a suspended frame holding a value of a generic instance's type, and
yield_from a generic hand-written Coroutine of an implicit functor:

  $ cat > frame_copy.stag <<'EOF'
  > type once['a] = { started : bool; v : 'a }
  > implicit module Once_copy ['a] : Copy with type t = once['a] = struct
  >   type t = once['a]
  >   let free (_ : t @ local) = ()
  >   let copy (x : t @ borrowed) = Unsafe.assume_owned x
  > end
  > let body = fun (_ : unit) =>
  >   let c = { started = true; v = "x" } in
  >   yield 0;
  >   match c.started with
  >   | true -> 1
  >   | false -> 2
  > let show (s : step[int, int]) =
  >   match s with
  >   | Yield n -> print_endline (String.append "yield " (Int.to_string n))
  >   | Return s -> print_endline (String.append "return " (Int.to_string s))
  > let _ =
  >   let mut a = body in
  >   show (resume (&a) ());
  >   let mut b = copy a in
  >   show (resume (&a) ());
  >   show (resume (&b) ());
  >   free a;
  >   free b
  > EOF
  $ stag compile frame_copy.stag -o frame_copy
  $ ./frame_copy
  yield 0
  return 1
  return 1

  $ cat > yield_from_functor.stag <<'EOF'
  > type once['a] = { started : bool; v : 'a }
  > 
  > implicit module Once ['a] {D : Copy with type t = 'a} : Coroutine with type t = once['a] with type arg = unit
  >     with type yield = int with type ret = 'a = struct
  >   let _ = print_endline "instantiated"
  >   type t = once['a]
  >   type arg = unit
  >   type yield = int
  >   type ret = 'a
  >   let resume (c : ptr[t] @ local) (_ : unit) : step[int, 'a] =
  >     match c.*.started with
  >     | false -> c.*.started <- true; Yield 1
  >     | true -> Return c.*.v
  > end
  > 
  > let body = fun (_ : unit) =>
  >   let s = yield_from { started = false; v = "x" } () in
  >   String.append s "!"
  > 
  > let _ =
  >   let mut a = body in
  >   let _ = resume (&a) () in
  >   (match resume (&a) () with
  >    | Return s -> print_endline s
  >    | Yield _ -> ());
  >   free a
  > EOF
  $ stag compile yield_from_functor.stag -o yield_from_functor
  $ ./yield_from_functor
  instantiated
  x!
