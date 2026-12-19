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
  stag_jit: compiling the code of run site 0 (6 items emitted) (1 loaded)
  stag_jit: the program gained 0 statics, 0 exception names and 0 type table entries
  stag_jit: compiling the code of run site 0 (2 items emitted) (2 loaded)
  stag_jit: the program gained 0 statics, 0 exception names and 0 type table entries
  stag_jit: compiling the code of run site 0 (2 items emitted) (3 loaded)
  stag_jit: the program gained 0 statics, 0 exception names and 0 type table entries
  stag_jit: compiling the code of run site 0 (2 items emitted) (4 loaded)
  stag_jit: the program gained 0 statics, 0 exception names and 0 type table entries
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
otherwise use:

  $ cat > ext.stag <<'EOF'
  > external shadow_depth : unit -> C.size_t = "stag_shadow_depth"
  > let main =
  >   print_int (Stag.Code.run .< shadow_depth () >.);
  >   print_string " ";
  >   print_endline (Stag.Code.run .< String.concat "-" ["a"; "b"] >.)
  > EOF
  $ stag compile -runtime-codegen ext.stag -o ext
  $ ./ext
  2 a-b

Code capturing a polymorphic local is compiled and specialized in the JIT:

  $ cat > poly.stag <<'EOF'
  > let g (u @ portable) =
  >   let id (y @ portable) = y in
  >   Stag.Code.run .< id u >.
  > let main = print_int (g 5); print_endline ""
  > EOF
  $ stag run poly.stag
  5
  $ stag compile -runtime-codegen poly.stag -o poly
  $ ./poly
  5
  $ stag compile -runtime-codegen -runtime stag poly.stag -o poly_stag_rt
  $ ./poly_stag_rt
  5

Seals and viewpoints are preserved when running code at run time (abstract
types, nominal view types, containers, functions, and encapsulated private
mutable bindings):

  $ cat > seals.stag <<'EOF'
  > module Secret : sig
  >   type t
  >   val q : <t>{}
  >   val to_int : t -> int
  > end = struct
  >   type t = int
  >   let x : t = 42
  >   let q = .< x >.
  >   let to_int n = n
  > end
  > 
  > module M = struct
  >   type r = { f : int }
  >   let x = { f = 42 }
  >   let q = .< x >.
  >   let mk _ = .< x >.
  >   let pair = (.< x >., 1)
  > end
  > 
  > module V : sig
  >   type r = { f : int }
  >   val x : r
  >   val q : <r>{}
  >   val mk : unit -> <r>{}
  >   val pair : <r>{} * int
  > end = M
  > 
  > module S : sig
  >   val code_mut : <unit>{}
  >   val get : unit -> int
  > end = struct
  >   let mut c = 0
  >   let code_mut = .< c <- 5 >.
  >   let get _ = c
  > end
  > 
  > let c : <V.r>{} = .< V.x >.
  > 
  > let main =
  >   print_int (Secret.to_int (Stag.Code.run Secret.q));
  >   print_endline "";
  >   print_int (Stag.Code.run .< Secret.to_int (.~Secret.q) >.);
  >   print_endline "";
  >   print_int (Stag.Code.run c).f;
  >   print_endline "";
  >   print_int (Stag.Code.run V.q).f;
  >   print_endline "";
  >   print_int (Stag.Code.run (V.mk ())).f;
  >   print_endline "";
  >   print_int (match V.pair with q, _ -> (Stag.Code.run q).f);
  >   print_endline "";
  >   Stag.Code.run S.code_mut;
  >   print_int (S.get ());
  >   print_endline ""
  > EOF
  $ stag run seals.stag
  42
  42
  42
  42
  42
  42
  5
  $ stag compile -runtime-codegen seals.stag -o seals
  $ ./seals
  42
  42
  42
  42
  42
  42
  5
  $ stag compile -runtime-codegen -runtime stag seals.stag -o seals_stag_rt
  $ ./seals_stag_rt
  42
  42
  42
  42
  42
  42
  5

Seal modalities (read_only) hold of code quoted outside the sealed module, as
its code type carries the mode of its value, so running it is rejected statically:

  $ cat > seals_ro.stag <<'EOF'
  > module Secret : sig
  >   val ro : ptr[int] @@ read_only
  > end = struct
  >   let ro = Ptr.make 0
  > end
  > let main =
  >   (Stag.Code.run .< Secret.ro >.).* <- 999;
  >   print_int Secret.ro.*;
  >   print_endline ""
  > EOF
  $ stag compile -runtime-codegen seals_ro.stag -o seals_ro 2>&1 | grep -o "Error: This is read_only"
  Error: This is read_only

Embedded values with unresolved weak type variables are rejected at run time:

  $ cat > weak_capture.stag <<'EOF'
  > let wrap (x @ portable) = .< let _ = Box.make x in 1 >.
  > let main =
  >   print_int (Stag.Code.run (wrap None));
  >   print_endline ""
  > EOF
  $ stag compile -runtime-codegen weak_capture.stag -o weak_capture
  $ (./weak_capture) 2>&1 | grep -o "Stag.Code.run: weak_capture.stag:1:29-52: The code embeds x, of type option\['_a\]"
  Stag.Code.run: weak_capture.stag:1:29-52: The code embeds x, of type option['_a]

Records, variants, offsets, and nested quotes with implicit providers
decode and run cleanly under -runtime-codegen:

  $ cat > decoded_forms.stag <<'EOF'
  > type v = A of int | B of string
  > type r = { x : int; y : int }
  > let top = 10
  > let q_x : <int>{ x : int } = .< Int.add x 1 >.
  > let main =
  >   let r1 = Stag.Code.run .< let rr = { x = 1; y = 40 } in Int.add rr.x { rr with y = 41 }.y >. in
  >   let r2 = Stag.Code.run .< match A 7 with A n -> n | B _ -> 0 >. in
  >   let r3 = Stag.Code.run .< let p = Ptr.make { x = 3; y = 9 } in p.*.@(.y) >. in
  >   let q_nested = Stag.Code.run .< .< let x = top in .~q_x >. >. in
  >   let r4 = Stag.Code.run q_nested in
  >   print_int r1; print_string " ";
  >   print_int r2; print_string " ";
  >   print_int r3; print_string " ";
  >   print_int r4; print_endline ""
  > EOF
  $ stag run decoded_forms.stag
  42 7 9 11
  $ stag compile -runtime-codegen decoded_forms.stag -o decoded_forms
  $ ./decoded_forms
  42 7 9 11

Code made at compile time carries the compile-time values it embeds, in
nested quotes too:

  $ cat > compile_time_embedded.stag <<'EOF'
  > let g : <int>{} = .~(let n = 5 in .< .< n >. >.)
  > let sum : <int>{} = .~(let n = 5 in .< .< Int.add n n >. >.)
  > let str : <string>{} = .~(let x = "hi" in let p = (3, x) in .< .< match p with (n, s) -> String.append s (Int.to_string n) >. >.)
  > let f (_ : unit) : <int>{} = .~(let n = 7 in .< .< n >. >.)
  > let gg : <<int>{}>{} = .~(let n = 9 in .< .< .< n >. >. >.)
  > let c = .~(let n = 4 in let c = .< n >. in .< c >.)
  > let main =
  >   print_int (Stag.Code.run g); print_string " ";
  >   print_int (Stag.Code.run sum); print_string " ";
  >   print_string (Stag.Code.run str); print_string " ";
  >   print_int (Stag.Code.run (f ())); print_string " ";
  >   print_int (Stag.Code.run .< Int.add .~g 1 >.); print_string " ";
  >   print_int (Stag.Code.run (Stag.Code.run gg)); print_string " ";
  >   print_int (Stag.Code.run c); print_endline ""
  > EOF
  $ stag run compile_time_embedded.stag
  5 10 hi3 7 6 9 4
  $ stag compile -runtime-codegen compile_time_embedded.stag -o compile_time_embedded
  $ ./compile_time_embedded
  5 10 hi3 7 6 9 4

A function or polymorphic value made at compile time is carried uniformly
(including its own compile-time captures):

  $ cat > compile_time_fn.stag <<'EOF'
  > let g : <int>{} = .~(let k x = Int.add x 1 in .< .< k 1 >. >.)
  > let captured_ct : <int>{} =
  >   .~(let base = 40 in
  >      let k x = Int.add base x in
  >      .< .< k 2 >. >.)
  > let main =
  >   print_int (Stag.Code.run g); print_string " ";
  >   print_int (Stag.Code.run captured_ct); print_endline ""
  > EOF
  $ stag run compile_time_fn.stag
  2 42
  $ stag compile -runtime-codegen compile_time_fn.stag -o compile_time_fn
  $ ./compile_time_fn
  2 42
  $ stag compile -runtime-codegen -runtime stag compile_time_fn.stag -o compile_time_fn_stag_rt
  $ ./compile_time_fn_stag_rt
  2 42
