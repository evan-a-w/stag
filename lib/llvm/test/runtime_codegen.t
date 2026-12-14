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

Nor can code held in data made at compile time:

  $ cat > compile_time_boxed.stag <<'EOF'
  > let cs = .~(let n = 5 in let p : box[<int>{}] = Box.make (.< n >.) in .< p >.)
  > let main = print_int (Stag.Code.run cs.*); print_endline ""
  > EOF
  $ stag run compile_time_boxed.stag
  5
  $ stag compile -runtime-codegen compile_time_boxed.stag -o compile_time_boxed
  Error: compile_time_boxed.stag:1:61-62: code made at compile time and held in data, embedding n from compile time, can't be compiled with run-time code generation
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

Multiple JIT modules register their own exception names and static string
payloads without clobbering each other (including exceptions never referenced
by the host program):

  $ cat > jit_exns.stag <<'EOF'
  > exception First_exn of string
  > exception Second_exn of string
  > let main =
  >   (match Stag.Code.run .< raise (First_exn "from-first"); 0 >. with
  >    | _ -> ()
  >    | exception _ -> print_endline "caught-first");
  >   (match Stag.Code.run .< raise (Second_exn "from-second"); 0 >. with
  >    | _ -> ()
  >    | exception _ -> print_endline "caught-second");
  >   Stag.Code.run .< raise (First_exn "uncaught-first"); () >.
  > EOF
  $ stag compile -runtime-codegen jit_exns.stag -o jit_exns
  $ ./jit_exns 2>&1
  caught-first
  caught-second
  Uncaught exception Jit_exns.First_exn "uncaught-first"
  [2]
  $ cat > jit_exns2.stag <<'EOF'
  > exception First_exn of string
  > exception Second_exn of string
  > let main =
  >   (match Stag.Code.run .< raise (First_exn "from-first"); 0 >. with
  >    | _ -> ()
  >    | exception _ -> print_endline "caught-first");
  >   (match Stag.Code.run .< raise (Second_exn "from-second"); 0 >. with
  >    | _ -> ()
  >    | exception _ -> print_endline "caught-second");
  >   Stag.Code.run .< raise (Second_exn "uncaught-second"); () >.
  > EOF
  $ stag compile -runtime-codegen jit_exns2.stag -o jit_exns2
  $ ./jit_exns2 2>&1
  caught-first
  caught-second
  Uncaught exception Jit_exns2.Second_exn "uncaught-second"
  [2]

Nested quotes with Outside_quote implicit splice providers round-trip through
runtime code generation and the code wire format:

  $ cat > outside_quote.stag <<'EOF'
  > let mk_fn =
  >   .< fun (n : int) ->
  >        let q : <int>{x : int} = .< .~(.< Int.add x 1 >.) >. in
  >        Stag.Code.run .< let x = Int.mul n 2 in .~q >. >.
  > let main =
  >   let f = Stag.Code.run mk_fn in
  >   print_int (f 20);
  >   print_endline ""
  > EOF
  $ stag run outside_quote.stag
  41
  $ stag compile -runtime-codegen outside_quote.stag -o outside_quote
  $ ./outside_quote
  41

A generalised code value spliced twice, at two types, has each splice's
types its own (they share no type variables):

  $ cat > two_types.stag <<'EOF'
  > let c = .< fun x -> x >.
  > let mk (u : unit) =
  >   .< Int.add ((.~c) 1) (Core.String.length ((.~c) "ab")) >.
  > let main =
  >   print_int (Stag.Code.run (mk ())); print_endline ""
  > EOF
  $ stag run two_types.stag
  3
  $ stag compile -runtime-codegen two_types.stag -o two_types
  $ ./two_types
  3
  $ stag compile -runtime-codegen -runtime stag two_types.stag -o two_types_stag_rt
  $ ./two_types_stag_rt
  3

Code whose types are cyclic (a tuple whose record refers back to it) carries
them in its type table:

  $ cat > cyclic_types.stag <<'EOF'
  > let c =
  >   .< fun p -> match p with (r, n) -> let _ = [[p]; r.`next] in n >.
  > let main = print_int (Stag.Code.run c ({`next = []}, 5)); print_endline ""
  > EOF
  $ stag run cyclic_types.stag
  5
  $ stag compile -runtime-codegen cyclic_types.stag -o cyclic_types
  $ ./cyclic_types
  5
  $ stag compile -runtime-codegen -runtime stag cyclic_types.stag -o cyclic_types_stag_rt
  $ ./cyclic_types_stag_rt
  5

Code built in a sealed module is typed as the module sees it, so splicing it
types it as the splice site sees it (here, the abstract `M.t`), in every form:

  $ cat > sealed_splice.stag <<'EOF'
  > module M : sig
  >   type t
  >   val c : <t>{x : int}
  >   val d : <t>{}
  >   val show : t -> int
  > end = struct
  >   type t = int
  >   let c = .< Int.add x 1 >.
  >   let d = .< 7 >.
  >   let show (v : t) = v
  > end
  > let p v = print_int (M.show v); print_endline ""
  > let main =
  >   p (Stag.Code.run .< .~M.c.{x = 3} >.);
  >   p (Stag.Code.run .< let x = 4 in .~M.c >.);
  >   p (Stag.Code.run .< let y = 5 in .~M.c.{x = y} >.);
  >   p (Stag.Code.run M.d);
  >   p (Stag.Code.run .< .~M.d >.)
  > EOF
  $ stag run sealed_splice.stag
  4
  5
  6
  7
  7
  $ stag compile -runtime-codegen sealed_splice.stag -o sealed_splice
  $ ./sealed_splice
  4
  5
  6
  7
  7
  $ stag compile -runtime-codegen -runtime stag sealed_splice.stag -o sealed_splice_stag_rt
  $ ./sealed_splice_stag_rt
  4
  5
  6
  7
  7

Offsets, pointer-level Ptr.at / .@, and place-level place.@o / &place.@o
round-trip through both runtime codegen (Stag.Code.run) and Stag.Code.erase:

  $ cat > offsets.stag <<'EOF'
  > type t = { a : int; b : int }
  > type u = { n : int; t : t }
  > 
  > let show_expr (e : Stag.Expr.t) : string =
  >   match e with
  >   | Stag.Expr.Lit (Stag.Lit.Int n) -> Int.to_string n
  >   | Stag.Expr.Var (Stag.Path.Name s, _) -> s
  >   | Stag.Expr.Var (Stag.Path.Ref r, _) -> Stag.Value_ref.name r
  >   | Stag.Expr.App p ->
  >     (match p.* with
  >      | f, x -> String.concat "" ["App("; show_expr f; ","; show_expr x; ")"])
  >   | Stag.Expr.Fun p ->
  >     (match p.* with
  >      | _, _, body -> String.concat "" ["Fun("; show_expr body; ")"])
  >   | Stag.Expr.Let_mut p ->
  >     (match p.* with
  >      | x, _, _, in_ -> String.concat "" ["Let_mut("; x; ","; show_expr in_; ")"])
  >   | Stag.Expr.Seq p ->
  >     (match p.* with
  >      | a, b -> String.concat "" ["Seq("; show_expr a; ","; show_expr b; ")"])
  >   | Stag.Expr.Store p ->
  >     (match p.* with
  >      | dst, v -> String.concat "" ["Store("; show_expr dst; ","; show_expr v; ")"])
  >   | Stag.Expr.Deref p -> String.concat "" ["Deref("; show_expr p.*; ")"]
  >   | Stag.Expr.Addr p -> String.concat "" ["Addr("; show_expr p.*; ")"]
  >   | Stag.Expr.Offset steps ->
  >     let show_field (p : Stag.Path.t[Stag.Field_ref.t]) =
  >       match p with
  >       | Stag.Path.Name s -> s
  >       | Stag.Path.Ref f -> Stag.Field_ref.name f
  >     in
  >     let show_steps xs =
  >       match xs with
  >       | Nil -> ""
  >       | Cons b ->
  >         (match b.* with
  >          | Stag.Offset_step.Field f, Nil -> show_field f
  >          | Stag.Offset_step.Field f, rest ->
  >            String.concat "." [show_field f; show_steps rest]
  >          | Stag.Offset_step.Poly_field l, Nil -> l
  >          | Stag.Offset_step.Poly_field l, rest ->
  >            String.concat "." [l; show_steps rest])
  >     in
  >     String.concat "" ["Offset("; show_steps steps; ")"]
  >   | Stag.Expr.At_offset p ->
  >     (match p.* with
  >      | base, off -> String.concat "" ["At_offset("; show_expr base; ","; show_expr off; ")"])
  >   | _ -> "<other>"
  > 
  > let ob = (.b)
  > let o_tb = Offset.compose (.t) (.b)
  > 
  > let main =
  >   let local_ob = (.b) in
  >   let q_read = .< fun (p : ptr[t]) -> p.*.@ob >. in
  >   let q_read_local = .< fun (p : ptr[t]) -> p.*.@local_ob >. in
  >   let q_store = .< fun (p : ptr[t]) -> p.*.@(.b) <- 10 >. in
  >   let q_addr = .< fun (p : ptr[t]) -> &p.*.@(.b) >. in
  >   let q_ptr_at = .< fun (p : ptr[u]) -> Ptr.at p o_tb >. in
  >   let q_local_place =
  >     .< fun (x : int) ->
  >          let mut r = { a = x; b = 2 } in
  >          let pb = &r.@(.b) in
  >          pb.* <- Int.add r.@(.a) 30;
  >          r.@(.b) >.
  >   in
  >   print_endline (show_expr (Stag.Code.erase q_read));
  >   print_endline (show_expr (Stag.Code.erase q_store));
  >   print_endline (show_expr (Stag.Code.erase q_addr));
  >   print_endline (show_expr (Stag.Code.erase q_ptr_at));
  >   let f_read = Stag.Code.run q_read in
  >   let f_read_local = Stag.Code.run q_read_local in
  >   let f_store = Stag.Code.run q_store in
  >   let f_addr = Stag.Code.run q_addr in
  >   let f_ptr_at = Stag.Code.run q_ptr_at in
  >   let f_local = Stag.Code.run q_local_place in
  >   let p = Ptr.make { a = 1; b = 2 } in
  >   let u = Ptr.make { n = 0; t = { a = 3; b = 4 } } in
  >   print_int (f_read p);
  >   print_string " ";
  >   print_int (f_read_local p);
  >   print_string " ";
  >   f_store p;
  >   print_int (f_addr p).*;
  >   print_string " ";
  >   (f_ptr_at u).* <- 99;
  >   print_int u.*.t.b;
  >   print_string " ";
  >   print_int (f_local 12);
  >   print_endline ""
  > EOF
  $ stag run offsets.stag
  Fun(Deref(Addr(At_offset(Deref(Addr(Deref(p))),ob))))
  Fun(Store(Deref(Addr(At_offset(Deref(Addr(Deref(p))),Offset(b)))),10))
  Fun(Addr(Deref(Addr(At_offset(Deref(Addr(Deref(p))),Offset(b))))))
  Fun(App(App(at,p),o_tb))
  2 2 10 99 42
  $ stag compile -runtime-codegen offsets.stag -o offsets
  $ ./offsets
  Fun(Deref(Addr(At_offset(Deref(Addr(Deref(p))),ob))))
  Fun(Store(Deref(Addr(At_offset(Deref(Addr(Deref(p))),Offset(b)))),10))
  Fun(Addr(Deref(Addr(At_offset(Deref(Addr(Deref(p))),Offset(b))))))
  Fun(App(App(at,p),o_tb))
  2 2 10 99 42

Sealed viewpoints are preserved opaquely by Stag.Code.erase and executed
soundly by Stag.Code.run at run time:

  $ cat > sealed_viewpoint.stag <<'EOF'
  > let show_expr (e : Stag.Expr.t) : string =
  >   match e with
  >   | Stag.Expr.Lit (Stag.Lit.Int n) -> Int.to_string n
  >   | Stag.Expr.Var (Stag.Path.Name s, _) -> s
  >   | Stag.Expr.Var (Stag.Path.Ref v, _) -> Stag.Value_ref.name v
  >   | Stag.Expr.App p ->
  >     (match p.* with
  >      | f, a -> String.concat "" ["App("; show_expr f; ","; show_expr a; ")"])
  >   | Stag.Expr.Tuple (Cons b) ->
  >     (match b.* with
  >      | a, Cons b2 ->
  >        (match b2.* with
  >         | c, Nil -> String.concat "" ["Tuple("; show_expr a; ","; show_expr c; ")"]
  >         | _ -> "Tuple")
  >      | _ -> "Tuple")
  >   | Stag.Expr.Sealed _ -> "Sealed"
  >   | _ -> "<other>"
  > 
  > module M = struct
  >   type t = int
  >   let c = .< 7 >.
  >   let reveal x = x
  > end
  > 
  > module Secret_view : sig
  >   type t
  >   val c : <t>{} @@ const
  >   val reveal : t -> int
  > end = M
  > 
  > module Secret : sig
  >   type t
  >   val c : <t>{} @@ const
  >   val reveal : t -> int
  > end = struct
  >   type t = int
  >   let c = .< 42 >.
  >   let reveal x = x
  > end
  > 
  > module type S = sig type t end
  > 
  > module F (X : S) : sig
  >   val c : <int>{} @@ const
  > end = struct
  >   let secret = 123
  >   let c = .< secret >.
  > end
  > 
  > module A = F(struct type t = int end)
  > 
  > let main =
  >   let nested = .< Int.add 1 .~(A.c) >. in
  >   let view_pair = .< (1, .~(Secret_view.c)) >. in
  >   print_endline (show_expr (Stag.Code.erase Secret.c));
  >   print_endline (show_expr (Stag.Code.erase A.c));
  >   print_endline (show_expr (Stag.Code.erase nested));
  >   print_endline (show_expr (Stag.Code.erase view_pair));
  >   print_endline (show_expr (Stag.Code.erase .< Int.add 1 2 >.));
  >   print_int (Secret.reveal (Stag.Code.run Secret.c));
  >   print_string " ";
  >   print_int (Stag.Code.run A.c);
  >   print_string " ";
  >   print_int (Stag.Code.run nested);
  >   print_string " ";
  >   (match Stag.Code.run view_pair with
  >    | a, b ->
  >      print_int a;
  >      print_string ",";
  >      print_int (Secret_view.reveal b));
  >   print_endline ""
  > EOF
  $ stag run sealed_viewpoint.stag
  Sealed
  Sealed
  App(App(add,1),Sealed)
  Tuple(1,Sealed)
  App(App(add,1),2)
  42 123 124 1,7
  $ stag compile -runtime-codegen sealed_viewpoint.stag -o sealed_viewpoint
  $ ./sealed_viewpoint
  Sealed
  Sealed
  App(App(add,1),Sealed)
  Tuple(1,Sealed)
  App(App(add,1),2)
  42 123 124 1,7

AOT Stag.Code.erase receives incremental seal_delta registrations when a
JIT-compiled Stag.Code.run builds a quote introducing new viewpoints or
sealed types:

  $ cat > jit_seal_delta.stag <<'EOF'
  > module M = struct
  >   type t = int
  >   let c = .< 42 >.
  > end
  > module Secret_view : sig
  >   type t
  >   val c : <t>{} @@ const
  > end = M
  > let aot_erase (x : <int * Secret_view.t>{}) =
  >   match Stag.Code.erase x with
  >   | Stag.Expr.Tuple (Cons b) ->
  >     (match b.* with
  >      | Stag.Expr.Lit (Stag.Lit.Int 1), Cons b2 ->
  >        (match b2.* with
  >         | Stag.Expr.Sealed _, Nil -> "Tuple(1, Sealed)"
  >         | _ -> "bad-second")
  >      | _ -> "bad-first")
  >   | _ -> "bad"
  > let main =
  >   let jit_built : <int * Secret_view.t>{} =
  >     Stag.Code.run .< .< (1, .~(Secret_view.c)) >. >.
  >   in
  >   print_endline (aot_erase jit_built)
  > EOF
  $ stag run jit_seal_delta.stag
  Tuple(1, Sealed)
  $ stag compile -runtime-codegen jit_seal_delta.stag -o jit_seal_delta
  $ ./jit_seal_delta
  Tuple(1, Sealed)
  $ stag compile -runtime-codegen -runtime stag jit_seal_delta.stag -o jit_seal_delta_stag_rt
  $ ./jit_seal_delta_stag_rt
  Tuple(1, Sealed)

Code values built from one template keep their binders and captures apart,
side by side and nested, when spliced together, erased and run:

  $ cat > template.stag <<'EOF'
  > let show_expr (e : Stag.Expr.t) : string =
  >   match e with
  >   | Stag.Expr.Lit (Stag.Lit.Int n) -> Int.to_string n
  >   | Stag.Expr.Var (Stag.Path.Name s, _) -> s
  >   | Stag.Expr.Var (Stag.Path.Ref r, _) -> Stag.Value_ref.name r
  >   | Stag.Expr.App p ->
  >     (match p.* with
  >      | f, x -> String.concat "" ["("; show_expr f; " "; show_expr x; ")"])
  >   | Stag.Expr.Let p ->
  >     (match p.* with
  >      | x, _, _, _, e, in_ ->
  >        String.concat "" ["(let "; x; " = "; show_expr e; " in "; show_expr in_; ")"])
  >   | Stag.Expr.Fun p ->
  >     (match p.* with
  >      | _, Cons b, body ->
  >        (match b.* with
  >         | (y, _), _ -> String.concat "" ["(fun "; y; " -> "; show_expr body; ")"])
  >      | _, Nil, body -> show_expr body)
  >   | _ -> "_"
  > let mk (n @ portable) = .< let x = n in fun (y : int) -> Int.add (Int.mul x 10) y >.
  > let a = mk 1
  > let b = mk 3
  > let side_by_side = .< Int.add ((.~a) 2) ((.~b) 4) >.
  > let nested = .< let f = .~a in let g = .~b in Int.add (f 2) (g 4) >.
  > let plain (u : unit) = .< let x = 5 in fun (y : int) -> Int.add x y >.
  > let plain_nested = .< let f = .~(plain ()) in let g = .~(plain ()) in Int.add (f 1) (g 2) >.
  > let main =
  >   print_endline (show_expr (Stag.Code.erase plain_nested));
  >   print_int (Stag.Code.run side_by_side);
  >   print_endline "";
  >   print_int (Stag.Code.run nested);
  >   print_endline "";
  >   print_int (Stag.Code.run plain_nested);
  >   print_endline ""
  > EOF
  $ stag run template.stag
  (let f = (let x = 5 in (fun y -> ((add x) y))) in (let g = (let x = 5 in (fun y -> ((add x) y))) in ((add (f 1)) (g 2))))
  46
  46
  13
  $ stag compile -runtime-codegen template.stag -o template
  $ ./template
  (let f = (let x = 5 in (fun y -> ((add x) y))) in (let g = (let x = 5 in (fun y -> ((add x) y))) in ((add (f 1)) (g 2))))
  46
  46
  13
  $ stag compile -runtime-codegen -runtime stag template.stag -o template_stag_rt
  $ ./template_stag_rt
  (let f = (let x = 5 in (fun y -> ((add x) y))) in (let g = (let x = 5 in (fun y -> ((add x) y))) in ((add (f 1)) (g 2))))
  46
  46
  13

Code embedding a value at a type not known when the code was built is
rejected when it runs, as on the interpreters: the capture's type in the
code's capture table still has the variable, and the error is at the code's
location, as on the interpreter:

  $ cat > unknown_type.stag <<'EOF'
  > let wrap (x @ portable) = .< let _ = Box.make x in 1 >.
  > let main =
  >   print_int (Stag.Code.run (wrap None));
  >   print_endline ""
  > EOF
  $ stag run unknown_type.stag 2>&1 | grep Error
  Error: unknown_type.stag:1:29-52: The code embeds x, of type option['_a], whose type variables were not known when the splice ran, so it was made at another type than it may be used at. Annotate x's type
  $ stag compile -runtime-codegen unknown_type.stag -o unknown_type
  $ (./unknown_type) 2>&1 | grep "fatal error"
  stag runtime fatal error: Stag.Code.run: unknown_type.stag:1:29-52: The code embeds x, of type option['_a], whose type variables were not known when the splice ran, so it was made at another type than it may be used at. Annotate x's type
  $ stag compile -runtime-codegen -runtime stag unknown_type.stag -o unknown_type_stag_rt
  $ (./unknown_type_stag_rt) 2>&1 | grep "fatal error"
  stag runtime fatal error: Stag.Code.run: unknown_type.stag:1:29-52: The code embeds x, of type option['_a], whose type variables were not known when the splice ran, so it was made at another type than it may be used at. Annotate x's type

Annotated, it runs:

  $ cat > known_type.stag <<'EOF'
  > let wrap (x : option[int] @ portable) = .< let _ = Box.make x in 1 >.
  > let main =
  >   print_int (Stag.Code.run (wrap None));
  >   print_endline ""
  > EOF
  $ stag compile -runtime-codegen known_type.stag -o known_type
  $ ./known_type
  1

A polymorphic local the code embeds that reaches a value at an unknown type is
rejected when the code runs, matching the interpreters:

  $ cat > unknown_type_fn.stag <<'EOF'
  > let wrap (x @ portable) = let f (u : unit) = let _ = Box.make x in 1 in .< f () >.
  > let main = print_int (Stag.Code.run (wrap None)); print_endline ""
  > EOF
  $ stag run unknown_type_fn.stag 2>&1 | grep Error
  Error: unknown_type_fn.stag:1:75-79: The code embeds x, of type option['_a], whose type variables were not known when the splice ran, so it was made at another type than it may be used at. Annotate x's type
  $ stag compile -runtime-codegen unknown_type_fn.stag -o unknown_type_fn
  $ (./unknown_type_fn) 2>&1 | grep "fatal error"
  stag runtime fatal error: Stag.Code.run: unknown_type_fn.stag:1:75-79: The code embeds x, of type option['_a], whose type variables were not known when the splice ran, so it was made at another type than it may be used at. Annotate x's type
  $ stag compile -runtime-codegen -runtime stag unknown_type_fn.stag -o unknown_type_fn_stag_rt
  $ (./unknown_type_fn_stag_rt) 2>&1 | grep "fatal error"
  stag runtime fatal error: Stag.Code.run: unknown_type_fn.stag:1:75-79: The code embeds x, of type option['_a], whose type variables were not known when the splice ran, so it was made at another type than it may be used at. Annotate x's type

Constructor-only equi-recursive types work in code values run via Stag.Code.run
on both the interpreter and native JIT:

  $ cat > cyclic_list_code.stag <<'EOF'
  > let depth (l : (list['a] as 'a)) =
  >   match l with
  >   | [] -> 0
  >   | Cons * (x, _) -> Int.add 1 (depth x)
  > let embed (x : (list['a] as 'a) @ portable) =
  >   .< Int.add (depth x) (depth [x]) >.
  > let main =
  >   let e : (list['a] as 'a) = [] in
  >   let l : (list['a] as 'a) = [[e]; e] in
  >   print_int (Stag.Code.run (embed e));
  >   print_string " ";
  >   print_int (Stag.Code.run (embed l));
  >   print_string " ";
  >   print_int (Stag.Code.run .< let f x = let _ = [x; [x]] in 1 in f [] >.);
  >   print_endline ""
  > EOF
  $ stag run cyclic_list_code.stag
  1 5 1
  $ stag compile -runtime-codegen cyclic_list_code.stag -o cyclic_list_code
  $ ./cyclic_list_code
  1 5 1
  $ stag compile -runtime-codegen -runtime stag cyclic_list_code.stag -o cyclic_list_code_stag_rt
  $ ./cyclic_list_code_stag_rt
  1 5 1

Comprehensive polymorphic local capture tests (monomorphic-in-type local fns,
correlated mode-polymorphic locals on access and locality, followed
allocations, mode-observing locals, JIT cache reuse with fresh runtime
sub-captures, double-splicing with distinct sub-captures, closures and
polymorphic values, transitive nested polymorphic locals, and nested quotes
capturing run-local or re-captured polymorphic locals):

  $ cat > poly_comprehensive.stag <<'EOF'
  > let p_top = Ptr.make 10
  > let ro_top : ptr[int] @ read_only = p_top
  > let p_obs = Ptr.make 100
  > let ro_obs : ptr[int] @ read_only = p_obs
  > let get_rw (_ : unit) = p_obs
  > let get_ro (_ : unit) = ro_obs
  > let mk_box_fn (f : (box[int] @ 'm -> int) @ portable) = .< f >.
  > let mk_box_pair
  >   (f1 : (box[int] @ 'm1 -> int) @ portable)
  >   (f2 : (box[int] @ 'm2 -> int) @ portable)
  >   =
  >   .< fun (b1 : box[int] @ local) (b2 : box[int] @ global) ->
  >        Int.add (f1 b1) (f2 b2) >.
  > 
  > let test_mono_fn (_ : unit) =
  >   let f (x : int) = Int.add x 1 in
  >   Stag.Code.run .< f 41 >.
  > 
  > let test_modes (_ : unit) =
  >   let id_ptr (q : ptr[int]) = q in
  >   let id_box (b : box[int]) = b in
  >   Stag.Code.run .<
  >     let w = id_ptr p_top in
  >     w.* <- Int.add (id_ptr ro_top).* 5;
  >     let g = id_box (Box.make 7) in
  >     let l = region_ (let b = id_box (stack_ (Box.make 3)) in b.*) in
  >     Int.add p_top.* (Int.add g.* l)
  >   >.
  > 
  > let test_followed (_ : unit) =
  >   let mk x = Box.make x in
  >   Stag.Code.run .<
  >     let g : box[int] @ global = mk 10 in
  >     let l = region_ (let b = mk 20 in b.*) in
  >     Int.add g.* l
  >   >.
  > 
  > let test_mode_observing (_ : unit) =
  >   let wrap (f @ portable) = .< f () >. in
  >   let q_rw = Stag.Code.run .< wrap get_rw >. in
  >   let q_ro = Stag.Code.run .< wrap get_ro >. in
  >   (Stag.Code.run q_rw).* <- 101;
  >   (Stag.Code.run q_ro).*
  > 
  > let run_cached_add (x @ portable) =
  >   let add y = Int.add x y in
  >   Stag.Code.run .< add 5 >.
  > 
  > let mk_add (x @ portable) =
  >   let add y = Int.add x y in
  >   .< add 1 >.
  > 
  > let test_closure_and_poly_value (x @ portable) =
  >   let add y = Int.add x y in
  >   let pair = (7, fun z -> z) in
  >   let f = Stag.Code.run .< fun w -> add w >. in
  >   let r =
  >     Stag.Code.run
  >       .< match pair with
  >          | a, id1 ->
  >            (match pair with
  >             | _, id2 -> Int.add (id1 a) (match id2 true with true -> 1 | false -> 0)) >.
  >   in
  >   Int.add (f 3) r
  > 
  > let test_nested_poly (x @ portable) (k @ portable) =
  >   let h z = Int.add x z in
  >   let g y = Int.mul (h y) k in
  >   let f w = Int.add (g w) 1 in
  >   Stag.Code.run .< f 4 >.
  > 
  > let test_nested_quote (_ : unit) =
  >   let q = Stag.Code.run .< let id x = x in .< match (id 12, id true) with a, true -> a | _, false -> 0 >. >. in
  >   Stag.Code.run q
  > 
  > let test_recapture (x @ portable) =
  >   let id y = (x, y) in
  >   let q1 = .< .< match (id 1, id true) with (a, b), (c, true) -> Int.add (Int.add a b) c | _ -> 0 >. >. in
  >   let q2 = Stag.Code.run q1 in
  >   Stag.Code.run q2
  > 
  > let test_self_rec (x @ portable) =
  >   let loop n y =
  >     match Int.equal n 0 with
  >     | true -> (x, y)
  >     | false -> loop (Int.sub n 1) y
  >   in
  >   Stag.Code.run
  >     .< match (loop 3 10, loop 2 true) with
  >        | (a, b), (c, true) -> Int.add (Int.add a b) c
  >        | _ -> 0 >.
  > 
  > let test_indirect_recapture (x @ portable) =
  >   let h z = Int.add x z in
  >   let g (y @ portable) = .< h y >. in
  >   let q = Stag.Code.run .< g 1 >. in
  >   Stag.Code.run q
  > 
  > let test_indirect_recapture_ro (ro : Unsafe.Raw_ptr.t @ read_only) =
  >   let h z = (ro, z) in
  >   let g (_ : unit) =
  >     .< match h 1 with
  >        | p, a ->
  >          (match h true with
  >           | _, true -> (p, a)
  >           | _, false -> (p, 0)) >.
  >   in
  >   let q = Stag.Code.run .< g () >. in
  >   match Stag.Code.run q with
  >   | p, a ->
  >     let _ : Unsafe.Raw_ptr.t @ read_only = p in
  >     a
  > 
  > let test_direct_and_indirect (x @ portable) =
  >   let f y = Int.add x y in
  >   Stag.Code.run .< Int.add x (f 5) >.
  > 
  > let test_indirect_then_direct (x @ portable) =
  >   let f y = Int.add x y in
  >   Stag.Code.run .< Int.add (f 5) x >.
  > 
  > let test_diamond (x @ portable) =
  >   let h z = Int.add x z in
  >   let f y = Int.add (h y) 1 in
  >   let g w = Int.add (h w) 2 in
  >   Stag.Code.run .< Int.add (f 3) (g 4) >.
  > 
  > let test_conflicting_fixed (_ : unit) =
  >   let f_local (b : box[int] @ local) = b.* in
  >   let f_global (b : box[int] @ global) = b.* in
  >   let q1 =
  >     .< let fl = .~(mk_box_fn f_local) in
  >        let fg = .~(mk_box_fn f_global) in
  >        let g = Box.make 10 in
  >        let l = region_ (fl (stack_ (Box.make 20))) in
  >        Int.add (fg g) l >.
  >   in
  >   let fn = Stag.Code.run (mk_box_pair f_local f_global) in
  >   let r2 = region_ (fn (stack_ (Box.make 20)) (Box.make 10)) in
  >   Int.add (Stag.Code.run q1) r2
  > 
  > let main =
  >   print_int (test_mono_fn ()); print_string " ";
  >   print_int (test_modes ()); print_string " ";
  >   print_int (test_followed ()); print_string " ";
  >   print_int (test_mode_observing ()); print_string " ";
  >   print_int (run_cached_add 10); print_string " ";
  >   print_int (run_cached_add 20); print_string " ";
  >   let c1 = mk_add 10 in
  >   let c2 = mk_add 20 in
  >   print_int (Stag.Code.run .< Int.add .~c1 .~c2 >.); print_string " ";
  >   print_int (test_closure_and_poly_value 7); print_string " ";
  >   print_int (test_nested_poly 3 5); print_string " ";
  >   print_int (test_nested_quote ()); print_string " ";
  >   print_int (test_recapture 9); print_string " ";
  >   print_int (test_self_rec 6); print_string " ";
  >   print_int (test_indirect_recapture 41); print_string " ";
  >   let ro : Unsafe.Raw_ptr.t @ read_only = Unsafe.Raw_ptr.of_int 5 in
  >   print_int (test_indirect_recapture_ro ro); print_string " ";
  >   print_int (test_direct_and_indirect 10); print_string " ";
  >   print_int (test_indirect_then_direct 10); print_string " ";
  >   print_int (test_diamond 10); print_string " ";
  >   print_int (test_conflicting_fixed ()); print_endline ""
  > EOF
  $ stag run poly_comprehensive.stag
  42 25 30 101 15 25 32 18 36 12 19 22 42 1 25 25 30 60
  $ stag compile -runtime-codegen poly_comprehensive.stag -o poly_comprehensive
  $ ./poly_comprehensive
  42 25 30 101 15 25 32 18 36 12 19 22 42 1 25 25 30 60
  $ stag compile -runtime-codegen -runtime stag poly_comprehensive.stag -o poly_comprehensive_stag_rt
  $ ./poly_comprehensive_stag_rt
  42 25 30 101 15 25 32 18 36 12 19 22 42 1 25 25 30 60

Verify JIT cache reuse with a polymorphic local capturing a dynamic local
(compiled once, called twice with fresh runtime sub-captures):

  $ cat > poly_cache.stag <<'EOF'
  > let run_add (x @ portable) =
  >   let add y = Int.add x y in
  >   Stag.Code.run .< add 100 >.
  > let main =
  >   print_int (run_add 1); print_string " ";
  >   print_int (run_add 2); print_endline ""
  > EOF
  $ stag compile -runtime-codegen poly_cache.stag -o poly_cache
  $ STAG_JIT_DEBUG=1 ./poly_cache 2> poly_cache.log
  101 102
  $ grep -c 'compiling' poly_cache.log
  1

Mode-observing polymorphic local captured by code preserves read_only soundness:

  $ cat > poly_mode_ro_reject.stag <<'EOF'
  > let p = Ptr.make 0
  > let ro : ptr[int] @ read_only = p
  > let get_ro (_ : unit) = ro
  > let main =
  >   let wrap (f @ portable) = .< f () >. in
  >   let q = Stag.Code.run .< wrap get_ro >. in
  >   (Stag.Code.run q).* <- 42;
  >   print_int p.*
  > EOF
  $ stag compile -runtime-codegen poly_mode_ro_reject.stag -o poly_mode_ro_reject 2>&1 | grep -o "Error: This is read_only"
  Error: This is read_only

Indirect recapture of a read_only polymorphic local preserves read_only soundness:

  $ cat > poly_indirect_ro_reject.stag <<'EOF'
  > let take_w (_ : Unsafe.Raw_ptr.t @ writable) = ()
  > let main =
  >   let ro : Unsafe.Raw_ptr.t @ read_only = Unsafe.Raw_ptr.of_int 5 in
  >   let h z = (ro, z) in
  >   let g (_ : unit) = .< match h 1 with p, _ -> p >. in
  >   let q = Stag.Code.run .< g () >. in
  >   take_w (Stag.Code.run q)
  > EOF
  $ stag compile -runtime-codegen poly_indirect_ro_reject.stag -o poly_indirect_ro_reject 2>&1 | grep -o "Error: This is read_only"
  Error: This is read_only
