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
