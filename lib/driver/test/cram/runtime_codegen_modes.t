Run-time compiled code checks each value it embeds at the modes of the
instance that made it: [wrap] is copied per mode instance, on each axis.

  $ cat > axes.stag <<'EOF'
  > let wrap (x : 'a @ portable) = .< x >.
  > let locality =
  >   let f_global (p : ptr[int] @ global) = p.* in
  >   let f_local (p : ptr[int] @ local) = p.* in
  >   let c1 = .< let g = .~(wrap f_global) in let p = Ptr.make 1 in g p >. in
  >   let c2 = .< let g = .~(wrap f_local) in let p = stack_ (Ptr.make 42) in g p >. in
  >   print_endline (Int.to_string (Stag.Code.run c1));
  >   print_endline (Int.to_string (Stag.Code.run c2))
  > let stage =
  >   let f_portable (h : (unit -> int) @ portable) = h () in
  >   let f_nonportable (h : (unit -> int) @ nonportable) = h () in
  >   let c1 = .< let g = .~(wrap f_portable) in g (fun _ -> 1) >. in
  >   let c2 = .< let g = .~(wrap f_nonportable) in let r = Ptr.make 42 in g (fun _ -> r.*) >. in
  >   print_endline (Int.to_string (Stag.Code.run c1));
  >   print_endline (Int.to_string (Stag.Code.run c2))
  > let provenance =
  >   let f_gc (p : ptr[int] @ gc) = p.* in
  >   let f_external (p : ptr[int] @ external) = p.* in
  >   let c1 = .< let g = .~(wrap f_gc) in g (Ptr.make 1) >. in
  >   let c2 = .< let g = .~(wrap f_external) in let p @ external = Ptr.make 42 in g p >. in
  >   print_endline (Int.to_string (Stag.Code.run c1));
  >   print_endline (Int.to_string (Stag.Code.run c2))
  > let access =
  >   let f_writable (p : ptr[int] @ writable) = p.* in
  >   let f_read_only (p : ptr[int] @ read_only) = p.* in
  >   let c1 = .< let g = .~(wrap f_writable) in g (Ptr.make 1) >. in
  >   let c2 = .< let g = .~(wrap f_read_only) in let p @ read_only = Ptr.make 42 in g p >. in
  >   print_endline (Int.to_string (Stag.Code.run c1));
  >   print_endline (Int.to_string (Stag.Code.run c2))
  > EOF
  $ stag compile -runtime-codegen axes.stag -o axes && ./axes
  1
  42
  1
  42
  1
  42
  1
  42

Two instances of one quote, each embedding its own [n]:

  $ cat > gen.stag <<'EOF'
  > let gen n = .< fun x -> Int.add x n >.
  > let a = Stag.Code.run (gen 1) 1
  > let b = Stag.Code.run (gen 2) 1
  > let main = print_int (Int.add a b); print_endline ""
  > EOF
  $ stag compile -runtime-codegen gen.stag -o gen && ./gen
  5

Captured non-const locals are lifted to [global const static] (preserving
access) when run at run time:

  $ cat > lifted.stag <<'EOF'
  > let snd p = match p with (_, y) -> y
  > let from_param (x : int) =
  >   Stag.Code.run .< let p = (x, fun y -> y) in let _ = (snd p) true in (snd p) 3 >.
  > let from_box (b : box[int] @ portable) =
  >   Stag.Code.run .< (b : box[int] @ static) >.
  > let from_closure (x : int) =
  >   let g : int -> int * int = fun y -> (x, y) in
  >   Stag.Code.run .< let p = (g, fun z -> z) in let _ = (snd p) true in (snd p) 3 >.
  > let from_read_only (p : Unsafe.Raw_ptr.t @ read_only) =
  >   let _ : Unsafe.Raw_ptr.t @ read_only =
  >     Stag.Code.run .< (p : Unsafe.Raw_ptr.t @ const static read_only) >.
  >   in
  >   Stag.Code.run .< let pair = (p, fun y -> y) in let _ = (snd pair) true in (snd pair) 5 >.
  > let main =
  >   let one = Int.add 1 0 in
  >   print_int
  >     (Stag.Code.run .< let p = (one, fun x -> x) in let _ = (snd p) true in (snd p) 3 >.);
  >   print_string " ";
  >   print_int (from_param 10);
  >   print_string " ";
  >   print_int (from_box (Box.make 20)).*;
  >   print_string " ";
  >   print_int (from_closure 30);
  >   print_string " ";
  >   let ro @ read_only = Unsafe.Raw_ptr.of_int 5 in
  >   print_int (from_read_only ro);
  >   print_endline ""
  > EOF
  $ stag compile -runtime-codegen lifted.stag -o lifted && ./lifted
  3 3 20 3 5

Code made by run code embeds [x] at a type whose variables weren't known
when it was made, so it is rejected, as by both interpreters (compiled, the
code value carries the capture's name):

  $ cat > unknown.stag <<'EOF'
  > let c = .< fun (x @ portable) -> .< let _ = Box.make x in 1 >. >.
  > let wrap (y @ portable) = Stag.Code.run (Stag.Code.run c y)
  > let main = print_int (wrap None)
  > EOF
  $ stag run unknown.stag 2>&1 | grep -E '^(Error|[0-9]+$)'
  Error: unknown.stag:1:36-59: The code embeds x, of type option['_a], whose type variables were not known when the splice ran, so it was made at another type than it may be used at. Annotate x's type
  $ stag compile -runtime-codegen unknown.stag -o unknown && ./unknown 2>&1 | grep -o 'The code embeds [^,]*, of type [^,]*'
  The code embeds x, of type option['_a]

Re-capturing a value inside nested [Stag.Code.run] preserves its fixed inner
modes (both contravariant and covariant):

  $ cat > nested_fixed.stag <<'EOF'
  > let mk_contra (f : (box[int] @ 'm -> int) @ portable) = .< .< f >. >.
  > let f_local (b : box[int] @ local) = b.*
  > let mk_contra_ro (f : (Unsafe.Raw_ptr.t @ 'm -> int) @ portable) = .< .< f >. >.
  > let f_contra_ro (_ : Unsafe.Raw_ptr.t @ read_only) = 7
  > let mk_ho_ro (h : ((unit -> Unsafe.Raw_ptr.t @ 'm) -> int) @ portable) =
  >   .< .< h >. >.
  > let ro @ read_only = Unsafe.Raw_ptr.of_int 7
  > let f_ro (_ : unit) : Unsafe.Raw_ptr.t @ read_only = ro
  > let h_ro (g : unit -> Unsafe.Raw_ptr.t @ read_only) =
  >   let _ : Unsafe.Raw_ptr.t @ read_only = g () in
  >   11
  > let mk_ho_loc (h : ((unit -> box[int] @ 'm) -> int) @ portable) =
  >   .< .< h >. >.
  > let f_loc (_ : unit) = exclave_ (stack_ (Box.make 99))
  > let h_loc (g : unit -> box[int] @ local) = (g ()).*
  > let main =
  >   let q1 = Stag.Code.run (mk_contra f_local) in
  >   let f1 = Stag.Code.run q1 in
  >   print_int (f1 (stack_ (Box.make 42)));
  >   print_string " ";
  >   let q1b = Stag.Code.run (mk_contra_ro f_contra_ro) in
  >   let f1b = Stag.Code.run q1b in
  >   let p @ read_only = Unsafe.Raw_ptr.of_int 1 in
  >   print_int (f1b p);
  >   print_string " ";
  >   let q2 =
  >     Stag.Code.run .< Stag.Code.run (mk_ho_ro h_ro) >.
  >   in
  >   let h2 = Stag.Code.run q2 in
  >   print_int (h2 f_ro);
  >   print_string " ";
  >   let q3 =
  >     Stag.Code.run .< Stag.Code.run (mk_ho_loc h_loc) >.
  >   in
  >   let h3 = Stag.Code.run q3 in
  >   print_int (h3 f_loc);
  >   print_endline ""
  > EOF
  $ stag compile -runtime-codegen nested_fixed.stag -o nested_fixed && ./nested_fixed
  42 7 11 99
