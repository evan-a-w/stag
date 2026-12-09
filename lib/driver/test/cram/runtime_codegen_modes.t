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

Code made by run code embeds [x] at a type whose variables weren't known
when it was made, so it is rejected, as by both interpreters (compiled, the
JIT names the capture by its position until the closed code value carries
its name):

  $ cat > unknown.stag <<'EOF'
  > let c = .< fun (x @ portable) -> .< let _ = Box.make x in 1 >. >.
  > let wrap (y @ portable) = Stag.Code.run (Stag.Code.run c y)
  > let main = print_int (wrap None)
  > EOF
  $ stag run unknown.stag 2>&1 | grep -E '^(Error|[0-9]+$)'
  Error: unknown.stag:1:36-59: The code embeds x, of type option['_a], whose type variables were not known when the splice ran, so it was made at another type than it may be used at. Annotate x's type
  $ stag compile -runtime-codegen unknown.stag -o unknown && ./unknown 2>&1 | grep -o 'The code embeds [^,]*, of type [^,]*'
  The code embeds stag_capture__0, of type option['_a]
