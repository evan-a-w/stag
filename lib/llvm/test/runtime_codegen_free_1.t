A buffer run code made stays usable after its run object is unloaded: the
first run's buffer keeps its 42 while 40 other pieces of code, each writing
1034 to a buffer of its own, are compiled and unloaded. Running the same code
again reuses its compiled module, so its buffer, as a C [static] would:

  $ cat > static_buf_lives.stag <<'EOF'
  > let sink = Ptr.make (Ptr.make 0)
  > let garbage (n : int) =
  >   match n with
  >   | 0 -> ()
  >   | _ -> sink.* <- Ptr.make n; garbage (Int.sub n 1)
  > let build (n : int) =
  >   match n with
  >   | 0 -> .< 0 >.
  >   | _ -> .< Int.add 1 .~(build (Int.sub n 1)) >.
  > let keep (u : unit) =
  >   Stag.Code.run
  >     .< let b = Unsafe.Raw_ptr.static_buf 8 in
  >        let _ = Unsafe.Raw_ptr.store_i64 b 0 42 in
  >        b >.
  > let churn (i : int) =
  >   match i with
  >   | 0 -> ()
  >   | _ ->
  >     let _ =
  >       Stag.Code.run
  >         .< let b = Unsafe.Raw_ptr.static_buf 8 in
  >            let _ = Unsafe.Raw_ptr.store_i64 b 0 (Int.add 1034 (Int.sub .~(build i) .~(build i))) in
  >            0 >.
  >     in
  >     garbage 20000;
  >     churn (Int.sub i 1)
  > let count (u : unit) =
  >   Stag.Code.run
  >     .< let b = Unsafe.Raw_ptr.static_buf 8 in
  >        let _ = Unsafe.Raw_ptr.store_i64 b 0 (Int.add (Unsafe.Raw_ptr.load_i64 b 0) 1) in
  >        Unsafe.Raw_ptr.load_i64 b 0 >.
  > let main =
  >   let p = keep () in
  >   churn 40;
  >   garbage 20000;
  >   print_int (Unsafe.Raw_ptr.load_i64 p 0);
  >   print_string " ";
  >   print_int (count ());
  >   print_string " ";
  >   print_int (count ());
  >   print_endline ""
  > EOF
  $ stag compile -runtime-codegen static_buf_lives.stag -o static_buf_lives
  $ STAG_JIT_DEBUG=1 ./static_buf_lives 2> static_buf_lives.log
  42 1 2
  $ grep -c 'unloading' static_buf_lives.log
  25
  $ stag compile -runtime-codegen -runtime stag static_buf_lives.stag -o static_buf_lives_stag_rt
  $ ./static_buf_lives_stag_rt
  42 1 2

Code whose run object is unloaded and that is then run again is compiled
again, and its call sites get the buffers they had: [count]'s buffers, one
in its body and one in a function it defines, keep counting across two
rounds of [churn] that unload it (66 unloads in all). Only the first of its
three compilations adds statics to the program: its two buffers, and one for
the program's [bump] its function reaches; the later ones, and the 80 of
[churn]'s code, add none:

  $ cat > static_buf_again.stag <<'EOF'
  > let sink = Ptr.make (Ptr.make 0)
  > let garbage (n : int) =
  >   match n with
  >   | 0 -> ()
  >   | _ -> sink.* <- Ptr.make n; garbage (Int.sub n 1)
  > let build (n : int) =
  >   match n with
  >   | 0 -> .< 0 >.
  >   | _ -> .< Int.add 1 .~(build (Int.sub n 1)) >.
  > let churn (i : int) =
  >   match i with
  >   | 0 -> ()
  >   | _ ->
  >     let _ = Stag.Code.run .< Int.add 1034 (Int.sub .~(build i) .~(build i)) >. in
  >     garbage 20000;
  >     churn (Int.sub i 1)
  > let bump (b : Unsafe.Raw_ptr.t) =
  >   let _ = Unsafe.Raw_ptr.store_i64 b 0 (Int.add (Unsafe.Raw_ptr.load_i64 b 0) 1) in
  >   Unsafe.Raw_ptr.load_i64 b 0
  > let count (u : unit) =
  >   Stag.Code.run
  >     .< let b = Unsafe.Raw_ptr.static_buf 8 in
  >        let tens (u : unit) = Int.mul 10 (bump (Unsafe.Raw_ptr.static_buf 16)) in
  >        Int.add (tens ()) (bump b) >.
  > let main =
  >   print_int (count ());
  >   print_string " ";
  >   print_int (count ());
  >   churn 40;
  >   garbage 20000;
  >   print_string " ";
  >   print_int (count ());
  >   churn 40;
  >   garbage 20000;
  >   print_string " ";
  >   print_int (count ());
  >   print_endline ""
  > EOF
  $ stag compile -runtime-codegen static_buf_again.stag -o static_buf_again
  $ STAG_JIT_DEBUG=1 ./static_buf_again 2> static_buf_again.log
  11 22 33 44
  $ stag compile -runtime-codegen -runtime stag static_buf_again.stag -o static_buf_again_stag_rt
  $ STAG_JIT_DEBUG=1 ./static_buf_again_stag_rt 2> static_buf_again_stag_rt.log
  11 22 33 44
  $ for log in static_buf_again.log static_buf_again_stag_rt.log; do
  >   grep -c 'compiling' $log
  >   grep -c 'unloading' $log
  >   awk '/gained/ { s += $5 } END { print s }' $log
  > done
  83
  66
  3
  83
  66
  3

Each instance of run code has its own buffer: [count], a generic local, used
at int and at string, counts each apart. A buffer of the program its code
uses is the program's one:

  $ cat > static_buf_instances.stag <<'EOF'
  > let g = Unsafe.Raw_ptr.static_buf 8
  > let bump_g (u : unit) =
  >   let _ = Unsafe.Raw_ptr.store_i64 g 0 (Int.add (Unsafe.Raw_ptr.load_i64 g 0) 1) in
  >   Unsafe.Raw_ptr.load_i64 g 0
  > let two (u : unit) =
  >   Stag.Code.run
  >     .< let count x =
  >          let b = Unsafe.Raw_ptr.static_buf 8 in
  >          let _ = Unsafe.Raw_ptr.store_i64 b 0 (Int.add (Unsafe.Raw_ptr.load_i64 b 0) 1) in
  >          let _ = x in
  >          Unsafe.Raw_ptr.load_i64 b 0
  >        in
  >        let a = count 1 in
  >        let a = count 2 in
  >        let c = count "s" in
  >        Int.add (Int.mul 100 (bump_g ())) (Int.add (Int.mul 10 a) c) >.
  > let main =
  >   print_int (bump_g ()); print_string " ";
  >   print_int (two ()); print_string " ";
  >   print_int (two ()); print_endline ""
  > EOF
  $ for runtime in c stag; do
  >   stag compile -runtime-codegen -runtime $runtime static_buf_instances.stag -o static_buf_instances_$runtime
  >   ./static_buf_instances_$runtime
  > done
  1 221 342
  1 221 342

A buffer is per call site and instance of the code around it by its types
alone: instances that differ only in their modes share it (as clones of a C
function share its statics). [count] at string has one buffer, whether
called from a toplevel value, a toplevel function, or run code; at int,
another:

  $ cat > static_buf_modes_plain.stag <<'EOF'
  > let count x =
  >   let b = Unsafe.Raw_ptr.static_buf 8 in
  >   let _ = Unsafe.Raw_ptr.store_i64 b 0 (Int.add (Unsafe.Raw_ptr.load_i64 b 0) 1) in
  >   let _ = x in
  >   Unsafe.Raw_ptr.load_i64 b 0
  > let from_fn (u : unit) = count "a"
  > let main =
  >   print_int (count "v"); print_string " ";
  >   print_int (from_fn ()); print_string " ";
  >   print_int (count "c"); print_string " ";
  >   print_int (from_fn ()); print_endline ""
  > EOF
  $ cat > static_buf_modes_mixed.stag <<'EOF'
  > let count x =
  >   let b = Unsafe.Raw_ptr.static_buf 8 in
  >   let _ = Unsafe.Raw_ptr.store_i64 b 0 (Int.add (Unsafe.Raw_ptr.load_i64 b 0) 1) in
  >   let _ = x in
  >   Unsafe.Raw_ptr.load_i64 b 0
  > let from_fn (u : unit) = count "a"
  > let main =
  >   print_int (count "v"); print_string " ";
  >   print_int (from_fn ()); print_string " ";
  >   print_int (Stag.Code.run .< count "r" >.); print_string " ";
  >   print_int (count "c"); print_string " ";
  >   print_int (from_fn ()); print_string " ";
  >   print_int (Stag.Code.run .< count "s" >.); print_endline ""
  > EOF
  $ cat > static_buf_modes_share.stag <<'EOF'
  > let count x =
  >   let b = Unsafe.Raw_ptr.static_buf 8 in
  >   let _ = Unsafe.Raw_ptr.store_i64 b 0 (Int.add (Unsafe.Raw_ptr.load_i64 b 0) 1) in
  >   let _ = x in
  >   Unsafe.Raw_ptr.load_i64 b 0
  > let main =
  >   print_int (count "a"); print_string " ";
  >   print_int (Stag.Code.run .< count "b" >.); print_string " ";
  >   print_int (count "c"); print_string " ";
  >   print_int (count 1); print_string " ";
  >   print_int (Stag.Code.run .< count 2 >.); print_endline ""
  > EOF
  $ for f in plain mixed share; do
  >   stag compile static_buf_modes_$f.stag -o static_buf_modes_${f}_aot 2>/dev/null && ./static_buf_modes_${f}_aot
  >   for runtime in c stag; do
  >     stag compile -runtime-codegen -runtime $runtime static_buf_modes_$f.stag -o static_buf_modes_${f}_$runtime
  >     ./static_buf_modes_${f}_$runtime
  >   done
  > done
  1 2 3 4
  1 2 3 4
  1 2 3 4
  1 2 3 4 5 6
  1 2 3 4 5 6
  1 2 3 1 2
  1 2 3 1 2

Run code whose splices are settled once its definitions are inferred, and
whose spliced code embeds an earlier stage's local (bound around the splice),
is unloaded as any other: each of the 30 outer pieces of code is compiled
once, and the code they build (the same at the same type each time) once in
all; all but the 16 most recently used and those running are unloaded, and
what each emits doesn't grow:

  $ cat > settled.stag <<'EOF'
  > let sink = Ptr.make (Ptr.make 0)
  > let garbage (n : int) =
  >   match n with
  >   | 0 -> ()
  >   | _ -> sink.* <- Ptr.make n; garbage (Int.sub n 1)
  > let build (n : int) =
  >   match n with
  >   | 0 -> .< 0 >.
  >   | _ -> .< Int.add 1 .~(build (Int.sub n 1)) >.
  > let churn_from (i : int) (n : int) (acc : int) =
  >   match n with
  >   | 0 -> acc
  >   | _ ->
  >     let r =
  >       Stag.Code.run
  >         (Stag.Code.run
  >            .< let k = 2 in
  >               let settled c = .< Int.add 1 .~c >. in
  >               let embeds (c : <int>{k : int}) = .< .~c >. in
  >               let n = .~(build i) in
  >               settled (embeds .< Int.add k n >.) >.)
  >     in
  >     garbage 20000;
  >     churn_from (Int.add i 1) (Int.sub n 1) (Int.add acc r)
  > let main = print_int (churn_from 1 30 0); print_endline ""
  > EOF
  $ stag compile -runtime-codegen settled.stag -o settled
  $ STAG_JIT_DEBUG=1 ./settled 2> settled.log
  555
  $ stag compile -runtime-codegen -runtime stag settled.stag -o settled_stag_rt
  $ STAG_JIT_DEBUG=1 ./settled_stag_rt 2> settled_stag_rt.log
  555
  $ for log in settled.log settled_stag_rt.log; do
  >   grep -c 'compiling' $log
  >   grep -c 'unloading' $log
  >   sed -n 's/.*(\([0-9]*\) loaded)$/\1/p' $log | sort -n | tail -1
  >   sed -n 's/.*(\([0-9]*\) items emitted).*/\1/p' $log | sort -n | tail -1
  > done
  31
  14
  17
  10
  31
  14
  17
  10

Code built inside a run capturing a run-local polymorphic local holds its run
object alive while reachable (surviving churn), and releases it once swept so
churning distinct run-local polymorphic captures stays bounded:

  $ cat > poly_run_local.stag <<'EOF'
  > let sink = Ptr.make (Ptr.make 0)
  > let garbage (n : int) =
  >   match n with
  >   | 0 -> ()
  >   | _ -> sink.* <- Ptr.make n; garbage (Int.sub n 1)
  > let build (n : int) =
  >   match n with
  >   | 0 -> .< 0 >.
  >   | _ -> .< Int.add 1 .~(build (Int.sub n 1)) >.
  > let kept =
  >   Stag.Code.run
  >     .< let x = 40 in
  >        let id y = Int.add x y in
  >        .< id 2 >. >.
  > let churn_poly (i : int) (n : int) (acc : int) =
  >   match n with
  >   | 0 -> acc
  >   | _ ->
  >     let q =
  >       Stag.Code.run
  >         .< let _ = .~(build i) in
  >            let id y = y in
  >            .< id 1 >. >.
  >     in
  >     let r = Stag.Code.run q in
  >     garbage 20000;
  >     churn_poly (Int.add i 1) (Int.sub n 1) (Int.add acc r)
  > let main =
  >   let sum = churn_poly 1 30 0 in
  >   print_int sum; print_string " ";
  >   print_int (Stag.Code.run kept); print_endline ""
  > EOF
  $ stag compile -runtime-codegen poly_run_local.stag -o poly_run_local
  $ STAG_JIT_DEBUG=1 ./poly_run_local 2> poly_run_local.log
  30 42
  $ stag compile -runtime-codegen -runtime stag poly_run_local.stag -o poly_run_local_stag_rt
  $ STAG_JIT_DEBUG=1 ./poly_run_local_stag_rt 2> poly_run_local_stag_rt.log
  30 42
  $ for log in poly_run_local.log poly_run_local_stag_rt.log; do
  >   grep -c 'compiling' $log
  >   grep -c 'unloading' $log
  >   sed -n 's/.*(\([0-9]*\) loaded)$/\1/p' $log | sort -n | tail -1
  >   sed -n 's/.*(\([0-9]*\) items emitted).*/\1/p' $log | sort -n | tail -1
  > done
  62
  43
  21
  4
  62
  43
  21
  4
