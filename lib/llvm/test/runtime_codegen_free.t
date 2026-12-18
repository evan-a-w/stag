What a run of compiled code makes outlives it: closures, partial
applications, exceptions, code values, and a function tail-called after its
closure is gone, each used after [churn] has run many distinct pieces of
code, whose run objects are unloaded once nothing they made is reachable:

  $ cat > free.stag <<'EOF'
  > let sink = Ptr.make (Ptr.make 0)
  > let garbage (n : int) =
  >   match n with
  >   | 0 -> ()
  >   | _ -> sink.* <- Ptr.make n; garbage (Int.sub n 1)
  > let build (n : int) =
  >   match n with
  >   | 0 -> .< 0 >.
  >   | _ -> .< Int.add 1 .~(build (Int.sub n 1)) >.
  > let churn_from (i : int) (n : int) =
  >   match n with
  >   | 0 -> 0
  >   | _ ->
  >     let _ = Stag.Code.run .< let id x = x in let f (u : unit) = id 1 in Int.add (f ()) .~(build i) >. in
  >     garbage 20000;
  >     churn_from (Int.add i 1) (Int.sub n 1)
  > let churn (n : int) = churn_from 1 n
  > exception Carried of (int -> int)
  > let closure = Stag.Code.run .< let k = Ptr.make 1 in fun (x : int) -> Int.add x k.* >.
  > let partial = (Stag.Code.run .< let k = Ptr.make 2 in fun (a : int) (b : int) -> Int.add (Int.add a b) k.* >.) 10
  > let raised =
  >   match Stag.Code.run .< let k = Ptr.make 3 in Int.add 0 (raise (Carried (fun (x : int) -> Int.add x k.*))) >. with
  >   | exception Carried f -> f
  >   | n -> fun (x : int) -> n
  > let code = Stag.Code.run .< fun (x @ portable) -> .< let id y = y in Int.add (id x) 4 >. >.
  > let built = code 100
  > let tail_called =
  >   let go (u : unit) =
  >     (Stag.Code.run
  >        .< let last (x : int) = Int.add x 1 in
  >           let helper (x : int) = let _ = churn 30 in last x in
  >           fun (u : unit) -> helper 41 >.) ()
  >   in
  >   go ()
  > let main =
  >   let _ = churn 30 in
  >   print_int (closure 100);
  >   print_string " ";
  >   print_int (partial 20);
  >   print_string " ";
  >   print_int (raised 100);
  >   print_string " ";
  >   print_int (Stag.Code.run built);
  >   print_string " ";
  >   print_int tail_called;
  >   print_endline ""
  > EOF
  $ stag compile -runtime-codegen free.stag -o free
  $ STAG_JIT_DEBUG=1 ./free 2> jit.log
  101 32 103 104 42
  $ stag compile -runtime-codegen -runtime stag free.stag -o free_stag_rt
  $ STAG_JIT_DEBUG=1 ./free_stag_rt 2> jit_stag_rt.log
  101 32 103 104 42

Each of the 66 distinct pieces of code is compiled once; all but those whose
results are kept, and the 16 most recently used, are unloaded, so at most a
bounded number of run objects is ever loaded; and what an object emits (its
items and those they name) doesn't grow with the code compiled before it, as
unloaded code is gone from the program:

  $ for log in jit.log jit_stag_rt.log; do
  >   grep -c 'compiling' $log
  >   grep -c 'unloading' $log
  >   sed -n 's/.*(\([0-9]*\) loaded)$/\1/p' $log | sort -n | tail -1
  >   sed -n 's/.*(\([0-9]*\) items emitted).*/\1/p' $log | sort -n | tail -1
  > done
  66
  45
  22
  9
  66
  45
  22
  9

A run function's tail call pops its frame, and with it what holds the run
object, before the callee runs; so the call has to be a real tail call (a
[musttail] call of a [tailcc] function), or the callee would return into an
unloaded object. Tail calls whose callee takes arguments on the stack, called
directly or through a closure, from a run object to the program's code while
that unloads it:

  $ cat > tail.stag <<'EOF'
  > let sink = Ptr.make (Ptr.make 0)
  > let garbage (n : int) =
  >   match n with
  >   | 0 -> ()
  >   | _ -> sink.* <- Ptr.make n; garbage (Int.sub n 1)
  > let build (n : int) =
  >   match n with
  >   | 0 -> .< 0 >.
  >   | _ -> .< Int.add 1 .~(build (Int.sub n 1)) >.
  > let churn_from (i : int) (n : int) =
  >   match n with
  >   | 0 -> 0
  >   | _ ->
  >     let _ = Stag.Code.run .< let id x = x in let f (u : unit) = id 1 in Int.add (f ()) .~(build i) >. in
  >     garbage 20000;
  >     churn_from (Int.add i 1) (Int.sub n 1)
  > let churn (n : int) = churn_from 1 n
  > let big (a : int) (b : int) (c : int) (d : int) (e : int) (f : int) (g : int) (h : int) (i : int) (j : int) =
  >   garbage 50000;
  >   let _ = churn 40 in
  >   garbage 50000;
  >   Int.add a (Int.add b (Int.add c (Int.add d (Int.add e (Int.add f (Int.add g (Int.add h (Int.add i j))))))))
  > let direct (u : unit) =
  >   (Stag.Code.run .< let k (x : int) = big x 1 2 3 4 5 6 7 8 9 in fun (u : unit) -> k 41 >.) ()
  > let indirect (u : unit) =
  >   (Stag.Code.run
  >      .< let k (f : int -> int -> int -> int -> int -> int -> int -> int -> int -> int -> int) (x : int) =
  >           f x 1 2 3 4 5 6 7 8 9
  >         in
  >         fun (u : unit) -> k big 42 >.) ()
  > let main =
  >   print_int (direct ());
  >   print_string " ";
  >   print_int (indirect ());
  >   print_endline ""
  > EOF
  $ stag compile -runtime-codegen tail.stag -o tail
  $ ./tail
  86 87
  $ stag compile -runtime-codegen -runtime stag tail.stag -o tail_stag_rt
  $ ./tail_stag_rt
  86 87

The JIT always compiles run objects at -O2; -O 0 affects the program's own
code (where [direct] and [indirect] tail-call from):

  $ stag compile -O 0 -runtime-codegen tail.stag -o tail_o0
  $ ./tail_o0
  86 87

What run code adds to the program (the objects that stay loaded) is
interned: string literals and exception names by content and name, quote
templates by content (their binders numbered within the template), and the
syntax blocks code points at by content. So distinct pieces of code that
raise, build code with literals and annotations, and run it, add nothing
after the first:

  $ cat > statics.stag <<'EOF'
  > let build (n : int) =
  >   match n with
  >   | 0 -> .< 0 >.
  >   | _ -> .< Int.add 1 .~(build (Int.sub n 1)) >.
  > exception Boom of string
  > let churn_from (i : int) (n : int) =
  >   match n with
  >   | 0 -> 0
  >   | _ ->
  >     let c =
  >       Stag.Code.run
  >         .< let q = .< let t : string = "inner" in String.length t >. in
  >            match raise (Boom "outer") with
  >            | exception Boom m -> let _ = Int.add (String.length m) .~(build i) in q
  >            | _ -> q >.
  >     in
  >     let _ = Stag.Code.run c in
  >     churn_from (Int.add i 1) (Int.sub n 1)
  > let main = print_int (churn_from 1 30); print_endline ""
  > EOF
  $ stag compile -runtime-codegen statics.stag -o statics
  $ STAG_JIT_DEBUG=1 ./statics 2> statics.log
  0
  $ stag compile -runtime-codegen -runtime stag statics.stag -o statics_stag_rt
  $ STAG_JIT_DEBUG=1 ./statics_stag_rt 2> statics_stag_rt.log
  0
  $ for log in statics.log statics_stag_rt.log; do
  >   grep -c 'compiling' $log
  >   grep -c 'gained 0 statics, 0 exception names and 0 type table entries' $log
  >   awk '/gained/ { s += $5; e += $7; t += $11 } END { print s, e, t }' $log
  > done
  31
  29
  4 1 0
  31
  29
  4 1 0

A quote in run code that captures locals carries their types in its own
capture table (each with its name and exact type, written in the code's type
tables), not in a table of the program's, so distinct pieces of code capturing
an int, a string and a tuple add no type table entries:

  $ cat > captures.stag <<'EOF'
  > let build (n : int) =
  >   match n with
  >   | 0 -> .< 0 >.
  >   | _ -> .< Int.add 1 .~(build (Int.sub n 1)) >.
  > let churn_from (i : int) (n : int) =
  >   match n with
  >   | 0 -> 0
  >   | _ ->
  >     let c =
  >       Stag.Code.run
  >         .< fun (x @ portable) (s @ portable) ->
  >              let _ = .~(build i) in
  >              let t = (x, s) in
  >              .< match t with (a, b) -> Int.add (Int.add x (Int.add a (String.length b))) .~(build i) >. >.
  >     in
  >     let r = Stag.Code.run (c 5 "ab") in
  >     Int.add r (churn_from (Int.add i 1) (Int.sub n 1))
  > let main = print_int (churn_from 1 30); print_endline ""
  > EOF
  $ stag compile -runtime-codegen captures.stag -o captures
  $ STAG_JIT_DEBUG=1 ./captures 2> captures.log
  825
  $ stag compile -runtime-codegen -runtime stag captures.stag -o captures_stag_rt
  $ STAG_JIT_DEBUG=1 ./captures_stag_rt 2> captures_stag_rt.log
  825
  $ for log in captures.log captures_stag_rt.log; do
  >   grep -c 'compiling' $log
  >   grep -c 'gained 0 statics, 0 exception names and 0 type table entries' $log
  >   awk '/gained/ { s += $5; e += $7; t += $11 } END { print s, e, t }' $log
  > done
  60
  58
  4 0 0
  60
  58
  4 0 0

Run sites are numbered by their type in the same way, so a [Stag.Code.run]
in run code adds no run site, and code it runs at a type an earlier
compilation ran the same code at is not compiled again:

  $ cat > run_sites.stag <<'EOF'
  > let build (n : int) =
  >   match n with
  >   | 0 -> .< 0 >.
  >   | _ -> .< Int.add 1 .~(build (Int.sub n 1)) >.
  > let churn_from (i : int) (n : int) =
  >   match n with
  >   | 0 -> 0
  >   | _ ->
  >     let r =
  >       Stag.Code.run
  >         .< let _ = .~(build i) in
  >            Int.add (Stag.Code.run .< 1 >.) (String.length (Stag.Code.run .< "ab" >.)) >.
  >     in
  >     Int.add r (churn_from (Int.add i 1) (Int.sub n 1))
  > let main = print_int (churn_from 1 30); print_endline ""
  > EOF
  $ stag compile -runtime-codegen run_sites.stag -o run_sites
  $ STAG_JIT_DEBUG=1 ./run_sites 2> run_sites.log
  90
  $ stag compile -runtime-codegen -runtime stag run_sites.stag -o run_sites_stag_rt
  $ STAG_JIT_DEBUG=1 ./run_sites_stag_rt 2> run_sites_stag_rt.log
  90
  $ for log in run_sites.log run_sites_stag_rt.log; do
  >   grep -c 'compiling' $log
  >   grep -c 'gained 0 statics, 0 exception names and 0 type table entries' $log
  >   awk '/gained/ { s += $5; e += $7; t += $11 } END { print s, e, t }' $log
  > done
  32
  30
  4 0 1
  32
  30
  4 0 1

A static buffer ([Unsafe.Raw_ptr.static_buf]) is storage, one per call site
of the compiled code, living as long as the program (as a C [static] in a
function), also when run code makes it: it goes in the program object and is
never freed. So each distinct piece of code with its own buffer adds that one
buffer to the program and nothing else, and equal code reused through the
JIT's cache shares it:

  $ cat > static_buf.stag <<'EOF'
  > let sink = Ptr.make (Ptr.make 0)
  > let garbage (n : int) =
  >   match n with
  >   | 0 -> ()
  >   | _ -> sink.* <- Ptr.make n; garbage (Int.sub n 1)
  > let build (n : int) =
  >   match n with
  >   | 0 -> .< 0 >.
  >   | _ -> .< Int.add 1 .~(build (Int.sub n 1)) >.
  > let g_buf = Unsafe.Raw_ptr.static_buf 16
  > let churn_from (i : int) (n : int) =
  >   match n with
  >   | 0 -> 0
  >   | _ ->
  >     let r =
  >       Stag.Code.run
  >         .< let b = Unsafe.Raw_ptr.static_buf 64 in
  >            let _ = Unsafe.Raw_ptr.store_i64 b 0 (Int.add (Unsafe.Raw_ptr.load_i64 b 0) .~(build i)) in
  >            let _ = Unsafe.Raw_ptr.store_i64 g_buf 0 (Int.add (Unsafe.Raw_ptr.load_i64 g_buf 0) 1) in
  >            Unsafe.Raw_ptr.load_i64 b 0 >.
  >     in
  >     garbage 20000;
  >     Int.add r (churn_from (Int.add i 1) (Int.sub n 1))
  > let main =
  >   print_int (churn_from 1 30);
  >   print_string " ";
  >   print_int (Unsafe.Raw_ptr.load_i64 g_buf 0);
  >   print_endline ""
  > EOF
  $ stag compile -runtime-codegen static_buf.stag -o static_buf
  $ STAG_JIT_DEBUG=1 ./static_buf 2> static_buf.log
  465 30
  $ stag compile -runtime-codegen -runtime stag static_buf.stag -o static_buf_stag_rt
  $ STAG_JIT_DEBUG=1 ./static_buf_stag_rt 2> static_buf_stag_rt.log
  465 30
  $ for log in static_buf.log static_buf_stag_rt.log; do
  >   grep -c 'compiling' $log
  >   grep -c 'gained 1 statics, 0 exception names and 0 type table entries' $log
  >   awk '/gained/ { s += $5; e += $7; t += $11 } END { print s, e, t }' $log
  >   grep -c 'unloading' $log
  > done
  30
  30
  30 0 0
  13
  30
  30
  30 0 0
  13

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

How many are unloaded, and when, depends on when collections happen: with
STAG_GC_DEBUG (a collection at every allocation) the counts are checked
against bounds instead (without unloading, all 62 would be loaded at the end).

  $ for log in poly_run_local.log poly_run_local_stag_rt.log; do
  >   grep -c 'compiling' $log
  >   unloaded=$(grep -c 'unloading' $log)
  >   max_loaded=$(sed -n 's/.*(\([0-9]*\) loaded)$/\1/p' $log | sort -n | tail -1)
  >   if [ -z "$STAG_GC_DEBUG" ]; then
  >     echo "$unloaded unloaded, at most $max_loaded loaded at once"
  >   elif [ $unloaded -ge 31 ] && [ $max_loaded -le 31 ]; then
  >     echo "43 unloaded, at most 21 loaded at once"
  >   else
  >     echo "$unloaded unloaded, at most $max_loaded loaded at once (bounds: >= 31, <= 31)"
  >   fi
  >   sed -n 's/.*(\([0-9]*\) items emitted).*/\1/p' $log | sort -n | tail -1
  > done
  62
  43 unloaded, at most 21 loaded at once
  4
  62
  43 unloaded, at most 21 loaded at once
  4
