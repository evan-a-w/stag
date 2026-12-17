A frame sealed [_ : Copy] by a library's interface is copied with its
implementation's instance, given those of what it is over: checking a dependent
against the interface and building the whole program agree.

The library's own copy instance for what the frame holds is not exported, and
is the one used:

  $ touch stag-project
  $ mkdir gen bin
  $ echo '(library (name gen))' > gen/stag
  $ cat > gen/g.stag <<'X'
  > type u = U of array[int]
  > let copy_arr (a : array[int]) = copy a
  > implicit module U_copy : Copy with type t = u = struct
  >   type t = u
  >   let free (_ : t @ local) = ()
  >   let copy (x : t) = match x with U a -> (print_endline "deep copy"; U (copy_arr a))
  > end
  > module A = struct
  >   let make (n : int) = fun (_ : unit) =>
  >     let p = U [| n |] in
  >     yield 0;
  >     match p with U a -> (a.[0] <- Int.add a.[0] 1; a.[0])
  > end
  > module I = struct
  >   let ignore _ = fun (_ : unit) => (yield 0; 1)
  > end
  > X
  $ cat > gen/gen.stagi <<'X'
  > module G : sig
  >   type u = U of array[int]
  >   module A : sig
  >     val make : int -> (unit =[int]=> int)[_ : Copy]
  >   end
  >   module I : sig
  >     val ignore : 'a -> (unit =[int]=> int)[_ : Copy]
  >   end
  > end
  > X
  $ echo '(executable (name main) (libraries gen))' > bin/stag
  $ cat > bin/main.stag <<'X'
  > let main =
  >   let mut a = Gen.G.A.make 3 in
  >   let _ = a () in
  >   let mut b = copy a in
  >   (match b () with
  >    | Return n -> print_endline (Int.to_string n)
  >    | Yield _ -> ());
  >   match a () with
  >   | Return n -> print_endline (Int.to_string n)
  >   | Yield _ -> ()
  > X
  $ stag-build build -explain
  gen: checked
  main: checked without gen/g.stag
  $ stag-build exec main
  deep copy
  4
  4

A frame over ['a] asks [Copy] of ['a], as the signature says, even if the
implementation does not hold it, both checked against the interface and in one
file:

  $ cat > bin/main.stag <<'X'
  > let f (p : ptr[int]) =
  >   let mut a = Gen.G.I.ignore p in
  >   let mut b = copy a in
  >   let _ = b in
  >   ()
  > let main = f (Ptr.make 1)
  > X
  $ stag-build build -explain 2>&1 | grep -c 'No implicit `Copy`'
  1

  $ cat > one.stag <<'X'
  > module I : sig
  >   val ignore : 'a -> (unit =[int]=> int)[_ : Copy]
  > end = struct
  >   let ignore _ = fun (_ : unit) => (yield 0; 1)
  > end
  > let f (p : ptr[int]) =
  >   let mut a = I.ignore p in
  >   let mut b = copy a in
  >   let _ = b in
  >   ()
  > X
  $ stag check one.stag 2>&1 | grep -c 'No implicit `Copy`'
  1

A frame over ['a] that holds an ['a] is copied with the user's instance for
['a], given to the library's:

  $ cat > gen/g.stag <<'X'
  > module H = struct
  >   let hold x = fun (_ : unit) => (yield 0; let _ = x in 1)
  > end
  > X
  $ cat > gen/gen.stagi <<'X'
  > module G : sig
  >   module H : sig
  >     val hold : 'a -> (unit =[int]=> int)[_ : Copy]
  >   end
  > end
  > X
  $ cat > bin/main.stag <<'X'
  > type v = V of int
  > implicit module V_copy : Copy with type t = v = struct
  >   type t = v
  >   let free (_ : t @ local) = print_endline "free v"
  >   let copy (x : t) = (print_endline "copy v"; x)
  > end
  > let main =
  >   let mut a = Gen.G.H.hold (V 1) in
  >   let mut b = copy a in
  >   free a;
  >   free b
  > X
  $ stag-build build -explain
  gen: checked
  main: checked without gen/g.stag
  $ stag-build exec main
  copy v
  free v
  free v

A frame capturing an array of handles, whose `Copy` a library gives through
its interface, copied in a dependent:

  $ rm -rf h g bin gen; mkdir h g
  $ echo '(library (name h))' > h/stag
  $ echo '(library (name g) (libraries h))' > g/stag
  $ cat > h/handle.stag <<'X'
  > type t['a] = {cell : ptr['a]}
  > implicit module Copy ['a] : Copy with type t = t['a] = struct
  >   type nonrec t = t['a]
  >   let free (_ : t @ local) = ()
  >   let copy (x : t @ borrowed) = Unsafe.assume_owned x
  > end
  > X
  $ cat > h/handle.stagi <<'X'
  > type t['a] = {cell : ptr['a]}
  > implicit module Copy ['a] : Copy with type t = t['a]
  > X
  $ cat > h/h.stag <<'X'
  > type t['a] = Handle.t['a]
  > let read (n : t[int]) = fun (_ : unit) => yield 0; n.cell.*
  > let node {C : Copy with type t = (unit =[int]=> 'a)['k]} (body : C.t) : C.t = C.copy body
  > X
  $ cat > g/a.stag <<'X'
  > let make (inputs : array[H.H.t[int]]) =
  >   H.H.node (fun (_ : unit) =>
  >     let loop (i : int) (acc : int) =
  >       match Int.lt i (Array.length inputs) with
  >       | false -> acc
  >       | true ->
  >         let x = yield_from (H.H.read (copy inputs.[i])) () in
  >         loop (Int.add i 1) (Int.add acc x)
  >     in
  >     loop 0 0)
  > let%expect_test "e" =
  >   let mut c = make [| { cell = Ptr.make 3 } |] in
  >   let _ = resume (&c) () in
  >   (match resume (&c) () with Return n -> print_int n | Yield _ -> ());
  >   free c;
  >   [%expect {| 3 |}]
  > X
  $ stag-build test
  $ stag-build test -compiled

Snapshots of a frame suspended in a sealed `[_ : Copy]` child, copied and
freed by an implicit parameter's instance:

  $ cat > h/h.stag <<'X'
  > type t['a] = {cell : ptr['a]}
  > implicit module T_copy ['a] : Copy with type t = t['a] = struct
  >   type nonrec t = t['a]
  >   let free (_ : t @ local) = ()
  >   let copy (x : t @ borrowed) = Unsafe.assume_owned x
  > end
  > let make (x : 'a) : t['a] = {cell = Ptr.make x}
  > let read (n : t[int]) = fun (_ : unit) =>
  >   yield 0;
  >   n.cell.*
  > X
  $ cat > h/h.stagi <<'X'
  > type t['a]
  > implicit module T_copy ['a] : Copy with type t = t['a]
  > val make : 'a -> t['a]
  > val read : t[int] -> (unit =[int]=> int)[_ : Copy]
  > X
  $ cat > g/a.stag <<'X'
  > module type R = sig
  >   type k : unsized
  >   val mut co : k
  >   val restart : ptr[k] @ local -> unit
  >   val step : ptr[k] @ local -> option[int]
  >   val snapshot : ptr[k] @ local -> unit
  > end
  > 
  > let pack {C : Copy with type t = (unit =[int]=> int)['k]} (body : C.t) : (module R) =
  >   (module struct
  >     type k = C.t
  >     let mut co = C.copy body
  >     let snaps : array[box[C.t]] = [||]
  >     let restart (p : ptr[C.t] @ local) =
  >       let loop _ =
  >         match Array.pop snaps with
  >         | Some s -> C.free s.*; loop ()
  >         | None -> ()
  >       in
  >       loop ();
  >       C.free p.*;
  >       p.* <- C.copy body
  >     let step (p : ptr[C.t] @ local) =
  >       match resume p () with
  >       | Yield _ -> None
  >       | Return r -> Some r
  >     let snapshot (p : ptr[C.t] @ local) = Array.push snaps (Box.make (C.copy p.*))
  >   end : R)
  > 
  > let%expect_test "package, snapshots, restart" =
  >   let inputs = Array.init 3 (fun (i : int) -> H.H.make (Int.add i 1)) in
  >   let r = pack (fun (_ : unit) =>
  >     let loop (i : int) (acc : int) =
  >       match Int.lt i (Array.length inputs) with
  >       | false -> acc
  >       | true ->
  >         let x = yield_from (H.H.read (copy inputs.[i])) () in
  >         loop (Int.add i 1) (Int.add (Int.mul acc 10) x)
  >     in
  >     loop 0 0) in
  >   let module R = (val r : R) in
  >   let run _ =
  >     let loop _ =
  >       match R.step (&R.co) with
  >       | None -> R.snapshot (&R.co); loop ()
  >       | Some v -> v
  >     in
  >     print_int (loop ())
  >   in
  >   run ();
  >   R.restart (&R.co);
  >   run ();
  >   [%expect {| 123123 |}]
  > X
  $ rm h/handle.stag h/handle.stagi
  $ stag-build test
  $ stag-build test -compiled
