open! Import

(* The errors of [source], else its signature with modes. *)
let check source =
  match Mode_helpers.located_errors source with
  | Error errors ->
    List.iter errors ~f:(fun (loc, message) ->
      printf "%s: %s\n" (Loc.to_string loc) message)
  | Ok () ->
    (match Mode_helpers.signature source with
     | Ok signature -> print_string signature
     | Error errors -> List.iter errors ~f:print_endline)
;;

let%expect_test "[&x] of a [let mut] is a writable pointer to its cell" =
  check
    {|
let incr (p : ptr[int]) = p.* <- Int.add p.* 1
let f (u : unit) = let mut x = 1 in incr (&x); x
let g (u : unit) = let mut x = { `a = 1 } in let p = &x in p.*.`a <- 2; x
|};
  [%expect
    {|
    val incr : ptr[int] @ 'm0 -> unit @ _ with 'm0 <= writable
    val f : unit @ _ -> int @ _
    val g : unit @ _ -> {`a : int} @ _
    |}]
;;

let%expect_test "what the cell holds is the pointer's pointee" =
  check
    {|
let f (u : unit) =
  let mut x = Ptr.make 1 in
  let p = &x in
  p.* <- Ptr.make 2;
  x.*
let g (u : unit) =
  let mut x = 1 in
  let p : ptr[string] = &x in
  0
|};
  [%expect
    {| t.stag:9:24-26: This expression has type int but an expression was expected of type string |}]
;;

let%expect_test "the pointer is local to the variable's region" =
  check
    {|
let escape (u : unit) = let mut x = 1 in &x
let in_exclave (u : unit) = let mut x = 1 in exclave_ (&x).*
let global (u : unit) = let mut x = 1 in let p @ global = &x in 0
let stored (q : ptr[ptr[int]]) = let mut x = 1 in q.* <- &x
|};
  [%expect
    {|
    t.stag:2:24-43: This is local, because it is the address of x, which may be in its region (at t.stag:2:41-43), then it is the address of x (at t.stag:2:41-43), but must be at most regional, because the function returns it, ending its region (return it with [exclave_] instead) (at t.stag:2:24-43)
    t.stag:3:54-58: This is local, because it is the address of x, which may be in its region (at t.stag:3:54-58), then the address of x is taken in an [exclave_] (at t.stag:3:54-58), but must be at most regional, because the [exclave_] has ended its region (at t.stag:3:54-58)
    t.stag:4:49-55: This is local, because it is the address of x, which may be in its region (at t.stag:4:58-60), then it is the address of x (at t.stag:4:58-60), then it is bound by an annotated let (at t.stag:4:49-55), but must be at most global, because it is annotated global (at t.stag:4:49-55)
    t.stag:5:50-59: This is local, because it is the address of x, which may be in its region (at t.stag:5:57-59), then it is the address of x (at t.stag:5:57-59), but must be at most global, because it is stored through a pointer, which may outlive any region (at t.stag:5:57-59)
    |}]
;;

let%expect_test "inside a closure or [region_], it may leave them" =
  check
    {|
let in_closure (u : unit) =
  let mut x = 1 in
  let get (u : unit) = &x in
  (get ()).*
let in_region (u : unit) =
  let mut x = 1 in
  let p = region_ (&x) in
  p.*
|};
  [%expect
    {|
    val in_closure : unit @ _ -> int @ _
    val in_region : unit @ _ -> int @ _
    |}]
;;

let%expect_test "stores need a writable pointer" =
  check
    {|
let store (p : ptr[int] @ read_only) = p.* <- 1
let read (p : ptr[int] @ read_only) = p.*
let deep (p : ptr[ptr[int]] @ read_only) = p.*.* <- 1
let deep_read (p : ptr[ptr[int]] @ read_only) = p.*.*
let array (a : array[int] @ read_only) = a.[0] <- 1
let length (a : array[int] @ read_only) = Array.length a
|};
  [%expect
    {|
    t.stag:2:39-42: This is read_only, because it is annotated read_only (at t.stag:2:26-35), then p is passed to the function (at t.stag:2:39-47), then p is used (at t.stag:2:39-40), then it is read from a pointer's cell, which may hold it (at t.stag:2:39-42), then it is dereferenced (at t.stag:2:39-42), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at t.stag:2:39-42)
    t.stag:4:43-48: This is read_only, because it is annotated read_only (at t.stag:4:30-39), then p is passed to the function (at t.stag:4:43-53), then p is used (at t.stag:4:43-44), then it is read from a pointer's cell, which may hold it (at t.stag:4:43-46), then it is dereferenced (at t.stag:4:43-46), then it is read from a pointer's cell, which may hold it (at t.stag:4:43-48), then it is dereferenced (at t.stag:4:43-48), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at t.stag:4:43-48)
    t.stag:6:41-51: This is read_only, because it is annotated read_only (at t.stag:6:28-37), then a is passed to the function (at t.stag:6:41-51), then a is used (at t.stag:6:41-42), but must be at most writable, because it is mutated (at t.stag:6:41-51)
    |}]
;;

let%expect_test "only a local variable in the same stage can be addressed" =
  check
    {|
let immutable_escape (u : unit) = let x = 1 in &x
let pointee (p : ptr[int]) = &p.*
let mut counter = 0
let toplevel (u : unit) = &counter
let quoted (u : unit) = let mut x = 1 in .< &x >.
let quoted_imm (u : unit) = let x = 1 in .< &x >.
let bad_place (u : unit) = &(1, 2)
let self_rec (n : int) = let _ = &self_rec in n
let local_self_rec (u : unit) = let f (n : int) = let _ = &f in n in f 1
|};
  [%expect
    {|
    t.stag:2:34-49: This is local, because it is the address of x, which may be in its region (at t.stag:2:47-49), then it is the address of x (at t.stag:2:47-49), but must be at most regional, because the function returns it, ending its region (return it with [exclave_] instead) (at t.stag:2:34-49)
    t.stag:5:26-34: This has no address to take: only a local variable's address can be taken, not a toplevel's
    t.stag:6:44-46: This has no address to take: the variable is bound at another stage
    t.stag:7:44-46: This has no address to take: the variable is bound at another stage
    t.stag:8:27-34: This has no address to take: only a place's address can be taken: a local variable, a pointee ([p.*]), an array element ([a.[i]]), or a field of one
    t.stag:9:33-42: This has no address to take: only a local variable's address can be taken, not a toplevel's
    t.stag:10:58-60: This has no address to take: a variable's address can't be taken in its own definition
    |}]
;;

let ext = {|
let ext (x : string) = let y @ external = x in y
|}

let%expect_test "[&] of a field, a pointee or an element" =
  check
    {|
type inner = { c : int; d : string }
type r = { a : int; b : inner }
let pointee (p : ptr[int]) = &p.*
let field (p : ptr[r]) = &p.*.b.c
let whole_field (p : ptr[r]) = &p.*.b
let of_var (u : unit) = let mut x = { a = 1; b = { c = 2; d = "" } } in (&x.b.c).* <- 3; x.b.c
let element (a : array[int]) = &a.[0]
let element_field (a : array[{ `x : int; `y : char }]) = &a.[1].`y
let poly (p : ptr[{ `x : int; `y : bool }]) = &p.*.`y
let boxed (b : box[r]) = &b.*.b
let through (p : ptr[ptr[r]]) = &p.*.*.b.d
let infer p = &p.*.b
|};
  [%expect
    {|
    type inner = { c : int; d : string }
    type r = { a : int; b : inner }
    val pointee : ptr[int] @ 'm0 -> ptr[int] @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
    val field : ptr[r] @ 'm0 -> ptr[int] @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
    val whole_field : ptr[r] @ 'm0 -> ptr[inner] @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
    val of_var : unit @ _ -> int @ _
    val element : array[int] @ 'm0 -> ptr[int] @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
    val element_field : array[{`x : int; `y : char}] @ 'm0 -> ptr[char] @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
    val poly : ptr[{`x : int; `y : bool}] @ 'm0 -> ptr[bool] @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
    val boxed : box[r] @ 'm0 -> box[inner] @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
    val through : ptr[ptr[r]] @ 'm0 -> ptr[string] @ 'm1 with access('m0) <= access('m1) and ownership('m0) <= ownership('m1) and nonportable gc <= 'm1
    val infer : ptr[r @@ 'm0] @ 'm1 -> ptr[inner @@ 'm0] @ 'm2 with 'm1 <= 'm2 and release(locality('m1)) <= locality('m2)
    |}]
;;

let%expect_test "the pointer takes its base's access" =
  check
    {|
type r = { a : int; b : int }
let read_only (p : ptr[r] @ read_only) = (&p.*.b).* <- 1
let read_only_array (a : array[int] @ read_only) = (&a.[0]).* <- 1
let store_box (b : box[r]) = (&b.*.a).* <- 1
|};
  [%expect
    {|
    t.stag:3:41-51: This is read_only, because it is annotated read_only (at t.stag:3:28-37), then p is passed to the function (at t.stag:3:41-56), then p is used (at t.stag:3:43-44), then it is read from a pointer's cell, which may hold it (at t.stag:3:41-51), then it is dereferenced (at t.stag:3:41-51), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at t.stag:3:41-51)
    t.stag:4:51-61: This is read_only, because it is annotated read_only (at t.stag:4:38-47), then a is passed to the function (at t.stag:4:51-66), then a is used (at t.stag:4:53-54), then it is read from a pointer's cell, which may hold it (at t.stag:4:51-61), then it is dereferenced (at t.stag:4:51-61), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at t.stag:4:51-61)
    t.stag:5:29-44: A box is immutable: only a pointer ([ptr]) can be stored to
    |}]
;;

let%expect_test "the pointer takes its base's locality" =
  check
    {|
type r = { a : int; b : int }
let local (u : unit) = let p @ local = stack_ (Ptr.make { a = 1; b = 2 }) in &p.*.a
let local_array (u : unit) = let a = stack_ [| 1; 2 |] in &a.[0]
let local_var (u : unit) = let mut x = { a = 1; b = 2 } in &x.a
|};
  [%expect
    {|
    t.stag:3:23-83: This is local, because it is annotated local (at t.stag:3:31-36), then p is used (at t.stag:3:78-79), but must be at most regional, because the function returns it, ending its region (return it with [exclave_] instead) (at t.stag:3:23-83)
    t.stag:4:29-64: This is local, because it is allocated by [stack_] (at t.stag:4:37-54), then it is part of the value (at t.stag:4:37-54), then a is used (at t.stag:4:59-60), but must be at most regional, because the function returns it, ending its region (return it with [exclave_] instead) (at t.stag:4:29-64)
    t.stag:5:27-63: This is local, because it is the address of x, which may be in its region (at t.stag:5:59-63), then it is the address of x (at t.stag:5:59-63), but must be at most regional, because the function returns it, ending its region (return it with [exclave_] instead) (at t.stag:5:27-63)
    |}];
  check
    {|
type r = { a : int; b : int }
let global (p : ptr[r]) = let q @ global = &p.*.a in q
let global_array (a : array[int]) = let q @ global = &a.[0] in q
let local_var (u : unit) = let mut x = { a = 1; b = 2 } in (&x.a).* <- 2; x.a
|};
  [%expect
    {|
    type r = { a : int; b : int }
    val global : ptr[r] @ 'm0 -> ptr[int] @ 'm1 with 'm0 <= 'm1 and 'm0 <= global
    val global_array : array[int] @ 'm0 -> ptr[int] @ 'm1 with 'm0 <= 'm1 and 'm0 <= global
    val local_var : unit @ _ -> int @ _
    |}]
;;

let%expect_test "an element's address needs a pointer-free element" =
  check
    {|
let strings (a : array[string]) = &a.[0]
let options (a : array[option[int]]) = &a.[0]
let poly (a : array['a]) = &a.[0]
|};
  [%expect
    {| t.stag:2:34-40: This has no address to take: the array's elements, of type string, have pointers, which a pop or clear zeroes |}];
  check
    {|
let ok (a : array[int * char]) = &a.[0]
let poly (a : array['a]) = &a.[0]
let infer a = &a.[0]
let later a = let p = &a.[0] in Array.push a "s"; p
|};
  [%expect
    {| t.stag:5:45-48: This type has pointers, because its type turned out to be string, which has pointers, but must be pointer-free, because its address is taken, which a pop or clear could leave pointing at a zeroed pointer (at t.stag:5:22-28) |}];
  check
    {|
let poly (a : array['a]) = &a.[0]
let infer a = &a.[0]
let use (u : unit) = infer [| 1 |]
|};
  [%expect
    {|
    val poly : array['a] @ 'm0 -> ptr['a] @ 'm1 with 'a : pointer_free and 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
    val infer : array['a] @ 'm0 -> ptr['a] @ 'm1 with 'a : pointer_free and 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
    val use : unit @ _ -> ptr[int] @ 'm0 with nonportable gc <= 'm0
    |}]
;;

let%expect_test "the cell's modality composes with the field's" =
  check
    (ext
     ^ {|
type g = { x : string @@ gc; y : string }
let into_field (p : ptr[g]) = (&p.*.x).* <- ext "x"
|}
    );
  [%expect
    {| t.stag:5:44-51: This is external, because it is annotated external (at t.stag:2:31-39), then y is used (at t.stag:2:47-48), then the function returns it (at t.stag:2:23-48), then the function returns it (at t.stag:5:44-51), but must be at most gc, because it is stored into a cell, which holds only what fits its modality (at t.stag:5:44-51) |}];
  check
    (ext
     ^ {|
type g = { x : string @@ gc; y : string }
let from_ext_cell (p : ptr[g @@ external]) = &p.*.x
let from_ext_cell_y (p : ptr[g @@ external]) = &p.*.y
|}
    );
  [%expect
    {|
    val ext : string @ 'm0 -> string @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and external <= 'm1
    type g = { x : string @@ gc; y : string }
    val from_ext_cell : ptr[g @@ external] @ 'm0 -> ptr[string] @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
    val from_ext_cell_y : ptr[g @@ external] @ 'm0 -> ptr[string @@ external] @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
    |}]
;;

let%expect_test "only places" =
  check
    {|
type s = { a : int }
let f (u : unit) = { a = 1 }
let call (u : unit) = &(f ()).a
let not_record (p : ptr[int]) = &p.*.a
|};
  [%expect
    {|
    t.stag:4:22-31: This has no address to take: only a place's address can be taken: a local variable, a pointee ([p.*]), an array element ([a.[i]]), or a field of one
    t.stag:5:33-36: This expression has type int but an expression was expected of type s
    |}]
;;

let%expect_test "a field's modality applies through a cell of a variable" =
  check
    {|
type g = { x : string @@ gc; y : string }
let var p = &p.*.x
let fixed (p : ptr[g @@ nonportable external]) = &p.*.x
|};
  [%expect
    {|
    type g = { x : string @@ gc; y : string }
    val var : ptr[g @@ 'm0] @ 'm1 -> ptr[string @@ 'm2] @ 'm3 with stage('m0) <= stage('m2) and meet(provenance('m0), gc) <= provenance('m2) and 'm1 <= 'm3 and release(locality('m1)) <= locality('m3) and 'm2 <= 'm0 and 'm2 <= gc
    val fixed : ptr[g @@ external] @ 'm0 -> ptr[string] @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
    |}]
;;

(* What [mut] parameters were for: the callee writes the caller's [let mut]
   through a local pointer, which can't escape it. *)
let%expect_test "a local pointer parameter writes the caller's variable" =
  check
    {|
type r = { a : int; b : int }
let incr (p : ptr[int] @ local) = p.* <- Int.add p.* 1
let count (u : unit) = let mut c = 0 in incr (&c); incr (&c); c
let field (u : unit) = let mut x = { a = 1; b = 2 } in incr (&x.b); x
|};
  [%expect
    {|
    type r = { a : int; b : int }
    val incr : ptr[int] @ 'm0 -> unit @ _ with local <= 'm0 and 'm0 <= writable
    val count : unit @ _ -> int @ _
    val field : unit @ _ -> r @ _
    |}];
  Source_helpers.run
    ~eval:true
    {|
type r = { a : int; b : int }
let incr (p : ptr[int] @ local) = p.* <- Int.add p.* 1
let count = let mut c = 0 in incr (&c); incr (&c); c
let field = let mut x = { a = 1; b = 2 } in incr (&x.b); x
|};
  [%expect
    {|
    type r = { a : int; b : int }
    val incr : ptr[int] @ local -> unit
    val count : int
    val field : r
    -- evaluated at compile time
    -- evaluated
    (incr <fun>)
    (count 2)
    (field (r (a 1) (b 3)))
    |}];
  check
    {|
let stash = Ptr.make (Ptr.make 0)
let keep (p : ptr[int] @ local) = stash.* <- p
|};
  [%expect
    {| t.stag:3:34-46: This is regional, because it is annotated local (at t.stag:3:25-30), then p is passed to the function (at t.stag:3:34-46), then p is used (at t.stag:3:45-46), but must be at most global, because it is stored through a pointer, which may outlive any region (at t.stag:3:45-46) |}]
;;

let%expect_test "[&x] needs [x] to hold what a pointer's cell may" =
  check
    {|
type r = { a : ptr[int]; b : int }
let local (u : unit) = let mut x = stack_ (Ptr.make 1) in let p = &x in p.*
let local_field (u : unit) =
  let mut x = { a = stack_ (Ptr.make 1); b = 2 } in
  let p = &x.a in
  p.*
let local_offset (u : unit) =
  let mut x = { a = stack_ (Ptr.make 1); b = 2 } in
  x.@(.a)
let read_only (p : ptr[int] @ read_only) = let mut x = p in (&x).*.* <- 1
let read_only_field (p : ptr[int] @ read_only) =
  let mut x = { a = p; b = 2 } in
  (&x.a).*.* <- 1
let read_only_offset (p : ptr[int] @ read_only) =
  let mut x = { a = p; b = 2 } in
  x.@(.a).* <- 1
|};
  [%expect
    {|
    t.stag:3:66-68: This is local, because it is allocated by [stack_] (at t.stag:3:35-54), then it is part of the value (at t.stag:3:35-54), then it initializes x (at t.stag:3:23-75), but must be at most global, because the address of x is taken, so it holds what a pointer's cell may (at t.stag:3:66-68)
    t.stag:6:10-14: This is local, because it is allocated by [stack_] (at t.stag:5:20-39), then it is part of the value (at t.stag:5:20-39), then it is held (at t.stag:5:20-39), then it initializes x (at t.stag:5:2-7:5), but must be at most global, because the address of x is taken, so it holds what a pointer's cell may (at t.stag:6:10-14)
    t.stag:10:2-3: This is local, because it is allocated by [stack_] (at t.stag:9:20-39), then it is part of the value (at t.stag:9:20-39), then it is held (at t.stag:9:20-39), then it initializes x (at t.stag:9:2-10:9), but must be at most global, because the address of x is taken, so it holds what a pointer's cell may (at t.stag:10:2-3)
    t.stag:11:60-64: This is read_only, because it is annotated read_only (at t.stag:11:30-39), then p is passed to the function (at t.stag:11:43-73), then p is used (at t.stag:11:55-56), then it initializes x (at t.stag:11:43-73), but must be at most writable, because the address of x is taken, so it holds what a pointer's cell may (at t.stag:11:60-64)
    t.stag:14:2-8: This is read_only, because it is annotated read_only (at t.stag:12:36-45), then p is passed to the function (at t.stag:13:2-14:17), then p is used (at t.stag:13:20-21), then it is held (at t.stag:13:20-21), then it initializes x (at t.stag:13:2-14:17), but must be at most writable, because the address of x is taken, so it holds what a pointer's cell may (at t.stag:14:2-8)
    t.stag:17:2-3: This is read_only, because it is annotated read_only (at t.stag:15:37-46), then p is passed to the function (at t.stag:16:2-17:16), then p is used (at t.stag:16:20-21), then it is held (at t.stag:16:20-21), then it initializes x (at t.stag:16:2-17:16), but must be at most writable, because the address of x is taken, so it holds what a pointer's cell may (at t.stag:17:2-3)
    |}];
  check
    {|
type r = { a : ptr[int]; b : int }
let global (q : ptr[int]) = let mut x = q in let p = &x in p.*
let field (q : ptr[int]) = let mut x = { a = q; b = 2 } in x.@(.a).* <- 1; (&x.b).*
|};
  [%expect
    {|
    type r = { a : ptr[int]; b : int }
    val global : ptr[int] @ 'm0 -> ptr[int] @ 'm1 with 'm0 <= 'm1 and 'm0 <= global writable owned and nonportable <= 'm1
    val field : ptr[int] @ 'm0 -> int @ _ with 'm0 <= global writable owned
    |}]
;;

let%expect_test "[&x] of an immutable local is [local read_only]" =
  check
    {|
type r = { a : int; b : string }
let read_ptr (p : ptr[int] @ local read_only) = p.*
let read_local (u : unit) = let x = 1 in read_ptr (&x) [@nontail]
let read_param (x : int) = read_ptr (&x) [@nontail]
let read_field (x : r) = read_ptr (&x.a) [@nontail]
let read_offset (x : r) = x.@(.a)
let read_addr_offset (x : r) = read_ptr (&x.@(.a)) [@nontail]
let keep_const (u : unit) =
  let x @ const = 42 in
  let _ = (&x).* in
  .< x >.
let read_only_local (r : ptr[int] @ read_only) =
  let p = &r in
  p.*.*
let region_exclave (u : unit) =
  let x = 1 in
  let p = region_ (exclave_ (&x)) in
  p.*
let exclave_bind (u : unit) : ptr[int] @ local read_only =
  exclave_ (let x = 1 in &x)
let local_module (u : unit) =
  let module M = struct let x = 7 end in
  (&M.x).*
let local_closure (u : unit) =
  let x = 1 in
  let g (u : unit) = &x in
  (g ()).*
let global_reader (u : unit) =
  let x = 1 in
  let _ = (&x).* in
  let g (u : unit) = x in
  g
let nested_global_reader (u : unit) =
  let x = 1 in
  let h (u : unit) =
    let _ = (&x).* in
    let g (u : unit) = x in
    g
  in
  h () [@nontail]
let poly_local (u : unit) =
  let id y = y in
  let p = &id in
  p.* 42
let external_local (s : string @ external) =
  (&s).*
let local_ptr_free (u : unit) =
  let x @ local = { a = 1; b = "s" } in
  let _ = x in
  let y @ local = { `a = 1; `b = 2 } in
  (&y.`b).*
let same_stage_splice (u : unit) =
  let x = 1 in
  .< .~(let _ = (&x).* in .< 2 >.) >.
let sealed_modalities (s : string @ external) (ro : ptr[int] @ read_only) =
  let module M1 : sig val x : string @@ external end = struct
    let x = s
  end in
  let module M2 : sig val x : int @@ portable end = struct
    let x = 5
  end in
  let module M3 : sig val x : ptr[int] @@ read_only end = struct
    let mut x = ro
  end in
  ((&M1.x).*, (&M2.x).*, (&M3.x).*.*)
let pack_addressed_local_module (u : unit) =
  let module M = struct let x = 9 end in
  let h (u : unit) =
    let _ = (&M.x).* in
    (module M : sig val x : int end)
  in
  h () [@nontail]
|};
  [%expect
    {|
    type r = { a : int; b : string }
    val read_ptr : ptr[int] @ 'm0 -> int @ _ with local read_only <= 'm0
    val read_local : unit @ _ -> int @ _
    val read_param : int @ _ -> int @ _
    val read_field : r @ 'm0 -> int @ _ with 'm0 <= global gc
    val read_offset : r @ 'm0 -> int @ _ with 'm0 <= global
    val read_addr_offset : r @ 'm0 -> int @ _ with 'm0 <= global gc
    val keep_const : unit @ _ -> <int @ _>{..'a} @ _
    val read_only_local : ptr[int] @ 'm0 -> int @ _ with read_only <= 'm0 and 'm0 <= global
    val region_exclave : unit @ _ -> int @ _
    val exclave_bind : unit @ _ -> ptr[int] @ 'm0 with local nonportable gc read_only <= 'm0
    val local_module : unit @ _ -> int @ _
    val local_closure : unit @ _ -> int @ _
    val global_reader : unit @ _ -> (unit @ _ -> int @ _) @ _
    val nested_global_reader : unit @ _ -> (unit @ _ -> int @ _) @ 'm0 with nonportable <= 'm0
    val poly_local : unit @ _ -> int @ _
    val external_local : string @ 'm0 -> string @ 'm1 with external <= 'm0 and 'm0 <= 'm1 and 'm0 <= global
    val local_ptr_free : unit @ _ -> int @ _
    val same_stage_splice : unit @ _ -> <int @ 'm0>{..'a} @ 'm1 with nonportable <= 'm0 and gc <= 'm1
    val sealed_modalities : string @ 'm0 -> (ptr[int] @ 'm1 -> string * int * int @ 'm2) @ 'm3 with external <= 'm0 and 'm0 <= 'm3 and 'm0 <= global and read_only <= 'm1 and 'm1 <= global gc owned and nonportable external <= 'm2
    val pack_addressed_local_module : unit @ _ -> (module sig val x : int end) @ 'm0 with nonportable <= 'm0
    |}];
  check
    {|
type r = { a : int; b : string }
let write_int (u : unit) = let x = 1 in (&x).* <- 2
let write_field (x : r) = (&x.a).* <- 2
let write_offset (x : r) = x.@(.a) <- 2
let pass_writable (p : ptr[int] @ local) = p.* <- 1
let call_writable (u : unit) = let x = 1 in pass_writable (&x) [@nontail]
let write_through_ro (r : ptr[int] @ read_only) = ((&r).*).* <- 1
let in_exclave (u : unit) = let x = 1 in exclave_ (&x).*
let local_box (u : unit) = let b = stack_ (Box.make 1) in (&b).*
let local_closure_addr (u : unit) =
  let b = stack_ (Box.make 1) in
  let g (u : unit) = b in
  (&g).*
let global_closure_capturing_addr (u : unit) =
  let x = 1 in
  let g (u : unit) = (&x).* in
  g
|};
  [%expect
    {|
    t.stag:3:40-46: This is read_only, because x is not mutable (at t.stag:3:40-44), then it is the address of x (at t.stag:3:40-44), then it is read from a pointer's cell, which may hold it (at t.stag:3:40-46), then it is dereferenced (at t.stag:3:40-46), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at t.stag:3:40-46)
    t.stag:4:26-34: This is read_only, because x is not mutable (at t.stag:4:26-32), then it is the address of x (at t.stag:4:26-32), then it is read from a pointer's cell, which may hold it (at t.stag:4:26-34), then it is dereferenced (at t.stag:4:26-34), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at t.stag:4:26-34)
    t.stag:5:27-34: This is read_only, because x is not mutable (at t.stag:5:27-28), then it is the address of x (at t.stag:5:27-28), then it is read from a pointer's cell, which may hold it (at t.stag:5:27-34), then it is dereferenced (at t.stag:5:27-34), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at t.stag:5:27-34)
    t.stag:7:44-62: This is read_only, because x is not mutable (at t.stag:7:58-62), then it is the address of x (at t.stag:7:58-62), then it is passed to a function (at t.stag:7:44-62), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at t.stag:6:43-46), then it is dereferenced (at t.stag:6:43-46), then it is read from a pointer's cell, which may hold it (at t.stag:6:43-46), then p is used (at t.stag:6:43-44), then p is passed to the function (at t.stag:6:43-51)
    t.stag:8:50-60: This is read_only, because r is not mutable (at t.stag:8:51-55), then it is the address of r (at t.stag:8:51-55), then it is read from a pointer's cell, which may hold it (at t.stag:8:50-58), then it is dereferenced (at t.stag:8:50-58), then it is read from a pointer's cell, which may hold it (at t.stag:8:50-60), then it is dereferenced (at t.stag:8:50-60), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at t.stag:8:50-60)
    t.stag:9:50-54: This is local, because it is the address of x, which may be in its region (at t.stag:9:50-54), then the address of x is taken in an [exclave_] (at t.stag:9:50-54), but must be at most regional, because the [exclave_] has ended its region (at t.stag:9:50-54)
    t.stag:10:58-62: This is local, because it is allocated by [stack_] (at t.stag:10:35-54), then it is part of the value (at t.stag:10:35-54), but must be at most global, because the address of b is taken, so it holds what a pointer's cell may (at t.stag:10:58-62)
    t.stag:14:2-6: This is local, because it is allocated by [stack_] (at t.stag:12:10-29), then it is part of the value (at t.stag:12:10-29), then b is captured by a closure (at t.stag:13:21-22), then the closure is made (at t.stag:13:2-14:8), but must be at most global, because the address of g is taken, so it holds what a pointer's cell may (at t.stag:14:2-6)
    t.stag:16:2-18:3: This is local, because x is captured by a closure (at t.stag:17:21-25), then the closure is made (at t.stag:17:2-18:3), then g is used (at t.stag:18:2-3), but must be at most regional, because the function returns it, ending its region (return it with [exclave_] instead) (at t.stag:16:2-18:3)
    |}]
;;
