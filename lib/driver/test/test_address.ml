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

let%expect_test "only a [let mut] in the same stage can be addressed" =
  check
    {|
let immutable (u : unit) = let x = 1 in &x
let pointee (p : ptr[int]) = &p.*
let mut counter = 0
let toplevel (u : unit) = &counter
let quoted (u : unit) = let mut x = 1 in .< &x >.
let bad_place (u : unit) = &(1, 2)
|};
  [%expect
    {|
    t.stag:2:40-42: This has no address to take: the variable is not mutable: bind it with [let mut]
    t.stag:3:29-33: This has no address to take: only a [let mut] variable's address can be taken, as [&x]
    t.stag:5:26-34: This has no address to take: only a local [let mut] variable's address can be taken, not a toplevel's
    t.stag:6:44-46: This has no address to take: the variable is bound at another stage
    t.stag:7:27-34: This has no address to take: only a [let mut] variable's address can be taken, as [&x]
    |}]
;;
