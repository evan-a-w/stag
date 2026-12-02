open! Import

let check source =
  match Mode_helpers.located_errors source with
  | Ok () -> print_endline "ok"
  | Error errors ->
    List.iter errors ~f:(fun (_, error) ->
      match String.substr_index error ~pattern:"but must be" with
      | Some i -> print_endline (String.drop_prefix error i)
      | None -> print_endline error)
;;

let types =
  {|
type r = { p : ptr[int]; n : int }
type v = V of ptr[int] | W
type b = { q : ptr[int] }
|}
;;

(* Each projection of a [read_only] value is checked separately. *)
let each projections =
  List.iter projections ~f:(fun (name, body) ->
    printf "%s: " name;
    check (types ^ body))
;;

let%expect_test "read_only is deep: writes through any projection are rejected" =
  each
    [ "pointee", "let f (p : ptr[ptr[int]] @ read_only) = p.*.* <- 1"
    ; "field", "let f (x : r @ read_only) = x.p.* <- 1"
    ; "field of pointee", "let f (p : ptr[r] @ read_only) = p.*.p.* <- 1"
    ; ( "pattern"
      , "let f (x : r @ read_only) = match x with | { p = p; n = n } -> p.* <- \
         n" )
    ; ( "constructor payload"
      , "let f (x : v @ read_only) = match x with | V p -> p.* <- 1 | W -> ()" )
    ; ( "tuple"
      , "let f (x : (ptr[int] * int) @ read_only) = match x with | (p, _) -> \
         p.* <- 1" )
    ; "box", "let f (x : box[b] @ read_only) = x.*.q.* <- 1"
    ; "element", "let f (a : array[ptr[int]] @ read_only) = a.[0].* <- 1"
    ; ( "Array.get"
      , "let f (a : array[ptr[int]] @ read_only) = (Array.get a 0).* <- 1" )
    ; ( "Array.iter"
      , "let f (a : array[ptr[int]] @ read_only) = Array.iter (fun p -> p.* <- \
         1) a" )
    ; ( "Array.copy"
      , "let f (a : array[ptr[int]] @ read_only) = Array.set (Array.copy a) 0 \
         (Ptr.make 1)" )
    ; ( "Array.copy element"
      , "let f (a : array[ptr[int]] @ read_only) = (Array.copy a).[0].* <- 1" )
    ; ( "Array.map"
      , "let f (a : array[ptr[int]] @ read_only) = Array.map (fun p -> p.* <- \
         1) a" )
    ; "address", "let f (p : ptr[r] @ read_only) = (&p.*.n).* <- 1"
    ; "offset", "let f (p : ptr[r] @ read_only) = p.*.@(.n) <- 1"
    ; "Ptr.at", "let f (p : ptr[r] @ read_only) = (Ptr.at p (.n)).* <- 1"
    ; ( "address of element"
      , "let f (a : array[int] @ read_only) = (&a.[0]).* <- 1" )
    ];
  [%expect
    {|
    pointee: but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at t.stag:5:40-45)
    field: but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at t.stag:5:28-33)
    field of pointee: but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at t.stag:5:33-40)
    pattern: but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at t.stag:5:63-66)
    constructor payload: but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at t.stag:5:50-53)
    tuple: but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at t.stag:5:68-71)
    box: but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at t.stag:5:33-40)
    element: but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at t.stag:5:42-49)
    Array.get: but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at t.stag:5:42-59)
    Array.iter: but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at t.stag:5:63-66), then it is dereferenced (at t.stag:5:63-66), then it is read from a pointer's cell, which may hold it (at t.stag:5:63-66), then its type turned out to be ptr['_a], which has pointers, then p is used (at t.stag:5:63-64), then p is passed to the function (at t.stag:5:53-72), then it is passed to a function (at <prelude>:169:8-15), then it is read from an array (at <prelude>:169:10-15), then it is read from a pointer's cell, which may hold it (at <prelude>:169:10-15), then a is used (at <prelude>:169:10-11), then a is passed to the function (at <prelude>:165:4-173:21)
    Array.copy: but must be at most writable, because it is mutated
    Array.copy element: but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at t.stag:5:42-62)
    Array.map: but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at t.stag:5:62-65), then it is dereferenced (at t.stag:5:62-65), then it is read from a pointer's cell, which may hold it (at t.stag:5:62-65), then its type turned out to be ptr['_a], which has pointers, then p is used (at t.stag:5:62-63), then p is passed to the function (at t.stag:5:52-71), then it is passed to a function (at <prelude>:181:17-26), then it is read from an array (at <prelude>:181:20-25), then it is read from a pointer's cell, which may hold it (at <prelude>:181:20-25), then a is used (at <prelude>:181:20-21), then a is passed to the function (at <prelude>:176:4-185:21)
    address: but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at t.stag:5:33-43)
    offset: but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at t.stag:5:33-42)
    Ptr.at: but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at t.stag:5:33-50)
    address of element: but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at t.stag:5:37-47)
    |}]
;;

let%expect_test "reading through every projection of a read_only value" =
  each
    [ "pointee", "let f (p : ptr[ptr[int]] @ read_only) = p.*.*"
    ; "field", "let f (x : r @ read_only) = x.p.*"
    ; ( "constructor payload"
      , "let f (x : v @ read_only) = match x with | V p -> p.* | W -> 0" )
    ; "box", "let f (x : box[b] @ read_only) = x.*.q.*"
    ; "element", "let f (a : array[ptr[int]] @ read_only) = a.[0].*"
    ; "Array.get", "let f (a : array[ptr[int]] @ read_only) = (Array.get a 0).*"
    ; ( "Array.fold"
      , "let f (a : array[ptr[int]] @ read_only) = Array.fold_left (fun acc p \
         -> Int.add acc p.*) 0 a" )
    ; "offset", "let f (p : ptr[r] @ read_only) = p.*.@(.n)"
    ; "address", "let f (p : ptr[r] @ read_only) = (&p.*.n).*"
    ];
  [%expect
    {|
    pointee: ok
    field: ok
    constructor payload: ok
    box: ok
    element: ok
    Array.get: ok
    Array.fold: ok
    offset: ok
    address: ok
    |}]
;;

let%expect_test "a read_only closure's result is as declared" =
  each
    [ "result", "let f (g : (unit -> ptr[int]) @ read_only) = (g ()).* <- 1" ];
  [%expect {| result: ok |}]
;;
