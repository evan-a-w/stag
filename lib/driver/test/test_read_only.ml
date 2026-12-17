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
    Array.iter: but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at t.stag:5:63-66), then it is dereferenced (at t.stag:5:63-66), then it is read from a pointer's cell, which may hold it (at t.stag:5:63-66), then its type turned out to be ptr['_a], which has pointers, then p is used (at t.stag:5:63-64), then p is passed to the function (at t.stag:5:53-72), then it is passed to a function (at <prelude>:379:8-15), then it is read from an array (at <prelude>:379:10-15), then it is read from a pointer's cell, which may hold it (at <prelude>:379:10-15), then a is used (at <prelude>:379:10-11), then a is passed to the function (at <prelude>:375:4-383:21)
    Array.copy: but must be at most writable, because it is mutated
    Array.copy element: but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at t.stag:5:42-62)
    Array.map: but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at t.stag:5:62-65), then it is dereferenced (at t.stag:5:62-65), then it is read from a pointer's cell, which may hold it (at t.stag:5:62-65), then its type turned out to be ptr['_a], which has pointers, then p is used (at t.stag:5:62-63), then p is passed to the function (at t.stag:5:52-71), then it is passed to a function (at <prelude>:391:17-26), then it is read from an array (at <prelude>:391:20-25), then it is read from a pointer's cell, which may hold it (at <prelude>:391:20-25), then a is used (at <prelude>:391:20-21), then a is passed to the function (at <prelude>:386:4-395:21)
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

let%expect_test "a cell holds only writable values" =
  (* Reads through a writable pointer are writable, so a [read_only] value
     stored in a cell could be written through. *)
  each
    [ "Ptr.make", "let f (p : ptr[int] @ read_only) = (Ptr.make p).*.* <- 1"
    ; ( "Ptr.make, read later"
      , "let f (p : ptr[int] @ read_only) = let c = Ptr.make p in let w = c.* \
         in w.* <- 1" )
    ; "store", "let f (c : ptr[ptr[int]]) (p : ptr[int] @ read_only) = c.* <- p"
    ; ( "Array.make"
      , "let f (p : ptr[int] @ read_only) = (Array.make 1 p).[0].* <- 1" )
    ; "literal", "let f (p : ptr[int] @ read_only) = [| p |].[0].* <- 1"
    ; ( "Array.push"
      , "let f (a : array[ptr[int]]) (p : ptr[int] @ read_only) = Array.push a \
         p" )
    ; ( "Array.set"
      , "let f (a : array[ptr[int]]) (p : ptr[int] @ read_only) = Array.set a \
         0 p" )
    ; ( "index set"
      , "let f (a : array[ptr[int]]) (p : ptr[int] @ read_only) = a.[0] <- p" )
    ; ( "address of a let mut"
      , "let f (p : ptr[int] @ read_only) = let mut c = p in (&c).*.* <- 1" )
    ; ( "writable"
      , "let f (p : ptr[int]) = (Ptr.make p).*.* <- 1; (Array.make 1 p).[0].* \
         <- 1; let mut c = p in (&c).*.* <- 1" )
    ];
  [%expect
    {|
    Ptr.make: but must be at most writable, because Ptr.make stores it in a cell, which holds only writable values
    Ptr.make, read later: but must be at most writable, because Ptr.make stores it in a cell, which holds only writable values
    store: but must be at most writable, because it is stored into a cell, which holds only what fits its modality (at t.stag:5:62-63)
    Array.make: but must be at most writable, because a function type fixes it, as a function is used at a type with other modes
    literal: but must be at most writable, because it is stored in an array, which holds only gc values (at t.stag:5:38-39)
    Array.push: but must be at most writable, because a function type fixes it, as a function is used at a type with other modes
    Array.set: but must be at most writable, because a function type fixes it, as a function is used at a type with other modes
    index set: but must be at most writable, because it is stored in an array, which holds only gc values (at t.stag:5:66-67)
    address of a let mut: but must be at most writable, because the address of c is taken, so it holds what a pointer's cell may (at t.stag:5:52-56)
    writable: ok
    |}]
;;

let%expect_test "a box keeps its contents' access" =
  each
    [ "Box.make", "let f (p : ptr[int] @ read_only) = (Box.make p).*.* <- 1"
    ; "read", "let f (p : ptr[int] @ read_only) = (Box.make p).*.*"
    ];
  [%expect
    {|
    Box.make: but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at t.stag:5:35-51)
    read: ok
    |}]
;;

let%expect_test "Unsafe.assume_global keeps access" =
  each
    [ ( "read_only"
      , "let f (p : ptr[int] @ read_only) = (Unsafe.assume_global p).* <- 1" )
    ; ( "writable"
      , "let f (p : ptr[int] @ local) = (Unsafe.assume_global p).* <- 1" )
    ];
  [%expect
    {|
    read_only: but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at t.stag:5:35-61)
    writable: ok
    |}]
;;

let%expect_test "no modality makes a part writable" =
  each
    [ ( "store to a field"
      , "type w = { x : int @@ writable }\n\
         let f (p : ptr[w] @ read_only) = p.*.x <- 42" )
    ; ( "field"
      , "type w = { c : ptr[int] @@ writable }\n\
         let f (x : w @ read_only) = x.c.* <- 1" )
    ; ( "constructor argument"
      , "type w = X of ptr[int] @@ writable\n\
         let f (x : w @ read_only) = match x with X p -> p.* <- 1" )
    ; "with other atoms", "type w = { c : ptr[int] @@ portable writable }"
    ; ( "read_only, the identity"
      , "type w = { c : ptr[int] @@ read_only }\n\
         let f (x : w @ read_only) = x.c.* <- 1" )
    ; ( "in a signature"
      , "module M : sig type w = { c : ptr[int] @@ writable } end = struct \
         type w = { c : ptr[int] } end" )
    ];
  [%expect
    {|
    store to a field: A modality can't be [writable]: access is deep, so what is read from a [read_only] block is [read_only] whatever its field's modality
    but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at t.stag:6:33-38)
    field: A modality can't be [writable]: access is deep, so what is read from a [read_only] block is [read_only] whatever its field's modality
    but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at t.stag:6:28-33), then it is dereferenced (at t.stag:6:28-33), then it is read from a pointer's cell, which may hold it (at t.stag:6:28-33), then its field is read (at t.stag:6:28-31)
    constructor argument: A modality can't be [writable]: access is deep, so what is read from a [read_only] block is [read_only] whatever its field's modality
    with other atoms: A modality can't be [writable]: access is deep, so what is read from a [read_only] block is [read_only] whatever its field's modality
    read_only, the identity: but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at t.stag:6:28-33)
    in a signature: A modality can't be [writable]: access is deep, so what is read from a [read_only] block is [read_only] whatever its field's modality
    |}]
;;

let%expect_test "an annotation [@ local 'm] names 'm's access" =
  each
    [ ( "let annotation"
      , "let f (x : ptr[int] @ read_only) =\n\
        \  let y : ptr[int] @ 'm with 'm <= writable = Ptr.make 0 in\n\
        \  let _ = (x @ local 'm) in\n\
        \  y" )
    ; ( "parameters"
      , "let f (x @ 'm) (y @ local 'm) = y.* <- 1; x\n\
         let g (ro : ptr[int] @ read_only) (w : ptr[int]) = f ro w" )
    ; ( "parameters, writable"
      , "let f (x @ 'm) (y @ local 'm) = y.* <- 1; x\n\
         let g (a : ptr[int]) (w : ptr[int]) = f a w" )
    ];
  [%expect
    {|
    let annotation: but must be at most writable, because it is annotated 'm <= writable (at t.stag:6:29-43)
    parameters: but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at t.stag:5:32-35), then it is dereferenced (at t.stag:5:32-35), then it is read from a pointer's cell, which may hold it (at t.stag:5:32-35), then its type turned out to be ptr['_a], which has pointers, then y is used (at t.stag:5:32-33), then y is passed to the function (at t.stag:5:32-43), then it is annotated local 'm (at t.stag:5:20-28), then it is annotated 'm (at t.stag:5:11-13)
    parameters, writable: ok
    |}]
;;

let%expect_test "a type reaching no cell crosses access, so a cell may hold it" =
  each
    [ "list", "let f (x : list[int] @ read_only) = Ptr.make x"
    ; "string", "let f (x : string @ read_only) = Ptr.make x"
    ; "box", "let f (x : box[string] @ read_only) = Ptr.make x"
    ; ( "a field"
      , "type s = { l : list[int]; t : string }\n\
         let f (x : s @ read_only) = (Ptr.make x.l, Ptr.make x.t)" )
    ; "box of a pointer", "let f (x : box[ptr[int]] @ read_only) = Ptr.make x"
    ; "list of pointers", "let f (x : list[ptr[int]] @ read_only) = Ptr.make x"
    ; "exn", "let f (x : exn @ read_only) = Ptr.make x"
    ];
  [%expect
    {|
    list: ok
    string: ok
    box: ok
    a field: ok
    box of a pointer: but must be at most writable, because Ptr.make stores it in a cell, which holds only writable values
    list of pointers: but must be at most writable, because Ptr.make stores it in a cell, which holds only writable values
    exn: but must be at most writable, because Ptr.make stores it in a cell, which holds only writable values
    |}]
;;

let%expect_test "a modality in a module type is checked where it is declared" =
  each
    [ ( "writable field"
      , "module type S = sig type w = { c : ptr[int] @@ writable } end" )
    ; ( "writable constructor argument"
      , "module type S = sig type w = A of ptr[int] @@ writable end" )
    ; ( "local field"
      , "module type S = sig type w = { c : ptr[int] @@ local } end" )
    ; ( "used twice"
      , "module type S = sig type w = { c : ptr[int] @@ writable } end\n\
         module A : S = struct type w = { c : ptr[int] } end\n\
         module B : S = struct type w = { c : ptr[int] } end" )
    ];
  [%expect
    {|
    writable field: A modality can't be [writable]: access is deep, so what is read from a [read_only] block is [read_only] whatever its field's modality
    writable constructor argument: A modality can't be [writable]: access is deep, so what is read from a [read_only] block is [read_only] whatever its field's modality
    local field: A modality's locality can only be [global]: [regional] and [local] are relative to a region, and a part read from a block returned to the caller's region (with [exclave_]) would outlive the region it was allocated in
    used twice: A modality can't be [writable]: access is deep, so what is read from a [read_only] block is [read_only] whatever its field's modality
    |}]
;;

let%expect_test "lifted raw_ptr keeps read_only access" =
  each
    [ ( "lifted raw_ptr @ read_only"
      , "let f (p : Unsafe.Raw_ptr.t @ read_only) : <Unsafe.Raw_ptr.t @ \
         writable>{} = .< p >." )
    ; ( "lifted raw_ptr in closure"
      , "let f (p : Unsafe.Raw_ptr.t @ read_only) : <(unit -> Unsafe.Raw_ptr.t \
         @ writable)>{} = .< fun _ -> p >." )
    ; ( "lifted raw_ptr kept read_only"
      , "let f (p : Unsafe.Raw_ptr.t @ read_only) : <Unsafe.Raw_ptr.t @ \
         read_only>{} = .< p >." )
    ];
  [%expect
    {|
    lifted raw_ptr @ read_only: but must be at most writable, because it is annotated writable (at t.stag:5:63-71)
    lifted raw_ptr in closure: but must be at most writable, because it is annotated writable (at t.stag:5:72-80)
    lifted raw_ptr kept read_only: ok
    |}]
;;

let%expect_test "Eq, Ord and Show take read_only arguments" =
  (* A cutoff comparing an old and a new value it must not change (sink's gap
     H), at instances of the prelude and of a user's type. *)
  each
    [ ( "equal"
      , "let f {E : Eq} (a : E.t @ local read_only) (b : E.t @ local \
         read_only) = E.equal a b" )
    ; ( "prelude equal"
      , "let f {E : Eq} (a : E.t @ local read_only) (b : E.t @ local \
         read_only) = equal a b" )
    ; ( "compare and show"
      , "let f {O : Ord} {S : Show with type t = O.t} (a : O.t @ local \
         read_only) (b : O.t @ local read_only) = (O.compare a b, S.show a)" )
    ; ( "a list of pointers"
      , "implicit module Ptr_eq : Eq with type t = ptr[int] = struct\n\
        \  type t = ptr[int]\n\
        \  let equal (a : t @ local read_only) (b : t @ local read_only) = \
         Int.equal a.* b.*\n\
         end\n\
         let f (a : list[ptr[int]] @ local read_only) (b : list[ptr[int]] @ \
         local read_only) = equal a b" )
    ; ( "an instance that writes its arguments"
      , "module W : Eq with type t = ptr[int] = struct\n\
        \  type t = ptr[int]\n\
        \  let equal (a : t @ local) (b : t @ local) = (a.* <- 0; Int.equal \
         a.* b.*)\n\
         end" )
    ];
  [%expect
    {|
    equal: ok
    prelude equal: ok
    compare and show: ok
    a list of pointers: ok
    an instance that writes its arguments: The value equal has type ptr[int] @ local -> ptr[int] @ local -> bool, which is not as general as the type ptr[int] @ local read_only -> ptr[int] @ local read_only -> bool of the signature
    |}]
;;

let print_diagnostics contents =
  match
    Driver.check_files
      ~interpreter:Treewalk.interpreter
      [ { Source_file.path = "t.stag"; contents } ]
  with
  | Ok _ -> print_endline "ok"
  | Error error ->
    print_string
      (Diagnostic.list_to_string_hum
         ~contents:(fun _ -> Some contents)
         (List.map error ~f:Diagnostic.of_driver_error))
;;

let%expect_test "a module of the wrong modes passed as an implicit argument is \
                 reported at the argument"
  =
  let source =
    {|module W = struct
  type t = ptr[int]
  let equal (a : t @ local) (b : t @ local) = (a.* <- 0; Int.equal a.* b.*)
end
let same {E : Eq} (a : E.t) (b : E.t) = E.equal a b
let f (p : ptr[int]) = same {W} p p
|}
  in
  print_diagnostics source;
  [%expect
    {|
    File "t.stag", line 6, characters 29-30:
    6 | let f (p : ptr[int]) = same {W} p p
                                     ^
    Error: The value equal has type ptr[int] @ local -> ptr[int] @ local -> bool, which is not as general as the type ptr[int] @ local read_only -> ptr[int] @ local read_only -> bool of the signature (of the argument to the implicit parameter E)
    File "t.stag", line 3, characters 2-75:
    3 |   let equal (a : t @ local) (b : t @ local) = (a.* <- 0; Int.equal a.* b.*)
          ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Note: The module defines it here
    File "<prelude>", line 37, characters 2-64:
    Note: The signature of the implicit parameter E declares it here
    |}]
;;

let%expect_test "a module of the wrong modes passed to an implicit functor is \
                 reported at the application"
  =
  print_diagnostics
    {|module W = struct
  type t = ptr[int]
  let equal (a : t @ local) (b : t @ local) = (a.* <- 0; Int.equal a.* b.*)
end
implicit module Pair {E : Eq} : Eq with type t = E.t * E.t = struct
  type t = E.t * E.t
  let equal (a : t @ local read_only) (b : t @ local read_only) =
    match a, b with
    | (a1, a2), (b1, b2) -> (match E.equal a1 b1 with true -> E.equal a2 b2 | false -> false)
end
let same {E : Eq} (a : E.t) (b : E.t) = E.equal a b
let f (p : ptr[int]) = same {Pair(W)} (p, p) (p, p)
|};
  [%expect
    {|
    File "t.stag", line 12, characters 29-36:
    12 | let f (p : ptr[int]) = same {Pair(W)} (p, p) (p, p)
                                      ^^^^^^^
    Error: The argument for the parameter E of T.Pair does not match its signature: The value equal has type ptr[int] @ local -> ptr[int] @ local -> bool, which is not as general as the type ptr[int] @ local read_only -> ptr[int] @ local read_only -> bool of the signature
    |}]
;;
