open! Import

(* A program using a functor is accepted as the program with the functor's body
   written out for each instance, its parameter a module sealed by the
   parameter's signature with the argument's types, its toplevels outside
   modules evaluating the same. Prints whether they agree, then each one's
   errors, or those toplevels' values. *)
let paired ~functor_ ~written_out ~(output : unit -> string) =
  (* What was printed before, which running the programs would take. *)
  let before = output () in
  let outcome source =
    match Mode_helpers.located_errors source with
    | Error errors -> `Rejected (List.map errors ~f:snd)
    | Ok () ->
      Source_helpers.run source;
      let evaluated =
        String.split_lines (output ())
        |> List.rev
        |> List.take_while ~f:(fun line ->
          not (String.equal line "-- evaluated"))
        |> List.rev
      in
      `Accepted
        (List.filter_map
           (Sexp.of_string_many (String.concat ~sep:"\n" evaluated))
           ~f:(function
             | List (Atom name :: _) as value when not (String.mem name '.') ->
               Some value
             | _ -> None))
  in
  let outcomes = outcome functor_, outcome written_out in
  print_string before;
  match outcomes with
  | `Accepted functor_, `Accepted written_out
    when [%equal: Sexp.t list] functor_ written_out ->
    print_endline "agree: accepted";
    List.iter functor_ ~f:print_s
  | `Rejected functor_, `Rejected written_out
    when List.length functor_ = List.length written_out ->
    print_endline "agree: rejected";
    print_s [%message (functor_ : string list) (written_out : string list)]
  | functor_, written_out ->
    print_s
      [%message
        "differ"
          (functor_ : [ `Accepted of Sexp.t list | `Rejected of string list ])
          (written_out
           : [ `Accepted of Sexp.t list | `Rejected of string list ])]
;;

let cell_functor =
  {|
module F (X : sig end) = struct
  let mut cell = None
  let store x = cell <- Some x
  let get u = cell
end
module I = F (struct end)
|}
;;

let cell_written_out =
  {|
module I = struct
  let mut cell = None
  let store x = cell <- Some x
  let get u = cell
end
|}
;;

let%expect_test "a local value stored in a weak cell" =
  let uses =
    {|
let fill (y : int) = let p = stack_ (Ptr.make y) in I.store p [@nontail]
let main = fill 5; match I.get () with Some p -> p.* | None -> 0
|}
  in
  paired
    ~output:(fun () -> [%expect.output])
    ~functor_:(cell_functor ^ uses)
    ~written_out:(cell_written_out ^ uses);
  [%expect
    {|
    agree: rejected
    ((functor_
      ("This is local, because it is allocated by [stack_] (at t.stag:9:29-48), then it is part of the value (at t.stag:9:29-48), then p is used (at t.stag:9:60-61), then it is passed to a function (at t.stag:9:52-61), but must be at most global, because F(I#1).cell is a toplevel (at t.stag:3:17-21), then its type turned out to be ptr[int], which has pointers, then F(I#1).cell holds it (at t.stag:3:17-21), then it is assigned to F(I#1).cell (at t.stag:4:16-30), then it is held (at t.stag:4:29-30), then x is used (at t.stag:4:29-30), then x is passed to the function (at t.stag:4:16-30)"))
     (written_out
      ("This is local, because it is allocated by [stack_] (at t.stag:8:29-48), then it is part of the value (at t.stag:8:29-48), then p is used (at t.stag:8:60-61), then it is passed to a function (at t.stag:8:52-61), but must be at most global, because I.cell is a toplevel (at t.stag:3:17-21), then its type turned out to be ptr[int], which has pointers, then I.cell holds it (at t.stag:3:17-21), then it is assigned to I.cell (at t.stag:4:16-30), then it is held (at t.stag:4:29-30), then x is used (at t.stag:4:29-30), then x is passed to the function (at t.stag:4:16-30)")))
    |}]
;;

let%expect_test "a local value stored in a weak cell, read after its region" =
  let uses =
    {|
let fill (y : int) = let p = stack_ (Ptr.make y) in I.store p [@nontail]
let deep n = match n with | 0 -> 0 | _ -> let q = stack_ (Ptr.make (Int.mul n 1000)) in Int.add (deep (Int.sub n 1)) q.* [@nontail]
let main = fill 5; let _ = deep 10 in match I.get () with | Some p -> print_int p.* | None -> ()
|}
  in
  paired
    ~output:(fun () -> [%expect.output])
    ~functor_:(cell_functor ^ uses)
    ~written_out:(cell_written_out ^ uses);
  [%expect
    {|
    agree: rejected
    ((functor_
      ("This is local, because it is allocated by [stack_] (at t.stag:9:29-48), then it is part of the value (at t.stag:9:29-48), then p is used (at t.stag:9:60-61), then it is passed to a function (at t.stag:9:52-61), but must be at most global, because F(I#1).cell is a toplevel (at t.stag:3:17-21), then its type turned out to be ptr[int], which has pointers, then F(I#1).cell holds it (at t.stag:3:17-21), then it is assigned to F(I#1).cell (at t.stag:4:16-30), then it is held (at t.stag:4:29-30), then x is used (at t.stag:4:29-30), then x is passed to the function (at t.stag:4:16-30)"))
     (written_out
      ("This is local, because it is allocated by [stack_] (at t.stag:8:29-48), then it is part of the value (at t.stag:8:29-48), then p is used (at t.stag:8:60-61), then it is passed to a function (at t.stag:8:52-61), but must be at most global, because I.cell is a toplevel (at t.stag:3:17-21), then its type turned out to be ptr[int], which has pointers, then I.cell holds it (at t.stag:3:17-21), then it is assigned to I.cell (at t.stag:4:16-30), then it is held (at t.stag:4:29-30), then x is used (at t.stag:4:29-30), then x is passed to the function (at t.stag:4:16-30)")))
    |}]
;;

let%expect_test "a nonportable value of a weak cell used in a quote" =
  let uses =
    {|
let fill (f : int -> int) = I.store f
let code = match I.get () with Some f -> .< f 1 >. | None -> .< 0 >.
|}
  in
  paired
    ~output:(fun () -> [%expect.output])
    ~functor_:(cell_functor ^ uses)
    ~written_out:(cell_written_out ^ uses);
  [%expect
    {|
    agree: rejected
    ((functor_
      ("The quote can't embed f, as it isn't portable. Write [forget f in ...] to make f a free variable of the quote"))
     (written_out
      ("The quote can't embed f, as it isn't portable. Write [forget f in ...] to make f a free variable of the quote")))
    |}]
;;

let%expect_test "a global value stored in a weak cell" =
  let uses =
    {|
let fill (y : int) = I.store (Ptr.make y)
let main = fill 5; match I.get () with Some p -> p.* | None -> 0
|}
  in
  paired
    ~output:(fun () -> [%expect.output])
    ~functor_:(cell_functor ^ uses)
    ~written_out:(cell_written_out ^ uses);
  [%expect {|
    agree: accepted
    (fill <fun>)
    (main 5)
    |}]
;;

let%expect_test "a pointer-free value stored in a weak cell" =
  let uses =
    {|
let fill (y : int) = I.store y
let main = fill 5; match I.get () with Some n -> n | None -> 0
|}
  in
  paired
    ~output:(fun () -> [%expect.output])
    ~functor_:(cell_functor ^ uses)
    ~written_out:(cell_written_out ^ uses);
  [%expect {|
    agree: accepted
    (fill <fun>)
    (main 5)
    |}]
;;

let%expect_test "a nonportable value of a weak cell used as portable" =
  let uses =
    {|
let fill (f : int -> int) = I.store f
let use u = match I.get () with Some f -> let g @ portable = f in g 1 | None -> 0
|}
  in
  paired
    ~output:(fun () -> [%expect.output])
    ~functor_:(cell_functor ^ uses)
    ~written_out:(cell_written_out ^ uses);
  [%expect
    {|
    agree: rejected
    ((functor_
      ("This is nonportable, because F(I#1).cell is mutable (at t.stag:5:14-18), then the function returns it (at t.stag:5:14-18), then its type turned out to be int -> int, which has pointers, then the function returns it (at t.stag:10:18-26), then f is used (at t.stag:10:61-62), then it is bound by an annotated let (at t.stag:10:50-58), but must be at most portable, because it is annotated portable (at t.stag:10:50-58)"))
     (written_out
      ("This is nonportable, because I.cell is mutable (at t.stag:5:14-18), then the function returns it (at t.stag:5:14-18), then its type turned out to be int -> int, which has pointers, then the function returns it (at t.stag:9:18-26), then f is used (at t.stag:9:61-62), then it is bound by an annotated let (at t.stag:9:50-58), but must be at most portable, because it is annotated portable (at t.stag:9:50-58)")))
    |}]
;;

let%expect_test "a read_only value of a weak cell written through" =
  let uses =
    {|
let fill (p : ptr[int] @ read_only) = I.store p
let main = match I.get () with Some p -> p.* <- 1 | None -> ()
|}
  in
  paired
    ~output:(fun () -> [%expect.output])
    ~functor_:(cell_functor ^ uses)
    ~written_out:(cell_written_out ^ uses);
  [%expect
    {|
    agree: rejected
    ((functor_
      ("This is read_only, because it is annotated read_only (at t.stag:9:25-34), then p is passed to the function (at t.stag:9:38-47), then p is used (at t.stag:9:46-47), then it is passed to a function (at t.stag:9:38-47), then x is passed to the function (at t.stag:4:16-30), then x is used (at t.stag:4:29-30), then it is held (at t.stag:4:29-30), then it is assigned to F(I#1).cell (at t.stag:4:16-30), then its type turned out to be ptr[int], which has pointers, then F(I#1).cell is used (at t.stag:5:14-18), then the function returns it (at t.stag:5:14-18), then the function returns it (at t.stag:10:17-25), then p is used (at t.stag:10:41-42), then it is read from a pointer's cell, which may hold it (at t.stag:10:41-44), then it is dereferenced (at t.stag:10:41-44), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at t.stag:10:41-44)"))
     (written_out
      ("This is read_only, because it is annotated read_only (at t.stag:8:25-34), then p is passed to the function (at t.stag:8:38-47), then p is used (at t.stag:8:46-47), then it is passed to a function (at t.stag:8:38-47), then x is passed to the function (at t.stag:4:16-30), then x is used (at t.stag:4:29-30), then it is held (at t.stag:4:29-30), then it is assigned to I.cell (at t.stag:4:16-30), then its type turned out to be ptr[int], which has pointers, then I.cell is used (at t.stag:5:14-18), then the function returns it (at t.stag:5:14-18), then the function returns it (at t.stag:9:17-25), then p is used (at t.stag:9:41-42), then it is read from a pointer's cell, which may hold it (at t.stag:9:41-44), then it is dereferenced (at t.stag:9:41-44), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at t.stag:9:41-44)")))
    |}]
;;

let%expect_test "two instances, each with its own uses" =
  let functor_ =
    cell_functor
    ^ {|
module J = F (struct end)
let a (y : int) = I.store y
let b (y : int) = J.store (Ptr.make y)
let main = a 1; b 2; (I.get (), match J.get () with Some p -> p.* | None -> 0)
|}
  in
  let written_out =
    cell_written_out
    ^ {|
module J = struct
  let mut cell = None
  let store x = cell <- Some x
  let get u = cell
end
let a (y : int) = I.store y
let b (y : int) = J.store (Ptr.make y)
let main = a 1; b 2; (I.get (), match J.get () with Some p -> p.* | None -> 0)
|}
  in
  paired ~output:(fun () -> [%expect.output]) ~functor_ ~written_out;
  [%expect
    {|
    agree: accepted
    (a <fun>)
    (b <fun>)
    (main (Tuple (Some 1) 2))
    |}]
;;

let sealed_arg =
  {|
module type T = sig
  type t
  val v : t
  val show : t -> string
end
module A = struct
  type t = string
  let v = "hello"
  let show (s : string) = s
end
module V : T = A
|}
;;

let%expect_test "a sealed argument" =
  let functor_ =
    sealed_arg
    ^ {|
module F (X : T) = struct
  let mut r = None
  let set x = r <- Some x
  let init = set X.v
  let shown u = match r with Some x -> X.show x | None -> ""
end
module I = F (V)
let main = I.shown ()
|}
  in
  let written_out =
    sealed_arg
    ^ {|
module I = struct
  module X : T with type t = V.t = V
  let mut r = None
  let set x = r <- Some x
  let init = set X.v
  let shown u = match r with Some x -> X.show x | None -> ""
end
let main = I.shown ()
|}
  in
  paired ~output:(fun () -> [%expect.output]) ~functor_ ~written_out;
  [%expect {|
    agree: accepted
    (main (String hello))
    |}];
  let uses = {|
let bad = I.set "str"
|} in
  paired
    ~output:(fun () -> [%expect.output])
    ~functor_:(functor_ ^ uses)
    ~written_out:(written_out ^ uses);
  [%expect
    {|
    agree: rejected
    ((functor_
      ("This expression has type string but an expression was expected of type V.t"))
     (written_out
      ("This expression has type string but an expression was expected of type V.t")))
    |}]
;;

let poly_arg =
  {|
module type T = sig
  type t
  val g : t -> t
end
module A = struct
  type t = int
  let g x = x
end
|}
;;

let%expect_test "an argument's values have the parameter's types" =
  let functor_ =
    poly_arg
    ^ {|
module F (O : T) = struct
  let h = O.g
end
module M = F (A)
|}
  in
  let written_out =
    poly_arg
    ^ {|
module M = struct
  module O : T with type t = A.t = A
  let h = O.g
end
|}
  in
  let int_use = {|
let main = M.h 1
|} in
  paired
    ~output:(fun () -> [%expect.output])
    ~functor_:(functor_ ^ int_use)
    ~written_out:(written_out ^ int_use);
  [%expect {|
    agree: accepted
    (main 1)
    |}];
  let str_use = {|
let main = M.h "str"
|} in
  paired
    ~output:(fun () -> [%expect.output])
    ~functor_:(functor_ ^ str_use)
    ~written_out:(written_out ^ str_use);
  [%expect
    {|
    agree: rejected
    ((functor_
      ("This expression has type string but an expression was expected of type int"))
     (written_out
      ("This expression has type string but an expression was expected of type int")))
    |}]
;;

let%expect_test "a parameter's signature giving a value a stricter mode" =
  let arg =
    {|
module type T = sig
  val f : ptr[int] @ global -> int
end
module A = struct
  let f (p : ptr[int]) = p.*
end
|}
  in
  let functor_ =
    arg
    ^ {|
module F (O : T) = struct
  let call (p : ptr[int]) = O.f p
end
module M = F (A)
let main (y : int) = let p = stack_ (Ptr.make y) in A.f p [@nontail]
|}
  in
  let written_out =
    arg
    ^ {|
module M = struct
  module O : T = A
  let call (p : ptr[int]) = O.f p
end
let main (y : int) = let p = stack_ (Ptr.make y) in A.f p [@nontail]
|}
  in
  let use =
    {|
let local (y : int) = let p = stack_ (Ptr.make y) in M.call p [@nontail]
|}
  in
  paired
    ~output:(fun () -> [%expect.output])
    ~functor_:(functor_ ^ use)
    ~written_out:(written_out ^ use);
  [%expect
    {|
    agree: rejected
    ((functor_
      ("This is local, because it is allocated by [stack_] (at t.stag:15:30-49), then it is part of the value (at t.stag:15:30-49), then p is used (at t.stag:15:60-61), then it is passed to a function (at t.stag:15:53-61), but must be at most global, because it is annotated global (at t.stag:3:21-27), then it is passed to a function (at t.stag:10:28-33), then p is used (at t.stag:10:32-33), then p is passed to the function (at t.stag:10:28-33)"))
     (written_out
      ("This is local, because it is allocated by [stack_] (at t.stag:15:30-49), then it is part of the value (at t.stag:15:30-49), then p is used (at t.stag:15:60-61), then it is passed to a function (at t.stag:15:53-61), but must be at most global, because it is annotated global (at t.stag:3:21-27), then it is passed to a function (at t.stag:11:28-33), then p is used (at t.stag:11:32-33), then p is passed to the function (at t.stag:11:28-33)")))
    |}]
;;

let%expect_test "a parameter's seal covers the argument's submodule aliases" =
  let case ~args ~arg =
    let functor_ =
      {|
module type T = sig module Sub : sig val g : int -> int end end
|}
      ^ args
      ^ {|
module F (O : T) = struct
  let h = O.Sub.g
  module P = O
  let k = P.Sub.g
end
module M = F (|}
      ^ arg
      ^ {|)
|}
    in
    let written_out =
      {|
module type T = sig module Sub : sig val g : int -> int end end
|}
      ^ args
      ^ {|
module M = struct
  module O : T = |}
      ^ arg
      ^ {|
  let h = O.Sub.g
  module P = O
  let k = P.Sub.g
end
|}
    in
    List.iter
      [ {|
let main = (M.h 1, M.k 2)
|}
      ; {|
let main = M.h "str"
|}
      ; {|
let main = M.k "str"
|}
      ]
      ~f:(fun use ->
        paired
          ~output:(fun () -> [%expect.output])
          ~functor_:(functor_ ^ use)
          ~written_out:(written_out ^ use))
  in
  let b = {|
module B = struct let g x = x end
|} in
  case ~args:(b ^ {|
module A = struct module Sub = B end
|}) ~arg:"A";
  [%expect
    {|
    agree: accepted
    (main (Tuple 1 2))
    agree: rejected
    ((functor_
      ("This expression has type string but an expression was expected of type int"))
     (written_out
      ("This expression has type string but an expression was expected of type int")))
    agree: rejected
    ((functor_
      ("This expression has type string but an expression was expected of type int"))
     (written_out
      ("This expression has type string but an expression was expected of type int")))
    |}];
  case
    ~args:
      (b
       ^ {|
module C = B
module A0 = struct module Sub = C end
module A = A0
|}
      )
    ~arg:"A";
  [%expect
    {|
    agree: accepted
    (main (Tuple 1 2))
    agree: rejected
    ((functor_
      ("This expression has type string but an expression was expected of type int"))
     (written_out
      ("This expression has type string but an expression was expected of type int")))
    agree: rejected
    ((functor_
      ("This expression has type string but an expression was expected of type int"))
     (written_out
      ("This expression has type string but an expression was expected of type int")))
    |}];
  case
    ~args:
      (b
       ^ {|
module type U = sig module Sub : sig val g : 'a -> 'a end end
module A = struct module Sub = B end
module V : U = A
|}
      )
    ~arg:"V";
  [%expect
    {|
    agree: accepted
    (main (Tuple 1 2))
    agree: rejected
    ((functor_
      ("This expression has type string but an expression was expected of type int"))
     (written_out
      ("This expression has type string but an expression was expected of type int")))
    agree: rejected
    ((functor_
      ("This expression has type string but an expression was expected of type int"))
     (written_out
      ("This expression has type string but an expression was expected of type int")))
    |}]
;;

let%expect_test "a parameter's seal covers aliases nested in the argument" =
  let case args =
    let functor_ =
      {|
module type S = sig module Sub : sig module Inner : sig val f : int -> int end end end
|}
      ^ args
      ^ {|
module F (X : S) = struct let h = X.Sub.Inner.f end
module FA = F (A)
|}
    in
    let written_out =
      {|
module type S = sig module Sub : sig module Inner : sig val f : int -> int end end end
|}
      ^ args
      ^ {|
module FA = struct
  module X : S = A
  let h = X.Sub.Inner.f
end
|}
    in
    List.iter
      [ {|
let main = FA.h 1
|}; {|
let bad = FA.h "not an int"
|} ]
      ~f:(fun use ->
        paired
          ~output:(fun () -> [%expect.output])
          ~functor_:(functor_ ^ use)
          ~written_out:(written_out ^ use))
  in
  case
    {|
module Real_sub = struct module Inner = struct let f x = x end end
module A = struct module Sub = Real_sub end
|};
  [%expect
    {|
    agree: accepted
    (main 1)
    agree: rejected
    ((functor_
      ("This expression has type string but an expression was expected of type int"))
     (written_out
      ("This expression has type string but an expression was expected of type int")))
    |}];
  case
    {|
module Real_inner = struct let f x = x end
module Inner_alias = Real_inner
module Real_sub = struct module Inner = Inner_alias end
module Sub_alias = Real_sub
module Sub_alias2 = Sub_alias
module A0 = struct module Sub = Sub_alias2 end
module A = A0
|};
  [%expect
    {|
    agree: accepted
    (main 1)
    agree: rejected
    ((functor_
      ("This expression has type string but an expression was expected of type int"))
     (written_out
      ("This expression has type string but an expression was expected of type int")))
    |}]
;;

(* [paired] on each use, after [prefix], [functor_] or [written_out]. *)
let cases ~prefix ~functor_ ~written_out ~output uses =
  List.iter uses ~f:(fun use ->
    paired
      ~output
      ~functor_:(prefix ^ functor_ ^ use)
      ~written_out:(prefix ^ written_out ^ use))
;;

let%expect_test "a [val mut] parameter assigned through the instance" =
  cases
    ~output:(fun () -> [%expect.output])
    ~prefix:
      {|
module type C = sig val mut count : int end
module A = struct let mut count = 0 end
|}
    ~functor_:
      {|
module F (O : C) = struct
  let bump _ = O.count <- Int.add O.count 1
  let read _ = O.count
end
module M = F (A)
|}
    ~written_out:
      {|
module M = struct
  module O : C = A
  let bump _ = O.count <- Int.add O.count 1
  let read _ = O.count
end
|}
    [ {|
let main = M.bump (); M.bump (); (M.read (), A.count)
|}
    ; {|
let main = M.bump (); A.count <- 10; M.read ()
|}
    ];
  [%expect
    {|
    agree: accepted
    (main (Tuple 2 2))
    agree: accepted
    (main 10)
    |}]
;;

let%expect_test "[@@] modalities of a parameter's values" =
  cases
    ~output:(fun () -> [%expect.output])
    ~prefix:
      {|
module type T = sig
  val k : int @@ const
  val ro : ptr[int] @@ read_only
  val f : int -> int @@ portable
end
module A = struct
  let k = 3
  let view (p : ptr[int]) : ptr[int] @ read_only = p
  let ro = view (Ptr.make 1)
  let f (x : int) = Int.add x 1
end
|}
    ~functor_:
      {|
module F (O : T) = struct
  let k = O.k
  let ro = O.ro
  let f = O.f
end
module M = F (A)
|}
    ~written_out:
      {|
module M = struct
  module O : T = A
  let k = O.k
  let ro = O.ro
  let f = O.f
end
|}
    [ {|
let main = (M.k, M.ro.*, M.f 2)
|}
    ; {|
let write = M.ro.* <- 5
|}
    ; {|
let main = .~(.<M.f 3>.)
|}
    ];
  [%expect
    {|
    agree: accepted
    (main (Tuple 3 1 3))
    agree: rejected
    ((functor_
      ("This is read_only, because the signature gives A.ro mode read_only (at t.stag:4:23-32), then A.ro is used (at t.stag:16:11-15), then F(A).ro is used (at t.stag:21:12-16), then it is read from a pointer's cell, which may hold it (at t.stag:21:12-18), then it is dereferenced (at t.stag:21:12-18), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at t.stag:21:12-18)"))
     (written_out
      ("This is read_only, because the signature gives A.ro mode read_only (at t.stag:4:23-32), then A.ro is used (at t.stag:17:11-15), then M.ro is used (at t.stag:21:12-16), then it is read from a pointer's cell, which may hold it (at t.stag:21:12-18), then it is dereferenced (at t.stag:21:12-18), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at t.stag:21:12-18)")))
    agree: accepted
    (main 4)
    |}]
;;

let%expect_test "provenance and access through a parameter's seal" =
  cases
    ~output:(fun () -> [%expect.output])
    ~prefix:
      {|
module type T = sig
  val get : ptr[int] @ read_only -> int
  val set : ptr[int] -> int -> unit
end
module A = struct
  let get (p : ptr[int]) = p.*
  let set (p : ptr[int]) v = p.* <- v
end
|}
    ~functor_:
      {|
module F (O : T) = struct
  let get = O.get
  let set = O.set
end
module M = F (A)
|}
    ~written_out:
      {|
module M = struct
  module O : T = A
  let get = O.get
  let set = O.set
end
|}
    [ {|
let main = let p = Ptr.make 1 in M.set p 4; M.get p
|}
    ; {|
let ro (p : ptr[int] @ read_only) = M.get p
let main = ro (Ptr.make 7)
|}
    ; {|
let bad (p : ptr[int] @ read_only) = M.set p 1
|}
    ];
  [%expect
    {|
    agree: accepted
    (main 4)
    agree: accepted
    (ro <fun>)
    (main 7)
    agree: rejected
    ((functor_
      ("This is read_only, because it is annotated read_only (at t.stag:17:24-33), then p is passed to the function (at t.stag:17:37-46), then p is used (at t.stag:17:43-44), then it is passed to a function (at t.stag:17:37-44), but must be at most writable, because its type is written without a mode (at t.stag:4:12-20)"))
     (written_out
      ("This is read_only, because it is annotated read_only (at t.stag:17:24-33), then p is passed to the function (at t.stag:17:37-46), then p is used (at t.stag:17:43-44), then it is passed to a function (at t.stag:17:37-44), but must be at most writable, because its type is written without a mode (at t.stag:4:12-20)")))
    |}]
;;

let%expect_test "a nested functor's instance, and instances of instances" =
  cases
    ~output:(fun () -> [%expect.output])
    ~prefix:
      {|
module type S = sig type t val x : t val show : t -> int end
module A = struct type t = int let x = 1 let show (v : int) = v end
module B = struct type t = string let x = "b" let show (s : string) = 2 end
|}
    ~functor_:
      {|
module F (X : S) = struct
  module G (Y : S) = struct
    let both = (X.show X.x, Y.show Y.x)
    type t = X.t
    let x = X.x
    let show = X.show
  end
end
module FA = F (A)
module M = FA.G (B)
module N = F (M)
module K = N.G (A)
|}
    ~written_out:
      {|
module M = struct
  module X : S with type t = A.t = A
  module Y : S with type t = B.t = B
  let both = (X.show X.x, Y.show Y.x)
  type t = X.t
  let x = X.x
  let show = X.show
end
module K = struct
  module X : S with type t = M.t = M
  module Y : S with type t = A.t = A
  let both = (X.show X.x, Y.show Y.x)
  type t = X.t
  let x = X.x
  let show = X.show
end
|}
    [ {|
let main = (M.both, K.both)
|}; {|
let bad = M.show "s"
|} ];
  [%expect
    {|
    agree: accepted
    (main (Tuple (Tuple 1 2) (Tuple 1 1)))
    agree: rejected
    ((functor_
      ("This expression has type string but an expression was expected of type int"))
     (written_out
      ("This expression has type string but an expression was expected of type int")))
    |}]
;;

let%expect_test "a parameter's signature mentioning an earlier parameter" =
  cases
    ~output:(fun () -> [%expect.output])
    ~prefix:
      {|
module type S = sig type t val x : t val f : t -> int end
module A = struct type t = int let x = 1 let f (v : int) = Int.add v 1 end
module C = struct type t = int let x = 5 let f (v : int) = Int.add v 10 end
module D = struct type t = string let x = "d" let f (s : string) = 0 end
|}
    ~functor_:
      {|
module F (X : S) (Y : S with type t = X.t) = struct
  let cross = (X.f Y.x, Y.f X.x)
end
module M = F (A) (C)
|}
    ~written_out:
      {|
module M = struct
  module X : S with type t = A.t = A
  module Y : S with type t = X.t = C
  let cross = (X.f Y.x, Y.f X.x)
end
|}
    [ {|
let main = M.cross
|} ];
  [%expect {|
    agree: accepted
    (main (Tuple 6 11))
    |}];
  cases
    ~output:(fun () -> [%expect.output])
    ~prefix:
      {|
module type S = sig type t val x : t val f : t -> int end
module A = struct type t = int let x = 1 let f (v : int) = Int.add v 1 end
module D = struct type t = string let x = "d" let f (s : string) = 0 end
|}
    ~functor_:
      {|
module F (X : S) (Y : S with type t = X.t) = struct
  let cross = (X.f Y.x, Y.f X.x)
end
module M = F (A) (D)
|}
    ~written_out:
      {|
module M = struct
  module X : S with type t = A.t = A
  module Y : S with type t = X.t = D
  let cross = (X.f Y.x, Y.f X.x)
end
|}
    [ "" ];
  [%expect
    {|
    agree: rejected
    ((functor_
      ("The argument for the parameter Y of F does not match its signature: The type t does not match its declaration in the signature"))
     (written_out ("The type t does not match its declaration in the signature")))
    |}]
;;

let%expect_test "typed code splices of a parameter's and the body's types" =
  cases
    ~output:(fun () -> [%expect.output])
    ~prefix:
      {|
module type S = sig type t val v : t end
module A = struct type t = int let v = 7 end
module B = struct type t = string let v = "s" end
let abstract ty =
  match Stag.Type.expr ty with
  | Stag.Type_expr.Con (Stag.Path.Ref r, _) ->
    (match Stag.Type.decl r with
     | None -> .<"abstract">.
     | Some _ -> .<"declared">.)
  | _ -> .<"other">.
|}
    ~functor_:
      {|
module F (O : S) = struct
  type u = K of O.t | L
  exception E of u
  let b = .~(.<O.v>.)
  let c = .~(.<K O.v>.)
  let d = .~(.<(O.v, 1)>.)
  let e = .~(.<match raise (E L) with _ -> 0 | exception E L -> 1>.)
end
module M = F (A)
module N = F (B)
|}
    ~written_out:
      {|
module M = struct
  module O : S with type t = A.t = A
  type u = K of O.t | L
  exception E of u
  let b = .~(.<O.v>.)
  let c = .~(.<K O.v>.)
  let d = .~(.<(O.v, 1)>.)
  let e = .~(.<match raise (E L) with _ -> 0 | exception E L -> 1>.)
end
module N = struct
  module O : S with type t = B.t = B
  type u = K of O.t | L
  exception E of u
  let b = .~(.<O.v>.)
  let c = .~(.<K O.v>.)
  let d = .~(.<(O.v, 1)>.)
  let e = .~(.<match raise (E L) with _ -> 0 | exception E L -> 1>.)
end
|}
    [ {|
let main = (M.b, N.b, M.d, N.d, M.e, N.e)
|}
    ; {|
let main = ((match M.c with M.K x -> Int.add x 1 | M.L -> 0), (match N.c with N.K s -> s | N.L -> ""))
|}
    ];
  [%expect
    {|
    agree: accepted
    (abstract <fun>)
    (main (Tuple 7 (String s) (Tuple 7 1) (Tuple (String s) 1) 1 1))
    agree: accepted
    (abstract <fun>)
    (main (Tuple 8 (String s)))
    |}]
;;

(* Reflection sees a parameter through its signature, not strengthened by the
   argument's types. *)
let%expect_test "reflection in a functor's body" =
  cases
    ~output:(fun () -> [%expect.output])
    ~prefix:
      {|
module type S = sig type t type m = int val v : t end
module A = struct type t = int type m = int let v = 7 end
let abstract ty =
  match Stag.Type.expr ty with
  | Stag.Type_expr.Con (Stag.Path.Ref r, _) ->
    (match Stag.Type.decl r with
     | None -> .<"abstract">.
     | Some _ -> .<"declared">.)
  | _ -> .<"other">.
|}
    ~functor_:
      {|
module F (O : S) = struct
  type u = K of O.t | L
  module N : sig type n val x : string end = struct
    type n = int
    let x = .~(abstract (type n))
  end
  let r = (.~(abstract (type O.t)), .~(abstract (type O.m)), .~(abstract (type u)), .~(abstract (type N.n)), N.x)
end
module M = F (A)
|}
    ~written_out:
      {|
module M = struct
  module O : S = A
  type u = K of O.t | L
  module N : sig type n val x : string end = struct
    type n = int
    let x = .~(abstract (type n))
  end
  let r = (.~(abstract (type O.t)), .~(abstract (type O.m)), .~(abstract (type u)), .~(abstract (type N.n)), N.x)
end
|}
    [ {|
let main = M.r
|} ];
  [%expect
    {|
    agree: accepted
    (abstract <fun>)
    (main
     (Tuple (String abstract) (String declared) (String declared)
      (String abstract) (String declared)))
    |}]
;;

let%expect_test "a view as an argument: the parameter's types are the view's" =
  cases
    ~output:(fun () -> [%expect.output])
    ~prefix:
      {|
module Real = struct module Inner = struct type t = int let v = 1 let id (x : t) : t = x end end
module type S = sig module Inner : sig type t val v : t val id : t -> t end end
module V : S = Real
|}
    ~functor_:
      {|
module F (X : S) = struct
  let x = X.Inner.v
  let f (y : X.Inner.t) : X.Inner.t = X.Inner.id y
end
module I = F (V)
|}
    ~written_out:
      {|
module I = struct
  module X = V
  let x = X.Inner.v
  let f (y : X.Inner.t) : X.Inner.t = X.Inner.id y
end
|}
    [ {|
let leak : int = I.x
|}; {|
let ok : V.Inner.t = I.f I.x
|} ];
  [%expect
    {|
    agree: rejected
    ((functor_
      ("This expression has type V.Inner.t but an expression was expected of type int"))
     (written_out
      ("This expression has type V.Inner.t but an expression was expected of type int")))
    agree: accepted
    (ok 1)
    |}]
;;

let%expect_test "a seal over a parameter in the body or the result restricts it"
  =
  cases
    ~output:(fun () -> [%expect.output])
    ~prefix:{|
module P_arg = struct let p = Ptr.make 10 end
|}
    ~functor_:
      {|
module F1 (X : sig val p : ptr[int] end) = struct
  module VX : sig val p : ptr[int] @@ read_only end = X
end
module F2 (X : sig val p : ptr[int] end)
  : sig module M : sig val p : ptr[int] @@ read_only end end = struct
  module M = X
end
module I1 = F1 (P_arg)
module I2 = F2 (P_arg)
|}
    ~written_out:
      {|
module I1 = struct
  module X : sig val p : ptr[int] end = P_arg
  module VX : sig val p : ptr[int] @@ read_only end = X
end
module I2 : sig module M : sig val p : ptr[int] @@ read_only end end = struct
  module X : sig val p : ptr[int] end = P_arg
  module M = X
end
|}
    [ {|
let main = I1.VX.p.* <- 77
|}
    ; {|
let main = I2.M.p.* <- 88
|}
    ; {|
let main = Int.add I1.VX.p.* I2.M.p.*
|}
    ];
  [%expect
    {|
    agree: rejected
    ((functor_
      ("This is read_only, because the signature gives P_arg.p mode read_only (at t.stag:5:38-47), then P_arg.p is used (at t.stag:14:11-18), then it is read from a pointer's cell, which may hold it (at t.stag:14:11-20), then it is dereferenced (at t.stag:14:11-20), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at t.stag:14:11-20)"))
     (written_out
      ("This is read_only, because the signature gives P_arg.p mode read_only (at t.stag:6:38-47), then P_arg.p is used (at t.stag:13:11-18), then it is read from a pointer's cell, which may hold it (at t.stag:13:11-20), then it is dereferenced (at t.stag:13:11-20), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at t.stag:13:11-20)")))
    agree: rejected
    ((functor_
      ("This is read_only, because the signature gives P_arg.p mode read_only (at t.stag:8:43-52), then P_arg.p is used (at t.stag:14:11-17), then it is read from a pointer's cell, which may hold it (at t.stag:14:11-19), then it is dereferenced (at t.stag:14:11-19), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at t.stag:14:11-19)"))
     (written_out
      ("This is read_only, because the signature gives P_arg.p mode read_only (at t.stag:8:51-60), then P_arg.p is used (at t.stag:13:11-17), then it is read from a pointer's cell, which may hold it (at t.stag:13:11-19), then it is dereferenced (at t.stag:13:11-19), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at t.stag:13:11-19)")))
    agree: accepted
    (main 20)
    |}]
;;

let%expect_test "a functor's result signature keeps a parameter's types \
                 abstract"
  =
  cases
    ~output:(fun () -> [%expect.output])
    ~prefix:
      {|
module type S = sig type t val v : t end
module A = struct type t = int let v = 1 end
|}
    ~functor_:
      {|
module F2 (X : S) : sig module M : S end = struct module M = X end
module I2 = F2 (A)
|}
    ~written_out:
      {|
module I2 : sig module M : S end = struct
  module X : S with type t = A.t = A
  module M = X
end
|}
    [ {|
let leak : int = I2.M.v
|}; {|
let ok : I2.M.t = I2.M.v
|} ];
  [%expect
    {|
    agree: rejected
    ((functor_
      ("This expression has type F2(A).M.t but an expression was expected of type int"))
     (written_out
      ("This expression has type I2.M.t but an expression was expected of type int")))
    agree: accepted
    (ok 1)
    |}]
;;

let%expect_test "a module alias in the parameter's signature is a view too" =
  cases
    ~output:(fun () -> [%expect.output])
    ~prefix:
      {|
module type S = sig
  module A : sig
    val keep : string @ global -> string @ global
    val f : int -> int
  end
  module B = A
end
module Real = struct
  let keep (s : string @ local) : string @ global = "ok"
  let f x = x
end
module Arg = struct module A = Real  module B = A end
|}
    ~functor_:
      {|
module F (X : S) = struct
  let use_b s = X.B.keep s
  let fb x = X.B.f x
end
module I = F (Arg)
|}
    ~written_out:
      {|
module I = struct
  module X : S = Arg
  let use_b s = X.B.keep s
  let fb x = X.B.f x
end
|}
    [ {|
let test_b u = let s @ local = "hi" in let r @ global = I.use_b s in r
|}
    ; {|
let poly_b = I.fb "str"
|}
    ; {|
let main = I.fb 3
|}
    ];
  [%expect
    {|
    agree: rejected
    ((functor_
      ("This is local, because it is annotated local (at t.stag:21:23-28), then s is used (at t.stag:21:64-65), then it is passed to a function (at t.stag:21:56-65), but must be at most global, because it is annotated global (at t.stag:4:24-30), then it is passed to a function (at t.stag:16:16-26), then its type turned out to be string, which has pointers, then s is used (at t.stag:16:25-26), then s is passed to the function (at t.stag:16:16-26)"))
     (written_out
      ("This is local, because it is annotated local (at t.stag:21:23-28), then s is used (at t.stag:21:64-65), then it is passed to a function (at t.stag:21:56-65), but must be at most global, because it is annotated global (at t.stag:4:24-30), then it is passed to a function (at t.stag:17:16-26), then its type turned out to be string, which has pointers, then s is used (at t.stag:17:25-26), then s is passed to the function (at t.stag:17:16-26)")))
    agree: rejected
    ((functor_
      ("This expression has type string but an expression was expected of type int"))
     (written_out
      ("This expression has type string but an expression was expected of type int")))
    agree: accepted
    (main 3)
    |}]
;;

let%expect_test "a functor in the parameter's signature is a view too" =
  cases
    ~output:(fun () -> [%expect.output])
    ~prefix:
      {|
module type T = sig type t end
module type S = sig
  module G (Y : T) : sig val id : Y.t -> Y.t  val get : unit -> int end
end
module Arg = struct module G (Y : T) = struct let id x = x  let get x = 1 end end
|}
    ~functor_:
      {|
module F (X : S) = struct
  module B = struct type t = int end
  module R = X.G (B)
  let use_id x = R.id x
  let use_get x = R.get x
end
module I = F (Arg)
|}
    ~written_out:
      {|
module I = struct
  module X : S = Arg
  module B = struct type t = int end
  module R = X.G (B)
  let use_id x = R.id x
  let use_get x = R.get x
end
|}
    [ {|
let bad_id = I.use_id "not_an_int"
|}
    ; {|
let bad_get = I.use_get "not_unit"
|}
    ; {|
let main = (I.use_id 2, I.use_get ())
|}
    ];
  [%expect
    {|
    agree: rejected
    ((functor_
      ("This expression has type string but an expression was expected of type int"))
     (written_out
      ("This expression has type string but an expression was expected of type int")))
    agree: rejected
    ((functor_
      ("This expression has type string but an expression was expected of type unit"))
     (written_out
      ("This expression has type string but an expression was expected of type unit")))
    agree: accepted
    (main (Tuple 2 1))
    |}]
;;

let%expect_test "a parameter's modalities, in submodules and of [val mut]" =
  cases
    ~output:(fun () -> [%expect.output])
    ~prefix:
      {|
module type S = sig
  module A : sig val p : ptr[int] @@ read_only end
  val mut q : ptr[int] @@ read_only
end
module Arg = struct
  module A = struct let p = Ptr.make 1 end
  let mut q = Ptr.make 2
end
|}
    ~functor_:
      {|
module F (X : S) = struct
  let read u = Int.add X.A.p.* X.q.*
|}
    ~written_out:
      {|
module I = struct
  module X : S = Arg
  let read u = Int.add X.A.p.* X.q.*
|}
    [ {|
  let write u = X.A.p.* <- 99
end
|}
    ; {|
  let write u = X.q.* <- 99
end
|}
    ; {|
end
|}
    ];
  [%expect
    {|
    agree: rejected
    ((functor_
      ("This is read_only, because the signature gives F.X.A.p mode read_only (at t.stag:3:37-46), then F.X.A.p is used (at t.stag:14:16-21), then it is read from a pointer's cell, which may hold it (at t.stag:14:16-23), then it is dereferenced (at t.stag:14:16-23), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at t.stag:14:16-23)"))
     (written_out
      ("This is read_only, because the signature gives Arg.A.p mode read_only (at t.stag:3:37-46), then Arg.A.p is used (at t.stag:15:16-21), then it is read from a pointer's cell, which may hold it (at t.stag:15:16-23), then it is dereferenced (at t.stag:15:16-23), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at t.stag:15:16-23)")))
    agree: rejected
    ((functor_
      ("This is read_only, because the signature gives F.X.q mode read_only (at t.stag:4:26-35), then F.X.q is used (at t.stag:14:16-19), then it is read from a pointer's cell, which may hold it (at t.stag:14:16-21), then it is dereferenced (at t.stag:14:16-21), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at t.stag:14:16-21)"))
     (written_out
      ("This is read_only, because the signature gives Arg.q mode read_only (at t.stag:4:26-35), then Arg.q is used (at t.stag:15:16-19), then it is read from a pointer's cell, which may hold it (at t.stag:15:16-21), then it is dereferenced (at t.stag:15:16-21), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at t.stag:15:16-21)")))
    agree: accepted
    |}]
;;
