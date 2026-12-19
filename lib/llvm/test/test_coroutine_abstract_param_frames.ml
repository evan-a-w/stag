open! Import
open Test_helpers

(* Coroutine literals of functions with implicit parameters whose frames hold
   values of the parameters' abstract types: the frame's type takes those types
   last in its extension, so each specialisation's frames are laid out as its
   arguments have them, and a signature can only seal such a frame if it names
   them. *)

let%expect_test "a sealed frame whose parameter's type is abstract and unused" =
  diff_source
    ~js:true
    {|
module IC = struct type t = int let free (_ : t @ local) = () let copy (x : t) = x end
module M : sig
  val go : {C : Copy} -> int -> (unit =[int]=> int)[_]
end = struct
  let go {C : Copy} (n : int) : (unit =[int]=> int)[_] =
    fun (_ : unit) => (yield n; Int.add n 1)
end

let _ =
  let mut a = M.go {IC} 3 in
  let _ = resume (&a) () in
  match resume (&a) () with Return v -> print_int v | Yield _ -> ()
|};
  [%expect {| 4 |}]
;;

let%expect_test "a sealed copyable frame that holds none of its parameter's \
                 values"
  =
  diff_source
    ~js:true
    {|
module type P = sig
  type t
  val wrap : 'b -> t
  val get : t -> int
end

type counted = { id : int }
implicit module Counted : Copy with type t = counted = struct
  type t = counted
  let free (x : t @ local) = print_endline (String.append "free " (Int.to_string x.id))
  let copy (x : t) = print_endline (String.append "copy " (Int.to_string x.id)); { id = Int.add x.id 10 }
end

module M : sig
  val go : {K : P} -> counted -> (unit =[int]=> int)[_ : Copy]
end = struct
  let go {K : P} (c : counted) : (unit =[int]=> int)[_] =
    fun (_ : unit) => (let d = copy c in yield 0; Int.add d.id c.id)
end

module Glob = struct
  type t = int
  let wrap (_ : 'b) = 9
  let get (x : t) = x
end

let show (s : step[int, int]) =
  match s with
  | Yield n -> print_endline (String.append "yield " (Int.to_string n))
  | Return n -> print_endline (String.append "return " (Int.to_string n))

let _ =
  let mut a = M.go {Glob} { id = 1 } in
  show (resume (&a) ());
  let mut b = copy a in
  show (resume (&b) ());
  show (resume (&a) ());
  free a; free b
|};
  [%expect
    {|
    copy 1
    yield 0
    copy 1
    copy 11
    return 32
    return 12
    free 1
    free 11
    |}]
;;

let%expect_test "a sealed frame that holds none of its parameter's values" =
  diff_source
    ~js:true
    {|
module type P = sig
  type t
  val wrap : 'b -> t
  val get : t -> int
end

type counted = { id : int }
implicit module Counted : Copy with type t = counted = struct
  type t = counted
  let free (x : t @ local) = print_endline (String.append "free " (Int.to_string x.id))
  let copy (x : t) = print_endline (String.append "copy " (Int.to_string x.id)); { id = Int.add x.id 10 }
end

module M : sig
  val go : {K : P} -> counted -> (unit =[int]=> int)[_]
end = struct
  let go {K : P} (c : counted) : (unit =[int]=> int)[_] =
    fun (_ : unit) => (let d = copy c in yield 0; Int.add d.id c.id)
end

module Glob = struct
  type t = int
  let wrap (_ : 'b) = 9
  let get (x : t) = x
end

let show (s : step[int, int]) =
  match s with
  | Yield n -> print_endline (String.append "yield " (Int.to_string n))
  | Return n -> print_endline (String.append "return " (Int.to_string n))

let _ =
  let mut a = M.go {Glob} { id = 1 } in
  show (resume (&a) ());
  let mut b = M.go {Glob} { id = 5 } in let _ = resume (&b) () in
  show (resume (&b) ());
  show (resume (&a) ());
  ()
|};
  [%expect
    {|
    copy 1
    yield 0
    copy 5
    return 20
    return 12
    |}]
;;

let%expect_test "unsealed: a capture of the parameter's abstract type" =
  diff_source
    ~js:true
    {|
module IC = struct type t = int let free (_ : t @ local) = () let copy (x : t) = Int.add x 100 end
let go {C : Copy} (x : C.t) (n : int) =
  fun (_ : unit) => (yield n; let y = C.copy x in Int.add n 1)
let _ =
  let mut a = go {IC} 1 3 in
  let _ = resume (&a) () in
  let mut b = go {IC} 1 3 in let _ = resume (&b) () in
  (match resume (&a) () with Return v -> print_int v | Yield _ -> ());
  (match resume (&b) () with Return v -> print_int v | Yield _ -> ());
  print_endline ""
|};
  [%expect {| 44 |}]
;;

let%expect_test "unsealed: a live value of the parameter's abstract type" =
  diff_source
    ~js:true
    {|
module type Mk = sig
  type t
  val make : 'b -> t
  val get : 'b -> t -> int
end

module Big = struct
  type t = { a : int; b : int; c : int; d : int; e : int }
  let make (_ : 'b) = { a = 1; b = 2; c = 3; d = 4; e = 5 }
  let get (_ : 'b) (x : t) = Int.add x.a (Int.add x.b (Int.add x.c (Int.add x.d x.e)))
end

module Small = struct
  type t = int
  let make (_ : 'b) = 7
  let get (_ : 'b) (x : t) = x
end

let go {K : Mk} (_ : unit) =
  fun (_ : unit) => (let y = K.make () in yield 0; K.get () y)

let _ =
  let mut a = go {Big} () in
  let mut b = go {Small} () in
  let _ = resume (&a) () in
  let _ = resume (&b) () in
  let ra = match resume (&a) () with Return v -> v | Yield n -> n in
  let rb = match resume (&b) () with Return v -> v | Yield n -> n in
  print_endline (Core.String.concat ", " [Int.to_string ra; Int.to_string rb])
|};
  [%expect {| 15, 7 |}]
;;

let%expect_test "sealed: the parameter's type named by a type variable" =
  diff_source
    ~js:true
    {|
module type Mk = sig
  type t
  val make : 'b -> t
  val get : 'b -> t -> int
end

module Big = struct
  type t = { a : int; b : int; c : int; d : int; e : int }
  let make (_ : 'b) = { a = 1; b = 2; c = 3; d = 4; e = 5 }
  let get (_ : 'b) (x : t) = Int.add x.a (Int.add x.b (Int.add x.c (Int.add x.d x.e)))
end

module Small = struct
  type t = int
  let make (_ : 'b) = 7
  let get (_ : 'b) (x : t) = x
end

module M : sig
  val go : {K : Mk with type t = 'k} -> unit -> (unit =[int]=> int)[_]
end = struct
  let go {K : Mk with type t = 'k} (_ : unit) : (unit =[int]=> int)[_] =
    fun (_ : unit) => (let y = K.make () in yield 0; K.get () y)
end

let _ =
  let mut a = M.go {Big} () in
  let mut b = M.go {Small} () in
  let _ = resume (&a) () in
  let _ = resume (&b) () in
  let ra = match resume (&a) () with Return v -> v | Yield n -> n in
  let rb = match resume (&b) () with Return v -> v | Yield n -> n in

  print_endline (Core.String.concat ", " [Int.to_string ra; Int.to_string rb])
|};
  [%expect {| 15, 7 |}]
;;

let%expect_test "sealed: a live value of the parameter's abstract type" =
  print_check_errors
    {|
module type Mk = sig
  type t
  val make : 'b -> t
  val get : 'b -> t -> int
end

module Big = struct
  type t = { a : int; b : int; c : int; d : int; e : int }
  let make (_ : 'b) = { a = 1; b = 2; c = 3; d = 4; e = 5 }
  let get (_ : 'b) (x : t) = Int.add x.a (Int.add x.b (Int.add x.c (Int.add x.d x.e)))
end

module Small = struct
  type t = int
  let make (_ : 'b) = 7
  let get (_ : 'b) (x : t) = x
end

module M : sig
  val go : {K : Mk} -> unit -> (unit =[int]=> int)[_]
end = struct
  let go {K : Mk} (_ : unit) : (unit =[int]=> int)[_] =
    fun (_ : unit) => (let y = K.make () in yield 0; K.get () y)
end

let _ =
  let mut a = M.go {Big} () in
  let mut b = M.go {Small} () in
  let _ = resume (&a) () in
  let _ = resume (&b) () in
  let ra = match resume (&a) () with Return v -> v | Yield n -> n in
  let rb = match resume (&b) () with Return v -> v | Yield n -> n in

  print_endline (Core.String.concat ", " [Int.to_string ra; Int.to_string rb])
|};
  [%expect
    {| The signature seals the frame of go, but its implementation's frame holds values of K.t, the abstract type of its implicit parameters: it is laid out as each implicit argument has it, so it is no one frame. Leave the frame unsealed, or name the type in the implicit parameter's signature (with type t = 'a) |}]
;;

let%expect_test "a static instance's value of type variables of its own" =
  diff_source
    ~js:true
    {|
module type P = sig
  type t
  val wrap : 'b -> t
  val get : t -> int
end

type counted = { id : int }
implicit module Counted : Copy with type t = counted = struct
  type t = counted
  let free (x : t @ local) = print_endline (String.append "free " (Int.to_string x.id))
  let copy (x : t) = print_endline (String.append "copy " (Int.to_string x.id)); { id = Int.add x.id 10 }
end

module M : sig
  val go : {K : P} -> counted -> (unit =[int]=> int)[_ : Copy]
end = struct
  let go {K : P} (c : counted) : (unit =[int]=> int)[_] =
    fun (_ : unit) => (let d = copy c in yield (K.get (K.wrap ())); Int.add d.id c.id)
end

module Glob = struct
  type t = int
  let wrap (_ : 'b) = 9
  let get (x : t) = x
end

let show (s : step[int, int]) =
  match s with
  | Yield n -> print_endline (String.append "yield " (Int.to_string n))
  | Return n -> print_endline (String.append "return " (Int.to_string n))

let _ =
  let mut a = M.go {Glob} { id = 1 } in
  show (resume (&a) ());
  let mut b = copy a in
  show (resume (&b) ());
  show (resume (&a) ());
  free a; free b
|};
  [%expect
    {|
    copy 1
    yield 9
    copy 1
    copy 11
    return 32
    return 12
    free 1
    free 11
    |}]
;;

let%expect_test "sealing a frame that holds a parameter's type reports that, \
                 and the rest of the mismatch too"
  =
  print_check_errors
    {|
module type Mk = sig
  type t
  val make : 'b -> t
  val get : 'b -> t -> int
end

module Big = struct
  type t = { a : int; b : int; c : int; d : int; e : int }
  let make (_ : 'b) = { a = 1; b = 2; c = 3; d = 4; e = 5 }
  let get (_ : 'b) (x : t) = Int.add x.a (Int.add x.b (Int.add x.c (Int.add x.d x.e)))
end

module Small = struct
  type t = int
  let make (_ : 'b) = 7
  let get (_ : 'b) (x : t) = x
end

module M : sig
  val go : {K : Mk} -> unit -> (unit =[int]=> string)[_]
end = struct
  let go {K : Mk} (_ : unit) : (unit =[int]=> int)[_] =
    fun (_ : unit) => (let y = K.make () in yield 0; K.get () y)
end

let _ =
  let mut a = M.go {Big} () in
  let mut b = M.go {Small} () in
  let _ = resume (&a) () in
  let _ = resume (&b) () in
  let ra = match resume (&a) () with Return v -> v | Yield n -> n in
  let rb = match resume (&b) () with Return v -> v | Yield n -> n in

  print_endline (Core.String.concat ", " [Int.to_string ra; Int.to_string rb])
|};
  [%expect
    {|
    The signature seals the frame of go, but its implementation's frame holds values of K.t, the abstract type of its implicit parameters: it is laid out as each implicit argument has it, so it is no one frame. Leave the frame unsealed, or name the type in the implicit parameter's signature (with type t = 'a)
    The value go has type {K : Mk} -> unit -> (unit =[int]=> int)[<coroutine at test.stag:24:4-64>], which is not as general as the type {K : Mk} -> unit -> (unit =[int]=> string)[<frame 0 of M.go>] of the signature
    This expression has type int but an expression was expected of type string
    This expression has type int but an expression was expected of type string
    No implicit `Coroutine` for t = (unit =[int]=> string)[<frame 0 of M.go>], arg = unit, yield = int, ret = int: Coroutine_frame is the instance, which determines arg = unit, yield = int, ret = string
    No implicit `Coroutine` for t = (unit =[int]=> string)[<frame 0 of M.go>], arg = unit, yield = int, ret = int: Coroutine_frame is the instance, which determines arg = unit, yield = int, ret = string
    |}]
;;

let%expect_test "nested literals and copies of frames in generic code" =
  diff_source
    ~js:true
    {|
type counted = { id : int }
implicit module Counted : Copy with type t = counted = struct
  type t = counted
  let free (_ : t @ local) = ()
  let copy (x : t) = { id = Int.add x.id 10 }
end
let finish (co : (unit =[int]=> int)['k]) =
  let mut co = co in
  let _ = resume (&co) () in
  match resume (&co) () with
  | Return v -> print_endline (Int.to_string v)
  | Yield _ -> ()
let outer {C : Copy with type t = counted} (x : counted) =
  fun (_ : unit) =>
    (yield 0;
     let mut inner = fun (_ : unit) => (yield 0; x.id) in
     let _ = resume (&inner) () in
     let mut inner2 = copy inner in
     let a = match resume (&inner) () with Return v -> v | Yield v -> v in
     let b = match resume (&inner2) () with Return v -> v | Yield v -> v in
     free inner2;
     Int.add a b)
let twice {C : Copy with type t = counted} (x : counted) =
  let mut co = fun (_ : unit) => (yield 0; C.free x; x.id) in
  let _ = resume (&co) () in
  let mut co2 = copy co in
  let a = match resume (&co) () with Return v -> v | Yield v -> v in
  let b = match resume (&co2) () with Return v -> v | Yield v -> v in
  free co2;
  Int.add a b
let aliased {C : Copy with type t = counted} (x : counted) =
  let implicit module L : Copy with type t = counted = C in
  fun (_ : unit) => (yield 0; let y = copy x in free y; y.id)
let inside {C : Copy with type t = counted} (x : counted) =
  fun (_ : unit) =>
    (yield 0;
     let implicit module L : Copy with type t = counted = C in
     let y = copy x in free y; y.id)
let outside {C : Copy} (x : C.t) =
  let k {D : Copy} (y : D.t) = let z = D.copy y in D.free z; C.free x; 6 in
  fun (_ : unit) => (yield 0; k { id = 3 })
let nested {C : Copy} (x : C.t) =
  let g {D : Copy} (y : D.t) =
    fun (_ : unit) => (yield 0; let z = D.copy y in D.free z; C.free x; 1)
  in
  finish (g {Counted} { id = 1 });
  finish (g x)
let _ =
  nested { id = 2 };
  finish (outside { id = 1 });
  finish (outer { id = 1 });
  print_endline (Int.to_string (twice { id = 1 }));
  let base = 5 in
  let implicit module Local : Copy with type t = counted = struct
    type t = counted
    let free (_ : t @ local) = ()
    let copy (x : t) = { id = Int.add x.id base }
  end in
  finish (outer { id = 1 });
  finish (aliased {Local} { id = 1 });
  finish (inside {Local} { id = 1 })
|};
  [%expect {|
    1
    1
    6
    12
    12
    7
    6
    6
  |}]
;;

let%expect_test "a local implicit functor runs once for multiple applications \
                 of its constructor"
  =
  diff_source
    ~js:true
    {|
module type Mk = sig
  type u
  type t['a]
  val make : 'a -> t['a]
  val get : t['a] -> 'a
end
module Pair = struct
  type u = int
  type t['a] = 'a * int
  let make x = (x, 2)
  let get (p : t['a]) = match p with (x, _) -> x
end
module type Tag = sig type t val n : int end
implicit module Lift {E : Tag} : Mk with type u = list[E.t] = struct
  type u = list[E.t]
  type t['a] = 'a * int
  let count = (print_endline "lift"; E.n)
  let make x = (x, count)
  let get (p : t['a]) = match p with (x, _) -> x
end
let go {K : Mk} x = (K.make x, K.make "held")
let run n =
  let module M = struct type t = int let nonrec n = n end in
  go {Lift(M)} 7
let _ = match run 2 with (i, s) -> (print_endline (Pair.get s); print_int (Pair.get i))
|};
  [%expect {|
    lift
    held
    7
  |}]
;;

let%expect_test "two applications of the same abstract constructor" =
  diff_source
    ~js:true
    {|
module type Mk = sig
  type t['a]
  val make : 'a -> t['a]
  val get : t['a] -> 'a
end
module Pair = struct
  type t['a] = 'a * int
  let make x = (x, 2)
  let get (p : t['a]) = match p with (x, _) -> x
end
let go {K : Mk} (_ : unit) =
  fun (_ : unit) =>
    (let x = K.make 7 in let y = K.make "held" in
     yield 0; print_endline (K.get y); K.get x)
let _ =
  let mut co = go {Pair} () in
  let _ = resume (&co) () in
  match resume (&co) () with Return n -> print_int n | Yield _ -> ()
|};
  [%expect {|
    held
    7
  |}]
;;

let%expect_test "a frame holds an application of an abstract type constructor" =
  diff_source
    ~js:true
    {|
module type Mk = sig
  type t['a]
  val make : int -> t[int]
  val get : t[int] -> int
end

module Big = struct
  type t['a] = { a : 'a; b : int; c : int; d : int; e : int }
  let make (x : int) = { a = x; b = 2; c = 3; d = 4; e = 5 }
  let get (x : t[int]) = Int.add x.a (Int.add x.b (Int.add x.c (Int.add x.d x.e)))
end

module Small = struct
  type t['a] = 'a
  let make (x : int) = x
  let get (x : t[int]) = x
end

let go {K : Mk} (_ : unit) =
  fun (_ : unit) => (let y = K.make 1 in yield 0; K.get y)

let _ =
  let mut a = go {Big} () in
  let mut b = go {Small} () in
  let _ = resume (&a) () in
  let _ = resume (&b) () in
  let ra = match resume (&a) () with Return v -> v | Yield n -> n in
  let rb = match resume (&b) () with Return v -> v | Yield n -> n in
  print_endline (Core.String.concat ", " [Int.to_string ra; Int.to_string rb]);
  let local_go {K : Mk} (_ : unit) =
    fun (_ : unit) => (let y = K.make 1 in yield 0; K.get y)
  in
  let mut x = local_go {Small} () in
  let mut y = local_go {Big} () in
  let _ = resume (&x) () in
  let _ = resume (&y) () in
  let rx = match resume (&x) () with Return v -> v | Yield n -> n in
  let ry = match resume (&y) () with Return v -> v | Yield n -> n in
  print_endline (Core.String.concat ", " [Int.to_string rx; Int.to_string ry])
|};
  [%expect {|
    15, 1
    1, 15
  |}]
;;

let%expect_test "a frame holds the values of its implicit parameters' members, \
                 static or local"
  =
  diff_source
    {|
type counted = { id : int }
implicit module Counted : Copy with type t = counted = struct
  type t = counted
  let free (_ : t @ local) = ()
  let copy (x : t) = { id = Int.add x.id 10 }
end

let size_of_val (_ : 'a) : int = Stag.Layout.size_of (type 'a : Stag.Type.t['a])

let plain (_ : unit) = fun (_ : unit) => (yield 0; 1)
let uses_none {C : Copy} (_ : C.t) = fun (_ : unit) => (yield 0; 1)
let uses_copy {C : Copy} (x : C.t) =
  fun (_ : unit) => (yield 0; let y = C.copy x in C.free y; 2)
let uses_copy_and_free {C : Copy} (x : C.t) =
  fun (_ : unit) => (yield 0; C.free x; 3)

let _ =
  let c = { id = 1 } in
  print_endline (Int.to_string (size_of_val (plain ())));
  print_endline (Int.to_string (size_of_val (uses_none c)));
  print_endline (Int.to_string (size_of_val (uses_copy c)));
  print_endline (Int.to_string (size_of_val (uses_copy_and_free c)));
  let base = 5 in
  let implicit module Local : Copy with type t = counted = struct
    type t = counted
    let free (_ : t @ local) = ()
    let copy (x : t) = { id = Int.add x.id base }
  end in
  print_endline (Int.to_string (size_of_val (uses_none c)));
  print_endline (Int.to_string (size_of_val (uses_copy c)));
  let mut co = uses_copy c in
  let _ = resume (&co) () in
  match resume (&co) () with Return v -> print_int v | Yield _ -> ()
|};
  [%expect {|
    16
    16
    40
    32
    16
    40
    2
    |}]
;;

let%expect_test "a recursive specialisation replays the template frame members" =
  diff_source
    ~js:true
    {|
type counted = { id : int }
implicit module Counted : Copy with type t = counted = struct
  type t = counted
  let free (_ : t @ local) = ()
  let copy (x : t) = { id = Int.add x.id 10 }
end
let f {C : Copy with type t = counted} (x : counted) (n : int) =
  let co = fun (_ : unit) => (yield 0; C.free x; x.id) in
  (match n with 0 -> () | _ -> g ());
  co
let g (_ : unit) =
  let mut co = f {Counted} { id = 1 } 0 in
  let _ = resume (&co) () in
  let mut co2 = copy co in
  let a = match resume (&co) () with Return v -> v | Yield v -> v in
  let b = match resume (&co2) () with Return v -> v | Yield v -> v in
  free co2;
  print_endline (Int.to_string (Int.add a b))
let _ = g ()
|};
  [%expect {| 12 |}]
;;

let%expect_test "a returned template still waiting for its ancestor's checks" =
  diff_source
    ~js:true
    {|
module M : Copy with type t = int = struct
  type t = int
  let free (_ : t @ local) = ()
  let copy (x : t) = x
end
let a {A : Copy with type t = int} (n : int) : int =
  match n with 0 -> 1 | _ -> helper (Int.sub n 1)
let helper (n : int) : int =
  let mut co = b {M} n in
  let _ = resume (&co) () in
  let mut co2 = copy co in
  free co2;
  match resume (&co) () with Return v -> v | Yield v -> v
let b {B : Copy with type t = int} (n : int) =
  let r = a {M} n in
  fun (_ : unit) => (yield 0; B.free n; r)
let _ = print_endline (Int.to_string (a {M} 2))
|};
  [%expect {| 1 |}]
;;

let%expect_test "resumed specialisation uses the component owning a caller's \
                 frame"
  =
  let preamble =
    {|
module M : Copy with type t = int = struct
  type t = int
  let free (_ : t @ local) = ()
  let copy (x : t) = x
end
|}
  in
  let caller =
    {|
let a {A : Copy with type t = int} (n : int) : int =
  match n with 0 -> 1 | _ -> helper (Int.sub n 1)
let helper (n : int) : int =
  let mut co = b {M} (fun (_ : unit) => (yield 0; 1)) n in
  let _ = resume (&co) () in
  let mut co2 = copy co in
  free co2;
  match resume (&co) () with Return v -> v | Yield v -> v
|}
  in
  let template =
    {|
let b {B : Copy with type t = int} {C : Copy} (x : C.t) (n : int) =
  let r = a {M} n in
  fun (_ : unit) => (yield 0; B.free n; C.free x; r)
|}
  in
  let run = {|let _ = print_endline (Int.to_string (a {M} 2))|} in
  diff_source ~js:true (preamble ^ caller ^ template ^ run);
  diff_source ~js:true (preamble ^ template ^ caller ^ run);
  [%expect {|
    1
    1
    |}]
;;

let%expect_test "resuming an inline call with a local argument" =
  diff_source
    ~js:true
    {|
module M : Copy with type t = int = struct
  type t = int
  let free (_ : t @ local) = ()
  let copy (x : t) = x
end
let a {A : Copy with type t = int} (n : int) : int =
  match n with 0 -> 1 | _ -> helper (Int.sub n 1)
let helper (n : int) : int =
  let module Local = struct
    type t = int
    let free (_ : t @ local) = ()
    let copy (x : t) = Int.add x n
  end in
  let mut co = b {Local} n in
  let _ = resume (&co) () in
  let mut co2 = copy co in
  free co2;
  match resume (&co) () with Return v -> v | Yield v -> v
let b {B : Copy with type t = int} (n : int) =
  let r = a {M} n in
  fun (_ : unit) => (yield 0; B.free n; r)
let _ = print_endline (Int.to_string (a {M} 2))
|};
  [%expect {| 1 |}]
;;

let recursive_makers =
  {|
module type Mk = sig
  type t
  val make : 'b -> t
  val get : 'b -> t -> int
end
module Big = struct
  type t = { a : int; b : int }
  let make (_ : 'b) = { a = 1; b = 2 }
  let get (_ : 'b) (x : t) = Int.add x.a x.b
end
module Small = struct
  type t = int
  let make (_ : 'b) = 7
  let get (_ : 'b) (x : t) = x
end
|}
;;

let%expect_test "a recursive template holds an application to another parameter"
  =
  diff_source
    ~js:true
    (recursive_makers
     ^ {|
module type Wrap = sig
  type t['a]
  val make : 'a -> t['a]
  val get : t['a] -> 'a
end
module Pair = struct
  type t['a] = 'a * int
  let make x = (x, 2)
  let get (p : t['a]) = match p with (x, _) -> x
end
let helper (_ : unit) : unit =
  let mut a = go {Big} {Pair} 0 in
  let mut b = go {Small} {Pair} 0 in
  let _ = resume (&a) () in
  let _ = resume (&b) () in
  let ra = match resume (&a) () with Return v -> v | Yield n -> n in
  let rb = match resume (&b) () with Return v -> v | Yield n -> n in
  print_endline (Int.to_string (Int.add ra rb))
let go {K : Mk} {W : Wrap} (n : int) =
  (match n with 0 -> () | _ -> helper ());
  fun (_ : unit) => (let y = W.make (K.make ()) in yield 0; K.get () (W.get y))
let _ = helper ()
|}
    );
  [%expect {| 10 |}]
;;

let%expect_test "a recursive template captures a delayed result" =
  diff_source
    (recursive_makers
     ^ {|
let size_of_val (_ : 'a) : int = Stag.Layout.size_of (type 'a : Stag.Type.t['a])
let mk {K : Mk} (n : int) =
  (match n with 0 -> () | _ -> helper ());
  K.make ()
let helper (_ : unit) : unit =
  let mut a = go {Big} 0 in
  let mut b = go {Small} 0 in
  let _ = resume (&a) () in
  let _ = resume (&b) () in
  let ra = match resume (&a) () with Return v -> v | Yield n -> n in
  let rb = match resume (&b) () with Return v -> v | Yield n -> n in
  print_endline (Int.to_string (Int.add ra rb))
let go {K : Mk} (n : int) =
  let y = mk {K} n in
  fun (_ : unit) => (yield 0; size_of_val y)
let _ = helper ()
|}
    );
  [%expect {| 24 |}]
;;

let%expect_test "a recursive template captures a delayed result through a \
                 generic relay"
  =
  diff_source
    (recursive_makers
     ^ {|
let size_of_val (_ : 'a) : int = Stag.Layout.size_of (type 'a : Stag.Type.t['a])
let mk {K : Mk} (n : int) =
  (match n with 0 -> () | _ -> helper ());
  K.make ()
let helper (_ : unit) : unit =
  let mut a = relay {Big} 0 in
  let mut b = relay {Small} 0 in
  let _ = resume (&a) () in
  let _ = resume (&b) () in
  let ra = match resume (&a) () with Return v -> v | Yield n -> n in
  let rb = match resume (&b) () with Return v -> v | Yield n -> n in
  print_endline (Int.to_string (Int.add ra rb))
let relay {J : Mk} (n : int) = go {J} n
let go {K : Mk} (n : int) =
  let y = mk {K} n in
  fun (_ : unit) => (yield 0; size_of_val y)
let _ = helper ()
|}
    );
  [%expect {| 24 |}]
;;

let%expect_test "mutually recursive generic relays resolve a delayed result" =
  let relays =
    {|
let relay {J : Mk} (n : int) = go {J} n
let go {M : Mk} (n : int) = mk {M} n
|}
  in
  let maker =
    {|
let mk {K : Mk} (n : int) =
  match n with
  | 1 -> relay {K} 0
  | _ -> K.make ()
|}
  in
  let test definitions entry =
    diff_source
      ~js:true
      (recursive_makers
       ^ definitions
       ^ sprintf
           {|
let _ =
  let a = Big.get () (%s {Big} 1) in
  let b = Small.get () (%s {Small} 1) in
  print_endline (Int.to_string (Int.add a b))
|}
           entry
           entry)
  in
  test (maker ^ relays) "mk";
  test (relays ^ maker) "relay";
  test
    ({|
let mk {K : Mk} (n : int) =
  match n with 1 -> relay {K} 0 | _ -> source {K} n
|}
     ^ relays
     ^ {|
let source {L : Mk} (n : int) =
  match n with 2 -> mk {L} 0 | _ -> L.make ()
|}
    )
    "relay";
  [%expect {|
    10
    10
    10
  |}]
;;

let%expect_test "a recursive template holds a live abstract value" =
  diff_source
    ~js:true
    (recursive_makers
     ^ {|
let go {K : Mk} (n : int) =
  (match n with 0 -> () | _ -> helper ());
  fun (_ : unit) => (let y = K.make () in yield 0; K.get () y)
let helper (_ : unit) : unit =
  let mut a = go {Big} 0 in
  let mut b = go {Small} 0 in
  let _ = resume (&a) () in
  let _ = resume (&b) () in
  let ra = match resume (&a) () with Return v -> v | Yield n -> n in
  let rb = match resume (&b) () with Return v -> v | Yield n -> n in
  print_endline (Int.to_string (Int.add ra rb))
let _ = helper ()
|}
    );
  [%expect {| 10 |}]
;;

let%expect_test "copying a recursive result inside another coroutine" =
  diff_source
    ~js:true
    {|
type counted = { id : int }
implicit module Counted : Copy with type t = counted = struct
  type t = counted
  let free (_ : t @ local) = ()
  let copy (x : t) = { id = Int.add x.id 10 }
end
let g {D : Copy} (y : D.t) (n : int) =
  let r = (match n with 0 -> 0 | _ -> f y (Int.sub n 1)) in
  fun (_ : unit) => (yield 0; D.free y; Int.add r n)
let f {C : Copy} (x : C.t) (n : int) : int =
  let mut outer = fun (_ : unit) =>
    (yield 0;
     let mut co = g x n in
     let _ = resume (&co) () in
     let mut co2 = copy co in
     let a = match resume (&co) () with Return v -> v | Yield v -> v in
     let b = match resume (&co2) () with Return v -> v | Yield v -> v in
     free co2;
     Int.add a b) in
  let _ = resume (&outer) () in
  match resume (&outer) () with Return v -> v | Yield v -> v
let _ = print_endline (Int.to_string (f { id = 1 } 2))
|};
  [%expect {| 8 |}]
;;
