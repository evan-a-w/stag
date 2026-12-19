open! Import
open Test_helpers

(* A specialisation of generic code replays the implicits its generic check
   chose, rather than resolving them anew as its call site sees the arguments:
   so the code runs alike wherever it is called from. *)

let%expect_test "a callee used inside the sealing module, and outside" =
  diff_source
    ~js:true
    {|
module type Show = sig
  type t
  val show : t -> string
end
implicit module Any_show ['a] : Show with type t = 'a = struct
  type t = 'a
  let show (_ : t) = "any"
end
implicit module Int_show : Show with type t = int = struct
  type t = int
  let show (x : t) = String.append "int " (Int.to_string x)
end
let f {C : Copy} (x : C.t) : string =
  let show {S : Show with type t = 'b} (y : 'b) = S.show y in
  show x
module M : sig
  type t
  implicit module CT : Copy with type t = t
  val mk : int -> t
  val inner : unit -> string
end = struct
  type t = int
  implicit module CT : Copy with type t = int = struct
    type t = int
    let free (_ : t @ local) = ()
    let copy (x : t) = x
  end
  let mk (x : int) = x
  let inner (_ : unit) = f {CT} (mk 1)
end
let _ = print_endline (M.inner ()); print_endline (f {M.CT} (M.mk 2))
|};
  [%expect {|
    any
    any
    |}]
;;

let%expect_test "a callee used only outside the sealing module" =
  diff_source
    ~js:true
    {|
module type Show = sig
  type t
  val show : t -> string
end
implicit module Any_show ['a] : Show with type t = 'a = struct
  type t = 'a
  let show (_ : t) = "any"
end
implicit module Int_show : Show with type t = int = struct
  type t = int
  let show (x : t) = String.append "int " (Int.to_string x)
end
let f {C : Copy} (x : C.t) : string =
  let show {S : Show with type t = 'b} (y : 'b) = S.show y in
  show x
module M : sig
  type t
  implicit module CT : Copy with type t = t
  val mk : int -> t
  val inner : unit -> string
end = struct
  type t = int
  implicit module CT : Copy with type t = int = struct
    type t = int
    let free (_ : t @ local) = ()
    let copy (x : t) = x
  end
  let mk (x : int) = x
  let inner (_ : unit) = "skip"
end
let _ = print_endline (M.inner ()); print_endline (f {M.CT} (M.mk 2))
|};
  [%expect {|
    skip
    any
    |}]
;;

let%expect_test "a specialisation's choice of implicit is the generic check's" =
  diff_source
    ~js:true
    {|
module type Show = sig
  type t
  val show : t -> string
end

implicit module Any_show ['a] : Show with type t = 'a = struct
  type t = 'a
  let show (_ : t) = "any"
end

implicit module Int_show : Show with type t = int = struct
  type t = int
  let show (x : t) = String.append "int " (Int.to_string x)
end

module IC = struct
  type t = int
  let free (_ : t @ local) = ()
  let copy (x : t) = x
end

let f {C : Copy} (x : C.t) : string =
  let show {S : Show with type t = 'b} (y : 'b) = S.show y in
  show x

let _ = print_endline (f {IC} 2)
|};
  [%expect {| any |}]
;;

let%expect_test "a specialisation made inside a sealing module sees the \
                 argument's types through the seal, as its caller does"
  =
  diff_source
    ~js:true
    {|
module type Show = sig
  type t
  val show : t -> string
end
let f {C : Copy} (x : C.t) : C.t = C.copy x
module M : sig
  type t
  implicit module CT : Copy with type t = t
  val mk : int -> t
  val inner : unit -> int
  val get : t -> int
end = struct
  type t = int
  implicit module CT : Copy with type t = int = struct
    type t = int
    let free (_ : t @ local) = ()
    let copy (x : t) = x
  end
  let mk (x : int) = x
  let get (x : t) = x
  let inner (_ : unit) = f {CT} (mk 1)
end
let _ = print_int (M.inner ())
|};
  [%expect {| 1 |}]
;;

let%expect_test "a call outside the sealing module still sees its result \
                 abstract"
  =
  print_check_errors
    {|
module type Show = sig
  type t
  val show : t -> string
end
let f {C : Copy} (x : C.t) : C.t = C.copy x
module M : sig
  type t
  implicit module CT : Copy with type t = t
  val mk : int -> t
  val inner : unit -> int
  val get : t -> int
end = struct
  type t = int
  implicit module CT : Copy with type t = int = struct
    type t = int
    let free (_ : t @ local) = ()
    let copy (x : t) = x
  end
  let mk (x : int) = x
  let get (x : t) = x
  let inner (_ : unit) = f {CT} (mk 1)
end
let _ = print_int (M.inner ()); print_int (M.get (f {M.CT} (M.mk 2)))
let bad : int = f {M.CT} (M.mk 3)
let printed = print_int bad
|};
  [%expect
    {| This expression has type M.t but an expression was expected of type int |}]
;;

let%expect_test "a nested specialisation's argument is resolved where it was \
                 first resolved: a private instance passed on"
  =
  diff_source
    ~js:true
    {|
let f0 {C : Copy} (x : C.t) : C.t = C.copy x
let f1 {C : Copy} (x : C.t) : C.t = f0 {C} x
module Top : sig val run : unit -> int end = struct
  implicit module CT : Copy with type t = int = struct
    type t = int
    let free (_ : t @ local) = ()
    let copy (x : t) = Int.add x 1
  end
  let run (_ : unit) = f1 {CT} 7
end
let _ = print_int (Top.run ())
|};
  [%expect {| 8 |}]
;;

let%expect_test "a chain of specialisations through two seals" =
  diff_source
    ~js:true
    {|
let f {C : Copy} (x : C.t) : C.t = C.copy x
let g {C : Copy} (x : C.t) : C.t = f {C} (f {C} x)
let h {C : Copy} (x : C.t) : C.t = g {C} (g {C} x)
module Inner : sig
  type t
  val mk : int -> t
  val get : t -> int
end = struct
  type t = int
  let mk (x : int) = x
  let get (x : t) = x
end
module M : sig
  type t
  implicit module CT : Copy with type t = t
  val mk : int -> t
  val inner : unit -> int
  val get : t -> int
end = struct
  type t = Inner.t
  implicit module CT : Copy with type t = Inner.t = struct
    type t = Inner.t
    let free (_ : t @ local) = ()
    let copy (x : t) = Inner.mk (Int.add (Inner.get x) 1)
  end
  let mk (x : int) = Inner.mk x
  let get (x : t) = Inner.get x
  let inner (_ : unit) = Inner.get (h {CT} (mk 1))
end
module N : sig
  type t
  implicit module CN : Copy with type t = t
  val run : unit -> int
end = struct
  type t = M.t
  implicit module CN : Copy with type t = M.t = M.CT
  let run (_ : unit) = M.get (h {CN} (M.mk 10))
end
let _ = print_int (M.inner ()); print_int (N.run ()); print_int (M.get (g {M.CT} (M.mk 100)))
|};
  [%expect {| 514102 |}]
;;

let%expect_test "replayed implicits in local functions and coroutines of a \
                 template"
  =
  diff_source
    ~js:true
    {|
let copy2 {C : Copy} (x : C.t) : C.t = C.copy x
let t1 {C : Copy} (x : C.t) : int =
  let local_f (y : C.t) = copy2 {C} y in
  let p = local_f (local_f x) in
  let co = fun (_ : unit) => (yield 1; let q = copy2 {C} p in C.free q; 2) in
  let mut c = co in
  let a = match resume &c () with Yield n -> n | Return n -> n in
  let b = match resume &c () with Yield n -> n | Return n -> n in
  C.free p;
  Int.add a b
type r = { v : int }
implicit module RC : Copy with type t = r = struct
  type t = r
  let free (_ : t @ local) = ()
  let copy (x : t) = { v = Int.add x.v 1 }
end
let _ = print_int (t1 {RC} { v = 1 }); print_int (t1 { v = 2 })
|};
  [%expect {| 33 |}]
;;

let%expect_test "a specialisation shared by callers inside and outside a seal, \
                 holding the argument's type in a frame"
  =
  diff_source
    ~js:true
    {|
let mk {C : Copy} (x : C.t) =
  fun (_ : unit) => (let y = C.copy x in yield 0; let z = C.copy y in C.free y; z)
let drive {C : Copy} (x : C.t) : C.t =
  let mut co = mk {C} x in
  let _ = resume &co () in
  match resume &co () with Return v -> v | Yield _ -> x
module M : sig
  type t
  implicit module CT : Copy with type t = t
  val mk : int -> t
  val get : t -> int
  val inner : unit -> int
end = struct
  type t = int
  implicit module CT : Copy with type t = int = struct
    type t = int
    let free (_ : t @ local) = ()
    let copy (x : t) = Int.add x 1
  end
  let mk (x : int) = x
  let get (x : t) = x
  let inner (_ : unit) = drive {CT} 5
end
let outer (_ : unit) = M.get (drive {M.CT} (M.mk 10))
let _ = print_int (M.inner ()); print_int (outer ())
|};
  [%expect {| 712 |}]
;;

let%expect_test "a splice run while a function with implicit parameters is \
                 checked resolves its own implicit arguments"
  =
  diff_source
    ~js:true
    {|
module type Show = sig
  type t
  val show : t -> string
end
implicit module Int_show : Show with type t = int = struct
  type t = int
  let show (x : t) = Int.to_string x
end
let show_it {S : Show} (x : S.t) = S.show x
let spliced {C : Copy with type t = int} (x : C.t) : string =
  let _ = C.copy x in
  .~(.< show_it 41 >.)
let never_called {C : Copy with type t = int} (x : C.t) : string =
  let _ = C.copy x in
  .~(.< show_it 42 >.)
let mixed {C : Copy with type t = int} (x : C.t) : string =
  String.append (.~(.< show_it 4 >.)) (show_it (C.copy x))
let run_at_check {C : Copy with type t = int} (x : C.t) : string =
  let _ = C.copy x in
  .~(let n = String.length (show_it 12345) in .< show_it n >.)
let _ =
  print_endline (spliced 1);
  print_endline (mixed 11);
  print_endline (run_at_check 6)
|};
  [%expect {|
    41
    411
    5
    |}]
;;
