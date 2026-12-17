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
