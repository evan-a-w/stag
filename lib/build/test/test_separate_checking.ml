open! Import
open Stag_build

(* Prints how [target] checks against the interfaces of the libraries it depends
   on: the implementations left out, then its signature or errors. With [whole],
   then also how it checks as the whole program, if differently. *)
let check ?(whole = true) files ~target =
  Helpers.with_dir (("stag-project", "") :: files) ~f:(fun root ->
    match Project.load ~root () with
    | Error diagnostics -> Helpers.print_diagnostics ~root diagnostics
    | Ok project ->
      let target = Option.value_exn (Project.find project target) in
      let outcome parsed =
        match
          Program.check ~parsed ~limits:Limits.unlimited project target
          |> Result.map_error ~f:List.return
          |> Result.bind ~f:(fun (_, checked) ->
            Pipeline.Checked.to_result checked)
        with
        | Error diagnostics -> Helpers.diagnostics_to_string ~root diagnostics
        | Ok driver -> Signature.to_string_hum (Driver.checked driver).signature
      in
      let parsed, hidden = Program.against_interfaces project target in
      print_s
        [%sexp
          (List.map (Set.to_list hidden) ~f:(fun path ->
             String.chop_prefix_exn path ~prefix:(root ^ "/"))
           : string list)];
      let against = outcome parsed in
      print_string against;
      if whole
      then (
        let whole = outcome (Program.parse_recovering project target) in
        if String.equal whole against
        then print_endline "(the same as the whole program)"
        else (
          print_endline "As the whole program:";
          print_string whole)))
;;

let math
  ?(ops =
    {|type t = int
let make (n : int) : t = n
let add (a : t) (b : t) = Int.add a b
let to_int (a : t) = a
let mut count = 0
exception Overflow of t
type shape = Circle of int | Square of int
|})
  ()
  =
  [ "math/stag", "(library (name math))"
  ; "math/ops.stag", ops
  ; ( "math/math.stagi"
    , {|module Ops : sig
  type t
  val make : int -> t
  val add : t -> t -> t
  val to_int : t -> int
  val mut count : int
  exception Overflow of t
  type shape = Circle of int | Square of int
end|}
    )
  ; "bin/stag", "(executable (name main) (libraries math))"
  ]
;;

let%expect_test "a dependent is checked against the library's interface" =
  check
    (math ()
     @ [ ( "bin/main.stag"
         , {|let total = Math.Ops.to_int (Math.Ops.add (Math.Ops.make 1) (Math.Ops.make 2))
let bump (u : unit) = Math.Ops.count <- Int.add Math.Ops.count 1
let area (s : Math.Ops.shape) = match s with | Math.Ops.Circle r -> r | Math.Ops.Square n -> n
let fail (x : Math.Ops.t) = raise (Math.Ops.Overflow x)|}
         )
       ])
    ~target:"main";
  [%expect
    {|
    (math/ops.stag)
    module Math : sig
      module Ops : sig
        type t
        val make : int -> t
        val add : t -> t -> t
        val to_int : t -> int
        val mut count : int
        exception Overflow of t
        type shape = Circle of int | Square of int
      end
    end
    module Main : sig
      val total : int
      val bump : unit -> unit
      val area : Math.Ops.shape -> int
      val fail : Math.Ops.t -> 'a
    end
    (the same as the whole program)
    |}]
;;

let%expect_test "the implementation is not seen: its errors don't matter" =
  let files =
    math
      ~ops:
        {|type t = int
let make (n : int) : t = "not an int"
let add (a : t) (b : t) = Int.add a b
let to_int (a : t) = a
let mut count = 0
exception Overflow of t
type shape = Circle of int | Square of int
let broken = (|}
      ()
    @ [ "bin/main.stag", {|let total = Math.Ops.to_int (Math.Ops.make 1)|} ]
  in
  check files ~target:"main";
  [%expect
    {|
    (math/ops.stag)
    module Math : sig
      module Ops : sig
        type t
        val make : int -> t
        val add : t -> t -> t
        val to_int : t -> int
        val mut count : int
        exception Overflow of t
        type shape = Circle of int | Square of int
      end
    end
    module Main : sig
      val total : int
    end
    As the whole program:
    File "math/ops.stag", line 2, characters 25-37:
    2 | let make (n : int) : t = "not an int"
                                 ^^^^^^^^^^^^
    Error: This expression has type string but an expression was expected of type int
    File "math/ops.stag", line 8, characters 14-14:
    8 | let broken = (
                      ^
    Error: Expected an expression, found end of file
    |}]
;;

let%expect_test "abstract types stay abstract, hidden members unbound" =
  check
    (math ()
     @ [ ( "bin/main.stag"
         , {|let forge (n : int) : Math.Ops.t = n
let peek = Math.Ops.secret|} )
       ])
    ~target:"main";
  [%expect
    {|
    (math/ops.stag)
    File "bin/main.stag", line 1, characters 35-36:
    1 | let forge (n : int) : Math.Ops.t = n
                                           ^
    Error: This expression has type int but an expression was expected of type Math.Ops.t
    File "bin/main.stag", line 2, characters 11-26:
    2 | let peek = Math.Ops.secret
                   ^^^^^^^^^^^^^^^
    Error: Unbound value Math.Ops.secret
    (the same as the whole program)
    |}]
;;

let%expect_test "compile-time uses of a stubbed module fail" =
  check
    (math ()
     @ [ "bin/main.stag", {|let n = .~(let _ = Math.Ops.make 1 in .<1>.)|} ])
    ~target:"main";
  [%expect
    {|
    (math/ops.stag)
    File "bin/main.stag", line 1, characters 19-32:
    1 | let n = .~(let _ = Math.Ops.make 1 in .<1>.)
                           ^^^^^^^^^^^^^
    Error: The value Math.Ops.make is used at compile time, but Math is checked by its interface only, without its code
    As the whole program:
    module Math : sig
      module Ops : sig
        type t
        val make : int -> t
        val add : t -> t -> t
        val to_int : t -> int
        val mut count : int
        exception Overflow of t
        type shape = Circle of int | Square of int
      end
    end
    module Main : sig
      val n : int
    end
    |}]
;;

let%expect_test "files of a library without an interface, by their own" =
  check
    [ "util/stag", "(library (name util))"
    ; "util/hidden.stag", {|type t = int
let zero : t = 0
let secret = 1|}
    ; "util/hidden.stagi", {|type t
val zero : t|}
    ; "util/open.stag", {|let one = 1
let z = Hidden.zero|}
    ; "bin/stag", "(executable (name main) (libraries util))"
    ; ( "bin/main.stag"
      , {|let a = Util.Open.one
let b = Util.Hidden.zero
let c = Util.Open.z|} )
    ]
    ~target:"main";
  [%expect
    {|
    (util/hidden.stag)
    module Util : sig
      module Hidden : sig
        type t
        val zero : t
      end
      module Open : sig
        val one : int
        val z : Hidden.t
      end
    end
    module Main : sig
      val a : int
      val b : Util.Hidden.t
      val c : Util.Hidden.t
    end
    (the same as the whole program)
    |}]
;;

let%expect_test "every kind of signature item" =
  check
    [ "lib/stag", "(library (name lib))"
    ; ( "lib/a.stag"
      , {|module type S = sig type t val v : t end
module X = struct type t = int let v = 1 end
module Y = struct type t = string let v = "y" end
module Z = X
module W = struct type t = int let v = 2 end
let id x = x|}
      )
    ; ( "lib/a.stagi"
      , {|module type S = sig type t val v : t end
module X : sig type t val v : t end
module Y : sig type t val v : t end with type t = string
module Z = X
module W : sig include sig type t = int end val v : t end
val id : 'a -> 'a|}
      )
    ; "bin/stag", "(executable (name main) (libraries lib))"
    ; ( "bin/main.stag"
      , {|let a = Lib.A.X.v
let b = Lib.A.Y.v
let c : Lib.A.X.t = Lib.A.Z.v
let d = Lib.A.id 1
let e = Lib.A.id "e"
let f : int = Lib.A.W.v|}
      )
    ]
    ~target:"main";
  [%expect
    {|
    (lib/a.stag)
    module Lib : sig
      module A : sig
        module type S = sig
          type t
          val v : t
        end
        module X : sig
          type t
          val v : t
        end
        module Y : sig
          type t = string
          val v : t
        end
        module Z = X
        module W : sig
          type t = int
          val v : t
        end
        val id : 'a -> 'a
      end
    end
    module Main : sig
      val a : Lib.A.X.t
      val b : Lib.A.Y.t
      val c : Lib.A.X.t
      val d : int
      val e : string
      val f : int
    end
    (the same as the whole program)
    |}]
;;

let%expect_test "an interface including another library's module type" =
  check
    [ "base/stag", "(library (name base))"
    ; "base/sigs.stag", {|module type S = sig val v : int end|}
    ; "lib/stag", "(library (name lib) (libraries base))"
    ; "lib/a.stag", {|let v = 1|}
    ; "lib/a.stagi", {|include Base.Sigs.S|}
    ; "bin/stag", "(executable (name main) (libraries lib))"
    ; "bin/main.stag", {|let a = Lib.A.v|}
    ]
    ~target:"main";
  [%expect
    {|
    (lib/a.stag)
    module Base : sig
      module Sigs : sig
        module type S = sig
          val v : int
        end
      end
    end
    module Lib : sig
      module A : sig
        val v : int
      end
    end
    module Main : sig
      val a : int
    end
    (the same as the whole program)
    |}]
;;

let%expect_test "a library's functors, checked against its interface" =
  check
    [ "lib/stag", "(library (name lib))"
    ; ( "lib/sets.stag"
      , {|module type ORD = sig
  type t
  val compare : t -> t -> int
end
module Make (O : sig type t end) = struct
  type elt = O.t
  type t = list[elt]
  let empty = Nil
  let add x s = Cons (Box.make (x, s))
end|}
      )
    ; ( "lib/sets.stagi"
      , {|module type ORD = sig
  type t
  val compare : t -> t -> int
end
module Make (X : ORD) : sig
  type elt = X.t
  type t
  val empty : t
  val add : elt -> t -> t
end|}
      )
    ; "bin/stag", "(executable (name main) (libraries lib))"
    ; ( "bin/main.stag"
      , {|module Int_ord = struct
  type t = int
  let compare (a : int) (b : int) = Int.sub a b
end
module S = Lib.Sets.Make (Int_ord)
let s : Lib.Sets.Make(Int_ord).t = S.add 1 S.empty|}
      )
    ]
    ~target:"main";
  check
    [ "lib/stag", "(library (name lib))"
    ; ( "lib/sets.stag"
      , {|module Make (O : sig type t end) = struct
  type t = list[O.t]
  let empty = Nil
end|}
      )
    ; ( "lib/sets.stagi"
      , {|module Make (X : sig type t val compare : t -> t -> int end) : sig
  type t
  val empty : t
end|}
      )
    ; "bin/stag", "(executable (name main) (libraries lib))"
    ; ( "bin/main.stag"
      , {|module No_compare = struct type t = int end
module S = Lib.Sets.Make (No_compare)
let forged : list[int] = S.empty|}
      )
    ]
    ~target:"main";
  [%expect
    {|
    (lib/sets.stag)
    module Lib : sig
      module Sets : sig
        module type ORD = sig
          type t
          val compare : t -> t -> int
        end
        module Make (X : sig
          type t
          val compare : t -> t -> int
        end) : sig
          type elt = X.t
          type t
          val empty : t
          val add : X.t -> t -> t
        end
      end
    end
    module Main : sig
      module Int_ord : sig
        type t = int
        val compare : int -> int -> int
      end
      module S = Lib.Sets.Make(Int_ord)
      val s : S.t
    end
    (the same as the whole program)
    (lib/sets.stag)
    File "bin/main.stag", line 2, characters 11-24:
    2 | module S = Lib.Sets.Make (No_compare)
                   ^^^^^^^^^^^^^
    Error: The argument for the parameter X of Lib.Sets.Make does not match its signature: The value compare of the signature is not defined by the module
    File "bin/main.stag", line 3, characters 25-32:
    3 | let forged : list[int] = S.empty
                                 ^^^^^^^
    Error: This expression has type Lib.Sets.Make(Main.No_compare).t but an expression was expected of type list[int]
    (the same as the whole program)
    |}]
;;

let%expect_test "an abstract type stores its parameters by value, unless its \
                 signature says otherwise"
  =
  let check ?(impl = "") ?(sig_ = "") main =
    check
      [ "cell/stag", "(library (name cell))"
      ; ( "cell/ops.stag"
        , {|type t['a] = int
type m['a] = int
type a['x] = { f : t['x] }
|}
          ^ impl )
      ; ( "cell/cell.stagi"
        , {|module Ops : sig
  type t['a]
  type m['a] = int
  type a['x] = { f : t['x] }
|}
          ^ sig_
          ^ "end" )
      ; "bin/stag", "(executable (name main) (libraries cell))"
      ; "bin/main.stag", main
      ]
      ~target:"main"
  in
  check {|type u = { c : Cell.Ops.t[u] }|};
  check {|type u = { c : Cell.Ops.a[u] }|};
  check {|type v = { c : Cell.Ops.m[v] }|};
  check {|let f (x : 'a) = (x : Cell.Ops.t['a])|};
  check {|let f (x : 'a) = (x : Cell.Ops.m['a])|};
  [%expect
    {|
    (cell/ops.stag)
    File "bin/main.stag", line 1, characters 5-6:
    1 | type u = { c : Cell.Ops.t[u] }
             ^
    Error: The type Main.u contains itself by value; break the cycle with ptr
    (the same as the whole program)
    (cell/ops.stag)
    File "bin/main.stag", line 1, characters 5-6:
    1 | type u = { c : Cell.Ops.a[u] }
             ^
    Error: The type Main.u contains itself by value; break the cycle with ptr
    (the same as the whole program)
    (cell/ops.stag)
    module Cell : sig
      module Ops : sig
        type t['a]
        type m['a] = int
        type a['a] = { f : t['a] }
      end
    end
    module Main : sig
      type v = { c : Cell.Ops.m[v] }
    end
    (the same as the whole program)
    (cell/ops.stag)
    File "bin/main.stag", line 1, characters 17-37:
    1 | let f (x : 'a) = (x : Cell.Ops.t['a])
                         ^^^^^^^^^^^^^^^^^^^^
    Error: The type variable 'a occurs inside its own definition
    (the same as the whole program)
    (cell/ops.stag)
    module Cell : sig
      module Ops : sig
        type t['a]
        type m['a] = int
        type a['a] = { f : t['a] }
      end
    end
    module Main : sig
      val f : Cell.Ops.m[int] -> Cell.Ops.m[int]
    end
    (the same as the whole program)
    |}];
  (* Inside the seal, [t] is [int]: as its signature describes it, [w] contains
     itself. *)
  check ~impl:"type w = { c : t[w] }" "";
  check ~impl:"type w = { c : t[w] }" ~sig_:"  type w = { c : t[w] }\n" "";
  check ~impl:"type w = { c : t[w] }" ~sig_:"  type w\n" "";
  [%expect
    {|
    (cell/ops.stag)
    module Cell : sig
      module Ops : sig
        type t['a]
        type m['a] = int
        type a['a] = { f : t['a] }
      end
    end
    module Main : sig end
    (the same as the whole program)
    (cell/ops.stag)
    File "cell/cell.stagi", line 5, characters 7-8:
    5 |   type w = { c : t[w] }
               ^
    Error: The type Cell.Ops.w contains itself by value; break the cycle with ptr
    (the same as the whole program)
    (cell/ops.stag)
    module Cell : sig
      module Ops : sig
        type t['a]
        type m['a] = int
        type a['a] = { f : t['a] }
        type w
      end
    end
    module Main : sig end
    (the same as the whole program)
    |}]
;;

let%expect_test "a library's values keep their modalities, in its functors too" =
  check
    ~whole:false
    [ "lib/stag", "(library (name lib))"
    ; ( "lib/m.stag"
      , {|let p = Ptr.make 1
module F (O : sig type t end) = struct let q = Ptr.make 2 end
let id x = x|}
      )
    ; ( "lib/m.stagi"
      , {|val p : ptr[int] @@ read_only
module F (O : sig type t end) : sig val q : ptr[int] @@ read_only end
val id : 'a -> 'a with 'a : pointer_free|}
      )
    ; "bin/stag", "(executable (name main) (libraries lib))"
    ; ( "bin/main.stag"
      , {|module A = struct type t = int end
module Inst = Lib.M.F (A)
let read = Int.add Lib.M.p.* Inst.q.*
let write_p _ = Lib.M.p.* <- 99
let write_q _ = Inst.q.* <- 88
let leak (x : ptr[int]) = Lib.M.id x|}
      )
    ]
    ~target:"main";
  [%expect
    {|
    (lib/m.stag)
    File "bin/main.stag", line 4, characters 16-25:
    4 | let write_p _ = Lib.M.p.* <- 99
                        ^^^^^^^^^
    Error: This is read_only, because the signature gives Lib.M.p mode read_only (at lib/m.stagi:1:20-29), then Lib.M.p is used (at bin/main.stag:4:16-23), then it is read from a pointer's cell, which may hold it (at bin/main.stag:4:16-25), then it is dereferenced (at bin/main.stag:4:16-25), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at bin/main.stag:4:16-25)
    File "bin/main.stag", line 5, characters 16-24:
    5 | let write_q _ = Inst.q.* <- 88
                        ^^^^^^^^
    Error: This is read_only, because the signature gives Lib.M.F(Main.A).q mode read_only (at lib/m.stagi:2:56-65), then Lib.M.F(Main.A).q is used (at bin/main.stag:5:16-22), then it is read from a pointer's cell, which may hold it (at bin/main.stag:5:16-24), then it is dereferenced (at bin/main.stag:5:16-24), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at bin/main.stag:5:16-24)
    File "bin/main.stag", line 6, characters 26-34:
    6 | let leak (x : ptr[int]) = Lib.M.id x
                                  ^^^^^^^^
    Error: This type has pointers, because its type turned out to be ptr[int], which has pointers (at bin/main.stag:6:35-36), but must be pointer-free, because it is annotated 'a : pointer_free (at lib/m.stagi:3:9-40)
    |}]
;;

let%expect_test "higher-order functor application across a .stagi interface" =
  check
    [ "mylib/stag", "(library (name mylib))"
    ; ( "mylib/foo.stag"
      , {|module type S = sig
  type t
  val x : t
end
module type HAS_F = sig
  module G (X : S) : sig
    val y : X.t
  end
end
module Impl = struct
  module G (X : S) = struct
    let y = X.x
  end
end
module Apply (H : HAS_F) (A : S) = struct
  module R = H.G (A)
  let res = R.y
end|}
      )
    ; ( "mylib/foo.stagi"
      , {|module type S = sig
  type t
  val x : t
end
module type HAS_F = sig
  module G (X : S) : sig
    val y : X.t
  end
end
module Impl : HAS_F
module Apply (H : HAS_F) (A : S) : sig
  val res : A.t
end|}
      )
    ; "bin/stag", "(executable (name main) (libraries mylib))"
    ; ( "bin/main.stag"
      , {|module Int_arg = struct
  type t = int
  let x = 42
end
module R = Mylib.Foo.Apply (Mylib.Foo.Impl) (Int_arg)
let ans : int = R.res|}
      )
    ]
    ~target:"main";
  [%expect
    {|
    (mylib/foo.stag)
    module Mylib : sig
      module Foo : sig
        module type S = sig
          type t
          val x : t
        end
        module type HAS_F = sig
          module G (X : sig
            type t
            val x : t
          end) : sig
            val y : X.t
          end
        end
        module Impl : sig
          module G (X : sig
            type t
            val x : t
          end) : sig
            val y : X.t
          end
        end
        module Apply (H : sig
          module G (X : sig
            type t
            val x : t
          end) : sig
            val y : X.t
          end
        end) (A : sig
          type t
          val x : t
        end) : sig
          val res : A.t
        end
      end
    end
    module Main : sig
      module Int_arg : sig
        type t = int
        val x : int
      end
      module R = Mylib.Foo.Apply(Mylib.Foo.Impl)(Int_arg)
      val ans : int
    end
    (the same as the whole program)
    |}]
;;

let%expect_test "compile-time uses of a stubbed value, directly or not" =
  let main source =
    check ~whole:false (math () @ [ "bin/main.stag", source ]) ~target:"main"
  in
  main
    {|let f (n : int) = Math.Ops.to_int (Math.Ops.make n)
let n = .~(let _ = f 1 in .<1>.)|};
  main {|let n = .~(let _ = Math.Ops.count in .<1>.)|};
  main {|let n = .~(let _ = .<Math.Ops.make 1>. in .<1>.)|};
  [%expect
    {|
    (math/ops.stag)
    File "bin/main.stag", line 2, characters 19-20:
    2 | let n = .~(let _ = f 1 in .<1>.)
                           ^
    Error: The toplevel Main.f is used at compile time, but it may use a value of Math when run, and Math is checked by its interface only, without its code
    (math/ops.stag)
    File "bin/main.stag", line 1, characters 19-33:
    1 | let n = .~(let _ = Math.Ops.count in .<1>.)
                           ^^^^^^^^^^^^^^
    Error: The mutable toplevel Math.Ops.count is used at compile time: mutable toplevels exist only at runtime
    (math/ops.stag)
    module Math : sig
      module Ops : sig
        type t
        val make : int -> t
        val add : t -> t -> t
        val to_int : t -> int
        val mut count : int
        exception Overflow of t
        type shape = Circle of int | Square of int
      end
    end
    module Main : sig
      val n : int
    end
    |}]
;;

let%expect_test "includes, [with module], qualified module types and functors \
                 in an interface"
  =
  check
    [ "base/stag", "(library (name base))"
    ; ( "base/sigs.stag"
      , {|module type S = sig type t val v : t end
module type HAS = sig module M : S end
module Int_s = struct type t = int let v = 3 end|}
      )
    ; "lib/stag", "(library (name lib) (libraries base))"
    ; ( "lib/a.stag"
      , {|module type T = sig type u val w : u end
type u = string
let w = "w"
let v = 1
module B = struct type t = int let v = 2 end
module H = struct module M = Base.Sigs.Int_s end
module F (X : Base.Sigs.S) = struct type t = X.t let get = X.v end
module G (X : Base.Sigs.S) (Y : Base.Sigs.S) = struct let pair = (X.v, Y.v) end|}
      )
    ; ( "lib/a.stagi"
      , {|module type T = sig type u val w : u end
include T with type u = string
include sig val v : int end
module B : Base.Sigs.S with type t = int
module H : Base.Sigs.HAS with module M = Base.Sigs.Int_s
module F (X : Base.Sigs.S) : sig type t = X.t val get : t end
module G (X : Base.Sigs.S) (Y : Base.Sigs.S) : sig val pair : X.t * Y.t end|}
      )
    ; "bin/stag", "(executable (name main) (libraries lib base))"
    ; ( "bin/main.stag"
      , {|let a : string = Lib.A.w
let b : int = Lib.A.v
let c : int = Lib.A.B.v
let d : int = Lib.A.H.M.v
module I = Lib.A.F (Base.Sigs.Int_s)
let e : int = I.get
module J = Lib.A.G (Base.Sigs.Int_s) (Lib.A.B)
let f : int * int = J.pair|}
      )
    ]
    ~target:"main";
  [%expect
    {|
    (lib/a.stag)
    module Base : sig
      module Sigs : sig
        module type S = sig
          type t
          val v : t
        end
        module type HAS = sig
          module M : sig
            type t
            val v : t
          end
        end
        module Int_s : sig
          type t = int
          val v : int
        end
      end
    end
    module Lib : sig
      module A : sig
        module type T = sig
          type u
          val w : u
        end
        type u = string
        val w : u
        val v : int
        module B : sig
          type t = int
          val v : t
        end
        module H : sig
          module M : sig
            type t = Base.Sigs.Int_s.t
            val v : t
          end
        end
        module F (X : sig
          type t
          val v : t
        end) : sig
          type t = X.t
          val get : X.t
        end
        module G (X : sig
          type t
          val v : t
        end) (Y : sig
          type t
          val v : t
        end) : sig
          val pair : X.t * Y.t
        end
      end
    end
    module Main : sig
      val a : string
      val b : int
      val c : int
      val d : int
      module I = Lib.A.F(Base.Sigs.Int_s)
      val e : int
      module J = Lib.A.G(Base.Sigs.Int_s)(Lib.A.B)
      val f : int * int
    end
    (the same as the whole program)
    |}]
;;

let%expect_test "a library interface's own functors" =
  check
    [ "lib/stag", "(library (name lib))"
    ; ( "lib/m.stag"
      , {|module type S = sig type t val x : t end
module Make (X : S) = struct type t = X.t let y = X.x end|}
      )
    ; ( "lib/lib.stagi"
      , {|module M : sig
  module type S = sig type t val x : t end
  module Make (X : S) : sig type t = X.t val y : t end
end|}
      )
    ; "bin/stag", "(executable (name main) (libraries lib))"
    ; ( "bin/main.stag"
      , {|module R = Lib.M.Make (struct type t = int let x = 4 end)
let y : int = R.y
let n = .~(let _ = R.y in .<1>.)|}
      )
    ]
    ~target:"main";
  [%expect
    {|
    (lib/m.stag)
    File "bin/main.stag", line 3, characters 19-22:
    3 | let n = .~(let _ = R.y in .<1>.)
                           ^^^
    Error: The value Lib.M.Make(Main.R#1).y is used at compile time, but Lib is checked by its interface only, without its code
    As the whole program:
    module Lib : sig
      module M : sig
        module type S = sig
          type t
          val x : t
        end
        module Make (X : sig
          type t
          val x : t
        end) : sig
          type t = X.t
          val y : X.t
        end
      end
    end
    module Main : sig
      module R : sig
        type t = int
        val y : int
      end
      val y : int
      val n : int
    end
    |}]
;;

let%expect_test "a .stagi with include .~e calling prelude checks dependents \
                 without the library's implementation"
  =
  check
    [ "lib/stag", "(library (name lib))"
    ; "lib/m.stag", {|let k = 7
let add1 x = Int.add x 1|}
    ; ( "lib/m.stagi"
      , {|include .~(Stag.Sig.const_vals (Stag.Sig_item.Val {`name = "k"; `mut_ = false; `ty = Stag.Type_expr.con "int" []}))
val add1 : int -> int @@ const
|}
      )
    ; "bin/stag", "(executable (name main) (libraries lib))"
    ; "bin/main.stag", {|let res = Lib.M.add1 Lib.M.k|}
    ]
    ~target:"main";
  [%expect
    {|
    (lib/m.stag)
    module Lib : sig
      module M : sig
        val k : int
        val add1 : int -> int
      end
    end
    module Main : sig
      val res : int
    end
    (the same as the whole program)
    |}]
;;

let%expect_test "a .stagi with include .~e calling a stubbed library function \
                 triggers fallback"
  =
  check
    [ "gen/stag", "(library (name gen))"
    ; ( "gen/gen.stagi"
      , {|module Ops : sig
  val mk : unit -> list[Stag.Sig_item.t] @@ const
end|}
      )
    ; ( "gen/ops.stag"
      , {|let mk (_ : unit) : list[Stag.Sig_item.t] =
  [Stag.Sig_item.Val {`name = "x"; `mut_ = false; `ty = Stag.Type_expr.con "int" []}]|}
      )
    ; "lib/stag", "(library (name lib) (libraries gen))"
    ; "lib/m.stagi", {|include .~(Gen.Ops.mk ())|}
    ; "lib/m.stag", {|let x = 1|}
    ; "bin/stag", "(executable (name main) (libraries lib))"
    ; "bin/main.stag", {|let y = Lib.M.x|}
    ]
    ~target:"main";
  [%expect
    {|
    (gen/ops.stag lib/m.stag)
    File "lib/m.stagi", line 1, characters 11-21:
    1 | include .~(Gen.Ops.mk ())
                   ^^^^^^^^^^
    Error: The value Gen.Ops.mk is used at compile time, but Gen is checked by its interface only, without its code
    As the whole program:
    module Gen : sig
      module Ops : sig
        val mk : unit -> list[Stag.Module_type.Item.t]
      end
    end
    module Lib : sig
      module M : sig
        val x : int
      end
    end
    module Main : sig
      val y : int
    end
    |}]
;;

let%expect_test "a .stagi with default %apply.Stag.Sig.const_vals checks \
                 dependents without the library's implementation"
  =
  check
    [ "lib/stag", "(library (name lib))"
    ; "lib/m.stag", {|let k = 7
let add1 x = Int.add x 1|}
    ; ( "lib/m.stagi"
      , {|default %apply.Stag.Sig.const_vals
val k : int
val add1 : int -> int
|}
      )
    ; "bin/stag", "(executable (name main) (libraries lib))"
    ; "bin/main.stag", {|let res = Lib.M.add1 Lib.M.k|}
    ]
    ~target:"main";
  [%expect
    {|
    (lib/m.stag)
    module Lib : sig
      module M : sig
        val k : int
        val add1 : int -> int
      end
    end
    module Main : sig
      val res : int
    end
    (the same as the whole program)
    |}]
;;
