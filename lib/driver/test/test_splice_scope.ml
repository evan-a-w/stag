open! Import
open Source_helpers

(* Spliced code's free variables are resolved where the code is spliced, as
   names written there are: the closest binding, then the module's scope. *)

let%expect_test "a free variable of code spliced at toplevel, in a file" =
  File_check.check
    ~run:true
    {|
let n = Int.to_string 3
let code = forget n in .<(n, x)>.
let implicit x = .~code
let main =
  match implicit true with
  | (a, b) -> print_endline a; print_endline (match b with true -> "true" | false -> "false")
|};
  [%expect
    {|
    module A : sig
      val n : string
      val code : <'a * 'b>{n : 'a; x : 'b; ..'c}
      val implicit : 'a -> string * 'a
      val main : unit
    end
    --- output ---
    3
    true
    |}]
;;

let%expect_test "a free variable of code spliced in a module is resolved in \
                 the module"
  =
  run
    ~bodies:[ "M.inner" ]
    {|
let n = 1
let code = forget n in .<(n, x)>.
module M = struct
  let n = "M"
  let inner x = .~code
end
let applied = M.inner true
|};
  [%expect
    {|
    val n : int
    val code : <'a * 'b>{n : 'a; x : 'b; ..'c}
    module M : sig
      val n : string
      val inner : 'a -> string * 'a
    end
    val applied : string * bool
    (M.inner/7
     (Toplevel_splice
      (code
       (Var (Bound (Toplevel code/5)) :
        "<string * 'a>{n : immut string; x : immut 'a}"))
      (expansion
       (Tuple
        ((Var (Bound (Toplevel M.n/6)) : string) (Var (Bound (Local x/17)) : 'a))
        : "string * 'a"))
      : "string * 'a"))
    -- evaluated at compile time
    (code (Code (Tuple ((Var (Free n) : 'a) (Var (Free x) : 'b)) : "'a * 'b")))
    -- evaluated
    (n 1)
    (code (Code (Tuple ((Var (Free n) : 'a) (Var (Free x) : 'b)) : "'a * 'b")))
    (M.n (String M))
    (M.inner <fun>)
    (applied (Tuple (String M) true))
    |}];
  File_check.check
    ~run:true
    {|
let n = 1
let code = forget n in .<(n, x)>.
module M = struct
  let n = "M"
  let inner x = .~code
end
let main = match M.inner true with (a, _) -> print_endline a
|};
  [%expect
    {|
    module A : sig
      val n : int
      val code : <'a * 'b>{n : 'a; x : 'b; ..'c}
      module M : sig
        val n : string
        val inner : 'a -> string * 'a
      end
      val main : unit
    end
    --- output ---
    M
    |}]
;;

let%expect_test "a free variable bound locally at the splice is the local" =
  File_check.check
    ~run:true
    {|
let n = 1
let code = forget n in .<n>.
let f (n : string) = .~code
let main = print_endline (f "local")
|};
  [%expect
    {|
    module A : sig
      val n : int
      val code : <'a>{n : 'a; ..'b}
      val f : string -> string
      val main : unit
    end
    --- output ---
    local
    |}]
;;

let%expect_test "a qualified name unbound in a quote is an error, not a free \
                 variable"
  =
  File_check.check {|
module M = struct end
let code = .<M.n>.
|};
  [%expect
    {|
    File "a.stag", line 3, characters 13-16:
    3 | let code = .<M.n>.
                     ^^^
    Error: Unbound value M.n
    |}];
  File_check.check {|
let code = .<N.n>.
|};
  [%expect
    {|
    File "a.stag", line 2, characters 13-14:
    2 | let code = .<N.n>.
                     ^
    Error: Unbound module N
    |}]
;;

let%expect_test "a free variable of code spliced in a quote is the module's \
                 toplevel it names there"
  =
  run
    ~bodies:[ "M.inner"; "used" ]
    {|
let n = "root"
let code = forget n in .< n >.
module M = struct
  let n = 5
  let inner = .< .~code >.
end
let used = .~M.inner
|};
  [%expect
    {|
    val n : string
    val code : <'a>{n : 'a; ..'b}
    module M : sig
      val n : int
      val inner : <int>{..'a}
    end
    val used : int
    (M.inner/7
     (Quote
      (Splice
       (code (Var (Bound (Toplevel code/5)) : "<int>{n : immut int; ..'_a}"))
       (subs (Implicit ((n (Local (Toplevel M.n/6)))))) : int)
      : <int>{..'b} (where "..'_a <= {..'b} except [n]")))
    (used/8
     (Toplevel_splice (code (Var (Bound (Toplevel M.inner/7)) : <int>{}))
      (expansion (Var (Bound (Toplevel M.n/6)) : int)) : int))
    -- evaluated at compile time
    (code (Code (Var (Free n) : 'a)))
    (M.inner
     (Code
      (In_viewpoint (viewpoint "") (sealed_ty int)
       (expr
        (In_viewpoint (viewpoint M) (expr (Var (Bound (Toplevel M.n/6)) : 'a)) :
         'a))
       : int)))
    -- evaluated
    (n (String root))
    (code (Code (Var (Free n) : 'a)))
    (M.n 5)
    (M.inner
     (Code
      (In_viewpoint (viewpoint "") (sealed_ty int)
       (expr
        (In_viewpoint (viewpoint M) (expr (Var (Bound (Toplevel M.n/6)) : 'a)) :
         'a))
       : int)))
    (used 5)
    |}];
  (* One the quote can't embed is referred to by symbol, as when written. *)
  run
    {|
let code = forget n in .< n.* >.
module M = struct
  let n = Ptr.make 1
  let inner = .< .~code >.
end
|};
  [%expect
    {|
    val code : <'a>{n : ptr['a]; ..'b}
    module M : sig
      val n : ptr[int]
      val inner : <int>{..'a}
    end
    -- evaluated at compile time
    -- evaluated
    (code (Code (Deref (Var (Free n) : ptr['a]) : 'a)))
    (M.n (Ptr 1))
    (M.inner
     (Code
      (In_viewpoint (viewpoint "") (sealed_ty int)
       (expr
        (Deref
         (In_viewpoint (viewpoint M)
          (expr (Var (Bound (Toplevel M.n/5)) : ptr['a])) : ptr['a])
         : 'a))
       : int)))
    |}]
;;

(* The code [GO.c] is quoted in the viewpoint of [G(O)], an application, which
   in the instance [F(A)] is [G(A)]: its expansions agree. *)
let%expect_test "code quoted in a functor instance, spliced in a functor's \
                 body, agrees with the body's"
  =
  File_check.check
    ~run:true
    {|
module type S = sig type t val n : int val make : int -> t val get : t -> int end
module A = struct type t = int let n = 3 let make x = x let get x = x end
module G (X : S) = struct
  let c : <X.t -> X.t>{} = .< fun x -> x >.
end
module F (O : S) = struct
  module GO = G (O)
  let w = .~GO.c
end
module I = F (A)
let main = print_int (A.get (I.w (A.make 4)))
|};
  [%expect
    {|
    module A : sig
      module type S = sig
        type t
        val n : int
        val make : int -> t
        val get : t -> int
      end
      module A : sig
        type t = int
        val n : int
        val make : 'a -> 'a
        val get : 'a -> 'a
      end
      module G (X : sig
        type t
        val n : int
        val make : int -> t
        val get : t -> int
      end) : sig
        val c : <X.t -> X.t>{}
      end
      module F (O : sig
        type t
        val n : int
        val make : int -> t
        val get : t -> int
      end) : sig
        module GO = G(O)
        val w : O.t -> O.t
      end
      module I = F(A)
      val main : unit
    end
    --- output ---
    4
    |}];
  let case g =
    File_check.check
      ({|
module type S = sig type t val n : int end
module A = struct type t = int let n = 3 end
module G (X : S) = struct
|}
       ^ g
       ^ {|
end
module F (O : S) = struct
  module GO = G (O)
  let w = .~GO.c
end
module I = F (A)
|}
      )
  in
  case {|let c = .< 1 >.|};
  [%expect
    {|
    module A : sig
      module type S = sig
        type t
        val n : int
      end
      module A : sig
        type t = int
        val n : int
      end
      module G (X : sig
        type t
        val n : int
      end) : sig
        val c : <int>{..'a}
      end
      module F (O : sig
        type t
        val n : int
      end) : sig
        module GO = G(O)
        val w : int
      end
      module I = F(A)
    end
    |}];
  (* Names of the instance's values and its parameter's are its own. *)
  case {|let k = 1 let c = .< k >.|};
  [%expect
    {|
    module A : sig
      module type S = sig
        type t
        val n : int
      end
      module A : sig
        type t = int
        val n : int
      end
      module G (X : sig
        type t
        val n : int
      end) : sig
        val k : int
        val c : <int>{..'a}
      end
      module F (O : sig
        type t
        val n : int
      end) : sig
        module GO = G(O)
        val w : int
      end
      module I = F(A)
    end
    |}];
  case {|let c = .< Int.add X.n 1 >.|};
  [%expect
    {|
    module A : sig
      module type S = sig
        type t
        val n : int
      end
      module A : sig
        type t = int
        val n : int
      end
      module G (X : sig
        type t
        val n : int
      end) : sig
        val c : <int>{..'a}
      end
      module F (O : sig
        type t
        val n : int
      end) : sig
        module GO = G(O)
        val w : int
      end
      module I = F(A)
    end
    |}]
;;

(* Gap (docs/plans.md, "Toplevels for spliced code of unknown context"): where
   the code's context isn't known at the splice, its free variables that aren't
   locals there flow on to the quote's context, so [via_wrap] finds the root's
   [n] where [via_direct] and [via_annotated] find [M.n]. *)
let%expect_test "a module's toplevel isn't yet captured by code of unknown \
                 context"
  =
  File_check.check
    ~run:true
    {|
let code = forget n in .< n >.
module M = struct
  let n = 5
  let wrap c = .< .~c >.
  let direct = .< .~code >.
  let annotated (c : <int>{n : int}) = .< .~c >.
end
let n = "root"
let via_wrap = .~(M.wrap code)
let via_direct = .~M.direct
let via_annotated = .~(M.annotated code)
|};
  [%expect
    {|
    module A : sig
      val code : <'a>{n : 'a; ..'b}
      module M : sig
        val n : int
        val wrap : <'a>{..'b} -> <'a>{..'c} where ..'b <= {..'c}
        val direct : <int>{..'a}
        val annotated : <int>{n : immut int} -> <int>{..'a}
      end
      val n : string
      val via_wrap : string
      val via_direct : int
      val via_annotated : int
    end
    --- output ---
    |}]
;;
