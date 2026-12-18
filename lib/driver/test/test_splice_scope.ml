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
let implicit_splice x = .~code
let main =
  match implicit_splice true with
  | (a, b) -> print_endline a; print_endline (match b with true -> "true" | false -> "false")
|};
  [%expect
    {|
    module A : sig
      val n : string
      val code : <'a * 'b>{n : 'a; x : 'b; ..'c}
      val implicit_splice : 'a -> string * 'a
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

(* [M.direct] and [M.annotated] know their code's context at the splice, so find
   [M.n]. [M.wrap]'s splice is of code of the context of its parameter, which
   its type generalizes: it passes [n] through, as its type says, to where its
   result is spliced, which finds the root's [n]. *)
let%expect_test "a splice of code of a generalized context passes its names \
                 through"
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
let main = print_endline via_wrap; print_int via_direct; print_int via_annotated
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
      val main : unit
    end
    --- output ---
    root
    55
    |}]
;;

(* Each call of [M.wrap] is checked against its type, whatever another call of
   it, in [M], passed: [n] is the caller's. *)
let%expect_test "calls of a polymorphic function don't share what their \
                 splices resolve"
  =
  let sealed ~inside =
    sprintf
      {|
module M : sig val wrap : <int>{..'r} -> <int>{..'r} end = struct
  let n = 5
  let wrap c = .< .~c >.
  %s
end
let code = forget n in .< Int.add n 1 >.
let r = let n = 42 in .~(M.wrap code)
let main = print_int r
|}
      (if inside
       then "let inside = .~(wrap (forget n in .< Int.mul n 2 >.))"
       else "")
  in
  File_check.check ~run:true (sealed ~inside:true);
  [%expect
    {|
    module A : sig
      module M : sig
        val wrap : <int>{..'a} -> <int>{..'a}
      end
      val code : <int>{n : int; ..'a}
      val r : int
      val main : unit
    end
    --- output ---
    43
    |}];
  File_check.check ~run:true (sealed ~inside:false);
  [%expect
    {|
    module A : sig
      module M : sig
        val wrap : <int>{..'a} -> <int>{..'a}
      end
      val code : <int>{n : int; ..'a}
      val r : int
      val main : unit
    end
    --- output ---
    43
    |}]
;;

(* Checking [M] against its signature tries [wrap]'s type: only the real error,
   of [bad], is reported, and [wrap]'s callers are unaffected. *)
let%expect_test "checking a signature resolves nothing" =
  File_check.check
    ~run:true
    {|
module M : sig
  val wrap : <int>{..'a} -> <int>{..'b} where ..'a <= {..'b}
  val bad : <int>{..'a} -> <int>{}
end = struct
  let n = 5
  let wrap c = .< .~c >.
  let bad c = .< .~c >.
end
let code = forget n in .< Int.add n 1 >.
let r = let n = 42 in .~(M.wrap code)
let main = print_int r
|};
  [%expect
    {|
    File "a.stag", line 4, characters 2-34:
    4 |   val bad : <int>{..'a} -> <int>{}
          ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: The value bad has type <'a>{..'b} -> <'a>{..'c} where ..'b <= {..'c}, which is not as general as the type <int>{..'a} -> <int>{} of the signature
    File "a.stag", line 8, characters 2-23:
    8 |   let bad c = .< .~c >.
          ^^^^^^^^^^^^^^^^^^^^^
    Note: The module defines it here
    |}];
  File_check.check
    ~run:true
    {|
module M : sig
  val wrap : <int>{..'a} -> <int>{..'b} where ..'a <= {..'b}
end = struct
  let n = 5
  let wrap c = .< .~c >.
end
let code = forget n in .< Int.add n 1 >.
let r = let n = 42 in .~(M.wrap code)
let main = print_int r
|};
  [%expect
    {|
    module A : sig
      module M : sig
        val wrap : <int>{..'a} -> <int>{..'b} where ..'a <= {..'b}
      end
      val code : <int>{n : int; ..'a}
      val r : int
      val main : unit
    end
    --- output ---
    43
    |}]
;;

let%expect_test "a name forgotten at the splice stays free there" =
  File_check.check
    ~run:true
    {|
let n = 7
let wrap c = .< forget n in .~c >.
let known (c : <int>{n : int}) = .< forget n in .~c >.
let code = forget n in .< Int.add n 1 >.
let r = let n = 42 in .~(wrap code)
let s = let n = 50 in .~(known code)
let main = print_int r; print_endline ""; print_int s
|};
  [%expect
    {|
    module A : sig
      val n : int
      val wrap : <'a>{..'b} -> <'a>{..'c} where ..'b <= {..'c}
      val known : <int>{n : int} -> <int>{n : mut?'a int; ..'b} where 'c <= 'a
      val code : <int>{n : int; ..'a}
      val r : int
      val s : int
      val main : unit
    end
    --- output ---
    43
    51
    |}];
  (* Free in [known]'s result, [n] is the root's where that is spliced. *)
  File_check.check
    ~run:true
    {|
let n = 7
let known (c : <int>{n : int}) = .< forget n in .~c >.
let code = forget n in .< Int.add n 1 >.
let s = .~(known code)
let main = print_int s
|};
  [%expect
    {|
    module A : sig
      val n : int
      val known : <int>{n : int} -> <int>{n : mut?'a int; ..'b} where 'c <= 'a
      val code : <int>{n : int; ..'a}
      val s : int
      val main : unit
    end
    --- output ---
    8
    |}]
;;

let%expect_test "a local of an earlier stage provides code spliced in a quote" =
  File_check.check
    ~run:true
    {|
let code = forget n in .< Int.add n 1 >.
let known (n @ portable) = .< .~code >.
let n = 3
let a = .~(known 100)
let main = print_int a
|};
  [%expect
    {|
    module A : sig
      val code : <int>{n : int; ..'a}
      val known : int @ portable -> <int>{..'a}
      val n : int
      val a : int
      val main : unit
    end
    --- output ---
    101
    |}];
  (* As when written there, it must be embeddable: forgetting it leaves the name
     free. *)
  File_check.check
    ~run:true
    {|
let read_x = forget x in .< x.* >.
let unembeddable = .< let x = Ptr.make 1 in let c = .< .~read_x >. in 0 >.
|};
  [%expect
    {|
    File "a.stag", line 3, characters 55-63:
    3 | let unembeddable = .< let x = Ptr.make 1 in let c = .< .~read_x >. in 0 >.
                                                               ^^^^^^^^
    Error: The quote can't embed the spliced code's free variable x, as it isn't portable. Write [forget x in .~...] around the splice to keep x a free variable there
    |}];
  File_check.check
    ~run:true
    {|
let read_x = forget x in .< x.* >.
let forgotten = .<
  let x = Ptr.make 1 in
  let c = .< forget x in .~read_x >. in
  Stag.Code.run .< let x = Ptr.make 99 in .~c >.
>.
let main = print_int (Stag.Code.run forgotten)
|};
  [%expect
    {|
    module A : sig
      val read_x : <'a>{x : ptr['a]; ..'b}
      val forgotten : <int>{..'a}
      val main : unit
    end
    --- output ---
    99
    |}]
;;

(* [before]'s splice knows [n] when its definition ([r]'s) is inferred, so binds
   it; [after]'s learns of [n] only after, from outside [r]'s definition, which
   is an error rather than a binding that would depend on where the annotation
   is. *)
let%expect_test "what a splice resolves is decided by its definition alone" =
  File_check.check
    ~run:true
    {|
let code = forget n in .< Int.add n 1 >.
let before (c : <int>{n : int}) =
  let n @ portable = 10 in
  let r = .< .~c >. in
  r
let n = 1000
let a = .~(before code)
let main = print_int a; print_endline ""
|};
  File_check.check
    ~run:true
    {|
let code = forget n in .< Int.add n 1 >.
let after c =
  let n @ portable = 20 in
  let r = .< .~c >. in
  let _ = (c : <int>{n : int}) in
  r
let n = 1000
let b = .~(after code)
let main = print_int b
|};
  [%expect
    {|
    module A : sig
      val code : <int>{n : int; ..'a}
      val before : <int>{n : immut int} -> <int>{..'a}
      val n : int
      val a : int
      val main : unit
    end
    --- output ---
    11
    File "a.stag", line 5, characters 13-16:
    5 |   let r = .< .~c >. in
                     ^^^
    Error: The free variable n of the code spliced here reaches it only once the splice was settled, though n is bound here: whether it is bound here would depend on what was known when. Annotate the spliced code's context so that it names n before the splice (eg. where the code is bound), or write [forget n in .~...] around the splice to keep n free here
    |}]
;;

(* The error is at the splice whose names are unbound, not in [wrap]. *)
let%expect_test "an unbound name of passed-through code is reported where it \
                 is spliced"
  =
  File_check.check
    {|
let wrap c = .< .~c >.
let code = forget m in .< Int.add m 1 >.
let ok = let m = 1 in .~(wrap code)
let bad = .~(wrap code)
let also_bad = let n = 1 in .~(wrap code)
|};
  [%expect
    {|
    File "a.stag", line 5, characters 10-23:
    5 | let bad = .~(wrap code)
                  ^^^^^^^^^^^^^
    Error: Unbound value m
    File "a.stag", line 6, characters 28-41:
    6 | let also_bad = let n = 1 in .~(wrap code)
                                    ^^^^^^^^^^^^^
    Error: Unbound value m
    |}]
;;

(* [g]'s splice is settled once [g]'s definition is inferred, [c]'s context
   unknown: [n] reaches it only later, from [code], and [g]'s local would bind
   it, so it is an error, as is the same through [same]. *)
let%expect_test "an entry reaching a settled splice from outside its \
                 definition is an error if bound there"
  =
  File_check.check
    ~run:true
    {|
let code = forget n in .< Int.add n 1 >.
let x = (fun c -> let g (n @ portable) = .< .~c >. in g 5) code
let n = 1000
let main = print_int .~x
|};
  [%expect
    {|
    File "a.stag", line 3, characters 44-47:
    3 | let x = (fun c -> let g (n @ portable) = .< .~c >. in g 5) code
                                                    ^^^
    Error: The free variable n of the code spliced here reaches it only once the splice was settled, though n is bound here: whether it is bound here would depend on what was known when. Annotate the spliced code's context so that it names n before the splice (eg. where the code is bound), or write [forget n in .~...] around the splice to keep n free here
    |}];
  File_check.check
    ~run:true
    {|
let code = forget n in .< n 1 >.
let same (a : 'a) (b : 'a) = a
let x =
  (fun c d ->
    let g (u : unit) =
      let n @ portable = fun z -> Int.add z 6 in
      let q = .< .~c >. in
      same q d
    in
    g ())
    code
    .< 7 >.
let main = print_int .~x
|};
  [%expect
    {|
    File "a.stag", line 8, characters 17-20:
    8 |       let q = .< .~c >. in
                         ^^^
    Error: The free variable n of the code spliced here reaches it only once the splice was settled, though n is bound here: whether it is bound here would depend on what was known when. Annotate the spliced code's context so that it names n before the splice (eg. where the code is bound), or write [forget n in .~...] around the splice to keep n free here
    File "a.stag", line 14, characters 21-24:
    14 | let main = print_int .~x
                              ^^^
    Error: Unbound value n
    |}]
;;

(* Where [c]'s type names [n] before [g]'s splice, [g]'s local binds it,
   wherever [n = 1000] is; annotating after the splice is an error, as is not
   annotating at all (above). *)
let%expect_test "an annotation binds at a splice only if before it" =
  File_check.check
    ~run:true
    {|
let code = forget n in .< Int.add n 1 >.
let x = (fun (c : <int>{n : int}) -> let g (n @ portable) = .< .~c >. in g 5) code
let n = 1000
let main = print_int .~x; print_endline ""
|};
  File_check.check
    ~run:true
    {|
let code = forget n in .< Int.add n 1 >.
let x =
  (fun c ->
    let g (n @ portable) = .< .~c >. in
    let r = g 5 in
    let _ = (c : <int>{n : int}) in
    r)
    code
let n = 1000
let main = print_int .~x
|};
  [%expect
    {|
    module A : sig
      val code : <int>{n : int; ..'a}
      val x : <int>{}
      val n : int
      val main : unit
    end
    --- output ---
    6
    File "a.stag", line 5, characters 30-33:
    5 |     let g (n @ portable) = .< .~c >. in
                                      ^^^
    Error: The free variable n of the code spliced here reaches it only once the splice was settled, though n is bound here: whether it is bound here would depend on what was known when. Annotate the spliced code's context so that it names n before the splice (eg. where the code is bound), or write [forget n in .~...] around the splice to keep n free here
    |}]
;;

(* What a sealed rest receives later passes through when nothing at the splice
   would bind it, and a [forget] around the splice keeps a bound name free. *)
let%expect_test "an entry no binding at a settled splice names passes through" =
  File_check.check
    ~run:true
    {|
let code = forget m in .< Int.add m 1 >.
let x = (fun c -> let g (n @ portable) = .< .~c >. in g 5) code
let y = let m = 3 in .~x
let code_n = forget n in .< Int.add n 1 >.
let z = (fun c -> let g (n @ portable) = .< forget n in .~c >. in g 5) code_n
let w = let n = 40 in .~z
let main = print_int y; print_endline ""; print_int w
|};
  [%expect
    {|
    module A : sig
      val code : <int>{m : int; ..'a}
      val x : <int>{m : immut int}
      val y : int
      val code_n : <int>{n : int; ..'a}
      val z : <int>{n : immut int}
      val w : int
      val main : unit
    end
    --- output ---
    4
    41
    |}]
;;

(* [g]'s use of [f] would give [f]'s splice [n] only once the component is
   inferred, after [f]'s definition: an error, rather than binding [n] for every
   caller of [f]. Without [g], [f] is polymorphic, and [n] passes through to the
   splice of [f code]. *)
let%expect_test "a recursive sibling's use doesn't decide a splice's binding" =
  File_check.check
    ~run:true
    {|
let n = 5
let f c = match g with _ -> .< .~c >.
let g u = match u with _ -> f (forget n in .< Int.add n 1 >.)
let code = forget n in .< Int.mul n 2 >.
let a = let n = 100 in .~(f code)
let main = print_int a
|};
  File_check.check
    ~run:true
    {|
let n = 5
let f c = .< .~c >.
let code = forget n in .< Int.mul n 2 >.
let a = let n = 100 in .~(f code)
let main = print_int a
|};
  (* The same [f], generated by [gen]: its splice settled in [gen], which is
     generalized, so its callers' entries pass through. Checked again as [f],
     [n], which the first check didn't record, passes through too, whether [g]'s
     use brings it to the splice before it is checked ([f] first, [g] checked
     from [f]'s generated code) or after ([g] first, [f] checked from [g]'s
     use). *)
  File_check.check
    ~run:true
    {|
let n = 5
let gen (u : unit) = forget g in .< fun c -> match g with _ -> .< .~c >. >.
let f = .~(gen ())
let g u = match u with _ -> f (forget n in .< Int.add n 1 >.)
let code = forget n in .< Int.mul n 2 >.
let a = let n = 100 in .~(f code)
let main = print_int a
|};
  File_check.check
    ~run:true
    {|
let n = 5
let gen (u : unit) = forget g in .< fun c -> match g with _ -> .< .~c >. >.
let g u = match u with _ -> f (forget n in .< Int.add n 1 >.)
let f = .~(gen ())
let code = forget n in .< Int.mul n 2 >.
let a = let n = 100 in .~(f code)
let main = print_int a
|};
  [%expect
    {|
    File "a.stag", line 3, characters 31-34:
    3 | let f c = match g with _ -> .< .~c >.
                                       ^^^
    Error: The free variable n of the code spliced here reaches it only once the splice was settled, though n is bound here: whether it is bound here would depend on what was known when. Annotate the spliced code's context so that it names n before the splice (eg. where the code is bound), or write [forget n in .~...] around the splice to keep n free here
    module A : sig
      val n : int
      val f : <'a>{..'b} -> <'a>{..'c} where ..'b <= {..'c}
      val code : <int>{n : int; ..'a}
      val a : int
      val main : unit
    end
    --- output ---
    200module A : sig
      val n : int
      val gen : unit -> <<'a>{..'b} -> <'a>{..'c}>{g : 'd; ..'e} where ..'b <= {..'c}
      val f : <int>{n : immut int; ..'_a} -> <int>{n : immut int} where ..'_a <= {n : immut int} except [n], ..'_a <= {n : immut int} except [n]
      val g : '_a -> <int>{n : immut int}
      val code : <int>{n : int; ..'a}
      val a : int
      val main : unit
    end
    --- output ---
    200module A : sig
      val n : int
      val gen : unit -> <<'a>{..'b} -> <'a>{..'c}>{g : 'd; ..'e} where ..'b <= {..'c}
      val g : '_a -> <int>{n : immut int}
      val f : <int>{n : immut int; ..'_a} -> <int>{n : immut int} where ..'_a <= {n : immut int} except [n]
      val code : <int>{n : int; ..'a}
      val a : int
      val main : unit
    end
    --- output ---
    200
    |}]
;;

(* [zz] reaches [h]'s splice from [code] once [h] is settled: an error if [M]'s
   toplevel [zz] would bind it there, defined by a [let] or by an include before
   [h], and as [zz] written there would be if an include after [h] generates it,
   as whether [zz] is bound is judged once every include is expanded. *)
let%expect_test "a late entry is judged with the includes expanded" =
  let check m =
    File_check.check
      ~run:true
      [%string
        {|
let decls = .< struct let zz = 1 end >.
module M = struct
%{m}
end
let code = forget zz in .< Int.add zz 1 >.
let r = Stag.Code.run (.< let zz = 41 in .~(M.h code) >.)
let main = print_int r
|}]
  in
  let h =
    {|  let h c = let q = .< .~c >. in let k = (c : <int>{zz : int}) in q|}
  in
  check (h ^ "\n  include .~decls");
  check ("  include .~decls\n" ^ h);
  check (h ^ "\n  let zz = 1");
  [%expect
    {|
    File "a.stag", line 4, characters 23-26:
    4 |   let h c = let q = .< .~c >. in let k = (c : <int>{zz : int}) in q
                               ^^^
    Error: Unbound value zz
    File "a.stag", line 5, characters 2-17:
    5 |   include .~decls
          ^^^^^^^^^^^^^^^
    Note: This include generates it, but it is visible only after the include
    File "a.stag", line 5, characters 23-26:
    5 |   let h c = let q = .< .~c >. in let k = (c : <int>{zz : int}) in q
                               ^^^
    Error: The free variable zz of the code spliced here reaches it only once the splice was settled, though zz is bound here: whether it is bound here would depend on what was known when. Annotate the spliced code's context so that it names zz before the splice (eg. where the code is bound), or write [forget zz in .~...] around the splice to keep zz free here
    File "a.stag", line 4, characters 23-26:
    4 |   let h c = let q = .< .~c >. in let k = (c : <int>{zz : int}) in q
                               ^^^
    Error: The free variable zz of the code spliced here reaches it only once the splice was settled, though zz is bound here: whether it is bound here would depend on what was known when. Annotate the spliced code's context so that it names zz before the splice (eg. where the code is bound), or write [forget zz in .~...] around the splice to keep zz free here
    |}];
  (* Known at the splice, [zz] is as written there: [M]'s toplevel, or an error
     where an include after the splice generates it. *)
  let known = {|  let h (c : <int>{zz : int}) = .< .~c >.|} in
  check (known ^ "\n  include .~decls");
  check (known ^ "\n  let zz = 1");
  [%expect
    {|
    File "a.stag", line 4, characters 35-38:
    4 |   let h (c : <int>{zz : int}) = .< .~c >.
                                           ^^^
    Error: Unbound value zz
    File "a.stag", line 5, characters 2-17:
    5 |   include .~decls
          ^^^^^^^^^^^^^^^
    Note: This include generates it, but it is visible only after the include
    module A : sig
      val decls : list[Stag.Toplevel.t]
      module M : sig
        val h : <int>{zz : immut int} -> <int>{..'a}
        val zz : int
      end
      val code : <int>{zz : int; ..'a}
      val r : int
      val main : unit
    end
    --- output ---
    2
    |}];
  (* Without [M]'s [zz], [zz] passes through, to the quote's [zz]. *)
  File_check.check
    ~run:true
    {|
let decls = .< struct let yy = 1 end >.
module M = struct
  let h c = let q = .< .~c >. in let k = (c : <int>{zz : int}) in q
  include .~decls
end
let code = forget zz in .< Int.add zz 1 >.
let r = Stag.Code.run (.< let zz = 41 in .~(M.h code) >.)
let main = print_int r
|};
  [%expect
    {|
    module A : sig
      val decls : list[Stag.Toplevel.t]
      module M : sig
        val h : <int>{zz : int} -> <int>{zz : mut?'a int; ..'b} where 'c <= 'a
        val yy : int
      end
      val code : <int>{zz : int; ..'a}
      val r : int
      val main : unit
    end
    --- output ---
    42
    |}]
;;

(* Each splices [code], of free [n], in nested quotes and splices, at the
   toplevel [n]. *)
let%expect_test "nested splices of code with a free variable" =
  File_check.check
    ~run:true
    {|
let n = 5
let code = forget n in .< Int.add n 1 >.
let b1 = .~code
let b2 = .~(.~ .< code >.)
let g3 c = .< .~c >.
let b3 = .~(.~(g3 .< code >.))
let g c = .< .< .~(.~c) >. >.
let b4 = .~(.~(g .< code >.))
let main = print_int b1; print_int b2; print_int b3; print_int b4
|};
  [%expect
    {|
    module A : sig
      val n : int
      val code : <int>{n : int; ..'a}
      val b1 : int
      val b2 : int
      val g3 : <'a>{..'b} -> <'a>{..'c} where ..'b <= {..'c}
      val b3 : int
      val g : <<'a>{..'b}>{..'c} -> <<'a>{..'d}>{..'e} where ..'b <= {..'d}, ..'c <= {..'e}
      val b4 : int
      val main : unit
    end
    --- output ---
    6666
    |}]
;;

let%expect_test "an unembeddable local binding spliced code's free variable \
                 suggests forget around the splice"
  =
  File_check.check
    {|
let code = forget n in .< Int.add (n ()) 1 >.
let f (h : unit -> int) = let n u = h () in .< .~code >.
let fixed (h : unit -> int) = let n u = h () in .< forget n in .~code >.
|};
  [%expect
    {|
    File "a.stag", line 3, characters 47-53:
    3 | let f (h : unit -> int) = let n u = h () in .< .~code >.
                                                       ^^^^^^
    Error: The quote can't embed the spliced code's free variable n, as it may not be portable. Bind it as (n @ portable) to embed it, or write [forget n in .~...] around the splice to keep n a free variable there
    |}]
;;

(* Code checked again when it runs keeps the splices of its first check: [zz]
   reached [mk]'s splice in [h] only once it was settled ([ann] names it only
   after), so [h]'s local [zz] can't bind it in the run either, whether the run
   is checked at compile time (in a splice) or at run time. *)
let%expect_test "a late entry is an error in code checked when it runs" =
  let check ~q_first main =
    let h =
      if q_first
      then "let q = .< .~c >. in let k = .~ann c in q"
      else "let k = .~ann c in let q = .< .~c >. in q"
    in
    File_check.check
      ~run:true
      [%string
        {|
let mk ann = .< let zz @ portable = 1 in let h c = %{h} in h >.
let ann = .< fun (c : <int>{zz : int}) -> c >.
let code = forget zz in .< Int.add zz 10 >.
%{main}
|}]
  in
  let at_compile_time =
    {|let zz = 1000
let r u = match u with _ -> .~(Stag.Code.run (mk ann) code)
let main = print_int (r ())|}
  in
  let at_run_time =
    {|let main =
  print_int (Stag.Code.run .< let zz = 1000 in .~(Stag.Code.run (mk ann) code) >.)|}
  in
  check ~q_first:true at_compile_time;
  check ~q_first:false at_compile_time;
  check ~q_first:true at_run_time;
  [%expect
    {|
    File "a.stag", line 2, characters 62-65:
    2 | let mk ann = .< let zz @ portable = 1 in let h c = let q = .< .~c >. in let k = .~ann c in q in h >.
                                                                      ^^^
    Error: The free variable zz of the code spliced here reaches it only once the splice was settled, though zz is bound here: whether it is bound here would depend on what was known when. Annotate the spliced code's context so that it names zz before the splice (eg. where the code is bound), or write [forget zz in .~...] around the splice to keep zz free here
    File "a.stag", line 2, characters 81-84:
    2 | let mk ann = .< let zz @ portable = 1 in let h c = let k = .~ann c in let q = .< .~c >. in q in h >.
                                                                                         ^^^
    Error: The free variable zz of the code spliced here reaches it only once the splice was settled, though zz is bound here: whether it is bound here would depend on what was known when. Annotate the spliced code's context so that it names zz before the splice (eg. where the code is bound), or write [forget zz in .~...] around the splice to keep zz free here
    module A : sig
      val mk : <<'a>{..'b} -> 'c>{c?'d : immut <'a>{..'b}; h?'e : immut <'a>{..'b} -> <'a>{..'f}; k?'g : immut 'c; q?'h : immut <'a>{..'f}; zz?'i : immut int; ..'j} -> <<'a>{..'b} -> <'a>{..'f}>{..'k} where ..'b <= {..'f}, ..'j <= {..'k} except [c; h; k; q; zz] under [closure]
      val ann : <<int>{zz : mut?'a int} -> <int>{zz : mut?'a int}>{..'b}
      val code : <int>{zz : int; ..'a}
      val main : unit
    end
    Error: a.stag:2:62-65: The free variable zz of the code spliced here reaches it only once the splice was settled, though zz is bound here: whether it is bound here would depend on what was known when. Annotate the spliced code's context so that it names zz before the splice (eg. where the code is bound), or write [forget zz in .~...] around the splice to keep zz free here
    --- output ---
    |}]
;;

(* [h] is checked while [ident] is, by the splice in [ident]: [c]'s use of
   [ident] is of a type of its own, and [f]'s scheme, generalized with it, is
   reopened in place and refined once [ident] is finished. The refinement brings
   [zz] to [f]'s splice from outside [f]'s definition, after the splice was
   settled: the reopened scheme keeps the seal, so it is an error, as [zz] is
   bound there, unless forgotten there. *)
let%expect_test "a reopened scheme keeps its splices' seals" =
  let check splice =
    File_check.check
      ~run:true
      [%string
        {|
let zz = 1000
let ident (x : <int>{zz : int}) = .~(let _ = h () in .< x >.)
let c (y @ portable) = .< ident y >.
let h (u : unit) =
  let f = fun (v @ portable) -> let q = .< %{splice} >. in let k = c v in q in
  f (forget zz in .< 1 >.)
let main = print_int .~(h ())
|}]
  in
  check ".~v";
  check "forget zz in .~v";
  [%expect
    {|
    File "a.stag", line 6, characters 43-46:
    6 |   let f = fun (v @ portable) -> let q = .< .~v >. in let k = c v in q in
                                                   ^^^
    Error: The free variable zz of the code spliced here reaches it only once the splice was settled, though zz is bound here: whether it is bound here would depend on what was known when. Annotate the spliced code's context so that it names zz before the splice (eg. where the code is bound), or write [forget zz in .~...] around the splice to keep zz free here
    module A : sig
      val zz : int
      val ident : <int>{zz : mut?'a int} -> <int>{zz : mut?'a int}
      val c : <int>{zz : mut?'a int} @ portable -> <<int>{zz : mut?'a int}>{..'b}
      val h : unit -> <int>{zz : int; ..'a}
      val main : unit
    end
    --- output ---
    1
    |}]
;;

(* [g]'s generic check fails, so its specialisation to [g 41]'s argument, which
   would replay the choices it made, is not made: only its own errors are
   reported. *)
let%expect_test "a call of a function with implicit parameters whose check \
                 failed reports only its errors"
  =
  File_check.check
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
let g {C : Copy with type t = int} (x : C.t) : string =
  .~(.< show_it (C.copy x) >.)
let _ = print_endline (g 41)
|};
  [%expect
    {|
    File "a.stag", line 12, characters 2-30:
    12 |   .~(.< show_it (C.copy x) >.)
           ^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: Unbound value C.copy, which the spliced code uses: C.copy is a free variable of the quote that made it, as the C.copy in scope there, runtime (level 0), is bound in another quote
    File "a.stag", line 12, characters 17-23:
    12 |   .~(.< show_it (C.copy x) >.)
                          ^^^^^^
    Note: C.copy is a variable of the code's context here
    File "a.stag", line 12, characters 8-15:
    12 |   .~(.< show_it (C.copy x) >.)
                 ^^^^^^^
    Error: No implicit `A.Show` found for '_a: type variable is unconstrained (add an implicit parameter `{M : A.Show ...}`, a type annotation, or an explicit argument `{M}`)
    |}]
;;
