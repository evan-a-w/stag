open! Import
open Source_helpers

(* Checks [source] after the test prelude, printing its signature or the
   messages of its errors. *)
let modes ?(const_toplevels = false) source =
  let stamps = Stamp_counter.create () in
  let interpreter = Interpreter.create Treewalk.interpreter ~stamps in
  Interpreter.set_limits interpreter limits;
  let typecheck = Typecheck.create ~stamps ~interpreter ~const_toplevels () in
  let prelude = program ~prelude:true "" in
  match Typecheck.typecheck typecheck ~program:(program source) with
  | Ok checked ->
    print_string
      (Signature.to_string_hum
         (List.drop checked.signature (List.length prelude)))
  | Error { errors; partial = _ } ->
    List.iter errors ~f:(fun error ->
      print_endline (Typecheck_error.message error))
;;

let%expect_test "toplevel constants resolve directly inside quotes" =
  run {|
let n = 3
let code = .<Int.add n 1>.
let ran = .~code
|};
  [%expect
    {|
    val n : int
    val code : <int>{..'a}
    val ran : int
    -- evaluated at compile time
    (code
     (Code
      (App
       (App (Var (Prim Int.add) : "int -> int -> int")
        (Var (Persistent (Toplevel n/4)) : int) : "int -> int")
       (Lit (Int 1) : int) : int)))
    -- evaluated
    (n 3)
    (code
     (Code
      (App
       (App (Var (Prim Int.add) : "int -> int -> int")
        (Var (Persistent (Toplevel n/4)) : int) : "int -> int")
       (Lit (Int 1) : int) : int)))
    (ran 4)
    |}]
;;

let%expect_test "computed toplevels are free variables of quotes" =
  check {|
let f x = x
let n = f 3
let code = .<n>.
|};
  [%expect
    {|
    val f : 'a -> 'a
    val n : int
    val code : <int>{..'a}
    |}]
;;

let%expect_test "a toplevel a function not generalized returned is a free \
                 variable of quotes, as a later use may raise it"
  =
  check
    {|
let ident x = x
let g = ident (fun x -> x)
let r = g "a"
let c = .< r >.
let s = g (Int.to_string 3)
|};
  [%expect
    {|
    val ident : 'a -> 'a
    val g : string -> string
    val r : string
    val c : <string>{..'a}
    val s : string
    |}]
;;

let%expect_test "quote lock: locals are embedded only when portable" =
  check
    {|
let constant = let k = 1 in .<k>.
let closure = let k = 1 in let g u = k in .<g ()>.
let computed_int = let k = Int.add 1 2 in .<k>.
let computed = let k = Int.to_string 3 in forget k in .<k>.
let argument x = forget x in .<x>.
let mutable_ = let mut m = 1 in let g u = m in forget g in .<g ()>.
|};
  [%expect
    {|
    val constant : <int>{..'a}
    val closure : <int>{..'a}
    val computed_int : <int>{..'_a}
    val computed : <'_a>{k : '_a; ..'_b}
    val argument : 'a -> <'b>{x : 'b; ..'c}
    val mutable_ : <'_a>{g : unit -> '_a; ..'_b}
    |}];
  (* Without [forget], a local that can't be embedded is an error. *)
  check {|
let computed = let k = Int.to_string 3 in .<k>.
|};
  check {|
let argument x = .<x>.
|};
  check {|
let mutable_ = let mut m = 1 in let g u = m in .<g ()>.
|};
  [%expect
    {|
    ((Not_embeddable (name k) (why Nonportable)) @ t.stag:2:44-45)
    ((Not_embeddable (name x) (why Unknown)) @ t.stag:2:19-20)
    ((Not_embeddable (name g) (why Nonportable)) @ t.stag:2:49-50)
    |}]
;;

let%expect_test "closure lock: a closure is as portable as what it captures" =
  check
    {|
let through_closures =
  let k = Int.to_string 3 in
  let f u = k in
  let g u = f () in
  forget g in .<g ()>.
let through_data =
  let pair = (1, fun u -> 2) in
  let g u = match pair with (_, h) -> h () in
  .<g ()>.
|};
  [%expect
    {|
    val through_closures : <'_a>{g : unit -> '_a; ..'_b}
    val through_data : <int>{..'a}
    |}]
;;

let%expect_test "generalization is decided by const" =
  check
    {|
type list['a] = Nil | Cons of box['a * list['a]]
let nil = Nil
let applied = let f x = x in f Nil
let quoted = .<Nil>.
let matched = match Nil with x -> x
let local = let x = Nil in let y = (x, x) in y
let computed = let x = Int.add 1 2 in Nil
|};
  [%expect
    {|
    type list['a] = Nil | Cons of box['a * list['a]]
    val nil : list['a] with 'a : unsized
    val applied : list['_a]
    val quoted : <list['a]>{..'b} with 'a : unsized
    val matched : list['a] with 'a : unsized
    val local : list['a] * list['b] with 'a : unsized and 'b : unsized
    val computed : list['_a]
    |}]
;;

let%expect_test "mode annotations on the stage axis" =
  modes
    {|
let ok @ const = 1
let portable_closure @ portable = let k = 1 in fun u -> k
let bad @ const = Int.add 1 2
let bad_local = let x @ portable = (fun u -> u) 1 in x
|};
  [%expect
    {| This is portable, because it applies a function (at t.stag:4:18-29), but must be at most const, because it is annotated const (at t.stag:4:10-15), then it is bound by an annotated let (at t.stag:4:10-15) |}]
;;

let%expect_test "const_toplevels" =
  let source =
    {|
let n = 1
let f x = x
let applied = f 1
let mut counter = 0
let mut computed_counter = f 0
|}
  in
  modes source;
  modes ~const_toplevels:true source;
  [%expect
    {|
    val n : int
    val f : 'a -> 'a
    val applied : int
    val mut counter : int
    val mut computed_counter : int
    This is portable, because it applies a function (at t.stag:4:14-17), but must be at most const, because applied is a toplevel (at t.stag:4:14-17)
    This is portable, because it applies a function (at t.stag:6:27-30), but must be at most const, because computed_counter is a toplevel (at t.stag:6:27-30)
    |}]
;;

let%expect_test "initialization cycles through non-functions are reported" =
  modes {|
let x = f 1
let f y = x
|};
  [%expect {| The value of x may be needed to compute itself: x -> f -> x |}]
;;

let%expect_test "a splice of unknown code captures what it may use" =
  check
    {|
let argument c = .< fun a -> let h b = .~c in forget h in .< h 1 >. >.
let uses_argument = argument .<a>.
let mutable_ c = .< let mut m = 1 in let h b = .~c in forget h in .< h 1 >. >.
let uses_mutable = mutable_ .<m>.
let free_of_the_quote c = .< let h b = .~c in forget h in .< h 1 >. >.
let closed (c : <int>{}) = .< let h b = .~c in .< h 1 >. >.
|};
  [%expect
    {|
    val argument : <'a>{a?'b : immut 'c; b?'d : immut 'e; h?'f : immut 'e -> 'a; ..'g} -> <'c -> <'h>{h : int -> 'h; ..'i}>{..'j} where ..'g <= {..'j} except [a; b; h] under [closure; closure]
    val uses_argument : <'_a -> <'_b>{h : int -> '_b; ..'_c}>{..'_d}
    val mutable_ : <'a>{b?'b : immut 'c; h?'d : immut 'c -> 'a; m?'e : int; ..'f} -> <<'g>{h : int -> 'g; ..'h}>{..'i} where ..'f <= {..'i} except [b; h; m] under [closure]
    val uses_mutable : <<'_a>{h : int -> '_a; ..'_b}>{..'_c}
    val free_of_the_quote : <'a>{b?'b : immut 'c; h?'d : immut 'c -> 'a; ..'e} -> <<'f>{h : int -> 'f; ..'g}>{..'h} where ..'e <= {..'h} except [b; h] under [closure]
    val closed : <int>{} -> <<int>{..'a}>{..'b}
    |}]
;;

let%expect_test "a function used in its own definition isn't decided on early" =
  check
    {|
let quote_first n = let g x = let c = .<g>. in Int.add x n in g 1
let quote_last n = let g x = let y = Int.add x n in let c = .<g>. in y in g 1
let bound_first n = let g x = let y = g in Int.add x n in g 1
let bound_last n = let g x = let z = Int.add x n in let y = g in z in g 1
let constant = let g x = let c = .<g>. in let y = g in x in .<g>.
|};
  [%expect
    {|
    ((Not_embeddable (name g) (why Defining)) @ t.stag:2:40-41)
    ((Not_embeddable (name g) (why Defining)) @ t.stag:3:62-63)
    ((Not_embeddable (name g) (why Defining)) @ t.stag:6:35-36)
    |}]
;;

let%expect_test "splices leave the locks of their quote" =
  let id = ref 0 in
  let lock name (kind : Env.Lock.Kind.t) =
    incr id;
    name, { Env.Lock.id = !id; kind }
  in
  let mode () = Mode.Var.create (Mode.Id_source.create ()) ~rank:0 in
  let closure name = lock name (Closure (mode ())) in
  let quote name = lock name (Quote (mode ())) in
  let splice name = lock name Splice in
  let names = ref [] in
  let show locks =
    print_s
      [%sexp
        (List.map locks ~f:(fun (lock : Env.Lock.t) ->
           List.Assoc.find_exn !names lock.id ~equal:Int.equal)
         : string list)]
  in
  let make locks =
    names
    := List.map locks ~f:(fun (name, (lock : Env.Lock.t)) -> lock.id, name)
       @ !names;
    List.map locks ~f:snd
  in
  (* .< let y = .. in fun b -> .~(.< y >.) >. *)
  let outer = make [ quote "outer" ] in
  let b = make [ closure "b" ] in
  let inner = make [ quote "inner"; splice "splice" ] in
  let at_use = inner @ b @ outer in
  show (Env.Lock.cancel_splices at_use);
  let y : Env.Entry.t =
    { (Env.Entry.toplevel
         ~defining:false
         ~ident:
           (Typed.Toplevel_ident.create
              ~name:(Canonical_name.toplevel "y")
              ~stamp:0
              ())
         ~scheme:Type.error
         ~mode:(Binding.of_mode (mode ()))
         ~held:None)
      with
      locks = outer
    }
  in
  show (Env.Entry.crossed y ~locks:at_use);
  let x = { y with locks = [] } in
  show (Env.Entry.crossed x ~locks:at_use);
  (* .< fun a -> .< fun b -> .~(fun c -> use) >. >. *)
  let nested =
    make
      [ closure "c"
      ; splice "splice'"
      ; closure "b'"
      ; quote "q2"
      ; closure "a"
      ; quote "q1"
      ]
  in
  show (Env.Lock.cancel_splices nested);
  [%expect {|
    (inner)
    (inner b)
    (inner)
    (c a q1)
    |}]
;;

let%expect_test "values computed at compile time are lifted as constants" =
  (* A portable value of the compile time is deeply immutable, so the code holds
     a copy of it: a constant, [const static], so generalized. Code run at run
     time ([applied]) is not. *)
  modes {|
let embeds = .~(let k x = x in .<k>.)
let quoted = .<embeds>.
|};
  modes
    ~const_toplevels:true
    {|
let embeds = .~(let k x = x in .<k>.)
let literal = .~(.<1>.)
let applied = .~(.<Int.to_string 3>.)
|};
  modes
    ~const_toplevels:true
    {|
let c = .~(let k = Int.add 1 2 in let v = fun y -> Int.add y k in .< .<v>. >.)
let d = .~(let k = Int.add 1 2 in let v = fun y -> Int.add y k in .<let w = fun x -> v x in w>.)
let e = .~(let k = Int.add 1 2 in let v = fun y -> Int.add y k in .<fun x -> v x>.)
|};
  modes
    {|
let d = .~(let k = Int.add 1 2 in let v = fun y -> Int.add y k in .<let w = fun x -> v x in w>.)
|};
  modes {|
let e = .~(let v = Ptr.make 1 in .<fun x -> v>.)
|};
  (* Only the copy in the code is a constant, not the binding. *)
  modes
    {|
let bound = .~(let t @ portable = (1, "a") in let u @ const = t in .<t>.)
|};
  [%expect
    {|
    val embeds : 'a -> 'a
    val quoted : <'a -> 'a>{..'b}
    This is nonportable, because a function type fixes it, as a function is used at a type with other modes, then the function returns it (at t.stag:4:19-34), then the code types are unified, then it is the value of the spliced code (at t.stag:4:14-37), but must be at most const, because applied is a toplevel (at t.stag:4:14-37)
    val c : <int @ const static -> int>{..'a}
    val d : int -> int
    val e : int -> int
    val d : int -> int
    The quote can't embed v, as it isn't portable. Write [forget v in ...] to make v a free variable of the quote
    This is portable, because it is annotated portable (at t.stag:2:23-31), then t is used (at t.stag:2:62-63), then it is bound by an annotated let (at t.stag:2:54-59), but must be at most const, because it is annotated const (at t.stag:2:54-59)
    |}]
;;

let%expect_test "reading through a pointer and matching exceptions compute" =
  check
    {|
type list['a] = Nil | Cons of box['a * list['a]]
exception E of list[int]
let cell = Ptr.make Nil
let read = let x = cell.* in x
let read_in_quote = let x = cell.* in forget x in .<x>.
let caught = match Nil with x -> x | exception E l -> l
let caught_in_quote f =
  match f () with x -> .<Nil>. | exception E l -> let y = l in forget y in .<y>.
|};
  [%expect
    {|
    type list['a] = Nil | Cons of box['a * list['a]]
    exception E of list[int]
    val cell : ptr[list['_a]]
    val read : list['_a]
    val read_in_quote : <'_a>{x : '_a; ..'_b}
    val caught : list[int]
    val caught_in_quote : (unit -> 'a) -> <list['b]>{y : list['b]; ..'c} with 'b : unsized
    |}]
;;

let%expect_test "mode annotations on functions and mode variables" =
  modes
    {|
let f @ const = fun x -> x
let g n = let h @ const = fun x -> Int.add x n in h
let k @ portable = let n = Int.to_string 3 in fun x -> String.append x n
let v @ 'm = 1
|};
  [%expect
    {|
    This is portable, because n is a parameter, which may differ between calls (at t.stag:3:10-51), then n is captured by a closure (at t.stag:3:45-46), then the closure is made (at t.stag:3:26-46), then it is bound by an annotated let (at t.stag:3:18-23), but must be at most const, because it is annotated const (at t.stag:3:18-23)
    This is nonportable, because a function type fixes it, as a function is used at a type with other modes, then the function returns it (at t.stag:4:27-42), then n is bound (at t.stag:4:19-72), but must be at most portable, because it is annotated portable (at t.stag:4:8-16), then it is bound by an annotated let (at t.stag:4:8-16)
    |}]
;;

let%expect_test "a limit is reported once, at what first exceeds it" =
  modes
    {|
let bad @ const = (Int.add 1 2, Int.add 3 4, Int.add (Int.add 5 6) 7)
|};
  [%expect
    {| This is portable, because it applies a function (at t.stag:2:19-30), then it is held (at t.stag:2:19-30), but must be at most const, because it is annotated const (at t.stag:2:10-15), then it is bound by an annotated let (at t.stag:2:10-15) |}]
;;

let%expect_test "substituting a name the code doesn't need is an error" =
  modes
    {|
let n = 3
let computed = Int.to_string 3
let resolved_directly = .~(.<n>.).{n = true}
let free = .~(.<computed>.).{computed = true}
let closed (c : <int>{}) = .<.~c.{x = 1}>.
let absent (c : <int>{x : int}) = .<let y = 1 in .~c.{x = 1; y}>.
let unknown c = .<.~c.{x = 1}>.
|};
  [%expect
    {|
    n is substituted, but the spliced code has no free variable n
    computed is substituted, but the spliced code has no free variable computed
    x is substituted, but the spliced code has no free variable x
    y is substituted, but the spliced code has no free variable y
    |}]
;;

let%expect_test "a quote checks the toplevels it uses first" =
  modes {|
let q = .<later>.
let later = .~(let z = q in .<1>.)
|};
  modes {|
let later = .~(let z = q in .<1>.)
let q = .<later>.
|};
  [%expect
    {|
    The toplevel q is used at compile time before it is fully checked (it is in the same recursive group as this splice)
    val later : int
    val q : <int>{..'a}
    |}]
;;

let%expect_test "closures using free variables of the quote through a splice \
                 are not embedded"
  =
  modes
    {|
let q = .< let h a = .~(.<x>.) in forget h in .<h>. >.
let q_direct = .< let h a = x in forget h in .<h>. >.
let q_param c = .< let h a = .~c in forget h in .<h>. >.
|};
  [%expect
    {|
    val q : <<'a>{h : 'a; ..'b}>{x : 'c; ..'d}
    val q_direct : <<'a>{h : 'a; ..'b}>{x : 'c; ..'d}
    val q_param : <'a>{a?'b : immut 'c; h?'d : immut 'c -> 'a; ..'e} -> <<'f>{h : 'f; ..'g}>{..'h} where ..'e <= {..'h} except [a; h] under [closure]
    |}];
  run
    {|
let q = .< let h a = .~(.<x>.) in forget h in .<h>. >.
let g = .< fun (y : int) -> .~q.{x = y} >.
let k : int -> <int -> int>{..'r} = .~g
|};
  [%expect
    {|
    val q : <<'a>{h : 'a; ..'b}>{x : 'c; ..'d}
    val g : <int -> <'a>{h : 'a; ..'b}>{..'c}
    val k : int -> <int -> int>{h : int -> int; ..'a}
    -- evaluated at compile time
    (q
     (Code
      (Let (ident h/16) (args (a/15)) (generalized true)
       (body (Var (Free x) : 'a))
       (in_ (Quote (Var (Free h) : 'b) : "<'b>{h : 'b; ..'c}")) :
       "<'b>{h : 'b; ..'c}")))
    (g
     (Code
      (Fun (args (y/17))
       (annots
        ((y/17 ((ty ((Con (<int> @ t.stag:3:20-23) ()) @ t.stag:3:20-23))))))
       (body
        (Let (ident h/18) (args (a/19)) (generalized true)
         (body (Var (Bound (Local y/17)) : 'a))
         (in_ (Quote (Var (Free h) : 'b) : "<'b>{h : 'b; ..'c}")) :
         "<'b>{h : 'b; ..'c}"))
       : "int -> <'d>{h : 'd; ..'e}")))
    -- evaluated
    (q
     (Code
      (Let (ident h/16) (args (a/15)) (generalized true)
       (body (Var (Free x) : 'a))
       (in_ (Quote (Var (Free h) : 'b) : "<'b>{h : 'b; ..'c}")) :
       "<'b>{h : 'b; ..'c}")))
    (g
     (Code
      (Fun (args (y/17))
       (annots
        ((y/17 ((ty ((Con (<int> @ t.stag:3:20-23) ()) @ t.stag:3:20-23))))))
       (body
        (Let (ident h/18) (args (a/19)) (generalized true)
         (body (Var (Bound (Local y/17)) : 'a))
         (in_ (Quote (Var (Free h) : 'b) : "<'b>{h : 'b; ..'c}")) :
         "<'b>{h : 'b; ..'c}"))
       : "int -> <'d>{h : 'd; ..'e}")))
    (k <fun>)
    |}]
;;

let%expect_test "a closure capturing a function being defined is not embedded" =
  modes
    {|
let outer n =
  let f x = let g u = f in let c = .<g>. in Int.add x n in f 1
let outer2 n =
  let f x = let p = (fun u -> f) in let c = .<p>. in Int.add x n in f 1
|};
  [%expect
    {|
    The quote can't embed g, as it isn't portable. Write [forget g in ...] to make g a free variable of the quote
    The quote can't embed p, as it isn't portable. Write [forget p in ...] to make p a free variable of the quote
    |}]
;;

let%expect_test "a toplevel being checked is nonportable, in either order" =
  modes {|
let r = (.<q>., Int.add 1 2)
let q = let z = r in 3
|};
  [%expect {|
    val r : <int>{..'_a} * int
    val q : int
    |}];
  modes {|
let q = let z = r in 3
let r = (.<q>., Int.add 1 2)
|};
  [%expect {|
    val q : int
    val r : <int>{..'_a} * int
    |}]
;;

let%expect_test "substituting a free variable of a quote inside the generated \
                 code is an error: the inner code is provided it where it is \
                 spliced"
  =
  modes {|
let a = .~(.< .<x>. >.).{x = 1}
let b = .~(.< .<x>. >.)
|};
  [%expect {| x is substituted, but the spliced code has no free variable x |}]
;;

let%expect_test "splices in closures make them nonportable (known limitation)" =
  modes {|
let q = .< fun a -> let p = fun u -> .~(.<1>.) in (p 1, p true) >.
|};
  [%expect
    {| This expression has type bool but an expression was expected of type int |}];
  modes {|
let q = .< fun a -> let h @ const = fun u -> .~(.<1>.) in h >.
|};
  [%expect
    {| This is nonportable, because h is captured by a closure in its own definition (at t.stag:2:45-54), then the closure is made (at t.stag:2:36-54), then it is bound by an annotated let (at t.stag:2:28-33), but must be at most const, because it is annotated const (at t.stag:2:28-33) |}]
;;

let%expect_test "data holding a toplevel function being checked is const" =
  let types = {|
type list['a] = Nil | Cons of box['a * list['a]]
|} in
  modes
    ~const_toplevels:true
    (types ^ {|
let table = (f, Nil)
let f x = match table with (g, _) -> x
|});
  modes
    ~const_toplevels:true
    (types ^ {|
let f x = match table with (g, _) -> x
let table = (f, Nil)
|});
  [%expect
    {|
    type list['a] = Nil | Cons of box['a * list['a]]
    val table : ('_a -> '_a) * list['_b]
    val f : '_a -> '_a
    type list['a] = Nil | Cons of box['a * list['a]]
    val f : '_a -> '_a
    val table : ('_a -> '_a) * list['_b]
    |}]
;;

let%expect_test "each expansion has its own annotation variables" =
  modes
    {|
let p = .< fun u -> (u : 'a) >.
let use = (.~p 1, .~p true)
let q = .< fun (u : 'a) -> u >.
let use2 = (.~q 1, .~q true)
|};
  [%expect
    {|
    val p : <'a -> 'a>{..'b}
    val use : int * bool
    val q : <'a -> 'a>{..'b}
    val use2 : int * bool
    |}]
;;

let%expect_test "a binding annotation is the variable's mode; an expression's \
                 only bounds it"
  =
  modes {|
let exact = let n @ portable = 1 in let m @ const = n in m
|};
  [%expect
    {| This is portable, because it is annotated portable (at t.stag:2:20-28), then n is used (at t.stag:2:52-53), then it is bound by an annotated let (at t.stag:2:44-49), but must be at most const, because it is annotated const (at t.stag:2:44-49) |}];
  modes
    {|
let checked = let one = 1 in let n = (one @ portable) in let m @ const = n in m
|};
  [%expect {| val checked : int |}];
  modes {|
let n @ portable = 1
let m @ const = n
|};
  [%expect
    {| This is portable, because it is annotated portable (at t.stag:2:8-16), then n is used (at t.stag:3:16-17), but must be at most const, because it is annotated const (at t.stag:3:8-13), then it is bound by an annotated let (at t.stag:3:8-13) |}];
  modes {|
let f u = let p @ local = Ptr.make (1, 2) in p
|};
  [%expect
    {| This is local, because it is annotated local (at t.stag:2:18-23), then p is used (at t.stag:2:45-46), but must be at most regional, because the function returns it, ending its region (return it with [exclave_] instead) (at t.stag:2:10-46) |}]
;;

let%expect_test "a local of plain data is copied into code whatever its stage" =
  modes {|
let r = .~(let q (s : int) = .< s >. in q 1)
|};
  [%expect {| val r : int |}];
  modes {|
let r = .~(let q (s : string) = .< s >. in q "a")
|};
  [%expect
    {| The quote can't embed s, as it may not be portable. Bind it as (s @ portable) to embed it, or write [forget s in ...] to make s a free variable of the quote |}];
  modes {|
let r = .~(let mut x = 1 in x <- 2; .< x >.)
|};
  [%expect
    {| The mutable variable x is bound at compile time (level -1) but used at runtime (level 0): a [let mut] local can only be used by the code that binds it, not in a quote or at compile time |}]
;;

let%expect_test "only values in the GC heap are lifted" =
  modes
    {|
let e = .~(let s @ portable external = "a" in .<s>.)
let g = .~(let s @ portable gc = "a" in .<s>.)
|};
  [%expect
    {| This is external, because it is annotated external (at t.stag:2:19-36), but must be at most gc, because s is lifted into the code's static data (at t.stag:2:48-49) |}]
;;

let%expect_test "a splice's constraints are all known before it runs" =
  modes
    {|
let d = .~(let k = id (fun p -> let y = (p, "s") in .< y >.) in print_endline "ran d"; k (Ptr.make 0))
|};
  [%expect
    {| The quote can't embed y, as it may not be portable. Bind it as (y @ portable) to embed it, or write [forget y in ...] to make y a free variable of the quote |}]
;;

let%expect_test "mode arguments are at least their parameter's floor" =
  modes
    {|
type c['p : mode] = { k : unit -> int @ 'p }
let z (r : c[const]) = r
|};
  modes
    {|
type c['p : mode] = { k : unit -> int @ 'p }
let z (r : c[portable]) = r
let w (r : c['m]) = r
|};
  [%expect
    {|
    This mode is invalid: this mode argument of c must be at least portable
    type c['m0 : mode] = { k : unit -> int @ 'm0 }
    val z : c[portable] -> c[portable]
    val w : c['m0] -> c['m0]
    |}]
;;

let%expect_test "portable toplevels keep their mode in quotes" =
  (* A portable (non-const) toplevel is not lifted into a quote's static data:
     it keeps its own stage and provenance, matching level 0, toplevel splices,
     and [Stag.Code.run]. *)
  modes
    {|
let snd p = match p with (_, y) -> y
let one = Int.add 1 0
let q = .< let p = (one, fun x -> x) in let _ = (snd p) true in (snd p) 3 >.
|};
  modes
    {|
let snd p = match p with (_, y) -> y
let one = Int.add 1 0
let level0 = let p = (one, fun x -> x) in let _ = (snd p) true in (snd p) 3
|};
  modes
    {|
let snd p = match p with (_, y) -> y
let one = 1
let q = .< let p = (one, fun x -> x) in let _ = (snd p) true in (snd p) 3 >.
let spliced = .~q
|};
  (* A portable gc toplevel stays [portable gc] inside quotes (not [static]),
     and can still be bound to a local and lifted into a nested quote. *)
  modes {|
let b = Box.make 1
let bad = .< (b : box[int] @ static) >.
|};
  modes
    {|
let b = Box.make 1
let ok = .< (b : box[int] @ portable gc) >.
let spliced = .~ok
let nested = .< let x = b in .< x >. >.
let nested_spliced = .~(.~nested)
|};
  (* A portable external toplevel stays [portable external] inside quotes (it is
     referenced by symbol, not lifted into static data), whereas binding it to a
     local and lifting that local into a nested quote is rejected. *)
  modes
    {|
let s @ portable external = "a"
let ok = .< (s : string @ portable external) >.
let spliced = .~ok
|};
  modes
    {|
let s @ portable external = "a"
let bad_gc = .< (s : string @ gc) >.
|};
  modes
    {|
let s @ portable external = "a"
let bad_lift = .< let x = s in .< x >. >.
|};
  (* Sealed module toplevels keep their signature mode inside quotes. *)
  modes
    {|
module M : sig
  val x : int @@ portable
  val b : box[int] @@ portable gc
end = struct
  let x = 1
  let b = Box.make 1
end
let bad_stage = .< (M.x : int @ const) >.
let bad_prov = .< (M.b : box[int] @ static) >.
|};
  [%expect
    {|
    This expression has type int but an expression was expected of type bool
    This expression has type int but an expression was expected of type bool
    val snd : 'a * 'b -> 'b
    val one : int
    val q : <int>{..'a}
    val spliced : int
    This is gc, because Box.make allocates it at run time, then the function returns it (at t.stag:2:8-18), then b is used (at t.stag:3:13-36), but must be at most static, because it is annotated static (at t.stag:3:29-35)
    val b : box[int]
    val ok : <box[int]>{..'a}
    val spliced : box[int]
    val nested : <<box[int]>{..'a}>{..'b}
    val nested_spliced : box[int]
    val s : string
    val ok : <string @ external>{..'a}
    val spliced : string
    This is external, because it is annotated external (at t.stag:2:8-25), then s is used (at t.stag:3:16-33), but must be at most gc, because it is annotated gc (at t.stag:3:30-32)
    This is external, because it is annotated external (at t.stag:2:8-25), then s is used (at t.stag:3:26-27), but must be at most gc, because x is lifted into the code's static data (at t.stag:3:34-35)
    This is portable, because the signature gives M.x mode portable (at t.stag:3:17-25), then M.x is used (at t.stag:9:19-38), but must be at most const, because it is annotated const (at t.stag:9:32-37)
    This is gc, because the signature gives M.b mode gc (at t.stag:4:22-33), then M.b is used (at t.stag:10:18-43), but must be at most static, because it is annotated static (at t.stag:10:36-42)
    |}]
;;

let%expect_test "compile-time lifted locals preserve read_only access" =
  modes
    {|
let ok = .~(let p @ read_only = Unsafe.Raw_ptr.of_int 5 in .< (p : Unsafe.Raw_ptr.t @ const static read_only) >.)
let bad_use : Unsafe.Raw_ptr.t @ writable = ok
|};
  modes
    {|
let mk (p : Unsafe.Raw_ptr.t @ 'm) = .< .< p >. >.
let c = .~(let p @ read_only = Unsafe.Raw_ptr.of_int 5 in mk p)
let d : Unsafe.Raw_ptr.t @ writable = .~c
|};
  modes
    {|
let mk (p : Unsafe.Raw_ptr.t @ 'm) = .< .< p >. >.
let c = .~(let p @ read_only = Unsafe.Raw_ptr.of_int 5 in mk p)
let d : Unsafe.Raw_ptr.t @ const static read_only = .~c
|};
  [%expect
    {|
    This is read_only, because it is annotated read_only (at t.stag:2:20-29), then p is lifted into the code (at t.stag:2:62-109), then it is used (at t.stag:2:62-109), then the code types are unified, then it is the value of the spliced code (at t.stag:2:9-113), then ok is used (at t.stag:3:44-46), but must be at most writable, because it is annotated writable (at t.stag:3:33-41), then it is bound by an annotated let (at t.stag:3:33-41)
    This is read_only, because it is annotated read_only (at t.stag:3:19-28), then p is used (at t.stag:3:61-62), then it is passed to a function (at t.stag:3:58-62), then p is passed to the function (at t.stag:2:37-50), then p is lifted into the code (at t.stag:2:43-44), then the code types are unified, then it is the value of the spliced code (at t.stag:4:38-41), but must be at most writable, because it is annotated writable (at t.stag:4:27-35), then it is bound by an annotated let (at t.stag:4:27-35)
    val mk : Unsafe.Raw_ptr.t -> <<Unsafe.Raw_ptr.t>{..'a}>{..'b}
    val c : <Unsafe.Raw_ptr.t @ read_only>{..'a}
    val d : Unsafe.Raw_ptr.t
    |}]
;;

let%expect_test "compile-time splice preserves inner fixed modes of embedded \
                 values"
  =
  (* Soundness repro: [f_global] fixes ['m] to [global], so [b] inside the
     spliced code MUST be heap-allocated (not stack/region-allocated), even when
     [f b] is not in tail position. *)
  Mode_helpers.allocations
    {|
let escape = Ptr.make (Box.make 0)
let f_global (b : box[int] @ global) = escape.* <- b; b.*
let mk (f : (box[int] @ 'm -> int) @ portable) =
  .< let b = Box.make 1 in let r = f b in Int.add r 0 >.
let run_global (_ : unit) = .~(mk f_global)
|};
  (* Polymorphic capture in a compile-time splice also preserves outer fixed
     modes while remaining polymorphic in its own type variables. *)
  Mode_helpers.allocations
    {|
let escape = Ptr.make (Box.make 0)
let f_global (b : box[int] @ global) = escape.* <- b; b.*
let snd p = match p with (_, y) -> y
let mk (f : (box[int] @ 'm -> int) @ portable) =
  let g x b = (x, f b) in
  .<
    let a = g 1 (Box.make 2) in
    let c = g true (Box.make 3) in
    Int.add (snd a) (snd c)
  >.
let run_global (_ : unit) = .~(mk f_global)
|};
  (* Nested compile-time splice re-capturing an embedded local preserves its
     fixed modes (including in Treewalk). *)
  Mode_helpers.allocations
    {|
let escape = Ptr.make (Box.make 0)
let f_global (b : box[int] @ global) = escape.* <- b; b.*
let mk (f : (box[int] @ 'm -> int) @ portable) =
  .< .< let b = Box.make 1 in let r = f b in Int.add r 0 >. >.
let c = .~(mk f_global)
let run_nested (_ : unit) = .~c
|};
  (* Negative / positive tests: passing a [local] box to the spliced [f_global]
     is rejected, whereas passing a [local] box to [f_local] is accepted. *)
  modes
    {|
let escape = Ptr.make (Box.make 0)
let f_global (b : box[int] @ global) = escape.* <- b; b.*
let mk (f : (box[int] @ 'm -> int) @ portable) = .< f b >.
let bad (_ : unit) =
  let b = stack_ (Box.make 1) in
  .~(mk f_global)
|};
  modes
    {|
let f_local (b : box[int] @ local) = b.*
let mk (f : (box[int] @ 'm -> int) @ portable) = .< f b >.
let ok (_ : unit) =
  let b = stack_ (Box.make 1) in
  let r = .~(mk f_local) in
  Int.add r 0
|};
  modes
    {|
let escape = Ptr.make (Box.make 0)
let f_global (b : box[int] @ global) = escape.* <- b; b.*
let mk (f : (box[int] @ 'm -> int) @ portable) =
  let g x b = (x, f b) in
  .< g 1 b >.
let bad (_ : unit) =
  let b = stack_ (Box.make 1) in
  .~(mk f_global)
|};
  [%expect
    {|
    val escape : ptr[box[int]]
    val f_global : box[int] @ 'm0 -> int @ _ with 'm0 <= global gc
    val mk : (box[int] @ 'm1 -> int) @ 'm0 -> <int @ 'm3>{..'a} @ 'm2 with portable <= 'm0 and 'm0 <= global portable gc and gc <= 'm1 and portable <= 'm3 and gc <= 'm2
    val run_global : unit @ _ -> int @ _
    t.stag:2:13-34 Pointer in escape: heap
    t.stag:2:22-34 Box in escape: heap
    t.stag:5:2-56 Code in mk: heap
    t.stag:5:13-23 Box in run_global: heap
    val escape : ptr[box[int]]
    val f_global : box[int] @ 'm0 -> int @ _ with 'm0 <= global gc
    val snd : 'a * 'b @ 'm0 -> 'b @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
    val mk : (box[int] @ 'm1 -> int) @ 'm0 -> <int @ 'm3>{..'a} @ 'm2 with portable <= 'm0 and 'm0 <= global portable gc and gc <= 'm1 and portable <= 'm3 and gc <= 'm2
    val run_global : unit @ _ -> int @ _
    t.stag:2:13-34 Pointer in escape: heap
    t.stag:2:22-34 Box in escape: heap
    t.stag:6:2-11:4 Closure in mk: heap
    t.stag:6:2-11:4 Partial_application in mk.g: heap, caller's region if res is local
    t.stag:7:2-11:4 Code in mk: heap
    t.stag:8:16-28 Box in run_global: heap
    t.stag:9:19-31 Box in run_global: heap
    val escape : ptr[box[int]]
    val f_global : box[int] @ 'm0 -> int @ _ with 'm0 <= global gc
    val mk : (box[int] @ 'm1 -> int) @ 'm0 -> <<int @ 'm3>{..'a} @ _>{..'b} @ 'm2 with portable <= 'm0 and 'm0 <= global portable gc and gc <= 'm1 and portable <= 'm3 and gc <= 'm2
    val c : <int @ 'm0>{..'a} with portable <= 'm0
    val run_nested : unit @ _ -> int @ _
    t.stag:2:13-34 Pointer in escape: heap
    t.stag:2:22-34 Box in escape: heap
    t.stag:5:2-62 Code in mk: heap
    t.stag:5:5-59 Code in c: heap
    t.stag:5:16-26 Box in run_nested: heap
    This is local, because it is allocated by [stack_] (at t.stag:6:10-29), then it is part of the value (at t.stag:6:10-29), then b is used (at t.stag:7:2-17), but must be at most global, because it is annotated global (at t.stag:3:29-35), then it is passed to a function (at t.stag:4:52-55), then its type turned out to be box[int], which has pointers, then b is used (at t.stag:4:54-55)
    val f_local : box[int] @ local -> int
    val mk : (box[int] -> int) @ portable -> <int>{b : box[int]; ..'a}
    val ok : unit -> int
    This is local, because it is allocated by [stack_] (at t.stag:8:10-29), then it is part of the value (at t.stag:8:10-29), then b is used (at t.stag:9:2-17), but must be at most global, because it is annotated global (at t.stag:3:29-35), then it is passed to a function (at t.stag:5:18-21), then its type turned out to be box[int], which has pointers, then b is used (at t.stag:5:20-21), then b is passed to the function (at t.stag:5:2-6:13), then it is passed to a function (at t.stag:6:5-10), then b is used (at t.stag:6:9-10)
    |}]
;;

let%expect_test "closures in quotes referencing portable toplevels" =
  (* A closure inside a quote referencing a portable toplevel does not capture
     the toplevel (referenced by symbol), so the closure itself stays
     [const static], while using the toplevel inside the closure body still sees
     the toplevel's own [portable] / [gc] mode. *)
  modes
    {|
let one = Int.add 1 0
let q = .< (fun (_ : unit) -> one : (unit -> int) @ const static) >.
let f = .~q
let b = Box.make 1
let q_gc = .< (fun (_ : unit) -> (b : box[int] @ portable gc) : (unit -> box[int]) @ const static) >.
let f_gc = .~q_gc
|};
  modes
    {|
let one = Int.add 1 0
let bad_const = .< fun (_ : unit) -> (one : int @ const) >.
|};
  modes
    {|
let b = Box.make 1
let bad_static = .< fun (_ : unit) -> (b : box[int] @ static) >.
|};
  [%expect
    {|
    val one : int
    val q : <unit -> int>{..'a}
    val f : unit -> int
    val b : box[int]
    val q_gc : <unit -> box[int]>{..'a}
    val f_gc : unit -> box[int]
    This is portable, because it applies a function (at t.stag:2:10-21), then one is used (at t.stag:3:37-56), but must be at most const, because it is annotated const (at t.stag:3:50-55)
    This is gc, because Box.make allocates it at run time, then the function returns it (at t.stag:2:8-18), then b is used (at t.stag:3:38-61), but must be at most static, because it is annotated static (at t.stag:3:54-60)
    |}]
;;

let%expect_test "read_only toplevels in nested quotes" =
  (* Toplevels are referenced by symbol (not lifted into quote payloads), so the
     outer code value stays [writable] while the inner value stays [read_only]. *)
  modes
    {|
let ro @ read_only = Unsafe.Raw_ptr.of_int 5
let q : <<Unsafe.Raw_ptr.t @ read_only>{..'a}>{..'b} @ writable = .< .< ro >. >.
let inner : <Unsafe.Raw_ptr.t @ read_only>{..'a} @ writable = .~q
let v : Unsafe.Raw_ptr.t @ read_only = .~inner
|};
  modes
    {|
let ro @ read_only = Unsafe.Raw_ptr.of_int 5
let q = .< .< ro >. >.
let bad : Unsafe.Raw_ptr.t @ writable = .~(.~q)
|};
  [%expect
    {|
    val ro : Unsafe.Raw_ptr.t
    val q : <<Unsafe.Raw_ptr.t @ read_only>{..'a}>{..'b}
    val inner : <Unsafe.Raw_ptr.t @ read_only>{}
    val v : Unsafe.Raw_ptr.t
    This is read_only, because it is annotated read_only (at t.stag:2:9-18), then ro is used (at t.stag:3:14-16), then the code types are unified, then it is the value of the spliced code (at t.stag:4:40-47), but must be at most writable, because it is annotated writable (at t.stag:4:29-37), then it is bound by an annotated let (at t.stag:4:29-37)
    |}]
;;

let%expect_test "implicit splice provision: portable toplevel vs non-const \
                 local"
  =
  (* A portable non-const toplevel keeps its [portable] / [gc] mode when
     implicitly provided to a splice inside a quote. *)
  modes
    {|
let q = .< (x : int @ const) >.
let x = Int.add 1 0
let bad_toplevel = .< .~q >.
|};
  modes
    {|
let q = .< (b : box[int] @ static) >.
let b = Box.make 1
let bad_toplevel_prov = .< .~q >.
|};
  (* By contrast, a portable non-const local crossing the quote lock is lifted
     to [global const static], satisfying [@ const] and [@ static]. *)
  modes
    {|
let q = .< (x : int @ const) >.
let ok_local = let x = Int.add 1 0 in .< .~q >.
let ran = .~ok_local
|};
  modes
    {|
let q = .< (b : box[int] @ static) >.
let ok_local_prov = let b = Box.make 1 in .< .~q >.
let ran = .~ok_local_prov
|};
  [%expect
    {|
    This is portable, because it applies a function (at t.stag:3:8-19), then x is used (at t.stag:2:11-28), but must be at most const, because it is annotated const (at t.stag:2:22-27)
    This is gc, because Box.make allocates it at run time, then the function returns it (at t.stag:3:8-18), then b is used (at t.stag:2:11-34), but must be at most static, because it is annotated static (at t.stag:2:27-33)
    val q : <int>{x : int @ const static; ..'a}
    val ok_local : <int>{}
    val ran : int
    val q : <box[int]>{b : box[int] @ static; ..'a}
    val ok_local_prov : <box[int]>{}
    val ran : box[int]
    |}]
;;
