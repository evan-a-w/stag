open! Import
open Source_helpers
open Mode_helpers

let round_trip source = round_trip source ~show:`Copies

let modes source =
  match signature source with
  | Ok signature -> print_string signature
  | Error errors -> List.iter errors ~f:print_endline
;;

let%expect_test "arrow modes are polymorphic" =
  modes
    {|
let ident x = x
let apply f x = f x
let const_ x y = x
let n = ident 3
let code = .<n>.
let m = Int.to_string 3
let code2 = .<m>.
|};
  [%expect
    {|
    val ident : 'a @ 'm0 -> 'a @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
    val apply : ('a @ 'm1 -> 'b @ 'm2) @ 'm0 -> ('a @ 'm4 -> 'b @ 'm5) @ 'm3 with 'm0 <= 'm3 and release(locality('m0)) <= locality('m3) and portable <= 'm1 and 'm2 <= 'm5 and stage('m4) <= stage('m1) and provenance('m4) <= provenance('m1) and meet(locality('m4), regional) <= locality('m1) and access('m4) <= access('m1) and gc <= 'm3
    val const_ : 'a @ 'm0 -> ('b @ _ -> 'a @ 'm2) @ 'm1 with 'm0 <= 'm2 and release(locality('m0)) <= locality('m2) and 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and gc <= 'm1
    val n : int
    val code : <int @ 'm0>{..'a} with portable <= 'm0
    val m : string
    val code2 : <string @ 'm0>{..'a} with nonportable gc <= 'm0
    |}]
;;

let%expect_test "instances are independent" =
  modes
    {|
let ident x = x
let a = ident 1
let b = ident (Int.to_string 3)
let qa = .<a>.
let qb = .<b>.
|};
  [%expect
    {|
    val ident : 'a @ 'm0 -> 'a @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
    val a : int
    val b : string
    val qa : <int @ 'm0>{..'a} with portable <= 'm0
    val qb : <string @ 'm0>{..'a} with nonportable gc <= 'm0
    |}]
;;

let%expect_test "annotations" =
  modes
    {|
let f (x @ portable) = .<x>.
let g : 'a @ 'm -> 'a @ 'm = fun x -> x
let h (x @ 'm) : int @ 'm = x
type t = { k : int @ portable -> int }

|};
  [%expect
    {|
    val f : 'a @ 'm0 -> <'a @ 'm2>{..'b} @ 'm1 with portable <= 'm0 and access('m0) <= access('m2) and 'm0 <= global portable gc and gc <= 'm1
    val g : 'a @ 'm0 -> 'a @ 'm0 with release(locality('m0)) <= locality('m0)
    val h : int @ 'm0 -> int @ 'm0
    type t = { k : int @ portable -> int }
    |}]
;;

let%expect_test "an arrow written without modes has the default modes" =
  (* As in a declaration: [(f : 'a -> 'a)] takes and returns global values. *)
  modes
    {|
let defaults : 'a -> 'a = fun x -> x
let poly : 'a @ 'm -> 'a @ 'n = fun x -> x
let local_arg : 'a @ local -> 'a @ local = fun x -> x
|};
  [%expect
    {|
    val defaults : 'a -> 'a
    val poly : 'a @ 'm0 -> 'a @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
    val local_arg : 'a @ local -> 'a @ local
    |}];
  modes
    {|
let defaults : 'a -> 'a = fun x -> x
let use (x @ local) = defaults x
|};
  [%expect
    {| This is regional, because it is annotated local (at t.stag:3:13-18), then x is passed to the function (at t.stag:3:22-32), then x is used (at t.stag:3:31-32), then it is passed to a function (at t.stag:3:22-32), but must be at most global, because its type is written without a mode (at t.stag:2:15-17) |}];
  modes
    {|
let poly : 'a @ 'm -> 'a @ 'n = fun x -> x
let use (x @ local) = exclave_ poly x
|};
  [%expect
    {|
    val poly : 'a @ 'm0 -> 'a @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
    val use : 'a @ 'm0 -> 'a @ 'm1 with local <= 'm0 and 'm0 <= 'm1
    |}];
  (* A parameter's function type too. *)
  modes
    {|
let apply (f : int -> int) x = f x
let use u = apply (fun (x @ local) -> x) 1
|};
  [%expect
    {|
    val apply : (int -> int) @ 'm0 -> (int @ _ -> int @ _) @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and gc <= 'm1
    val use : 'a @ _ -> int @ _
    |}];
  modes
    {|
let apply (f : string -> string) x = f x
let use (x @ local) = apply (fun y -> y) x
|};
  [%expect
    {| This is regional, because it is annotated local (at t.stag:3:13-18), then x is passed to the function (at t.stag:3:22-42), then x is used (at t.stag:3:41-42), then its type turned out to be string, which has pointers, then it is passed to a function (at t.stag:3:22-42), but must be at most global, because its type is written without a mode (at t.stag:2:15-21), then it is passed to a function (at t.stag:2:37-40), then x is used (at t.stag:2:39-40), then x is passed to the function (at t.stag:2:37-40) |}]
;;

let%expect_test "parameters used in quotes can't be embedded" =
  modes {|
let f x = .<x>.
|};
  modes {|
let g x = let h u = x in .<h>.
|};
  [%expect
    {|
    The quote can't embed x, as it may not be portable. Bind it as (x @ portable) to embed it, or write [forget x in ...] to make x a free variable of the quote
    The quote can't embed h, as it may not be portable. Bind it as (h @ portable) to embed it, or write [forget h in ...] to make h a free variable of the quote
    |}];
  modes
    {|
let f x = forget x in .<x>.
let g x = let h u = x in forget h in .<h>.
|};
  [%expect
    {|
    val f : 'a @ _ -> <'b @ 'm0>{x : 'b @ 'm1 <- _; ..'c} @ _ with 'm1 <= 'm0
    val g : 'a @ 'm0 -> <'b @ 'm2>{h : 'b @ 'm3 <- _; ..'c} @ 'm1 with stage('m0) <= stage('m1) and 'm3 <= 'm2
    |}]
;;

let%expect_test "an argument annotated portable must be" =
  modes {|
let f (x @ portable) = .<x>.
let bad = f (Int.to_string 3)
|};
  [%expect
    {| This is nonportable, because a function type fixes it, as a function is used at a type with other modes, then the function returns it (at t.stag:3:12-29), then it is passed to a function (at t.stag:3:10-29), but must be at most portable, because it is annotated portable (at t.stag:2:11-19) |}]
;;

let%expect_test "printed constraints are simplified" =
  modes
    {|
let h (x @ 'm) : int @ 'm = x
let chain f g x = f (g x)
let fixed (x @ portable) : int @ portable = x
let both (x @ portable) = x
|};
  [%expect
    {|
    val h : int @ 'm0 -> int @ 'm0
    val chain : ('a @ 'm1 -> 'b @ 'm2) @ 'm0 -> (('c @ 'm5 -> 'a @ 'm6) @ 'm4 -> ('c @ 'm8 -> 'b @ 'm9) @ 'm7) @ 'm3 with 'm0 <= 'm7 and release(locality('m0)) <= locality('m7) and 'm0 <= 'm3 and release(locality('m0)) <= locality('m3) and 'm2 <= 'm9 and 'm4 <= 'm7 and release(locality('m4)) <= locality('m7) and portable <= 'm5 and 'm6 <= 'm1 and 'm6 <= regional and stage('m8) <= stage('m5) and provenance('m8) <= provenance('m5) and meet(locality('m8), regional) <= locality('m5) and access('m8) <= access('m5) and gc <= 'm7 and gc <= 'm3
    val fixed : int @ 'm0 -> int @ 'm1 with portable <= 'm0 and 'm0 <= portable and 'm1 <= portable
    val both : 'a @ 'm0 -> 'a @ 'm1 with portable <= 'm0 and 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and 'm0 <= portable
    |}]
;;

let%expect_test "printed constraints are exact" =
  (* A field's modality: what is read is at most the record's mode met with
     [gc], on provenance. *)
  round_trip
    {|
type r2 = { x : string @@ gc; y : string }
let fx (r : r2) = r.x
let fy (r : r2) = r.y
|};
  [%expect
    {|
    let fx_copy : r2 @ 'm0 -> string @ 'm1 with stage('m0) <= stage('m1) and meet(provenance('m0), gc) <= provenance('m1) and release(locality('m0)) <= locality('m1) = fx
    let fy_copy : r2 @ 'm0 -> string @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) = fy
    |}];
  (* [exclave_]: a regional value is local in the caller. *)
  round_trip
    {|
let mk (x : ptr[int] @ local) = exclave_ stack_ (Ptr.make 1)
let pass (p : ptr[int] @ local) = exclave_ p
let wrap x = exclave_ stack_ (Ptr.make x)
|};
  [%expect
    {|
    let mk_copy : ptr[int] @ 'm0 -> ptr[int @@ _] @ 'm1 with local <= 'm0 and local nonportable gc <= 'm1 = mk
    let pass_copy : ptr[int] @ 'm0 -> ptr[int] @ 'm1 with local <= 'm0 and 'm0 <= 'm1 = pass
    let wrap_copy : 'a @ 'm0 -> ptr['a @@ 'm2] @ 'm1 with 'm0 <= 'm2 and 'm0 <= global writable and portable <= 'm2 and local nonportable gc <= 'm1 = wrap
    |}];
  (* Crossing: an [int] is the same value at every mode. *)
  round_trip
    {|
let cross (x : int) = x
let pair (x : int) (s : string) = (x, s)
let embed (x : int) = .< x >.
|};
  [%expect
    {|
    let cross_copy : int @ _ -> int @ _ = cross
    let pair_copy : int @ 'm0 -> (string @ 'm2 -> int * string @ 'm3) @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and 'm2 <= 'm3 and release(locality('m2)) <= locality('m3) and gc <= 'm1 = pair
    let embed_copy : int @ _ -> <int @ _>{..'a} @ 'm0 with gc <= 'm0 = embed
    |}];
  (* [const] is [static], and a value allocated at run time is [gc]. *)
  round_trip
    {|
let closure x = fun (y : int) -> x
let keep (s : string) = s
let pinned : string @ 'm -> string @ 'n with 'm <= const = fun s -> s
|};
  [%expect
    {|
    let closure_copy : 'a @ 'm0 -> (int @ _ -> 'a @ 'm2) @ 'm1 with 'm0 <= 'm2 and release(locality('m0)) <= locality('m2) and 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and gc <= 'm1 = closure
    let keep_copy : string @ 'm0 -> string @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) = keep
    let pinned_copy : string @ 'm0 -> string @ 'm1 with release(locality('m0)) <= locality('m1) and 'm0 <= const = pinned
    |}]
;;

let%expect_test "each written function reads back as the solver's" =
  round_trip
    {|
let diverge (u : unit) = diverge u
let meet_ : 'a @ 'm -> 'a @ 'n with meet(provenance('m), gc) <= provenance('n) = fun x -> diverge ()
let release_ : 'a @ 'm -> 'a @ 'n with release(locality('m)) <= locality('n) = fun x -> diverge ()
let nested : 'a @ 'm -> 'a @ 'n with meet(release(locality('m)), regional) <= locality('n) = fun x -> diverge ()
let static_if : 'a @ 'm -> 'a @ 'n with provenance('n) <= static_if_const(stage('m)) = fun x -> diverge ()
let const_if : 'a @ 'm -> 'a @ 'n with stage('n) <= const_if_static(provenance('m)) = fun x -> diverge ()
|};
  [%expect
    {|
    let diverge_copy : unit @ 'm0 -> 'a @ _ with portable <= 'm0 = diverge
    let meet__copy : 'a @ 'm0 -> 'a @ 'm1 with meet(provenance('m0), gc) <= provenance('m1) = meet_
    let release__copy : 'a @ 'm0 -> 'a @ 'm1 with release(locality('m0)) <= locality('m1) = release_
    let nested_copy : 'a @ 'm0 -> 'a @ 'm1 with meet(locality('m0), regional) <= locality('m1) = nested
    let static_if_copy : 'a @ 'm0 -> 'a @ 'm1 with provenance('m1) <= static_if_const(stage('m0)) = static_if
    let const_if_copy : 'a @ 'm0 -> 'a @ _ with gc <= 'm0 = const_if
    |}]
;;

let%expect_test "printed types read back as themselves" =
  round_trip
    {|
let ident x = x
let apply f x = f x
let const_ x y = x
let chain f g x = f (g x)
let f (x @ portable) = .<x>.
let g x = let h u = x in forget h in .<h>.
let h (x @ 'm) : int @ 'm = x
let fixed (x @ portable) : int @ portable = x
|};
  [%expect
    {|
    let ident_copy : 'a @ 'm0 -> 'a @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) = ident
    let apply_copy : ('a @ 'm1 -> 'b @ 'm2) @ 'm0 -> ('a @ 'm4 -> 'b @ 'm5) @ 'm3 with 'm0 <= 'm3 and release(locality('m0)) <= locality('m3) and portable <= 'm1 and 'm2 <= 'm5 and stage('m4) <= stage('m1) and provenance('m4) <= provenance('m1) and meet(locality('m4), regional) <= locality('m1) and access('m4) <= access('m1) and gc <= 'm3 = apply
    let const__copy : 'a @ 'm0 -> ('b @ _ -> 'a @ 'm2) @ 'm1 with 'm0 <= 'm2 and release(locality('m0)) <= locality('m2) and 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and gc <= 'm1 = const_
    let chain_copy : ('a @ 'm1 -> 'b @ 'm2) @ 'm0 -> (('c @ 'm5 -> 'a @ 'm6) @ 'm4 -> ('c @ 'm8 -> 'b @ 'm9) @ 'm7) @ 'm3 with 'm0 <= 'm7 and release(locality('m0)) <= locality('m7) and 'm0 <= 'm3 and release(locality('m0)) <= locality('m3) and 'm2 <= 'm9 and 'm4 <= 'm7 and release(locality('m4)) <= locality('m7) and portable <= 'm5 and 'm6 <= 'm1 and 'm6 <= regional and stage('m8) <= stage('m5) and provenance('m8) <= provenance('m5) and meet(locality('m8), regional) <= locality('m5) and access('m8) <= access('m5) and gc <= 'm7 and gc <= 'm3 = chain
    let f_copy : 'a @ 'm0 -> <'a @ 'm2>{..'b} @ 'm1 with portable <= 'm0 and access('m0) <= access('m2) and 'm0 <= global portable gc and gc <= 'm1 = f
    let g_copy : 'a @ 'm0 -> <'b @ 'm2>{h : 'b @ 'm3 <- _; ..'c} @ 'm1 with stage('m0) <= stage('m1) and 'm3 <= 'm2 = g
    let h_copy : int @ 'm0 -> int @ 'm0 = h
    let fixed_copy : int @ 'm0 -> int @ 'm1 with portable <= 'm0 and 'm0 <= portable and 'm1 <= portable = fixed
    |}]
;;

let%expect_test "annotated constraints constrain" =
  modes
    {|
let loose : 'a @ 'm -> 'a @ 'n = fun x -> x
let tight : 'a @ 'm -> 'a @ 'n with 'n <= 'm = fun x -> x
let capped : 'a @ 'm -> 'a @ 'n with 'n <= portable = fun x -> x
let ok = capped 1
|};
  [%expect
    {|
    val loose : 'a @ 'm0 -> 'a @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
    val tight : 'a @ 'm0 -> 'a @ 'm0 with release(locality('m0)) <= locality('m0)
    val capped : 'a @ 'm0 -> 'a @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and 'm1 <= portable
    val ok : int
    |}];
  modes
    {|
let capped : 'a @ 'm -> 'a @ 'n with 'n <= portable = fun x -> x
let bad = capped (Int.to_string 3)
|};
  [%expect
    {| This is nonportable, because a function type fixes it, as a function is used at a type with other modes, then the function returns it (at t.stag:3:17-34), then it is passed to a function (at t.stag:3:10-34), but must be at most portable, because it is annotated 'n <= portable (at t.stag:2:37-51), then the function returns it (at t.stag:2:63-64), then x is used (at t.stag:2:63-64), then x is passed to the function (at t.stag:2:54-64) |}];
  modes
    {|
let pinned : int @ 'm -> int @ 'n with 'n <= 'm and 'm <= const = fun x -> x
|};
  [%expect
    {| This is portable, because it is the result of a function (at t.stag:2:25-33), then it is annotated 'n <= 'm (at t.stag:2:39-47), but must be at most const, because it is annotated 'm <= const (at t.stag:2:52-63) |}];
  modes
    {|
let pinned : int @ 'm -> int @ 'n with 'n <= 'm and 'm <= portable = fun x -> x
|};
  [%expect
    {| val pinned : int @ 'm0 -> int @ 'm1 with 'm0 <= portable and 'm1 <= 'm0 |}]
;;

let%expect_test "equalities between arrows of different modes are kept" =
  modes
    {|
let f x = x
let user = .< let r = f (Int.to_string 1) in let s = String.append r "" in forget r in .<r>. >.
let pair c d = .< (.~c, .~d) >.
let both = pair user .< String.append (f "x") "" >.
let prov = .< let mut cell = "a" in let f (u : string) = cell in .~both >.
|};
  [%expect
    {|
    val f : 'a @ 'm0 -> 'a @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
    val user : <<'a @ 'm1>{r : 'a @ 'm2 <- _; ..'b} @ 'm0>{..'c} with nonportable <= 'm0 and 'm2 <= 'm1
    val pair : <'a @ 'm1>{..'b} @ 'm0 -> (<'c @ 'm4>{..'d} @ 'm3 -> <'a * 'c @ 'm6>{..'e} @ 'm5) @ 'm2 where ..'b <= {..'e}, ..'d <= {..'e} with 'm0 <= 'm5 and 'm0 <= 'm2 and 'm0 <= global and 'm1 <= 'm6 and 'm3 <= 'm5 and 'm3 <= global and 'm4 <= 'm6 and nonportable <= 'm6 and gc <= 'm5 and gc <= 'm2
    val both : <<'_a @ '_m1>{r : '_a @ '_m2 <- '_m3; ..'_b} * string @ '_m0>{cell?'_c : mut?'_d string @ '_m4 <- '_m5; f?'_e : immut (string @ '_m7 -> string @ '_m8) @ '_m6; ..'_f} where '_d => assign(cell : string @ '_m5 <= '_m9), ..'_f <= {..'_g} except [cell; f] with nonportable gc <= '_m0 and '_m2 <= '_m1 and nonportable <= '_m4 and nonportable gc <= '_m6 and nonportable <= '_m8 and '_m9 <= '_m4 and '_m9 <= '_m6 and release(locality('_m9)) <= locality('_m6) and '_m9 <= '_m8 and release(locality('_m9)) <= locality('_m8)
    val prov : <<'_a @ '_m1>{r : '_a @ '_m2 <- '_m3; ..'_b} * string @ '_m0>{..'_c} with nonportable gc <= '_m0 and '_m2 <= '_m1
    |}]
;;

let%expect_test "a parameter's mode annotation survives re-inference" =
  modes
    {|
let q = .< fun (x @ portable) -> .<x>. >.
let r = .~q
let s = .~(r 1)
|};
  [%expect
    {|
    val q : <('a @ 'm0 -> <'a @ 'm2>{..'b} @ 'm1) @ _>{..'c} with portable <= 'm0 and access('m0) <= access('m2) and 'm0 <= global portable gc and gc <= 'm1
    val r : 'a @ 'm0 -> <'a @ 'm2>{..'b} @ 'm1 with portable <= 'm0 and access('m0) <= access('m2) and 'm0 <= global portable gc and gc <= 'm1
    val s : int
    |}]
;;

let%expect_test "results of function parameters are not assumed portable" =
  modes {|
let t f = let r = f 1 in .<r>.
let u = t (Int.add 1)
|};
  [%expect
    {| The quote can't embed r, as it may not be portable. Bind it as (r @ portable) to embed it, or write [forget r in ...] to make r a free variable of the quote |}];
  modes
    {|
let b y = let w = a y in y
let a x = let r = b x in .<r>.
let c = a (Int.add 1 2)
|};
  [%expect
    {| The quote can't embed r, as it may not be portable. Bind it as (r @ portable) to embed it, or write [forget r in ...] to make r a free variable of the quote |}];
  modes
    {|
let a x = let r = b x in .<r>.
let b y = let w = a y in y
let c = a (Int.add 1 2)
|};
  [%expect
    {| The quote can't embed r, as it may not be portable. Bind it as (r @ portable) to embed it, or write [forget r in ...] to make r a free variable of the quote |}]
;;

let%expect_test "mutually recursive toplevels print constraints through each \
                 other"
  =
  round_trip {|
let a x = let r = b x in r
let b y = let w = a y in y
|};
  [%expect
    {|
    let a_copy : 'a @ 'm0 -> 'a @ 'm1 with portable <= 'm0 and 'm0 <= 'm1 and 'm0 <= global = a
    let b_copy : 'a @ 'm0 -> 'a @ 'm1 with portable <= 'm0 and 'm0 <= 'm1 and 'm0 <= global and 'm1 <= regional = b
    |}]
;;

let%expect_test "weak mode variables" =
  modes {|
let k = (fun f -> f) (fun w -> w)
let n = k 1
|};
  [%expect {|
    val k : int @ '_m0 -> int @ '_m1
    val n : int
    |}]
;;

let%expect_test "partial applications' constraints have locations" =
  modes
    {|
let make n = let mut cell = n in let f (u : int) = cell in f
let pair x y = x
let p @ portable = pair (make 1)
|};
  [%expect
    {| This is nonportable, because cell is mutable (at t.stag:2:13-60), then cell is captured by a closure (at t.stag:2:51-55), then the closure is made (at t.stag:2:33-60), then f is bound (at t.stag:2:33-60), then the function returns it (at t.stag:2:13-60), then the function returns it (at t.stag:4:24-32), then it is passed to a function (at t.stag:4:19-32), then a partial application holds it (at t.stag:3:15-16), then the partial application is made (at t.stag:3:15-16), then the function returns it (at t.stag:4:19-32), but must be at most portable, because it is annotated portable (at t.stag:4:8-16), then it is bound by an annotated let (at t.stag:4:8-16) |}]
;;

let%expect_test "annotations on uses bound the variable's mode" =
  modes
    {|
let cap x = (x @ portable)
let cap_with (x : string) = (x : string @ 'm with 'm <= portable)
let same (x @ 'm) = let y = (x @ 'm) in y
|};
  [%expect
    {|
    val cap : 'a @ 'm0 -> 'a @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and 'm0 <= portable
    val cap_with : string @ 'm0 -> string @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and 'm0 <= portable
    val same : 'a @ 'm0 -> 'a @ 'm1 with portable <= 'm0 and 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
    |}];
  modes {|
let bad = let mut c = 1 in (c @ portable)
|};
  [%expect
    {| This is nonportable, because c is mutable (at t.stag:2:27-41), but must be at most portable, because it is annotated portable (at t.stag:2:32-40) |}];
  modes {|
let bad = cap (Int.to_string 3)
let cap x = (x @ portable)
|};
  [%expect
    {| This is nonportable, because a function type fixes it, as a function is used at a type with other modes, then the function returns it (at t.stag:2:14-31), then it is passed to a function (at t.stag:2:10-31), but must be at most portable, because it is annotated portable (at t.stag:3:17-25), then x is used (at t.stag:3:12-26), then x is passed to the function (at t.stag:3:12-26) |}]
;;

let%expect_test "a let mut's mode bounds the values it holds" =
  modes {|
let ok u = let mut x @ portable = "a" in x <- "b"; x
|};
  [%expect {| val ok : 'a @ _ -> string @ 'm0 with nonportable <= 'm0 |}];
  modes {|
let bad u = let mut x @ const = "a" in x <- Int.to_string 3; x
|};
  [%expect
    {| This is nonportable, because a function type fixes it, as a function is used at a type with other modes, then the function returns it (at t.stag:2:44-59), then it is assigned to x (at t.stag:2:39-59), but must be at most const, because it is annotated const (at t.stag:2:24-29) |}];
  modes
    {|
let mut counter @ const = 0
let bump u = counter <- Int.add counter 1
|};
  [%expect
    {| This is portable, because it applies a function (at t.stag:3:24-41), then it is assigned to counter (at t.stag:3:13-41), but must be at most const, because it is annotated const (at t.stag:2:18-23) |}];
  modes {|
let mut counter @ portable = Int.to_string 3
|};
  [%expect
    {| This is nonportable, because a function type fixes it, as a function is used at a type with other modes, then the function returns it (at t.stag:2:29-44), but must be at most portable, because it is annotated portable (at t.stag:2:18-26), then it initializes counter (at t.stag:2:29-44) |}]
;;

let%expect_test "use and let mut annotations survive re-inference" =
  modes
    {|
let q = .< fun x -> (x @ portable) >.
let r = .~q
let q2 = .< fun x -> let mut c @ portable = "a" in c <- x; c >.
let r2 = .~q2
|};
  [%expect
    {|
    val q : <('a @ 'm0 -> 'a @ 'm1) @ _>{..'b} with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and 'm0 <= portable
    val r : 'a @ 'm0 -> 'a @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and 'm0 <= portable
    val q2 : <(string @ 'm0 -> string @ 'm1) @ _>{..'a} with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and 'm0 <= portable and nonportable <= 'm1
    val r2 : string @ 'm0 -> string @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and 'm0 <= portable and nonportable <= 'm1
    |}]
;;

let%expect_test "provenance bounds read back" =
  round_trip
    {|
let ext (x : string) = let y @ external = x in y
let p = Ptr.make "a"
let store (s : string) = p.* <- s
let keep (s : string) = let y @ static = s in y
let in_ptr u = Ptr.make (ext "a")
let k (a : int) (b : int) = a
let captures (s : string) = fun (v : int) -> s
let closed u = fun (v : int) -> 1
let ints (q : ptr[int]) = q.* <- 1
let strings (q : ptr[string]) (s : string) = q.* <- s
let get_any (p : ptr['a @@ 'm]) = p.*
let id_cell (p : ptr['a @@ 'm]) = p
let static_cell : ptr[string @@ static] = Ptr.make "a"
let ext_cell : ptr[string @@ external] = Ptr.make "a"
let swap_any p q = let v = p.* in p.* <- q.*; q.* <- v
|};
  [%expect
    {|
    let ext_copy : string @ 'm0 -> string @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and external <= 'm1 = ext
    let p_copy : ptr[string] = p
    let store_copy : string @ 'm0 -> unit @ _ with 'm0 <= global gc = store
    let keep_copy : string @ 'm0 -> string @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and 'm0 <= static = keep
    let in_ptr_copy : 'a @ _ -> ptr[string @@ 'm1] @ 'm0 with external <= 'm1 and nonportable gc <= 'm0 = in_ptr
    let k_copy : int @ 'm0 -> (int @ _ -> int @ _) @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and gc <= 'm1 = k
    let captures_copy : string @ 'm0 -> (int @ _ -> string @ 'm2) @ 'm1 with 'm0 <= 'm2 and release(locality('m0)) <= locality('m2) and 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and gc <= 'm1 = captures
    let closed_copy : 'a @ 'm0 -> (int @ _ -> int @ _) @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and gc <= 'm1 = closed
    let ints_copy : ptr[int] @ 'm0 -> unit @ _ with 'm0 <= writable = ints
    let strings_copy : ptr[string] @ 'm0 -> (string @ 'm2 -> unit @ _) @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and 'm0 <= writable and 'm2 <= global gc and gc <= 'm1 = strings
    let get_any_copy : ptr['a @@ 'm1] @ 'm0 -> 'a @ 'm2 with access('m0) <= access('m2) and 'm1 <= 'm2 = get_any
    let id_cell_copy : ptr['a @@ 'm1] @ 'm0 -> ptr['a @@ 'm1] @ 'm2 with 'm0 <= 'm2 and release(locality('m0)) <= locality('m2) = id_cell
    let static_cell_copy : ptr[string @@ static] = static_cell
    let ext_cell_copy : ptr[string @@ external] = ext_cell
    let swap_any_copy : ptr['a @@ 'm1] @ 'm0 -> (ptr['a @@ 'm1] @ 'm3 -> unit @ _) @ 'm2 with 'm0 <= 'm2 and release(locality('m0)) <= locality('m2) and 'm0 <= writable and portable <= 'm1 and 'm3 <= writable and gc <= 'm2 = swap_any
    |}]
;;

let%expect_test "an arrow's result is never const" =
  modes {|
let f : int -> int @ const = fun (x : int) -> 1
|};
  [%expect {| This mode is invalid: the result of a function is never const |}];
  modes {|
let g (h : int -> int @ 'm with 'm <= const) = h
|};
  [%expect
    {| This is portable, because it is the result of a function (at t.stag:2:18-26), but must be at most const, because it is annotated 'm <= const (at t.stag:2:32-43) |}];
  modes {|
type t = { f : int -> int @ const }
|};
  [%expect {| This mode is invalid: the result of a function is never const |}];
  modes {|
type t = { f : int @ const -> int @ portable }
|};
  [%expect {| type t = { f : int @ const static -> int @ portable } |}]
;;

let%expect_test "a relation between variables is on every axis, or on the one \
                 named"
  =
  (* Through [through_all], [f]'s result is as external as its argument, so the
     result is [external]; through [through_stage], it need not be. *)
  modes
    {|
let ext (x : string) = let y @ external = x in y
let through_all (f : string @ 'm -> string @ 'n with 'm <= 'n) (x : string) = f (ext x)
let through_stage (f : string @ 'm -> string @ 'n with stage('m) <= stage('n)) (x : string) = f (ext x)
|};
  [%expect
    {|
    val ext : string @ 'm0 -> string @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and external <= 'm1
    val through_all : (string @ 'm1 -> string @ 'm2) @ 'm0 -> (string @ 'm4 -> string @ 'm5) @ 'm3 with 'm0 <= 'm3 and release(locality('m0)) <= locality('m3) and external <= 'm1 and 'm1 <= 'm2 and 'm2 <= 'm5 and 'm4 <= 'm1 and 'm4 <= global and gc <= 'm3
    val through_stage : (string @ 'm1 -> string @ 'm2) @ 'm0 -> (string @ 'm4 -> string @ 'm5) @ 'm3 with 'm0 <= 'm3 and release(locality('m0)) <= locality('m3) and external <= 'm1 and stage('m1) <= stage('m2) and 'm2 <= 'm5 and 'm4 <= 'm1 and 'm4 <= global and gc <= 'm3
    |}]
;;

let%expect_test "relations on some axes read back" =
  round_trip
    {|
let pick (x : string) (y : string) = let z @ external = y in x
let ext (x : string) = let y @ external = x in y
let through_stage (f : string @ 'm -> string @ 'n with stage('m) <= stage('n)) (x : string) = f (ext x)
let fixed_stage u = Int.to_string 1
let fixed_and_related (x : string) = let y @ nonportable = x in y
let local_closure (x @ local) = exclave_ stack_ (fun (u : int) -> x)
let apply f x = f x
|};
  [%expect
    {|
    let pick_copy : string @ 'm0 -> (string @ 'm2 -> string @ 'm3) @ 'm1 with 'm0 <= 'm3 and release(locality('m0)) <= locality('m3) and 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and stage('m2) <= stage('m3) and gc <= 'm1 = pick
    let ext_copy : string @ 'm0 -> string @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and external <= 'm1 = ext
    let through_stage_copy : (string @ 'm1 -> string @ 'm2) @ 'm0 -> (string @ 'm4 -> string @ 'm5) @ 'm3 with 'm0 <= 'm3 and release(locality('m0)) <= locality('m3) and external <= 'm1 and stage('m1) <= stage('m2) and 'm2 <= 'm5 and 'm4 <= 'm1 and 'm4 <= global and gc <= 'm3 = through_stage
    let fixed_stage_copy : 'a @ _ -> string @ 'm0 with nonportable gc <= 'm0 = fixed_stage
    let fixed_and_related_copy : string @ 'm0 -> string @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and nonportable <= 'm1 = fixed_and_related
    let local_closure_copy : 'a @ 'm0 -> (int @ _ -> 'a @ 'm2) @ 'm1 with local <= 'm0 and 'm0 <= 'm2 and 'm0 <= 'm1 and gc <= 'm1 = local_closure
    let apply_copy : ('a @ 'm1 -> 'b @ 'm2) @ 'm0 -> ('a @ 'm4 -> 'b @ 'm5) @ 'm3 with 'm0 <= 'm3 and release(locality('m0)) <= locality('m3) and portable <= 'm1 and 'm2 <= 'm5 and stage('m4) <= stage('m1) and provenance('m4) <= provenance('m1) and meet(locality('m4), regional) <= locality('m1) and access('m4) <= access('m1) and gc <= 'm3 = apply
    |}]
;;

let big_apply n =
  let args = List.init n ~f:(sprintf "a%d") |> String.concat ~sep:" " in
  sprintf "let big f %s = f %s" args args
;;

(* Printing checks itself exact, so a large signature printing at all is
   correct; a smaller one is compared through annotations. *)
let%expect_test "printing: a large higher-order function" =
  round_trip (big_apply 4);
  [%expect
    {| let big_copy : ('a @ 'm1 -> ('b @ 'm2 -> ('c @ 'm3 -> ('d @ 'm4 -> 'e @ 'm5) @ _) @ _) @ _) @ 'm0 -> ('a @ 'm7 -> ('b @ 'm9 -> ('c @ 'm11 -> ('d @ 'm13 -> 'e @ 'm14) @ 'm12) @ 'm10) @ 'm8) @ 'm6 with 'm0 <= 'm12 and release(locality('m0)) <= locality('m12) and 'm0 <= 'm10 and release(locality('m0)) <= locality('m10) and 'm0 <= 'm8 and release(locality('m0)) <= locality('m8) and 'm0 <= 'm6 and release(locality('m0)) <= locality('m6) and portable <= 'm1 and portable <= 'm2 and portable <= 'm3 and portable <= 'm4 and 'm5 <= 'm14 and stage('m7) <= stage('m1) and provenance('m7) <= provenance('m1) and meet(locality('m7), regional) <= locality('m1) and access('m7) <= access('m1) and 'm7 <= 'm12 and release(locality('m7)) <= locality('m12) and 'm7 <= 'm10 and release(locality('m7)) <= locality('m10) and 'm7 <= 'm8 and release(locality('m7)) <= locality('m8) and stage('m9) <= stage('m2) and provenance('m9) <= provenance('m2) and meet(locality('m9), regional) <= locality('m2) and access('m9) <= access('m2) and 'm9 <= 'm12 and release(locality('m9)) <= locality('m12) and 'm9 <= 'm10 and release(locality('m9)) <= locality('m10) and stage('m11) <= stage('m3) and provenance('m11) <= provenance('m3) and meet(locality('m11), regional) <= locality('m3) and access('m11) <= access('m3) and 'm11 <= 'm12 and release(locality('m11)) <= locality('m12) and stage('m13) <= stage('m4) and provenance('m13) <= provenance('m4) and meet(locality('m13), regional) <= locality('m4) and access('m13) <= access('m4) and gc <= 'm12 and gc <= 'm10 and gc <= 'm8 and gc <= 'm6 = big |}];
  let checked =
    Result.ok_or_failwith
      (Result.map_error (checked (big_apply 40)) ~f:(String.concat ~sep:"\n"))
  in
  let printed = signature_string checked in
  print_s
    [%message
      (String.substr_index_all printed ~may_overlap:false ~pattern:" and "
       |> List.length
       : int)];
  [%expect
    {|
    ( "(String.substr_index_all printed ~may_overlap:false ~pattern:\" and \") |>\
     \n  List.length" 1880)
    |}]
;;

let%expect_test "crossing is decided once the type is known" =
  (* [c]'s type is only known after it is bound: then it crosses, so [g]'s
     result is unrelated to [compare]'s, unlike [g2]'s, whose [c] is never known
     to cross. *)
  modes
    {|
let g compare k k2 =
  let c = compare k k2 in
  match Int.equal c 0 with
  | true -> c
  | false -> 0
let g2 compare k k2 = let c = compare k k2 in c
let global_int (x @ local) = let c = x in let r @ global = c in Int.add r 1
|};
  [%expect
    {|
    val g : ('a @ 'm1 -> ('b @ 'm2 -> int @ _) @ _) @ 'm0 -> ('a @ 'm4 -> ('b @ 'm6 -> int @ _) @ 'm5) @ 'm3 with 'm0 <= 'm5 and release(locality('m0)) <= locality('m5) and 'm0 <= 'm3 and release(locality('m0)) <= locality('m3) and portable <= 'm1 and portable <= 'm2 and stage('m4) <= stage('m1) and provenance('m4) <= provenance('m1) and meet(locality('m4), regional) <= locality('m1) and access('m4) <= access('m1) and 'm4 <= 'm5 and release(locality('m4)) <= locality('m5) and stage('m6) <= stage('m2) and provenance('m6) <= provenance('m2) and meet(locality('m6), regional) <= locality('m2) and access('m6) <= access('m2) and gc <= 'm5 and gc <= 'm3
    val g2 : ('a @ 'm1 -> ('b @ 'm2 -> 'c @ 'm3) @ _) @ 'm0 -> ('a @ 'm5 -> ('b @ 'm7 -> 'c @ 'm8) @ 'm6) @ 'm4 with 'm0 <= 'm6 and release(locality('m0)) <= locality('m6) and 'm0 <= 'm4 and release(locality('m0)) <= locality('m4) and portable <= 'm1 and portable <= 'm2 and 'm3 <= 'm8 and release(locality('m3)) <= locality('m8) and 'm3 <= regional and stage('m5) <= stage('m1) and provenance('m5) <= provenance('m1) and meet(locality('m5), regional) <= locality('m1) and access('m5) <= access('m1) and 'm5 <= 'm6 and release(locality('m5)) <= locality('m6) and stage('m7) <= stage('m2) and provenance('m7) <= provenance('m2) and meet(locality('m7), regional) <= locality('m2) and access('m7) <= access('m2) and gc <= 'm6 and gc <= 'm4
    val global_int : int @ 'm0 -> int @ _ with local <= 'm0
    |}];
  (* Found not to cross: the error is reported then. *)
  modes
    {|
let global_ptr (x @ local) = let c = x in let r @ global = c in Int.add r.* 1
|};
  [%expect
    {| This is regional, because it is annotated local (at t.stag:2:20-25), then x is passed to the function (at t.stag:2:29-77), then x is used (at t.stag:2:37-38), then its type turned out to be ptr['_a], which has pointers, then c is used (at t.stag:2:59-60), but must be at most global, because it is annotated global (at t.stag:2:50-56), then it is bound by an annotated let (at t.stag:2:50-56) |}];
  (* Generalizing a let decides only the layouts of its own type variables, so
     the unrelated [id] doesn't decide whether [r] crosses: both are accepted. *)
  modes
    {|
let flushed (x @ local) =
  let r @ global = x in
  let id y = y in
  Int.add r 1
|};
  [%expect {| val flushed : int @ 'm0 -> int @ _ with local <= 'm0 |}];
  modes
    {|
let not_flushed (x @ local) =
  let r @ global = x in
  let n = Int.add r 1 in
  let id y = y in
  n
|};
  [%expect {| val not_flushed : int @ 'm0 -> int @ _ with local <= 'm0 |}];
  (* A crossing inside a generalized let, of a type of the enclosing scope only
     known after it, is decided when it is known: the order doesn't matter. *)
  modes
    {|
let late (x @ local) =
  let f u = let r @ global = x in r in
  Int.add (f ()) 1
|};
  [%expect {| val late : int @ 'm0 -> int @ _ with local <= 'm0 |}]
;;

let%expect_test "meets of mode variables" =
  round_trip
    {|
let diverge (u : unit) = diverge u
let meet_all : 'a @ 'm -> 'a @ 'n -> 'a @ 'o with meet('m, 'n) <= 'o = fun x y -> diverge ()
let meet_stage : 'a @ 'm -> 'a @ 'n -> 'a @ 'o with meet(stage('m), stage('n)) <= stage('o) = fun x y -> diverge ()
let use_meet x = meet_all x 1
|};
  [%expect
    {|
    let diverge_copy : unit @ 'm0 -> 'a @ _ with portable <= 'm0 = diverge
    let meet_all_copy : 'a @ 'm0 -> 'a @ 'm1 -> 'a @ 'm2 with 'm0 <= global gc and meet(stage('m0), stage('m1)) <= stage('m2) and meet(provenance('m0), provenance('m1)) <= provenance('m2) and meet(access('m0), access('m1)) <= access('m2) = meet_all
    let meet_stage_copy : 'a @ 'm0 -> 'a @ 'm1 -> 'a @ 'm2 with 'm0 <= global gc and meet(stage('m0), stage('m1)) <= stage('m2) = meet_stage
    let use_meet_copy : int @ _ -> int @ _ = use_meet
    |}];
  let errors source =
    match Or_error.try_with (fun () -> Mode_helpers.located_errors source) with
    | Error error -> print_s [%sexp (error : Error.t)]
    | Ok (Ok ()) -> print_endline "ok"
    | Ok (Error errors) ->
      List.iter errors ~f:(fun (loc, message) ->
        printf "%s: %s\n" (Loc.to_string loc) message)
  in
  let meet_all =
    {|
let diverge (u : unit) = diverge u
let meet_all : 'a @ 'm -> 'a @ 'n -> 'a @ 'o with meet('m, 'n) <= 'o = fun x y -> diverge ()
|}
  in
  errors
    {|let bad : 'a @ 'm -> 'a @ 'n with meet(stage('m), provenance('n)) <= stage('n) = fun x -> x|};
  errors
    {|let bad : 'a @ 'm -> 'a @ 'n with meet('m, 'n) <= portable = fun x -> x|};
  errors {|let bad : 'a @ 'm -> 'a @ 'n with 'n <= meet('m, 'n) = fun x -> x|};
  errors
    (meet_all
     ^ {|let ok_ (x : string @ nonportable) (y : string @ nonportable) : string @ nonportable = meet_all x y|}
    );
  errors
    (meet_all
     ^ {|let not_ok (x : string @ nonportable) (y : string @ nonportable) : string @ portable = meet_all x y|}
    );
  errors
    (meet_all
     ^ {|let ok_one (x : string @ portable) (y : string @ nonportable) : string @ portable = meet_all x y|}
    );
  [%expect
    {|
    "t.stag:1:34-78: `meet(...)` of terms meets variables on one axis, as in `meet(stage('m), stage('n))`, or on every axis, as in `meet('m, 'n) <= 'o`"
    "t.stag:1:34-58: `meet(...)` of terms meets variables on one axis, as in `meet(stage('m), stage('n))`, or on every axis, as in `meet('m, 'n) <= 'o`"
    "t.stag:1:34-52: `meet(...)` is only on the left of `<=`"
    ok
    t.stag:4:87-99: This is nonportable, because it is annotated nonportable (at t.stag:4:52-63), then y is passed to the function (at t.stag:4:87-99), then y is used (at t.stag:4:98-99), then it is passed to a function (at t.stag:4:87-99), then it is annotated meet('m, 'n) <= 'o (at t.stag:3:55-68), then the function returns it, by a tail call (at t.stag:4:87-99), but must be at most portable, because it is annotated portable (at t.stag:4:76-84)
    ok
    |}]
;;

let%expect_test "meets print exactly" =
  round_trip
    {|
let diverge (u : unit) = diverge u
let meet3 : 'a @ 'm -> 'a @ 'n -> 'a @ 'k -> 'a @ 'o with meet('m, 'n) <= 'p and meet('p, 'k) <= 'o = fun x y z -> diverge ()
let meet_via : ('a @ 'm -> 'a @ 'n -> unit -> 'a @ 'o) with meet('m, 'n) <= 'p and 'p <= 'o = fun x y u -> diverge ()
let meet_fn (f : 'a @ 'm -> 'a @ 'n -> unit -> 'a @ 'o with meet('m, 'n) <= 'o) = f
let meet_loc : 'a @ 'm -> 'a @ 'n -> unit -> 'a @ 'o with meet(locality('m), locality('n)) <= locality('o) and meet(access('m), access('n)) <= access('o) = fun x y u -> diverge ()
let use_meet3 x y = meet3 x y "s"
let fixed (x : string @ portable) (y : string) = meet3 x y x
|};
  [%expect
    {|
    let diverge_copy : unit @ 'm0 -> 'a @ _ with portable <= 'm0 = diverge
    let meet3_copy : 'a @ 'm0 -> 'a @ 'm1 -> 'a @ 'm2 -> 'a @ 'm3 with 'm0 <= global gc and 'm1 <= global gc and meet(stage('m0), stage('m1), stage('m2)) <= stage('m3) and meet(provenance('m0), provenance('m1), provenance('m2)) <= provenance('m3) and meet(access('m0), access('m1), access('m2)) <= access('m3) = meet3
    let meet_via_copy : 'a @ 'm0 -> 'a @ 'm1 -> unit -> 'a @ 'm2 with 'm0 <= global gc and 'm1 <= global gc and meet(stage('m0), stage('m1)) <= stage('m2) and meet(provenance('m0), provenance('m1)) <= provenance('m2) and meet(access('m0), access('m1)) <= access('m2) = meet_via
    let meet_fn_copy : ('a @ 'm1 -> 'a @ 'm2 -> unit -> 'a @ 'm3) @ 'm0 -> ('a @ 'm1 -> 'a @ 'm2 -> unit -> 'a @ 'm3) @ 'm4 with 'm0 <= 'm4 and release(locality('m0)) <= locality('m4) and meet('m1, 'm2) <= 'm3 = meet_fn
    let meet_loc_copy : 'a @ 'm0 -> 'a @ 'm1 -> unit -> 'a @ 'm2 with 'm0 <= global gc and 'm1 <= global gc and meet(access('m0), access('m1)) <= access('m2) = meet_loc
    let use_meet3_copy : string @ 'm0 -> (string @ 'm2 -> string @ _) @ 'm1 with 'm0 <= 'm1 and 'm0 <= global gc and 'm2 <= global gc and gc <= 'm1 = use_meet3
    let fixed_copy : string @ 'm0 -> (string @ 'm2 -> string @ 'm3) @ 'm1 with portable <= 'm0 and 'm0 <= global portable gc and 'm2 <= global gc and meet(provenance('m0), provenance('m2)) <= provenance('m3) and gc <= 'm1 = fixed
    |}]
;;

let%expect_test "meets of more than two variables" =
  Mode_helpers.round_trip
    {|
let diverge (u : unit) = diverge u
let meet3 : 'a @ 'm -> 'a @ 'n -> 'a @ 'k -> 'a @ 'o with meet('m, 'n, 'k) <= 'o = fun x y z -> diverge ()
let meet3_stage : 'a @ 'm -> 'a @ 'n -> 'a @ 'k -> 'a @ 'o with meet(stage('m), stage('n), stage('k)) <= stage('o) = fun x y z -> diverge ()
let meet4 : 'a @ 'm -> 'a @ 'n -> 'a @ 'k -> 'a @ 'l -> 'a @ 'o with meet('m, 'n, 'k, 'l) <= 'o = fun x y z w -> diverge ()
let nested : 'a @ 'm -> 'a @ 'n -> 'a @ 'k -> 'a @ 'o with meet(meet('m, 'n), 'k) <= 'o = fun x y z -> diverge ()
let use x y z = meet3 x y z
let bounded : 'a @ 'm -> 'a @ 'n -> 'a @ 'k -> 'a @ 'o with meet('m, 'n, 'k) <= 'o and 'o <= static = fun x y z -> diverge ()
let meet_portable : 'a @ 'm -> 'a @ 'n -> 'a @ 'o -> unit with meet('m, 'n) <= 'p and meet(stage('p), portable) <= stage('o) = fun x y z -> diverge ()
let disjunction : 'a @ 'm -> 'a @ 'n -> 'a @ 'o with meet('m, 'n) <= 'p and 'p <= static and 'p <= 'o = fun x y -> diverge ()
let meet7 : 'a @ 'b -> 'a @ 'c -> 'a @ 'd -> 'a @ 'e -> 'a @ 'f -> 'a @ 'g -> 'a @ 'h -> 'a @ 'o with meet('b, 'c, 'd, 'e, 'f, 'g, 'h) <= 'o = fun b c d e f g h -> diverge ()
let two_meets : 'x @ 'a -> 'x @ 'b -> 'x @ 'c -> 'x @ 'd -> 'x @ 'e with meet('b, 'a) <= 'e and meet('c, 'b) <= 'r and 'e <= 'c and 'c <= 'q and 'r <= 'a = fun a b c d -> diverge ()
|}
    ~show:`Signature;
  [%expect
    {|
    val diverge : unit @ 'm0 -> 'a @ _ with portable <= 'm0
    val meet3 : 'a @ 'm0 -> 'a @ 'm1 -> 'a @ 'm2 -> 'a @ 'm3 with 'm0 <= global gc and 'm1 <= global gc and meet(stage('m0), stage('m1), stage('m2)) <= stage('m3) and meet(provenance('m0), provenance('m1), provenance('m2)) <= provenance('m3) and meet(access('m0), access('m1), access('m2)) <= access('m3)
    val meet3_stage : 'a @ 'm0 -> 'a @ 'm1 -> 'a @ 'm2 -> 'a @ 'm3 with 'm0 <= global gc and 'm1 <= global gc and meet(stage('m0), stage('m1), stage('m2)) <= stage('m3)
    val meet4 : 'a @ 'm0 -> 'a @ 'm1 -> 'a @ 'm2 -> 'a @ 'm3 -> 'a @ 'm4 with 'm0 <= global gc and 'm1 <= global gc and 'm2 <= global gc and meet(stage('m0), stage('m1), stage('m2), stage('m3)) <= stage('m4) and meet(provenance('m0), provenance('m1), provenance('m2), provenance('m3)) <= provenance('m4) and meet(access('m0), access('m1), access('m2), access('m3)) <= access('m4)
    val nested : 'a @ 'm0 -> 'a @ 'm1 -> 'a @ 'm2 -> 'a @ 'm3 with 'm0 <= global gc and 'm1 <= global gc and meet(stage('m0), stage('m1), stage('m2)) <= stage('m3) and meet(provenance('m0), provenance('m1), provenance('m2)) <= provenance('m3) and meet(access('m0), access('m1), access('m2)) <= access('m3)
    val use : 'a @ 'm0 -> ('a @ 'm2 -> ('a @ 'm4 -> 'a @ 'm5) @ 'm3) @ 'm1 with 'm0 <= 'm3 and 'm0 <= 'm1 and 'm0 <= global gc and 'm2 <= 'm3 and 'm2 <= global gc and meet(stage('m0), stage('m2), stage('m4)) <= stage('m5) and meet(provenance('m0), provenance('m2), provenance('m4)) <= provenance('m5) and meet(access('m0), access('m2), access('m4)) <= access('m5) and gc <= 'm3 and gc <= 'm1
    val bounded : 'a @ 'm0 -> 'a @ 'm1 -> 'a @ 'm2 -> 'a @ 'm3 with 'm0 <= global gc and 'm1 <= global gc and 'm3 <= static and meet(stage('m0), stage('m1), stage('m2)) <= stage('m3) and meet(provenance('m0), provenance('m1), provenance('m2)) <= provenance('m3) and meet(access('m0), access('m1), access('m2)) <= access('m3)
    val meet_portable : 'a @ 'm0 -> 'a @ 'm1 -> 'a @ 'm2 -> unit with 'm0 <= global gc and 'm1 <= global gc and meet(stage('m3), portable) <= stage('m2) and meet(stage('m0), stage('m1)) <= stage('m3) and meet(provenance('m0), provenance('m1)) <= provenance('m3) and meet(access('m0), access('m1)) <= access('m3)
    val disjunction : 'a @ 'm0 -> 'a @ 'm1 -> 'a @ 'm2 with 'm0 <= global gc and stage('m3) <= stage('m2) and access('m3) <= access('m2) and 'm3 <= static and meet(stage('m0), stage('m1)) <= stage('m3) and meet(provenance('m0), provenance('m1)) <= provenance('m3) and meet(access('m0), access('m1)) <= access('m3)
    val meet7 : 'a @ 'm0 -> 'a @ 'm1 -> 'a @ 'm2 -> 'a @ 'm3 -> 'a @ 'm4 -> 'a @ 'm5 -> 'a @ 'm6 -> 'a @ 'm7 with 'm0 <= global gc and 'm1 <= global gc and 'm2 <= global gc and 'm3 <= global gc and 'm4 <= global gc and 'm5 <= global gc and meet(stage('m0), stage('m1), stage('m2), stage('m3), stage('m4), stage('m5), stage('m6)) <= stage('m7) and meet(provenance('m0), provenance('m1), provenance('m2), provenance('m3), provenance('m4), provenance('m5), provenance('m6)) <= provenance('m7) and meet(access('m0), access('m1), access('m2), access('m3), access('m4), access('m5), access('m6)) <= access('m7)
    val two_meets : 'a @ 'm0 -> 'a @ 'm1 -> 'a @ 'm2 -> 'a @ _ -> 'a @ 'm3 with 'm0 <= global gc and meet(stage('m1), stage('m2)) <= stage('m0) and meet(provenance('m1), provenance('m2)) <= provenance('m0) and meet(access('m1), access('m2)) <= access('m0) and 'm1 <= global gc and 'm2 <= global gc and 'm3 <= 'm2 and meet(stage('m0), stage('m1)) <= stage('m3) and meet(provenance('m0), provenance('m1)) <= provenance('m3) and meet(access('m0), access('m1)) <= access('m3)
    |}]
;;

let%expect_test "a meet below its other argument bounds a variable as an edge \
                 does"
  =
  (* The solver keeps the meet, so [Mode.Var.Node.upper] of ['e] is above the
     points raising it to succeeds at. *)
  Mode_helpers.round_trip
    {|
let diverge (u : unit) = diverge u
let via_var : 'x @ 'a -> 'x @ 'd -> 'x @ 'e with meet('e, 'd) <= 'p and 'p <= 'a and 'e <= 'd = fun a d -> diverge ()
let via_gc : 'x @ 'a -> 'x @ 'd -> 'x @ 'e with meet('e, 'd) <= 'p and 'p <= gc and 'e <= 'd = fun a d -> diverge ()
let arg_below : 'x @ 'a -> 'x @ 'd -> 'x @ 'e with meet('a, 'd) <= 'p and 'p <= gc and 'a <= 'd = fun a d -> diverge ()
let direct : 'x @ 'a -> 'x @ 'd -> 'x @ 'e with meet('e, 'd) <= 'a and 'e <= 'd = fun a d -> diverge ()
|}
    ~show:`Signature;
  [%expect
    {|
    val diverge : unit @ 'm0 -> 'a @ _ with portable <= 'm0
    val via_var : 'a @ 'm0 -> 'a @ 'm1 -> 'a @ 'm2 with 'm0 <= global gc and 'm2 <= 'm0 and 'm2 <= 'm1
    val via_gc : 'a @ 'm0 -> 'a @ 'm1 -> 'a @ 'm2 with 'm0 <= global gc and 'm2 <= 'm1 and 'm2 <= gc
    val arg_below : 'a @ 'm0 -> 'a @ 'm1 -> 'a @ _ with 'm0 <= 'm1 and 'm0 <= global gc
    val direct : 'a @ 'm0 -> 'a @ 'm1 -> 'a @ 'm2 with 'm0 <= global gc and 'm2 <= 'm0 and 'm2 <= 'm1
    |}]
;;

let%expect_test "eliminating a meet keeps its result's bounds and cycles" =
  Mode_helpers.round_trip
    {|
type box['p : mode] = { v : string @@ 'p }
let diverge (u : unit) = diverge u
let bounded_result : box['m3] @ 'm2 -> 'a @ 'm0 -> 'a @ 'm4 with meet('m2, 'm4) <= 'm3 and 'm3 <= regional = fun x -> diverge ()
let self_raise : ptr['a @@ 'm1] @ 'm0 -> 'a @ 'm2 with 'm2 <= 'm1 and release(locality('m1)) <= locality('m0) and 'm0 <= 'm1 and meet('m0, 'm1) <= 'm1 and meet(locality('m2), locality('m1)) <= locality('m1) = fun x -> diverge ()
let raises_itself : ptr['a @@ 'm0] @ 'm1 -> ('a @ 'm2 -> unit @ 'm3) @ 'm4 with meet('m0, 'm3) <= 'm2 and meet('m3, 'm2) <= 'm0 and release(locality('m0)) <= locality('m0) = fun x -> diverge ()
|}
    ~show:`Signature;
  [%expect
    {|
    type box['m0 : mode] = { v : string @@ 'm0 }
    val diverge : unit @ 'm0 -> 'a @ _ with portable <= 'm0
    val bounded_result : box['m1] @ 'm0 -> 'a @ _ -> 'a @ 'm2 with 'm1 <= regional and meet('m0, 'm2) <= 'm1
    val self_raise : ptr['a @@ 'm1] @ 'm0 -> 'a @ 'm2 with release(locality('m0)) <= locality('m0) and 'm0 <= 'm1 and release(locality('m2)) <= locality('m0) and 'm2 <= 'm1
    val raises_itself : ptr['a @@ 'm0] @ _ -> ('a @ 'm1 -> unit @ 'm2) @ _ with release(locality('m0)) <= locality('m0) and meet('m1, 'm2) <= 'm0 and meet('m0, 'm2) <= 'm1
    |}]
;;

let%expect_test "meet as a mode argument" =
  let round_trip source = Mode_helpers.round_trip source ~show:`Signature in
  round_trip
    {|
let diverge (u : unit) = diverge u
let at (p : ptr['s @@ 'm]) (o : offset['s, 'a, 'n]) : ptr['a @@ meet('m, 'n)] = &p.*.@o
let at2 p o = &p.*.@o
let pair (p : ptr['a @@ 'm]) (q : ptr['a @@ 'n]) : ptr['a @@ meet('m, 'n)] * ptr['a @@ meet('m, 'n)] = diverge ()
|};
  [%expect
    {|
    val diverge : unit @ 'm0 -> 'a @ _ with portable <= 'm0
    val at : ptr['a @@ 'm1] @ 'm0 -> (offset['a, 'b @@ 'm3] @ _ -> ptr['b @@ 'm5] @ 'm4) @ 'm2 with 'm0 <= 'm4 and release(locality('m0)) <= locality('m4) and 'm0 <= 'm2 and release(locality('m0)) <= locality('m2) and 'm5 <= 'm1 and 'm5 <= 'm3 and meet(stage('m1), stage('m3)) <= stage('m5) and meet(provenance('m1), provenance('m3)) <= provenance('m5) and gc <= 'm2
    val at2 : ptr['a @@ 'm1] @ 'm0 -> (offset['a, 'b @@ 'm3] @ _ -> ptr['b @@ 'm5] @ 'm4) @ 'm2 with 'm0 <= 'm4 and release(locality('m0)) <= locality('m4) and 'm0 <= 'm2 and release(locality('m0)) <= locality('m2) and 'm5 <= 'm1 and 'm5 <= 'm3 and meet(stage('m1), stage('m3)) <= stage('m5) and meet(provenance('m1), provenance('m3)) <= provenance('m5) and gc <= 'm2
    val pair : ptr['a @@ 'm1] @ 'm0 -> (ptr['a @@ 'm3] @ _ -> ptr['a @@ 'm4] * ptr['a @@ 'm4] @ _) @ 'm2 with 'm0 <= 'm2 and release(locality('m0)) <= locality('m2) and 'm4 <= 'm1 and 'm4 <= 'm3 and meet(stage('m1), stage('m3)) <= stage('m4) and meet(provenance('m1), provenance('m3)) <= provenance('m4) and gc <= 'm2
    |}];
  let errors source =
    match Mode_helpers.located_errors source with
    | Ok () -> print_endline "ok"
    | Error errors ->
      List.iter errors ~f:(fun (loc, message) ->
        printf "%s: %s\n" (Loc.to_string loc) message)
  in
  errors {|let bad (x : int @ meet('m, 'n)) = x|};
  errors {|let bad : 'a @ 'm -> 'a @ 'n with meet('m, 'n) <= 'n = fun x -> x|};
  errors {|type t['m] = ptr[int @@ meet('m, 'm)]|};
  let pick =
    {|
let diverge (u : unit) = diverge u
let pick : ptr['a @@ 'm] -> ptr['a @@ 'n] -> ptr['a @@ meet('m, 'n)] = fun p q -> diverge ()
|}
  in
  errors
    (pick
     ^ {|let ok_ (p : ptr[int @@ static]) (q : ptr[int @@ static]) : ptr[int @@ static] = pick p q|}
    );
  errors
    (pick
     ^ {|let meet_is_static (p : ptr[int @@ static]) (q : ptr[int @@ gc]) : ptr[int @@ static] = pick p q|}
    );
  errors
    (pick
     ^ {|let not_gc (p : ptr[int @@ static]) (q : ptr[int @@ gc]) : ptr[int @@ gc] = pick p q|}
    );
  [%expect
    {|
    t.stag:1:19-31: This mode is invalid: `meet('m, 'n)` is only a mode argument, as in `ptr[t @@ meet('m, 'n)]`
    ok
    t.stag:1:24-36: This mode is invalid: `meet(...)` is not a mode argument of a declaration
    ok
    ok
    t.stag:4:76-84: This expression has type ptr[int @@ static] but an expression was expected of type ptr[int]
    Their modes differ: This is gc, because the types are unified, but must be at most static, because the types are unified, then it is annotated meet('m, 'n) (at t.stag:3:55-67)
    |}]
;;

let%expect_test "meets too large to eliminate name their variables" =
  let vars prefix n = List.init n ~f:(sprintf "'%s%d" prefix) in
  let function_ name ~args ~constraints =
    sprintf
      "let %s : %s -> 'x @ 'o with %s = fun %s -> diverge ()"
      name
      (String.concat
         ~sep:" -> "
         (List.map args ~f:(fun var -> sprintf "'x @ %s" var)))
      (String.concat ~sep:" and " constraints)
      (String.concat ~sep:" " (List.mapi args ~f:(fun i _ -> sprintf "v%d" i)))
  in
  (* More arguments than premises allowed. *)
  let wide =
    function_
      "wide"
      ~args:(vars "a" 33)
      ~constraints:
        [ sprintf "meet(%s) <= 'o" (String.concat ~sep:", " (vars "a" 33)) ]
  in
  (* More clauses than allowed: a meet of joins of 17 each. *)
  let joins =
    function_
      "joins"
      ~args:(vars "x" 17 @ vars "y" 17)
      ~constraints:
        (List.map (vars "x" 17) ~f:(fun x -> x ^ " <= 'n")
         @ List.map (vars "y" 17) ~f:(fun y -> y ^ " <= 'm")
         @ [ "meet('n, 'm) <= 'o" ])
  in
  let source =
    String.concat
      ~sep:"\n"
      [ "let diverge (u : unit) = diverge u"; wide; joins ]
  in
  Mode_helpers.round_trip source ~show:`Quiet;
  (match signature source with
   | Error errors -> List.iter errors ~f:print_endline
   | Ok signature ->
     String.split_lines signature
     |> List.iter ~f:(fun line ->
       match
         Option.bind (String.chop_prefix line ~prefix:"val ") ~f:(fun line ->
           String.lsplit2 line ~on:':')
       with
       | None -> ()
       | Some (name, ty) ->
         let constraints =
           match String.substr_index ty ~pattern:" with " with
           | None -> []
           | Some i ->
             String.drop_prefix ty (i + String.length " with ")
             |> String.substr_replace_all ~pattern:" and " ~with_:"\000"
             |> String.split ~on:'\000'
         in
         let meets =
           List.filter constraints ~f:(String.is_prefix ~prefix:"meet(")
         in
         print_s
           [%message
             (String.strip name)
               ~meets:(List.length meets : int)
               ~first:(List.hd meets : string option)]));
  [%expect
    {|
    (diverge (meets 0) (first ()))
    (wide (meets 94) (first ("meet('m32, 'm34) <= 'm33")))
    (joins (meets 1) (first ("meet('m35, 'm36) <= 'm34")))
    |}]
;;

let%expect_test "code types record their value's mode" =
  modes
    {|
let gen (f : (unit -> ptr[int] @ 'm) @ portable) = .< f () >.
let run c = Stag.Code.run c
let ro : ptr[int] @ read_only = Ptr.make 0
let q = .< ro >.
let local_code = .< stack_ (Box.make 1) >.
let splice c = .< .~c >.
let annotated (c : <ptr[int] @ 'm>{}) : <ptr[int] @ 'm>{} = c
let defaulted (c : <ptr[int]>{}) = c
|};
  [%expect
    {|
    val gen : (unit -> ptr[int] @ 'm1) @ 'm0 -> <ptr[int] @ 'm3>{..'a} @ 'm2 with portable <= 'm0 and 'm0 <= global portable gc and 'm1 <= 'm3 and gc <= 'm2
    val run : <'a @ global 'm1>{} @ 'm0 -> 'a @ 'm2 with 'm0 <= global gc and 'm1 <= 'm2 and nonportable <= 'm2
    val ro : ptr[int]
    val q : <ptr[int] @ 'm0>{..'a} with nonportable gc read_only <= 'm0
    val local_code : <box[int] @ 'm0>{..'a} with local gc <= 'm0
    val splice : <'a @ 'm1>{..'b} @ 'm0 -> <'a @ 'm3>{..'c} @ 'm2 where ..'b <= {..'c} with 'm0 <= 'm2 and 'm0 <= global and 'm1 <= 'm3 and nonportable <= 'm3 and gc <= 'm2
    val annotated : <ptr[int] @ 'm1>{} @ 'm0 -> <ptr[int] @ 'm1>{} @ 'm2 with 'm0 <= 'm2 and release(locality('m0)) <= locality('m2)
    val defaulted : <ptr[int]>{} @ 'm0 -> <ptr[int]>{} @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
    |}]
;;
