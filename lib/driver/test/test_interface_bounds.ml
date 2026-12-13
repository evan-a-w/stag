open! Import

(* A [.stagi]'s [where] bounds, presence-polymorphic and absent entries and
   recursive types, as [print-interface] writes them, are elaborated into the
   constraints inference makes, so the printed signature reads back as itself. *)

let%expect_test "bounds as printed seal their implementation" =
  File_check.check_files
    [ ( "a.stag"
      , {|let power n x =
  match Int.equal n 0 with
  | true -> .< 1 >.
  | false -> .< Int.mul .~x .~(power (Int.sub n 1) x) >.

let app f x = .< .~f .~x >.

let k c = .< let y = 1 in .~c >.

let k2 c = (.< let x = true in .~c >., .< let x = 1 in .~c >.)

let v x = match x with | `A -> `A | y -> y

let print_nat n = match n with | `Z -> () | `S * m -> print_nat m
|}
      )
    ; ( "a.stagi"
      , {|val power : int -> <int>{..'a} -> <int @ 'm2>{..'b} where ..'a <= {..'b} with portable <= 'm2
val app : <('a @ 'm1 -> 'b @ 'm2) @ _>{..'c} @ 'm0 -> (<'a @ 'm5>{..'d} @ 'm4 -> <'b @ 'm7>{..'e} @ 'm6) @ 'm3 @@ const where ..'c <= {..'e}, ..'d <= {..'e} with stage('m0) <= stage('m6) and provenance('m0) <= provenance('m6) and stage('m0) <= stage('m3) and provenance('m0) <= provenance('m3) and 'm0 <= global and nonportable <= 'm1 and 'm2 <= 'm7 and stage('m4) <= stage('m6) and provenance('m4) <= provenance('m6) and 'm4 <= global and 'm5 <= 'm1 and gc <= 'm6 and gc <= 'm3
val k : <'a @ 'm1>{y?'b : immut int; ..'c} @ 'm0 -> <'a @ 'm3>{..'d} @ 'm2 @@ const where ..'c <= {..'d} except [y] with stage('m0) <= stage('m2) and provenance('m0) <= provenance('m2) and 'm0 <= global and 'm1 <= 'm3 and nonportable <= 'm3 and gc <= 'm2
val k2 : <'a @ 'm1>{-x; ..'b} @ 'm0 -> <'a @ 'm3>{..'c} * <'a @ 'm4>{..'d} @ 'm2 @@ const where ..'b <= {..'d} except [x], ..'b <= {..'c} except [x] with stage('m0) <= stage('m2) and provenance('m0) <= provenance('m2) and 'm0 <= global and 'm1 <= 'm3 and 'm1 <= 'm4 and nonportable <= 'm3 and nonportable <= 'm4 and gc <= 'm2
val v : [`A | `A; ..'a] -> [`A; ..'a]
val print_nat : ([`S of ptr['a @@ 'm1] | `Z] as 'a) @ 'm0 -> unit @@ const with portable <= 'm0 and 'm1 <= 'm0|}
      )
    ; ( "b.stag"
      , {|let cube = Stag.Code.run .< fun y -> .~(A.power 3 .< y >.) >.|} )
    ];
  [%expect
    {|
    module A : sig
      val power : int -> <int>{..'a} -> <int>{..'b} where ..'a <= {..'b}
      val app : <'a -> 'b>{..'c} -> <'a>{..'d} -> <'b>{..'e} where ..'c <= {..'e}, ..'d <= {..'e}
      val k : <'a>{y?'b : immut int; ..'c} -> <'a>{..'d} where ..'c <= {..'d} except [y]
      val k2 : <'a>{-x; ..'b} -> <'a>{..'c} * <'a>{..'d} where ..'b <= {..'c} except [x], ..'b <= {..'d} except [x]
      val v : [`A | `A; ..'a] -> [`A; ..'a]
      val print_nat : ([`S of ptr['a] | `Z] as 'a) -> unit
    end
    module B : sig
      val cube : int -> int
    end
    |}]
;;

(* Leaving the closure lock's mode unnamed loses the constraints that relate it,
   so the signature claims more than its implementation gives. *)
let%expect_test "an assignment under a closure" =
  File_check.check_files
    [ "a.stag", {|let s2 c = .< let mut x = 1 in (fun _ -> .~c) 0 >.|}
    ; ( "a.stagi"
      , {|val s2 : <'a @ 'm1>{x?'b : mut?'c int @ 'm2 <- 'm3; ..'d} @ 'm0 -> <'a @ 'm5>{..'e} @ 'm4 @@ const where 'c => assign(x : int @ 'm3 <= _ under [closure 'm6]), ..'d <= {..'e} except [x] under [closure 'm6] with stage('m0) <= stage('m4) and provenance('m0) <= provenance('m4) and 'm0 <= global and 'm1 <= 'm5 and nonportable <= 'm2 and nonportable <= 'm5 and gc <= 'm4|}
      )
    ];
  [%expect
    {|
    File "a.stagi", line 1, characters 0-366:
    1 | val s2 : <'a @ 'm1>{x?'b : mut?'c int @ 'm2 <- 'm3; ..'d} @ 'm0 -> <'a @ 'm5>{..'e} @ 'm4 @@ const where 'c => assign(x : int @ 'm3 <= _ under [closure 'm6]), ..'d <= {..'e} except [x] under [closure 'm6] with stage('m0) <= stage('m4) and provenance('m0) <= provenance('m4) and 'm0 <= global and 'm1 <= 'm5 and nonportable <= 'm2 and nonportable <= 'm5 and gc <= 'm4
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: The value s2 has type <'a @ 'm1>{x?'b : mut?'c int @ 'm2 <- 'm3; ..'d} @ 'm0 -> <'a @ 'm5>{..'e} @ 'm4 where 'c => assign(x : int @ 'm3 <= _ under [closure 'm6]), ..'d <= {..'e} except [x] under [closure 'm6] with stage('m0) <= stage('m4) and provenance('m0) <= provenance('m4) and 'm0 <= global and 'm1 <= 'm5 and release(locality('m1)) <= locality('m5) and 'm1 <= regional and nonportable <= 'm2 and nonportable <= 'm5 and gc <= 'm4 and nonportable gc <= 'm6, which is not as general as the type <'a @ 'm1>{x?'b : mut?'c int @ 'm2 <- 'm3; ..'d} @ 'm0 -> <'a @ 'm5>{..'e} @ 'm4 where 'c => assign(x : int @ 'm3 <= 'm6 under [closure 'm7]), ..'d <= {..'e} except [x] under [closure 'm7] with stage('m0) <= stage('m4) and provenance('m0) <= provenance('m4) and 'm0 <= global and 'm1 <= 'm5 and nonportable <= 'm2 and nonportable <= 'm5 and gc <= 'm4 of the signature
    File "a.stag", line 1, characters 0-50:
    1 | let s2 c = .< let mut x = 1 in (fun _ -> .~c) 0 >.
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Note: The module defines it here
    |}]
;;

let%expect_test "errors in bounds" =
  let check ty =
    File_check.check_files
      [ "a.stag", {|let f x = x|}; "a.stagi", "val f : " ^ ty ]
  in
  check "'a -> 'a where 'p <= 'a";
  check "'a -> 'a where int = bool";
  check "'a -> 'a where 'p => assign(x : int @ 'm <= 'a)";
  check "<int>{x : int; ..'r} -> int where ..'r <= {x : int; x : bool}";
  check "(('a -> int) as 'a) -> int";
  [%expect
    {|
    File "a.stagi", line 1, characters 29-31:
    1 | val f : 'a -> 'a where 'p <= 'a
                                     ^^
    Error: The variable a is used as more than one of a type, a row and a mode
    File "a.stagi", line 1, characters 23-33:
    1 | val f : 'a -> 'a where int = bool
                               ^^^^^^^^^^
    Error: This expression has type bool but an expression was expected of type int
    File "a.stagi", line 1, characters 52-54:
    1 | val f : 'a -> 'a where 'p => assign(x : int @ 'm <= 'a)
                                                            ^^
    Error: The variable a is used as more than one of a type, a row and a mode
    File "a.stagi", line 1, characters 0-69:
    1 | val f : <int>{x : int; ..'r} -> int where ..'r <= {x : int; x : bool}
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: The value f has type 'a -> 'a, which is not as general as the type <int>{x : int; ..'a} -> int where ..'a <= {x : int; x : bool} of the signature
    File "a.stag", line 1, characters 0-11:
    1 | let f x = x
        ^^^^^^^^^^^
    Note: The module defines it here
    File "a.stagi", line 1, characters 8-27:
    1 | val f : (('a -> int) as 'a) -> int
                ^^^^^^^^^^^^^^^^^^^
    Error: The type variable 'a occurs inside its own definition
    |}]
;;

(* A signature whose bounds don't all hold of its implementation is rejected:
   each [.stagi] below is the printed one with one bound weakened or left out,
   so the implementation's bound is not implied by the signature's. *)
let%expect_test "weakened bounds are rejected" =
  let results = ref [] in
  let check ?(others = []) source interface =
    File_check.check_files ([ "a.stag", source; "a.stagi", interface ] @ others);
    let output = [%expect.output] in
    let result =
      match
        String.split_lines output
        |> List.find ~f:(String.is_prefix ~prefix:"Error:")
      with
      | Some error -> String.prefix error 120 ^ "..."
      | None -> "accepted"
    in
    results := result :: !results
  in
  (* The row bound left out. *)
  check
    {|let power n x =
  match Int.equal n 0 with
  | true -> .< 1 >.
  | false -> .< Int.mul .~x .~(power (Int.sub n 1) x) >.|}
    "val power : int -> <int>{..'a} -> <int>{..'b}";
  let tw = {|let tw c = .<let x = 1 in .~c>.; .<.~c>.|} in
  let modes =
    "with stage('m0) <= stage('m3) and provenance('m0) <= provenance('m3) and \
     'm0 <= global and 'm1 <= 'm4 and nonportable <= 'm4 and meet(stage('m5), \
     portable) <= stage('m2) and gc <= 'm3"
  in
  let tw_sig where =
    sprintf
      "val tw : <'a @ 'm1>{x?'b : immut int @ 'm2; ..'c} @ 'm0 -> <'a @ \
       'm4>{x?'d : mut?'e 'f @ 'm5 <- 'm6; ..'g} @ 'm3 @@ const where %s %s"
      where
      modes
  in
  let row_bound = "..'c <= {x?'d : mut?'e 'f @ 'm5 <- 'm6; ..'g}" in
  (* As printed. *)
  check tw (tw_sig ("'b <= 'd, 'b => int = 'f, " ^ row_bound ^ " except [x]"));
  (* The presence bound left out. *)
  check tw (tw_sig ("'b => int = 'f, " ^ row_bound ^ " except [x]"));
  (* The [If_present] equality left out. *)
  check tw (tw_sig ("'b <= 'd, " ^ row_bound ^ " except [x]"));
  (* An entry the bound leaves out that the implementation's doesn't. *)
  check
    tw
    (tw_sig ("'b <= 'd, 'b => int = 'f, " ^ row_bound ^ " except [x; z]"));
  (* The [If_assigned] constraint left out. *)
  check
    {|let use c = .< let mut x = Ptr.make 0 in let g _ = .~c in g () >.|}
    "val use : <'a @ 'm1>{g?'b : immut (unit @ _ -> 'a @ 'm3) @ 'm2; x?'c : \
     mut?'d ptr[int @@ 'm6] @ 'm4 <- 'm5; ..'e} @ 'm0 -> <'a @ 'm8>{..'f} @ \
     'm7 @@ const where ..'e <= {..'f} except [g; x] under [closure 'm9] with \
     stage('m0) <= stage('m7) and provenance('m0) <= provenance('m7) and 'm0 \
     <= global and 'm1 <= 'm3 and release(locality('m1)) <= locality('m3) and \
     'm1 <= regional and nonportable <= 'm2 and nonportable <= 'm3 and 'm3 <= \
     'm8 and nonportable <= 'm4 and gc <= 'm7 and 'm10 <= 'm9 and \
     meet(locality('m9), regional) <= locality('m2)";
  (* The closure lock left out: [b.stag] would otherwise let a stack-allocated
     [x] escape in the global closure [g]. *)
  let f_sig locks =
    sprintf
      "val f : <'a @ 'm1>{g?'b : immut ('c @ 'm3 -> 'a @ 'm4) @ 'm2; ..'d} @ \
       'm0 -> <('c @ 'm3 -> 'a @ 'm4) @ 'm6>{..'e} @ 'm5 @@ const where ..'d \
       <= {..'e} except [g]%s with stage('m0) <= stage('m5) and \
       provenance('m0) <= provenance('m5) and 'm0 <= global and 'm1 <= 'm4 and \
       nonportable <= 'm2 and nonportable <= 'm4 and 'm4 <= global and gc <= \
       'm5 and nonportable gc <= 'm7 and meet(locality('m7), regional) <= \
       locality('m2) and 'm7 <= 'm6 and release(locality('m7)) <= \
       locality('m6)"
      locks
  in
  let escape =
    ( "b.stag"
    , {|let escape _ =
  let x = stack_ (Ptr.make 42) in
  .~(A.f .< forget x in x.* >.)|}
    )
  in
  let f = {|let f c = .< let g _ @ global = .~c in g >.|} in
  check f (f_sig "") ~others:[ escape ];
  check f (f_sig " under [closure 'm7]") ~others:[ escape ];
  List.iter (List.rev !results) ~f:print_endline;
  [%expect
    {|
    Error: The value power has type int -> <int>{..'a} -> <int>{..'b} where ..'a <= {..'b}, which is not as general as the t...
    accepted
    Error: The value tw has type <'a>{x?'b : immut int; ..'c} -> <'a>{x?'d : mut?'e 'f; ..'g} where 'b <= 'd, 'b => int = 'f...
    Error: The value tw has type <'a>{x?'b : immut int; ..'c} -> <'a>{x?'d : mut?'e 'f; ..'g} where 'b <= 'd, 'b => int = 'f...
    Error: The value tw has type <'a>{x?'b : immut int; ..'c} -> <'a>{x?'d : mut?'e 'f; ..'g} where 'b <= 'd, 'b => int = 'f...
    Error: The value use has type <'a @ 'm1>{g?'b : immut (unit @ _ -> 'a @ 'm3) @ 'm2; x?'c : mut?'d ptr[int @@ 'm6] @ 'm4 ...
    Error: The value f has type <'a>{g?'b : immut 'c -> 'a; ..'d} -> <'c -> 'a>{..'e} where ..'d <= {..'e} except [g] under ...
    Error: This is local, because it is allocated by [stack_] (at b.stag:2:10-30), then it is part of the value (at b.stag:2...
    |}]
;;

(* A signature may only state what its implementation's bounds are entailed by,
   choosing only the implementation's own variables: a weak variable of another
   declaration is the program's, not the signature's to choose. *)
let%expect_test "weak variables are not the signature's to choose" =
  let check ~impl ~intf =
    File_check.check_files [ "a.stag", impl; "a.stagi", intf ]
  in
  let impl =
    {|let mut cell = .< 1 >.
let f c = cell <- .< Int.add .~c .~cell >.|}
  in
  let permuted =
    {|let mut cell = .< 1 >.
let f c = cell <- .< Int.add .~cell .~c >.|}
  in
  List.iter
    [ impl, "val f : <int>{..'a} -> unit\nval mut cell : <int>{}"
    ; impl, "val mut cell : <int>{}\nval f : <int>{..'a} -> unit"
    ; permuted, "val f : <int>{..'a} -> unit\nval mut cell : <int>{}"
    ; ( "let mut cell : <int>{} = .< 1 >.\n\
         let f c = cell <- .< Int.add .~c .~cell >."
      , "val f : <int>{..'a} -> unit\nval mut cell : <int>{}" )
    ; ( impl
      , "val f : <int>{..'a} -> unit where ..'a <= {..'b}\n\
         val mut cell : <int>{}" )
    ; ( "let mut cell = .< 1 >.\nlet f c = cell <- c"
      , "val f : <int>{..'a} -> unit\nval mut cell : <int>{}" )
    ; impl, "val f : <int>{..'a} -> unit"
    ]
    ~f:(fun (impl, intf) ->
      print_endline "----";
      check ~impl ~intf);
  [%expect
    {|
    ----
    File "a.stagi", line 1, characters 0-27:
    1 | val f : <int>{..'a} -> unit
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: The value f has type <int>{..'a} -> unit where ..'a <= {..'_b}, which is not as general as the type <int>{..'a} -> unit of the signature
    File "a.stag", line 2, characters 0-42:
    2 | let f c = cell <- .< Int.add .~c .~cell >.
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Note: The module defines it here
    ----
    File "a.stagi", line 2, characters 0-27:
    2 | val f : <int>{..'a} -> unit
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: The value f has type <int>{..'a} -> unit where ..'a <= {}, which is not as general as the type <int>{..'a} -> unit of the signature
    File "a.stag", line 2, characters 0-42:
    2 | let f c = cell <- .< Int.add .~c .~cell >.
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Note: The module defines it here
    ----
    File "a.stagi", line 1, characters 0-27:
    1 | val f : <int>{..'a} -> unit
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: The value f has type <int>{..'a} -> unit where ..'a <= {..'_b}, which is not as general as the type <int>{..'a} -> unit of the signature
    File "a.stag", line 2, characters 0-42:
    2 | let f c = cell <- .< Int.add .~cell .~c >.
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Note: The module defines it here
    ----
    File "a.stagi", line 1, characters 0-27:
    1 | val f : <int>{..'a} -> unit
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: The value f has type <int>{..'a} -> unit where ..'a <= {}, which is not as general as the type <int>{..'a} -> unit of the signature
    File "a.stag", line 2, characters 0-42:
    2 | let f c = cell <- .< Int.add .~c .~cell >.
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Note: The module defines it here
    ----
    File "a.stagi", line 1, characters 0-48:
    1 | val f : <int>{..'a} -> unit where ..'a <= {..'b}
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: The value f has type <int>{..'a} -> unit where ..'a <= {..'_b}, which is not as general as the type <int>{..'a} -> unit of the signature
    File "a.stag", line 2, characters 0-42:
    2 | let f c = cell <- .< Int.add .~c .~cell >.
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Note: The module defines it here
    ----
    File "a.stagi", line 1, characters 0-27:
    1 | val f : <int>{..'a} -> unit
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: The value f has type <int>{..'_a} -> unit, which is not as general as the type <int>{..'a} -> unit of the signature
    File "a.stag", line 2, characters 0-19:
    2 | let f c = cell <- c
        ^^^^^^^^^^^^^^^^^^^
    Note: The module defines it here
    ----
    File "a.stagi", line 1, characters 0-27:
    1 | val f : <int>{..'a} -> unit
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: The value f has type <int>{..'a} -> unit where ..'a <= {..'_b}, which is not as general as the type <int>{..'a} -> unit of the signature
    File "a.stag", line 2, characters 0-42:
    2 | let f c = cell <- .< Int.add .~c .~cell >.
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Note: The module defines it here
    |}]
;;

let%expect_test "bounds the signature's entail" =
  let check intf =
    File_check.check_files
      [ ( "a.stag"
        , {|let f a b = .< .~a; .~b >.
let power n x =
  match Int.equal n 0 with
  | true -> .< 1 >.
  | false -> .< Int.mul .~x .~(power (Int.sub n 1) x) >.
|}
        )
      ; "a.stagi", intf
      ]
  in
  (* Through a variable only the bounds have, or transitively through the
     signature's. *)
  check
    {|val f : <unit>{..'a} -> <unit>{..'b} -> <unit>{..'c} where ..'a <= {..'b}, ..'b <= {..'c}
val power : int -> <int>{..'a} -> <int>{..'c} where ..'a <= {..'b}, ..'b <= {..'c}|};
  (* A stronger bound. *)
  check
    {|val f : <unit>{..'a} -> <unit>{..'b} -> <unit>{..'c} where ..'a <= {}, ..'b <= {..'c}
val power : int -> <int>{} -> <int>{..'c}|};
  (* Too weak. *)
  check
    {|val f : <unit>{..'a} -> <unit>{..'b} -> <unit>{..'c} where ..'b <= {..'c}
val power : int -> <int>{..'a} -> <int>{..'c}|};
  [%expect
    {|
    module A : sig
      val f : <unit>{..'a} -> <unit>{..'b} -> <unit>{..'c} where ..'a <= {..'b}, ..'b <= {..'c}
      val power : int -> <int>{..'a} -> <int>{..'b} where ..'a <= {..'c}, ..'c <= {..'b}
    end
    module A : sig
      val f : <unit>{..'a} -> <unit>{..'b} -> <unit>{..'c} where ..'a <= {}, ..'b <= {..'c}
      val power : int -> <int>{} -> <int>{..'a}
    end
    File "a.stagi", line 1, characters 0-73:
    1 | val f : <unit>{..'a} -> <unit>{..'b} -> <unit>{..'c} where ..'b <= {..'c}
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: The value f has type <'a>{..'b} -> <'c>{..'d} -> <'c>{..'e} where ..'b <= {..'e}, ..'d <= {..'e}, which is not as general as the type <unit>{..'a} -> <unit>{..'b} -> <unit>{..'c} where ..'b <= {..'c} of the signature
    File "a.stag", line 1, characters 0-26:
    1 | let f a b = .< .~a; .~b >.
        ^^^^^^^^^^^^^^^^^^^^^^^^^^
    Note: The module defines it here
    File "a.stagi", line 2, characters 0-45:
    2 | val power : int -> <int>{..'a} -> <int>{..'c}
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: The value power has type int -> <int>{..'a} -> <int>{..'b} where ..'a <= {..'b}, which is not as general as the type int -> <int>{..'a} -> <int>{..'b} of the signature
    File "a.stag", lines 2-5, characters 0-56:
    2 | let power n x =
    3 |   match Int.equal n 0 with
    4 |   | true -> .< 1 >.
    5 |   | false -> .< Int.mul .~x .~(power (Int.sub n 1) x) >.
    Note: The module defines it here
    |}]
;;

(* A guarded equality is the same either way round. *)
let%expect_test "symmetric equalities" =
  File_check.check_files
    [ "a.stag", {|let tw c = .<let x = 1 in .~c>.; .<.~c>.|}
    ; ( "a.stagi"
      , {|val tw : <'a @ 'm1>{x?'b : immut int @ 'm2; ..'c} @ 'm0 -> <'a @ 'm4>{x?'d : mut?'e 'f @ 'm5 <- 'm6; ..'g} @ 'm3 @@ const where 'b <= 'd, 'b => 'f = int, ..'c <= {x?'d : mut?'e 'f @ 'm5 <- 'm6; ..'g} except [x] with stage('m0) <= stage('m3) and provenance('m0) <= provenance('m3) and 'm0 <= global and 'm1 <= 'm4 and nonportable <= 'm4 and meet(stage('m5), portable) <= stage('m2) and gc <= 'm3|}
      )
    ];
  [%expect
    {|
    module A : sig
      val tw : <'a>{x?'b : immut int; ..'c} -> <'a>{x?'d : mut?'e 'f; ..'g} where 'b <= 'd, 'b => 'f = int, ..'c <= {x?'d : mut?'e 'f; ..'g} except [x]
    end
    |}]
;;

(* Without modes, a closure lock is printed bare, and read back as the closure
   of an arrow written without a mode. *)
let%expect_test "closure locks without modes" =
  File_check.check_files
    [ "a.stag", {|let lam c = .< fun z -> .~c >.|}
    ; ( "a.stagi"
      , {|val lam : <'a>{z?'b : immut 'c; ..'d} -> <'c -> 'a>{..'e} where ..'d <= {..'e} except [z] under [closure]|}
      )
    ];
  [%expect
    {|
    module A : sig
      val lam : <'a>{z?'b : immut 'c; ..'d} -> <'c -> 'a>{..'e} where ..'d <= {..'e} except [z] under [closure]
    end
    |}]
;;

let%expect_test "an [as] that makes no cycle is an error" =
  File_check.check_files
    [ "a.stag", {|let f x = x|}; "a.stagi", {|val f : (int as 'a) -> int|} ];
  [%expect
    {|
    File "a.stagi", line 1, characters 16-18:
    1 | val f : (int as 'a) -> int
                        ^^
    Error: This type has no 'a, so `as 'a` makes no cycle: write the type alone
    |}]
;;

(* Naming a cycle twice equates them; sealing a cyclic type ends. *)
let%expect_test "cycles named twice" =
  File_check.check_files
    [ "a.stag", {|let f x = match x with | Nil -> x | Cons _ -> x|}
    ; "a.stagi", {|val f : (list['a] as 'a) -> (list['a] as 'a)|}
    ];
  [%expect
    {|
    module A : sig
      val f : list[(list['a] as 'a)] -> list['a]
    end
    |}];
  File_check.check_files
    [ "a.stag", {|let f x = match x with | Nil -> x | Cons _ -> x|}
    ; "a.stagi", {|val f : (list['a] as 'a) -> list['b]|}
    ];
  [%expect
    {|
    File "a.stagi", line 1, characters 0-36:
    1 | val f : (list['a] as 'a) -> list['b]
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: The value f has type list['a] -> list['a] with 'a : unsized, which is not as general as the type list[(list['a] as 'a)] -> list['b] of the signature
    File "a.stag", line 1, characters 0-47:
    1 | let f x = match x with | Nil -> x | Cons _ -> x
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Note: The module defines it here
    |}]
;;
