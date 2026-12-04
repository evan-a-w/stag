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

(* The closure lock's mode, and the constraints only it relates, are not all
   printed, so the printed signature is more general than the implementation (to
   fix with the sealing check of bounds). *)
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
