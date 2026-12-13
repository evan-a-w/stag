open! Import

(* The interface [print-interface] prints for a staging program seals it: its
   [where] clauses and [with] constraints say all the program's types need.
   Programs of the other tests, whose interfaces have [where] clauses. *)

let round_trip ?(as_general = false) source =
  let check files =
    let files =
      List.map files ~f:(fun (path, contents) -> { Source_file.path; contents })
    in
    Driver.check_files ~interpreter:Treewalk.interpreter files
    |> Result.map_error ~f:(fun errors ->
      List.map errors ~f:(fun error ->
        Diagnostic.to_string_hum
          ~contents:(fun path ->
            List.find_map files ~f:(fun (file : Source_file.t) ->
              Option.some_if (String.equal file.path path) file.contents))
          (Diagnostic.of_driver_error error)))
  in
  match check [ "a.stag", source ] with
  | Error errors -> List.iter errors ~f:print_string
  | Ok driver ->
    let interface =
      Option.value_exn
        (Stag_driver.Interface_file.print (Driver.checked driver) ~path:[ "A" ])
    in
    print_string interface;
    (match check [ "a.stag", source; "a.stagi", interface ] with
     | Ok (_ : Driver.t) -> print_endline "sealed"
     | Error errors -> List.iter errors ~f:print_string);
    (* The interface is as general as the module: sealed by it, the module still
       has the interface written of each [val]'s scheme exactly. *)
    if as_general
    then (
      let exact =
        Option.value_exn
          (Stag_driver.Interface_file.print
             ~polar:false
             (Driver.checked driver)
             ~path:[ "A" ])
      in
      let user = sprintf "module M : sig\n%s\nend = A\n" exact in
      match
        check [ "a.stag", source; "a.stagi", interface; "b.stag", user ]
      with
      | Ok (_ : Driver.t) -> print_endline "as general"
      | Error errors -> List.iter errors ~f:print_string)
;;

let%expect_test "forget 52" =
  round_trip {|
let c y = .< ident .~y >.
|};
  [%expect
    {|
    val c : <'a @ 'm1>{..'b} @ 'm0 -> <'c @ 'm2>{ident : mut?'d ('a @ 'm5 -> 'c @ 'm6) @ 'm3 <- 'm4; ..'e} @ ('m0 >= gc) @@ const where ..'b <= {ident : mut?'d ('a @ 'm5 -> 'c @ 'm6) @ 'm3 <- 'm4; ..'e} with 'm0 <= global and 'm1 <= 'm5 and nonportable <= 'm5 and 'm6 <= 'm2
    sealed
    |}]
;;

let%expect_test "compile time 34" =
  round_trip {|
let tw c = .<let x = 1 in .~c>.; .<.~c>.
|};
  [%expect
    {|
    val tw : <'a @ 'm1>{x?'b : immut int @ 'm2; ..'c} @ 'm0 -> <'a @ 'm3>{x?'d : mut?'e 'f @ 'm4 <- 'm5; ..'g} @ ('m0 >= gc) @@ const where 'b <= 'd, 'b => int = 'f, ..'c <= {x?'d : mut?'e 'f @ 'm4 <- 'm5; ..'g} except [x] with 'm0 <= global and 'm1 <= 'm3 and nonportable <= 'm3 and meet(stage('m4), portable) <= stage('m2)
    sealed
    |}]
;;

let%expect_test "compile time 2" =
  round_trip
    {|
let wrap c = .<let y = .~c in (y, y)>.
let wrapped = .~(wrap .<1>.)
let generated = wrap .<1>.
|};
  [%expect
    {|
    val wrap : <'a @ 'm1>{y?'b : immut 'a @ 'm2; ..'c} @ 'm0 -> <'a * 'a @ 'm3>{..'d} @ ('m0 >= gc) @@ const where ..'c <= {..'d} except [y] with 'm0 <= global and locality('m1) <= locality('m2) and access('m1) <= access('m2) and 'm1 <= 'm3 and nonportable <= 'm2 and nonportable <= 'm3
    val wrapped : int * int @@ portable static
    (* val generated : <int * int @ '_m0>{..'_a} @@ portable with nonportable <= '_m0: weakly polymorphic, so annotate generated *)
    sealed
    |}]
;;

let%expect_test "forget 33" =
  round_trip
    {|
let h x = .~(let _ = e .< 1 >. in .< (x, x) >.)
let e (y : <'a>{..'r}) = .< h .~y >.
let later = e .< true >.
|};
  [%expect
    {|
    default @@ const
    val h : 'a @ 'm0 -> 'a * 'a @ exclave('m0)
    val e : <'a>{..'b} @ 'm0 -> <'a * 'a @ 'm1>{..'c} @ ('m0 >= gc) where ..'b <= {..'c} with 'm0 <= global and nonportable gc <= 'm1
    (* val later : <bool * bool @ '_m0>{..'_a} @@ portable with nonportable gc <= '_m0: weakly polymorphic, so annotate later *)
    sealed
    |}]
;;

let%expect_test "forget 81" =
  round_trip
    {|
let ident x = .~(let f = c in let _ = (f .< 1 >., f .< "s" >.) in .< x >.)
let c (y : <'a>{..'r}) = .< ident .~y >.
|};
  [%expect
    {|
    default @@ const
    val ident : 'a @ 'm0 -> 'a @ exclave('m0)
    val c : <'a>{..'b} @ 'm0 -> <'a @ 'm1>{..'c} @ ('m0 >= gc) where ..'b <= {..'c} with 'm0 <= global and nonportable gc <= 'm1
    sealed
    |}]
;;

let%expect_test "typed 14" =
  round_trip
    {|
let ident (x : int) : int = .~(let _ = h () in .< x >.)
let c y = .< ident .~y >.
let h (u : unit) = let f = fun v -> c v in f .< 1 >.
|};
  [%expect
    {|
    default @@ const
    val ident : int @ _ -> int @ _
    val c : <int @ _>{..'a} @ 'm0 -> <int @ 'm1>{..'b} @ ('m0 >= gc) where ..'a <= {..'b} with 'm0 <= global and portable <= 'm1
    val h : unit @ _ -> <int @ 'm0>{..'a} @ (>= gc) with portable <= 'm0
    sealed
    |}]
;;

let%expect_test "forget 31" =
  round_trip
    {|
let ident x = .~(let _ = (c .< 1 >., c .< "s" >.) in .< x >.)
let c (y : <'a>{..'r}) = .< ident .~y >.
let both = (c .< 1 >., c .< "s" >.)
|};
  [%expect
    {|
    default @@ const
    val ident : 'a @ 'm0 -> 'a @ exclave('m0)
    val c : <'a>{..'b} @ 'm0 -> <'a @ 'm1>{..'c} @ ('m0 >= gc) where ..'b <= {..'c} with 'm0 <= global and nonportable gc <= 'm1
    (* val both : <int @ '_m0>{..'_a} * <string @ '_m1>{..'_b} @@ portable with nonportable gc <= '_m0 and nonportable gc <= '_m1: weakly polymorphic, so annotate both *)
    sealed
    |}]
;;

let%expect_test "forget 12" =
  round_trip
    {|
let f (c : <int>{m : int}) = let mut m = 0 in .< forget m in .~c >.
let h c = let m = Int.to_string 0 in .< .~c >.
let g c = let mut m = 0 in m <- 1; .< .~c >.
|};
  [%expect
    {|
    default @@ const
    val f : <int>{m : mut?'a int} @ 'm0 -> <int @ 'm1>{m : mut?'b int @ _ <- 'm2; ..'c} @ ('m0 >= gc) where 'a <= 'b, 'a => assign(m : int @ global <= 'm2) with 'm0 <= global and nonportable <= 'm1
    val h : <'a @ 'm1>{..'b} @ 'm0 -> <'a @ 'm2>{..'c} @ ('m0 >= nonportable gc) where ..'b <= {..'c} with 'm0 <= global and 'm1 <= 'm2 and nonportable <= 'm2
    val g : <'a @ 'm1>{..'b} @ 'm0 -> <'a @ 'm2>{..'c} @ ('m0 >= nonportable gc) where ..'b <= {..'c} with 'm0 <= global and 'm1 <= 'm2 and nonportable <= 'm2
    sealed
    |}]
;;

let%expect_test "typed 15" =
  round_trip
    {|
let ident x = .~(let _ = h () in .< x >.)
let c y = .< ident .~y >.
let h (u : unit) = let f = fun v -> let k = c v in (k, (v : <'a>{..'r})) in f .< 1 >.
|};
  [%expect
    {|
    default @@ const
    val ident : 'a @ 'm0 -> 'a @ exclave('m0)
    val c : <'a @ 'm1>{..'b} @ 'm0 -> <'a @ 'm2>{..'c} @ ('m0 >= gc) where ..'b <= {..'c} with 'm0 <= global and 'm1 <= 'm2 and release(locality('m1)) <= locality('m2) and nonportable <= 'm2
    val h : unit @ _ -> <int @ 'm0>{..'a} * <int>{..'b} @ (>= gc) where ..'b <= {..'c}, ..'b <= {..'a} with nonportable <= 'm0
    sealed
    |}]
;;

let%expect_test "code run 36" =
  round_trip
    {|
let f c = .< let g _ = .~c in let r = g () in r >.
let ok _ =
  let x = stack_ (Ptr.make 42) in
  .~(f .< forget x in x.* >.)
let main = print_int (ok ())
|};
  [%expect
    {|
    default @@ const
    val f : <'a @ 'm1>{g?'b : immut (unit @ _ -> 'a @ 'm3) @ 'm2; ..'c} @ 'm0 -> <'a @ 'm4>{..'d} @ ('m0 >= gc) where ..'c <= {..'d} except [g] under [closure 'm5] with 'm0 <= global and 'm1 <= 'm3 and release(locality('m1)) <= locality('m3) and 'm1 <= regional and nonportable <= 'm2 and nonportable <= 'm3 and 'm3 <= 'm4 and nonportable gc <= 'm5 and meet(locality('m5), regional) <= locality('m2)
    val ok : 'a @ _ -> int @ _
    val main : unit @@ portable static
    sealed
    |}]
;;

let%expect_test "hygienic code 12" =
  round_trip
    {|
let value name code = Cons (Box.make ( (Stag.Toplevel.let_ name Nil (Stag.Code.erase code), Nil)))
let c1 = .< fun c -> .< fun x -> (.~c, forget x in .< x >.) >. >.
|};
  [%expect
    {|
    default @@ const
    val value : string @ 'm0 -> @('m0 >= gc) <'a @ _>{..'b} @ (<= global gc) -> list[Stag.Toplevel.t] @ ('m0 >= nonportable gc) with 'm0 <= global
    val c1 : <(<'a @ 'm1>{x?'b : immut 'c @ 'm2; ..'d} @ 'm0 -> <('c @ 'm5 -> 'a * <'e @ 'm7>{x : 'e @ 'm8 <- _; ..'f} @ 'm6) @ 'm4>{..'g} @ 'm3) @ _>{..'h} where ..'d <= {..'g} except [x] under [closure 'm9] with stage('m0) <= stage('m3) and provenance('m0) <= provenance('m3) and 'm0 <= global and 'm1 <= 'm6 and release(locality('m1)) <= locality('m6) and 'm1 <= regional and portable <= 'm2 and stage('m5) <= stage('m2) and provenance('m5) <= provenance('m2) and meet(locality('m5), regional) <= locality('m2) and access('m5) <= access('m2) and 'm8 <= 'm7 and nonportable <= 'm6 and gc <= 'm3 and nonportable gc <= 'm9 and 'm9 <= 'm4 and release(locality('m9)) <= locality('m4)
    sealed
    |}]
;;

let%expect_test "stage modes 22" =
  round_trip
    {|
let q = .< let h a = .~(.<x>.) in forget h in .<h>. >.
let q_direct = .< let h a = x in forget h in .<h>. >.
let q_param c = .< let h a = .~c in forget h in .<h>. >.
|};
  [%expect
    {|
    default @@ const
    val q : <<'a @ 'm1>{h : 'a @ 'm2 <- _; ..'b} @ 'm0>{x : 'c @ _ <- _; ..'d} with nonportable <= 'm0 and 'm2 <= 'm1
    val q_direct : <<'a @ 'm1>{h : 'a @ 'm2 <- _; ..'b} @ 'm0>{x : 'c @ _ <- _; ..'d} with nonportable <= 'm0 and 'm2 <= 'm1
    val q_param : <'a @ 'm1>{a?'b : immut 'c @ 'm2; h?'d : immut ('c @ 'm4 -> 'a @ 'm5) @ 'm3; ..'e} @ 'm0 -> <<'f @ 'm7>{h : 'f @ 'm8 <- _; ..'g} @ 'm6>{..'h} @ ('m0 >= gc) where ..'e <= {..'h} except [a; h] under [closure 'm9] with 'm0 <= global and 'm1 <= 'm5 and release(locality('m1)) <= locality('m5) and 'm1 <= regional and portable <= 'm2 and nonportable <= 'm3 and stage('m4) <= stage('m2) and provenance('m4) <= provenance('m2) and meet(locality('m4), regional) <= locality('m2) and access('m4) <= access('m2) and nonportable <= 'm5 and nonportable <= 'm6 and 'm8 <= 'm7 and nonportable gc <= 'm9 and meet(locality('m9), regional) <= locality('m3)
    sealed
    |}]
;;

let%expect_test "forget 36" =
  round_trip
    {|
let k (x : int) : int = .~(let _ = m .< 1 >. in .< x >.)
let m y = let _ = .~(let _ = n () in .< 0 >.) in .< k .~y >.
let n (u : unit) = .< m .< 2 >. >.
let both = n ()
|};
  [%expect
    {|
    default @@ const
    val k : int @ _ -> int @ _
    val m : <int @ _>{..'a} @ 'm0 -> <int @ 'm1>{..'b} @ ('m0 >= gc) where ..'a <= {..'b} with 'm0 <= global and portable <= 'm1
    val n : unit @ _ -> <<int @ 'm1>{..'a} @ 'm0>{..'b} @ _ with gc <= 'm0 and portable <= 'm1
    (* val both : <<int @ '_m1>{..'_a} @ '_m0>{..'_b} @@ portable static with gc <= '_m0 and portable <= '_m1: weakly polymorphic, so annotate both *)
    sealed
    |}]
;;

let%expect_test "code run 37" =
  round_trip
    {|
let wrap c = .< fun _ -> exclave_ (.~c) >.
let ok _ =
  let x = stack_ (Ptr.make 42) in
  let f = .~(wrap (forget x in .< x >.)) in
  let r = f () in
  r.*
let main = print_int (ok ())
|};
  [%expect
    {|
    default @@ const
    val wrap : <'a @ 'm1>{..'b} @ 'm0 -> <('c @ _ -> 'a @ 'm3) @ 'm2>{..'d} @ ('m0 >= gc) where ..'b <= {..'d} under [exclave; closure 'm4] with 'm0 <= global and 'm1 <= 'm3 and nonportable <= 'm3 and nonportable gc <= 'm4 and 'm4 <= 'm2 and release(locality('m4)) <= locality('m2)
    val ok : 'a @ _ -> int @ _
    val main : unit @@ portable static
    sealed
    |}]
;;

let%expect_test "code run 41" =
  round_trip
    {|
let wrap c = .< let g _ = .~c in g () >.
let run _ =
  let mut x = stack_ (Ptr.make 0) in
  .~(wrap (forget x in .< x <- Ptr.make 1 >.));
  let r = x.* in r
let main = print_int (run ())
|};
  [%expect
    {|
    default @@ const
    val wrap : <'a @ 'm1>{g?'b : immut (unit @ _ -> 'a @ 'm3) @ 'm2; ..'c} @ 'm0 -> <'a @ 'm4>{..'d} @ ('m0 >= gc) where ..'c <= {..'d} except [g] under [closure 'm5] with 'm0 <= global and 'm1 <= 'm3 and release(locality('m1)) <= locality('m3) and 'm1 <= regional and nonportable <= 'm2 and nonportable <= 'm3 and 'm3 <= 'm4 and nonportable gc <= 'm5 and meet(locality('m5), regional) <= locality('m2)
    val run : 'a @ _ -> int @ _
    val main : unit @@ portable static
    sealed
    |}]
;;

let%expect_test "typed 4" =
  round_trip
    {|
let bound = .<let x = 1 in .~(.<add x 1>.)>.
let propagates = .<.~(.<add x 1>.)>.
let tail c = let outer = 1 in .<let y = 1 in let f a = a in .~c>.
let later_level c = .<.<let y = 1 in .~(.~c)>.>.
|};
  [%expect
    {|
    default @@ const
    val bound : <'a @ 'm0>{add : (int @ _ -> (int @ _ -> 'a @ 'm1) @ _) @ _ <- _; ..'b} with nonportable <= 'm0 and 'm1 <= 'm0
    val propagates : <'a @ 'm0>{add : ('b @ 'm1 -> (int @ _ -> 'a @ 'm2) @ _) @ _ <- _; x : 'b @ 'm3 <- _; ..'c} with nonportable <= 'm0 and 'm2 <= 'm0 and 'm3 <= 'm1
    val tail : <'a @ 'm1>{f?'b : immut ('c @ 'm2 -> 'c @ 'm3) @ _; y?'d : immut int @ _; ..'e} @ 'm0 -> <'a @ 'm4>{..'f} @ ('m0 >= gc) where ..'e <= {..'f} except [f; y] with 'm0 <= global and 'm1 <= 'm4 and 'm2 <= 'm3 and release(locality('m2)) <= locality('m3) and nonportable <= 'm4
    val later_level : <<'a @ 'm2>{y?'b : immut int @ _; ..'c} @ 'm1>{-y; ..'d} @ 'm0 -> <<'a @ 'm4>{..'e} @ 'm3>{..'f} @ ('m0 >= gc) where ..'c <= {..'e} except [y], ..'d <= {..'f} except [y] with 'm0 <= global and 'm1 <= 'm3 and release(locality('m1)) <= locality('m3) and 'm2 <= 'm4 and nonportable gc <= 'm3 and nonportable <= 'm4
    sealed
    |}]
;;

let%expect_test "hygienic code 13" =
  round_trip
    {|
let around c = Stag.Code.erase .< fun x -> (x, .~c) >.
let e_free = around .< x >.
let e_closed = around .< 1 >.
let twice c = .< (.~c, .~c) >.
let e_twice = Stag.Code.erase (twice .< fun x -> x >.)
|};
  [%expect
    {|
    val around : <'a @ 'm0>{x?'b : immut 'c @ 'm1; ..'d} @ (<= global gc) -> Stag.Expr.t @@ const with 'm0 <= regional and portable <= 'm1
    val e_free : Stag.Expr.t
    val e_closed : Stag.Expr.t
    val twice : <'a @ 'm1>{..'b} @ 'm0 -> <'a * 'a @ 'm2>{..'c} @ ('m0 >= gc) @@ const where ..'b <= {..'c} with 'm0 <= global and 'm1 <= 'm2 and nonportable <= 'm2
    val e_twice : Stag.Expr.t
    sealed
    |}]
;;

let%expect_test "code run 42" =
  round_trip
    {|
let wrap c = .< let g _ = .~c in g () >.
let use c = .< let mut x = stack_ (Ptr.make 0) in .~(wrap c); let r = x.* in r >.
let run _ = .~(use (forget x in .< x <- Ptr.make 1 >.))
let main = print_int (run ())
|};
  [%expect
    {|
    default @@ const
    val wrap : <'a @ 'm1>{g?'b : immut (unit @ _ -> 'a @ 'm3) @ 'm2; ..'c} @ 'm0 -> <'a @ 'm4>{..'d} @ ('m0 >= gc) where ..'c <= {..'d} except [g] under [closure 'm5] with 'm0 <= global and 'm1 <= 'm3 and release(locality('m1)) <= locality('m3) and 'm1 <= regional and nonportable <= 'm2 and nonportable <= 'm3 and 'm3 <= 'm4 and nonportable gc <= 'm5 and meet(locality('m5), regional) <= locality('m2)
    val use : <'a @ 'm1>{g?'b : immut (unit @ _ -> 'a @ 'm3) @ 'm2; ..'c} @ 'm0 -> <int @ 'm4>{..'d} @ ('m0 >= gc) where ..'c <= {x?'e : mut?'f ptr[int @@ 'm9] @ 'm5 <- 'm8; ..'g} except [g] under [closure 'm7], 'f => assign(x : ptr[int @@ 'm9] @ 'm8 <= 'm6), ..'g <= {..'d} except [x] with 'm0 <= global and 'm1 <= 'm3 and release(locality('m1)) <= locality('m3) and 'm1 <= regional and nonportable <= 'm2 and nonportable <= 'm3 and nonportable <= 'm4 and nonportable gc <= 'm7 and meet(locality('m7), regional) <= locality('m2) and local nonportable gc <= 'm6 and 'm6 <= 'm5
    val run : 'a @ _ -> int @ _
    val main : unit @@ portable static
    sealed
    |}]
;;

let%expect_test "code run 43" =
  round_trip
    {|
let wrap c = .< let g _ = .~c in g () >.
let run _ =
  let mut x = stack_ (Ptr.make 10) in
  let v = .~(wrap (forget x in .< let a = x.* in x <- Ptr.make 20; a >.)) in
  Int.add v x.*
let main = print_int (run ())
|};
  [%expect
    {|
    default @@ const
    val wrap : <'a @ 'm1>{g?'b : immut (unit @ _ -> 'a @ 'm3) @ 'm2; ..'c} @ 'm0 -> <'a @ 'm4>{..'d} @ ('m0 >= gc) where ..'c <= {..'d} except [g] under [closure 'm5] with 'm0 <= global and 'm1 <= 'm3 and release(locality('m1)) <= locality('m3) and 'm1 <= regional and nonportable <= 'm2 and nonportable <= 'm3 and 'm3 <= 'm4 and nonportable gc <= 'm5 and meet(locality('m5), regional) <= locality('m2)
    val run : 'a @ _ -> int @ _
    val main : unit @@ portable static
    sealed
    |}]
;;

let%expect_test "compile time 1" =
  round_trip
    {|
type nat = Z | S of ptr[nat]
type list['a] = Nil | Cons of box['a * list['a]]
let power n c = match n with Z -> .<Nil>. | S * m -> .<Cons (Box.make ((.~c, .~(power m c))))>.
let three = S (Ptr.make (S (Ptr.make (S (Ptr.make Z)))))
let cube x = .~(power three .<x>.)
let used = cube 7
|};
  [%expect
    {|
    type nat = Z | S of ptr[nat]
    type list['a] = Nil | Cons of box['a * list['a]]
    val power : nat @ 'm0 -> <'a @ 'm2>{..'b} @ 'm1 -> <list['a] @ 'm4>{..'c} @ 'm3 @@ const where ..'b <= {..'c} with nonportable gc <= 'm0 and portable <= 'm1 and 'm1 <= 'm3 and 'm2 <= 'm4 and nonportable gc <= 'm4 and release(locality('m4)) <= locality('m4) and nonportable gc <= 'm3 and 'm3 <= global
    val three : nat
    val cube : 'a @ 'm0 -> list['a] @ ('m0 >= nonportable gc) @@ const with 'm0 <= global
    val used : list[int]
    sealed
    |}]
;;

let%expect_test "stage modes 10" =
  round_trip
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
    default @@ const
    val argument : <'a @ 'm1>{a?'b : immut 'c @ 'm2; b?'d : immut 'e @ 'm3; h?'f : immut ('e @ 'm5 -> 'a @ 'm6) @ 'm4; ..'g} @ 'm0 -> <('c @ 'm8 -> <'h @ 'm10>{h : (int @ _ -> 'h @ 'm11) @ _ <- _; ..'i} @ 'm9) @ 'm7>{..'j} @ ('m0 >= gc) where ..'g <= {..'j} except [a; b; h] under [closure 'm13; closure 'm12] with 'm0 <= global and 'm1 <= 'm6 and release(locality('m1)) <= locality('m6) and 'm1 <= regional and portable <= 'm2 and portable <= 'm3 and nonportable <= 'm4 and stage('m5) <= stage('m3) and provenance('m5) <= provenance('m3) and meet(locality('m5), regional) <= locality('m3) and access('m5) <= access('m3) and nonportable <= 'm6 and stage('m8) <= stage('m2) and provenance('m8) <= provenance('m2) and meet(locality('m8), regional) <= locality('m2) and access('m8) <= access('m2) and provenance('m8) <= provenance('m13) and meet(locality('m8), regional) <= locality('m13) and access('m8) <= access('m13) and 'm11 <= 'm10 and nonportable <= 'm9 and nonportable gc <= 'm13 and meet(locality('m13), regional) <= locality('m4) and nonportable gc <= 'm12 and 'm12 <= 'm7 and release(locality('m12)) <= locality('m7)
    (* val uses_argument : <('_a @ '_m1 -> <'_b @ '_m3>{h : (int @ '_m6 -> '_b @ '_m7) @ '_m4 <- '_m5; ..'_c} @ '_m2) @ '_m0>{..'_d} @@ portable with nonportable gc <= '_m0 and '_m7 <= '_m3 and nonportable <= '_m2: weakly polymorphic, so annotate uses_argument *)
    val mutable_ : <'a @ 'm1>{b?'b : immut 'c @ 'm2; h?'d : immut ('c @ 'm4 -> 'a @ 'm5) @ 'm3; m?'e : mut?'f int @ 'm6 <- 'm7; ..'g} @ 'm0 -> <<'h @ 'm9>{h : (int @ _ -> 'h @ 'm10) @ _ <- _; ..'i} @ 'm8>{..'j} @ ('m0 >= gc) where 'f => assign(m : int @ 'm7 <= _ under [closure 'm11]), ..'g <= {..'j} except [b; h; m] under [closure 'm11] with 'm0 <= global and 'm1 <= 'm5 and release(locality('m1)) <= locality('m5) and 'm1 <= regional and portable <= 'm2 and nonportable <= 'm3 and stage('m4) <= stage('m2) and provenance('m4) <= provenance('m2) and meet(locality('m4), regional) <= locality('m2) and access('m4) <= access('m2) and nonportable <= 'm5 and nonportable <= 'm6 and nonportable <= 'm8 and 'm10 <= 'm9 and nonportable gc <= 'm11 and meet(locality('m11), regional) <= locality('m3)
    (* val uses_mutable : <<'_a @ '_m1>{h : (int @ '_m4 -> '_a @ '_m5) @ '_m2 <- '_m3; ..'_b} @ '_m0>{..'_c} @@ portable with nonportable <= '_m0 and '_m5 <= '_m1: weakly polymorphic, so annotate uses_mutable *)
    val free_of_the_quote : <'a @ 'm1>{b?'b : immut 'c @ 'm2; h?'d : immut ('c @ 'm4 -> 'a @ 'm5) @ 'm3; ..'e} @ 'm0 -> <<'f @ 'm7>{h : (int @ _ -> 'f @ 'm8) @ _ <- _; ..'g} @ 'm6>{..'h} @ ('m0 >= gc) where ..'e <= {..'h} except [b; h] under [closure 'm9] with 'm0 <= global and 'm1 <= 'm5 and release(locality('m1)) <= locality('m5) and 'm1 <= regional and portable <= 'm2 and nonportable <= 'm3 and stage('m4) <= stage('m2) and provenance('m4) <= provenance('m2) and meet(locality('m4), regional) <= locality('m2) and access('m4) <= access('m2) and nonportable <= 'm5 and nonportable <= 'm6 and 'm8 <= 'm7 and nonportable gc <= 'm9 and meet(locality('m9), regional) <= locality('m3)
    val closed : <int>{} @ 'm0 -> <<int @ 'm1>{..'a} @ _>{..'b} @ ('m0 >= gc) with 'm0 <= global and portable <= 'm1
    sealed
    |}]
;;

let%expect_test "mutability 40" =
  round_trip
    {|
let f c = .<let mut x = 1 in .~c>.
let g c = .<let x = 1 in .~c>.
let reads = .<x>.
let assigns = .<x <- 1>.
let shared c = .<.~c; x>.
let unmarked_reads : <int>{x : int} = reads
let unmarked_assigns : <unit>{x : int} = assigns
let marked : <unit>{x : mut int} = assigns
let immut_reads : <int>{x : immut int} = reads
let unknown (c : <unit>{x : int}) = .<let x = 1 in .~c>.
let unknown_mut (c : <unit>{x : int}) = .<let mut x = 1 in .~c>.
let applied = unknown_mut assigns
|};
  [%expect
    {|
    default @@ const
    val f : <'a @ 'm1>{x?'b : mut?'c int @ 'm2 <- 'm3; ..'d} @ 'm0 -> <'a @ 'm4>{..'e} @ ('m0 >= gc) where 'c => assign(x : int @ 'm3 <= _), ..'d <= {..'e} except [x] with 'm0 <= global and 'm1 <= 'm4 and nonportable <= 'm2 and nonportable <= 'm4
    val g : <'a @ 'm1>{x?'b : immut int @ _; ..'c} @ 'm0 -> <'a @ 'm2>{..'d} @ ('m0 >= gc) where ..'c <= {..'d} except [x] with 'm0 <= global and 'm1 <= 'm2 and nonportable <= 'm2
    val reads : <'a @ 'm0>{x : 'a @ 'm1 <- _; ..'b} with 'm1 <= 'm0
    val assigns : <unit @ 'm0>{x : mut int @ _ <- _; ..'a} with nonportable <= 'm0
    val shared : <'a @ _>{..'b} @ 'm0 -> <'c @ 'm1>{x : mut?'d 'c @ 'm2 <- 'm3; ..'e} @ ('m0 >= gc) where ..'b <= {x : mut?'d 'c @ 'm2 <- 'm3; ..'e} with 'm0 <= global and nonportable <= 'm1 and 'm2 <= 'm1
    val unmarked_reads : <int>{x : int}
    val unmarked_assigns : <unit>{x : mut int}
    val marked : <unit>{x : mut int}
    val immut_reads : <int>{x : immut int}
    val unknown : <unit>{x : immut int} @ 'm0 -> <unit @ 'm1>{..'a} @ ('m0 >= gc) with 'm0 <= global and portable <= 'm1
    val unknown_mut : <unit>{x : mut?'a int} @ 'm0 -> <unit @ 'm1>{..'b} @ ('m0 >= gc) where 'a => assign(x : int @ global <= _) with 'm0 <= global and nonportable <= 'm1
    (* val applied : <unit @ '_m0>{..'_a} @@ portable with nonportable <= '_m0: weakly polymorphic, so annotate applied *)
    sealed
    |}]
;;

let%expect_test "mutability 32" =
  round_trip
    {|
let incr = .<x <- Int.add x 1>.
let read = .<x>.
let ran = .<let mut x = 0 in .~incr; .~incr; x>.
let ran_value = .~ran
let mixed = .<.~read; .~incr>.
let generator c = .<y <- Int.add y .~c>.
let twice = .<let mut y = 1 in let mut z = 10 in .~(generator .<2>.); .~(generator .<3>.).{y = z}; (y, z)>.
let twice_value = .~twice
let mut global = 5
let global_incr = .<let _ = .~incr.{x = global} in global>.
let global_value = .~global_incr
let explicit = .<let mut y = 1 in let mut x = 10 in .~incr.{x = y}; .~incr.{x}; (x, y)>.
let explicit_value = .~explicit
let reads_mut = .<let mut x = 4 in .~read.{x = x}>.
let reads_mut_value = .~reads_mut
let annotated : <unit>{x : mut int} = incr
let spliced
  : .~(Stag.Type_expr.Code (Ptr.make (
         { `inner = Stag.Type_expr.con "unit" []
         ; `context =
             Stag.Type_expr.Row.Extend (Ptr.make (
               ("x", Stag.Type_expr.Mut (Ptr.make ( (Stag.Type_expr.con "int" []))), Stag.Type_expr.Row.Empty)))
         })))
  = incr
|};
  [%expect
    {|
    default @@ const
    val incr : <unit @ 'm0>{x : mut int @ _ <- 'm1; ..'a} with nonportable <= 'm0 and portable <= 'm1
    val read : <'a @ 'm0>{x : 'a @ 'm1 <- _; ..'b} with 'm1 <= 'm0
    val ran : <int @ 'm0>{..'a} with nonportable <= 'm0
    val ran_value : int @@ static
    val mixed : <unit @ 'm0>{x : mut int @ _ <- 'm1; ..'a} with nonportable <= 'm0 and portable <= 'm1
    val generator : <int @ _>{..'a} @ 'm0 -> <unit @ 'm1>{y : mut int @ 'm2 <- 'm3; ..'b} @ ('m0 >= gc) where ..'a <= {y : mut int @ 'm2 <- 'm3; ..'b} with 'm0 <= global and nonportable <= 'm1 and portable <= 'm3
    (* val twice : <int * int @ '_m0>{} @@ portable with nonportable <= '_m0: weakly polymorphic, so annotate twice *)
    val twice_value : int * int @@ static
    val mut global : int @@ static
    val global_incr : <int @ 'm0>{..'a} with nonportable <= 'm0
    val global_value : int @@ static
    val explicit : <int * int @ 'm0>{..'a} with nonportable <= 'm0
    val explicit_value : int * int @@ static
    val reads_mut : <int @ 'm0>{..'a} with nonportable <= 'm0
    val reads_mut_value : int @@ static
    val annotated : <unit>{x : mut int}
    val spliced : <unit>{x : mut int}
    sealed
    |}]
;;

let%expect_test "functor with staging where bounds round-trips" =
  round_trip
    {|
module type Ring = sig
  type t
  val one : t
  val mul : t -> t -> t
end
module Power (R : Ring) = struct
  type elt = R.t
  let power n x =
    match Int.equal n 0 with
    | true -> .< R.one >.
    | false -> .< R.mul .~x .~(power (Int.sub n 1) x) >.
  let wrap c = .< let y = R.one in .~c >.
end
module Int_ring = struct
  type t = int
  let one = 1
  let mul a b = Int.mul a b
end
module P = Power (Int_ring)
let cube x = .~(P.power 3 .< x >.)
|};
  [%expect
    {|
    module type Ring = sig
      type t
      val one : t
      val mul : t -> t -> t
    end
    module Power (R : sig
      type t
      val one : t
      val mul : t -> t -> t
    end) : sig
      default @@ const
      type elt = R.t
      val power : int @ 'm0 -> <R.t @ 'm2>{..'a} @ 'm1 -> <R.t>{..'b} @ 'm3 where ..'a <= {..'b} with portable <= 'm0 and portable <= 'm1 and 'm1 <= 'm3 and 'm2 <= global gc writable and gc <= 'm3 and 'm3 <= global
      val wrap : <'a @ 'm1>{y?'b : immut R.t @ 'm2; ..'c} @ 'm0 -> <'a @ 'm3>{..'d} @ ('m0 >= gc) where ..'c <= {..'d} except [y] with 'm0 <= global and 'm1 <= 'm3 and nonportable gc <= 'm2 and nonportable <= 'm3
    end
    module Int_ring : sig
      default @@ const
      type t = int
      val one : int
      val mul : int @ _ -> int @ _ -> int @ _
    end
    module P = Power(Int_ring)
    val cube : Int_ring.t @ _ -> Int_ring.t @ _ @@ const
    sealed
    |}]
;;

let%expect_test "sealed functor and nested functor round-trip" =
  round_trip
    {|
module type S = sig
  type t
  val id : 'a @ 'm -> 'a @ 'm
  val ro : ptr[int] @@ read_only
end
module Outer (O : S) : sig
  type u
  val make : O.t -> u
  val get : u -> O.t
  val ro : ptr[int] @@ read_only
  module Inner (P : sig type t end) : sig
    type pair = u * P.t
    val mk : u -> P.t -> pair
  end
end = struct
  type u = O.t
  let make x = x
  let get x = x
  let ro = O.ro
  module Inner (P : sig type t end) = struct
    type pair = u * P.t
    let mk a b = (a, b)
  end
end
|};
  [%expect
    {|
    module type S = sig
      type t
      val id : 'a @ 'm0 -> 'a @ 'm0
      val ro : ptr[int] @@ read_only
    end
    module Outer (O : sig
      type t
      val id : 'a @ 'm0 -> 'a @ 'm0
      val ro : ptr[int] @@ read_only
    end) : sig
      type u
      val make : O.t -> u
      val get : u -> O.t
      val ro : ptr[int] @@ read_only
      module Inner (P : sig
        type t
      end) : sig
        type pair = u * P.t
        val mk : u -> P.t -> u * P.t
      end
    end
    sealed
    |}]
;;

let%expect_test "Module_group.interface_paths and nested \
                 Interface_file.corrections"
  =
  let mylib_files =
    [ { Source_file.path = "mylib/foo.stag"
      ; contents =
          "type t = int\ntype u = string\nlet x : t = 1\nlet y : u = \"hi\"\n"
      }
    ; { Source_file.path = "mylib/foo.stagi"
      ; contents = "type t = int\n[%%generated]\n"
      }
    ; { Source_file.path = "mylib/mylib.stagi"
      ; contents = "module Foo : sig\n  type t = int\n  val x : t\nend\n"
      }
    ]
  in
  let groups, errors =
    Stag_build.Pipeline.parse_library
      ~name:(Located.create ~loc:Loc.none "Mylib")
      mylib_files
  in
  print_s
    [%message
      (errors : Diagnostic.t list)
        ~interface_paths:
          (Option.map groups ~f:Driver.Module_group.interface_paths
           : string list String.Map.t option)];
  (* Check [Interface_file.corrections] directly against a sealed nested library
     module at path [["Mylib"; "Foo"]]. *)
  let checked =
    match
      Driver.check_modules
        ~interpreter:Treewalk.interpreter
        (Option.value_exn groups)
    with
    | Ok driver -> Driver.checked driver
    | Error { partial; _ } -> partial
  in
  let foo_stagi =
    { Source_file.path = "mylib/foo.stagi"
    ; contents = "type t = int\n[%%generated]\n"
    }
  in
  let corrections, errors =
    Stag_driver.Interface_file.corrections
      ~files:[ foo_stagi, [ "Mylib"; "Foo" ] ]
      checked
  in
  print_s [%message (errors : Diagnostic.t list)];
  List.iter corrections ~f:(fun c -> print_string c.corrected);
  let named_stagi =
    { Source_file.path = "mylib/foo.stagi"
    ; contents = "type t = int\n[%%generated x]\n[%%generated y]\n"
    }
  in
  let corrections, errors =
    Stag_driver.Interface_file.corrections
      ~files:[ named_stagi, [ "Mylib"; "Foo" ] ]
      checked
  in
  print_s [%message (errors : Diagnostic.t list)];
  List.iter corrections ~f:(fun c -> print_string c.corrected);
  let invalid_stagi =
    { Source_file.path = "mylib/foo.stagi"
    ; contents = "[%%generated missing]\n"
    }
  in
  let corrections, errors =
    Stag_driver.Interface_file.corrections
      ~files:[ invalid_stagi, [ "Mylib"; "Foo" ] ]
      checked
  in
  print_s
    [%message
      ""
        ~invalid_corrections:(List.length corrections : int)
        ~invalid_errors:(List.map errors ~f:(fun d -> d.message) : string list)];
  [%expect
    {|
    ((errors ())
     (interface_paths
      (((mylib/foo.stagi (Mylib Foo)) (mylib/mylib.stagi (Mylib))))))
    (errors ())
    type t = int
    [%%generated
      type u = string
      val x : t @@ const
      val y : u @@ const
    ]
    (errors ())
    type t = int
    [%%generated x
      val x : t @@ const
    ]
    [%%generated y
      val y : string @@ const
    ]
    ((invalid_corrections 0)
     (invalid_errors
      ("The implementation has no item named missing to generate")))
    |}]
;;

let%expect_test "curried function argument locality read-back" =
  (* A higher-order function that calls [compare] non-tail leaves [compare]'s
     [curry] unconstrained, so its printed interface reads back with [regional]
     curry and accepts both record-held comparators and sealed curried ones. One
     that tail-calls [f] prints a [regional] upper bound on [f]'s partial
     result, so it accepts sealed mode-polymorphic functions while rejecting a
     record-held comparator whose partial result may be [local]. *)
  let check files =
    let files =
      List.map files ~f:(fun (path, contents) -> { Source_file.path; contents })
    in
    Driver.check_files ~interpreter:Treewalk.interpreter files
    |> Result.map_error ~f:(fun errors ->
      List.map errors ~f:(fun error ->
        Diagnostic.to_string_hum
          ~contents:(fun path ->
            List.find_map files ~f:(fun (file : Source_file.t) ->
              Option.some_if (String.equal file.path path) file.contents))
          (Diagnostic.of_driver_error error)))
  in
  let lib =
    {|
let nontail compare x y =
  let c : int = compare x y in
  Int.equal c 0

let tail compare x y = compare x y
|}
  in
  let interface =
    match check [ "lib.stag", lib ] with
    | Error errors -> failwith (String.concat errors)
    | Ok driver ->
      Option.value_exn
        (Stag_driver.Interface_file.print
           (Driver.checked driver)
           ~path:[ "Lib" ])
  in
  print_string interface;
  let sealed_cmp_stag =
    {|
let cmp (a @ local) (b @ local) = Core.String.compare a b
|}
  in
  let sealed_cmp_stagi =
    {|
val cmp : string @ local -> string @ local -> int @@ const
|}
  in
  let ok_user =
    {|
type holder = { cmp : string @ local -> (string @ local -> int) @ local external }
let ok_holder (h : holder) = Lib.nontail h.cmp "a" "b"
let ok_curried = Lib.nontail Cmp.cmp "a" "b"
let ok_stdlib = Lib.nontail Core.String.compare "a" "b"
let ok_tail_stdlib = Lib.tail Core.String.compare "a" "b"
|}
  in
  (match
     check
       [ "lib.stag", lib
       ; "lib.stagi", interface
       ; "cmp.stag", sealed_cmp_stag
       ; "cmp.stagi", sealed_cmp_stagi
       ; "user.stag", ok_user
       ]
   with
   | Ok (_ : Driver.t) -> print_endline "ok_user checked"
   | Error errors -> List.iter errors ~f:print_string);
  let bad_user =
    {|
type holder = { cmp : string @ local -> (string @ local -> int) @ local external }
let bad_tail (h : holder) = Lib.tail h.cmp "a" "b"
|}
  in
  (match
     check [ "lib.stag", lib; "lib.stagi", interface; "user.stag", bad_user ]
   with
   | Ok (_ : Driver.t) -> print_endline "unexpectedly accepted"
   | Error errors -> List.iter errors ~f:print_string);
  [%expect
    {|
    default @@ const
    val nontail : ('a @ ('m0 <= regional >= portable) -> ('b @ ('m1 <= regional >= portable) -> int @ _) @ _) @ _ -> 'a @ 'm0 -> 'b @ 'm1 -> bool @ _
    val tail : ('a @ ('m0 <= regional >= portable) -> @(_) 'b @ ('m1 <= regional >= portable) -> 'c @ 'm2) @ _ -> 'a @ 'm0 -> 'b @ 'm1 -> 'c @ 'm2
    ok_user checked
    File "user.stag", line 3, characters 37-42:
    3 | let bad_tail (h : holder) = Lib.tail h.cmp "a" "b"
                                             ^^^^^
    Error: This expression has type string @ local -> (string @ local -> int) @ local external but an expression was expected of type string -> (string -> int) @ local external
    Their modes differ: This is local, because a function type fixes it, as a function is used at a type with other modes, then it is a curried arrow's partial application (at lib.stagi:3:52-53), but must be at most regional, because a function type fixes it, as the function types are unified
    |}]
;;

let%expect_test "curried arrow mode syntax -> @(mode)" =
  let check files =
    let files =
      List.map files ~f:(fun (path, contents) -> { Source_file.path; contents })
    in
    Driver.check_files ~interpreter:Treewalk.interpreter files
    |> Result.map_error ~f:(fun errors ->
      List.map errors ~f:(fun error ->
        Diagnostic.to_string_hum
          ~contents:(fun path ->
            List.find_map files ~f:(fun (file : Source_file.t) ->
              Option.some_if (String.equal file.path path) file.contents))
          (Diagnostic.of_driver_error error)))
  in
  (* A curried multi-argument function prints with [-> @('m)], keeping its curry
     unbounded so tail calls with local arguments work without [@nontail]. *)
  let curried =
    {|
let eq a b = String.equal a b
let make_closure (x : int) = exclave_ stack_ (fun (y : int) -> Int.add x y)
|}
  in
  let interface =
    match check [ "m.stag", curried ] with
    | Error errors -> failwith (String.concat errors)
    | Ok driver ->
      Option.value_exn
        (Stag_driver.Interface_file.print (Driver.checked driver) ~path:[ "M" ])
  in
  print_string interface;
  (match
     check
       [ "m.stag", curried
       ; "m.stagi", interface
       ; "use.stag", "let f (a @ local) (b @ local) = M.eq a b"
       ]
   with
   | Ok (_ : Driver.t) -> print_endline "curried tail call ok"
   | Error errors -> List.iter errors ~f:print_string);
  (* A function returning a local closure cannot be sealed with [-> @('m)]. *)
  (match
     check
       [ ( "m.stag"
         , "let f (x : int) = exclave_ stack_ (fun (y : int) -> Int.add x y)" )
       ; ( "m.stagi"
         , "val f : int @ _ -> @('m0) int @ _ -> int @ _ @@ const with local \
            gc <= 'm0" )
       ]
   with
   | Ok (_ : Driver.t) -> print_endline "unexpectedly accepted closure"
   | Error errors -> List.iter errors ~f:print_string);
  (* [-> @(...)] is rejected before a non-arrow and in type declarations. *)
  (match
     check
       [ "m.stag", "let x = 1"
       ; "m.stagi", "val x : int -> @('m0) int @@ const"
       ]
   with
   | Ok (_ : Driver.t) -> print_endline "unexpectedly accepted non-arrow"
   | Error errors -> List.iter errors ~f:print_string);
  (match check [ "m.stag", "type r = { f : int -> @(local) int -> int }" ] with
   | Ok (_ : Driver.t) -> print_endline "unexpectedly accepted declaration"
   | Error errors -> List.iter errors ~f:print_string);
  (* [-> @(...)] is rejected in non-signature annotations and struct quotes
     (clean error, no ICE). *)
  (match check [ "m.stag", "let f (x : int -> @(local) int -> int) = x" ] with
   | Ok (_ : Driver.t) -> print_endline "unexpectedly accepted annotation"
   | Error errors -> List.iter errors ~f:print_string);
  (match
     check
       [ ( "m.stag"
         , "let d = .< struct let f (x : int -> @(local) int -> int) = x end >."
         )
       ]
   with
   | Ok (_ : Driver.t) -> print_endline "unexpectedly accepted struct quote"
   | Error errors -> List.iter errors ~f:print_string);
  [%expect
    {|
    default @@ const
    val eq : string @ _ -> string @ _ -> bool @ _
    val make_closure : int @ _ -> (int @ _ -> int @ _) @ (>= local gc)
    curried tail call ok
    File "m.stagi", line 1, characters 0-74:
    1 | val f : int @ _ -> @('m0) int @ _ -> int @ _ @@ const with local gc <= 'm0
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: The value f returns a function value that may be local, but the signature's curried arrow lets a tail call give it further arguments: write the mode of the function value it returns, as in int -> (int -> int) @ local
    File "m.stag", line 1, characters 0-64:
    1 | let f (x : int) = exclave_ stack_ (fun (y : int) -> Int.add x y)
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Note: The module defines it here
    File "m.stagi", line 1, characters 17-20:
    1 | val x : int -> @('m0) int @@ const
                         ^^^
    Error: This mode is invalid: a curried arrow mode (`-> @(...)`) must be followed by another arrow
    File "m.stag", line 1, characters 24-29:
    1 | type r = { f : int -> @(local) int -> int }
                                ^^^^^
    Error: This mode is invalid: a curried arrow mode (`-> @(...)`) is not allowed in a declaration
    File "m.stag", line 1, characters 20-25:
    1 | let f (x : int -> @(local) int -> int) = x
                            ^^^^^
    Error: This mode is invalid: a curried arrow mode (`-> @(...)`) is only allowed in a signature
    File "m.stag", line 1, characters 38-43:
    1 | let d = .< struct let f (x : int -> @(local) int -> int) = x end >.
                                              ^^^^^
    Error: A curried arrow mode (`-> @(...)`) is only allowed in a signature, not in a struct quote
    |}]
;;

let%expect_test "round-trip contravariant and invariant curry lower bound local"
  =
  round_trip
    {|
let h (f : string -> (int -> int) @ local) (x : string) (y : int) = f x y
let inv (p : ptr[string -> (int -> int) @ local]) (x : string) (y : int) = (p.*) x y
let inv_bare (p : ptr[string @ local -> int -> int]) (x : string @ local) (y : int) = (p.*) x y
|};
  [%expect
    {|
    default @@ const
    val h : (string -> @(local) int -> int) @ _ -> string @ (<= global gc) -> int @ _ -> int @ _
    val inv : ptr[string -> @(local) int -> int] @ _ -> string @ (<= global gc) -> int @ _ -> int @ _
    val inv_bare : ptr[string @ local -> int -> int] @ _ -> string @ 'm0 -> int @ _ -> int @ _ with local <= 'm0 and 'm0 <= gc
    sealed
    |}]
;;

let%expect_test "round-trip sealed functor with module M = X" =
  round_trip
    {|
module type S = sig
  type t
  val v : t
end
module type OUT = sig
  module M : S
  val w : M.t
end
module F (X : S) : OUT with module M = X = struct
  module M = X
  let w = M.v
end
|};
  [%expect
    {|
    module type S = sig
      type t
      val v : t
    end
    module type OUT = sig
      module M : sig
        type t
        val v : t
      end
      val w : M.t
    end
    module F (X : sig
      type t
      val v : t
    end) : sig
      module M : sig
        type t = X.t
        val v : X.t
      end
      val w : X.t
    end
    sealed
    |}]
;;

let%expect_test "round-trip curried arrow and parenthesized moded arrow chains" =
  round_trip
    {|
module M : sig
  val f : string @ local -> @(local) int -> int -> int
  val g : string @ local -> (int -> int -> int) @ local
  val h : string @ local -> (int -> int -> int) @ global
end = struct
  let f (s : string @ local) (n : int) (k : int) : int =
    Int.add (Int.add (String.length s) n) k
  let g (s : string @ local) (n : int) (k : int) : int =
    Int.add (Int.add (String.length s) n) k
  let h (s : string @ local) : (int -> int -> int) @ global =
    let len = String.length s in
    fun (n : int) (k : int) -> Int.add (Int.add len n) k
end
|};
  [%expect
    {|
    module M : sig
      val f : string @ local -> int -> int -> int
      val g : string @ local -> (int -> int -> int) @ local
      val h : string @ local -> (int -> int -> int) @ global
    end
    sealed
    |}]
;;

let%expect_test "polar mode variables are written inline, merged or left out" =
  round_trip
    ~as_general:true
    {|
let some x = Some x
let value o d = match o with Some x -> x | None -> d
let first_some a b = match a with Some _ -> a | None -> b
let both a b = match a, b with Some a, Some b -> Some (a, b) | _ -> None
let apply f x = f x
let twice f x = f (f x)
let length (s : string @ global) = 0
let same (a : string @ 'm) (b : string @ 'm) : int with 'm <= global = 0
let two (f : string @ 'm -> unit) (g : string @ 'm -> unit) : unit with gc <= 'm = ()
|};
  [%expect
    {|
    default @@ const
    val some : 'a @ 'm0 -> option['a] @ exclave('m0)
    val value : option['a] @ 'm0 -> 'a @ 'm1 -> 'a @ 'm2 with 'm0 <= 'm2 and release(locality('m0)) <= locality('m2) and 'm1 <= 'm2 and release(locality('m1)) <= locality('m2)
    val first_some : option['a] @ 'm0 -> option['a] @ 'm1 -> option['a] @ 'm2 with 'm0 <= 'm2 and release(locality('m0)) <= locality('m2) and 'm1 <= 'm2 and release(locality('m1)) <= locality('m2)
    val both : option['a] @ 'm0 -> option['b] @ 'm1 -> option['a * 'b] @ 'm2 with 'm0 <= 'm2 and release(locality('m0)) <= locality('m2) and 'm1 <= 'm2 and release(locality('m1)) <= locality('m2)
    val apply : ('a @ ('m0 <= regional >= portable) -> 'b @ 'm1) @ _ -> 'a @ 'm0 -> 'b @ 'm1
    val twice : ('a @ 'm0 -> 'a @ 'm1) @ _ -> 'a @ exclave('m0) -> 'a @ 'm1 with 'm1 <= 'm0 and 'm1 <= regional
    val length : string @ (<= global) -> int @ _
    val same : string @ 'm0 -> @('m0 >= gc) string @ 'm0 -> int @ _ with 'm0 <= global
    val two : (string @ (>= gc) -> unit) @ _ -> (string @ (>= gc) -> unit) @ _ -> unit @ _
    sealed
    as general
    |}]
;;

let%expect_test "mode variables in invariant positions stay named" =
  round_trip
    {|
type r = { f : string }
let deref (p : ptr[string @@ 'm]) = p.*
let get (p : ptr[r]) = p.*.f
let set (p : ptr[r]) s = p.*.f <- s
let mut held = ""
let hold s = held <- s
let pass (p : ptr[string @@ 'm]) = p
let swap x f = f x x
|};
  [%expect
    {|
    default @@ const
    type r = { f : string }
    val deref : ptr[string @@ 'm0] @ _ -> string @ ('m0 >= portable)
    val get : ptr[r] @ _ -> string
    val set : ptr[r] @ (<= writable) -> string @ (<= global gc) -> unit @ _
    val mut held : string @@ static
    (* val hold : string @ (<= global) -> unit @ _: weakly polymorphic, so annotate hold *)
    val pass : ptr[string @@ 'm1] @ 'm0 -> ptr[string @@ 'm1] @ exclave('m0)
    val swap : 'a @ 'm0 -> ('a @ ('m0 <= regional >= portable) -> @(_) 'a @ ('m0 <= regional >= portable) -> 'b @ 'm1) @ _ -> 'b @ 'm1
    sealed
    |}]
;;

let%expect_test "mode arguments, assigned and higher-order modes, as general" =
  round_trip
    ~as_general:true
    {|
let deref (p : ptr[string @@ 'm]) = p.*
let pass (p : ptr[string @@ 'm]) = p
let set (p : ptr[string]) s = p.* <- s
let mut held = ""
let swap x f = f x x
let compose f g x = f (g x)
|};
  [%expect
    {|
    default @@ const
    val deref : ptr[string @@ 'm0] @ _ -> string @ ('m0 >= portable)
    val pass : ptr[string @@ 'm1] @ 'm0 -> ptr[string @@ 'm1] @ exclave('m0)
    val set : ptr[string] @ (<= writable) -> string @ (<= global gc) -> unit @ _
    val mut held : string @@ static
    val swap : 'a @ 'm0 -> ('a @ ('m0 <= regional >= portable) -> @(_) 'a @ ('m0 <= regional >= portable) -> 'b @ 'm1) @ _ -> 'b @ 'm1
    val compose : ('a @ 'm0 -> 'b @ 'm1) @ _ -> ('c @ ('m2 <= regional >= portable) -> 'a @ 'm0) @ _ -> 'c @ 'm2 -> 'b @ 'm1 with 'm0 <= regional
    sealed
    as general
    |}]
;;

(* A function returning a function value, not a partial application of its own,
   has its result written with a mode: written without one, it would read back
   as a partial application, whose curry lets a tail call give it further
   arguments. *)
let%expect_test "returned function values" =
  round_trip
    ~as_general:true
    {|
let g (y : int) = y
let add (a : int) (b : int) = Int.add a b
let r : ptr[int -> int] = Ptr.make g
type fn = { run : int -> int }
let q : ptr[fn] = Ptr.make { run = g }
let f (x : int) = r.*
let h (x : int) (z : int) = r.*
let k (x : int) = q.*.run
let closure (x : int) = exclave_ stack_ (fun (y : int) -> Int.add x y)
let global_closure (x : int) = fun (y : int) -> Int.add x y
let partial (x : int) = add x
let unapplied (x : int) = add
let either (x : bool) = match x with | true -> r.* | false -> g
|};
  [%expect
    {|
    default @@ const
    val g : int @ _ -> int @ _
    val add : int @ _ -> int @ _ -> int @ _
    val r : ptr[int -> int] @@ nonportable
    type fn = { run : int -> int }
    val q : ptr[fn] @@ nonportable
    val f : int @ _ -> (int -> int) @ global
    val h : int @ _ -> int @ _ -> (int -> int) @ global
    val k : int @ _ -> (int -> int) @ global
    val closure : int @ _ -> (int @ _ -> int @ _) @ (>= local gc)
    val global_closure : int @ _ -> int @ _ -> int @ _
    val partial : int @ _ -> (int @ _ -> int @ _) @ (>= gc)
    val unapplied : int @ _ -> (int @ 'm0 -> (int @ _ -> int @ _) @ (exclave('m0) >= gc)) @ _
    val either : bool @ _ -> (int @ (<= global gc) -> int) @ global
    sealed
    as general
    |}]
;;

let%expect_test "returned function values, used through the interface" =
  let source =
    {|
let g (y : int) = y
let r : ptr[int -> int] = Ptr.make g
let f (x : int) = r.*
let h (x : int) (z : int) = r.*
|}
  in
  let interface =
    let driver =
      Driver.check_files
        ~interpreter:Treewalk.interpreter
        [ { Source_file.path = "a.stag"; contents = source } ]
      |> Result.ok
      |> Option.value_exn
    in
    Option.value_exn
      (Stag_driver.Interface_file.print (Driver.checked driver) ~path:[ "A" ])
  in
  let user =
    {|
let a = A.f 1 2
let b = A.h 1 2 3
let c = (A.f 1) 2
let d (x : int) = A.f x
|}
  in
  File_check.check_files
    [ "a.stag", source; "a.stagi", interface; "b.stag", user ];
  [%expect
    {|
    module A : sig
      val g : int -> int
      val r : ptr[int -> int]
      val f : int -> int -> int
      val h : int -> int -> int -> int
    end
    module B : sig
      val a : int
      val b : int
      val c : int
      val d : int -> int -> int
    end
    |}]
;;

(* [b.stag]'s interface, printed with [a.stag] sealed by its own printed
   interface, seals [b.stag] too. *)
let round_trip_two ~a ~b =
  let check files =
    let files =
      List.map files ~f:(fun (path, contents) -> { Source_file.path; contents })
    in
    Driver.check_files ~interpreter:Treewalk.interpreter files
    |> Result.map_error ~f:(fun errors ->
      List.map errors ~f:(fun error ->
        Diagnostic.to_string_hum
          ~contents:(fun path ->
            List.find_map files ~f:(fun (file : Source_file.t) ->
              Option.some_if (String.equal file.path path) file.contents))
          (Diagnostic.of_driver_error error)))
  in
  let interface files ~path =
    match check files with
    | Error errors ->
      List.iter errors ~f:print_string;
      None
    | Ok driver ->
      let interface =
        Option.value_exn
          (Stag_driver.Interface_file.print (Driver.checked driver) ~path)
      in
      print_string interface;
      Some interface
  in
  Option.iter
    (interface [ "a.stag", a ] ~path:[ "A" ])
    ~f:(fun a_stagi ->
      let files = [ "a.stag", a; "a.stagi", a_stagi; "b.stag", b ] in
      Option.iter (interface files ~path:[ "B" ]) ~f:(fun b_stagi ->
        match check (files @ [ "b.stagi", b_stagi ]) with
        | Ok (_ : Driver.t) -> print_endline "sealed"
        | Error errors -> List.iter errors ~f:print_string))
;;

(* [A.k]'s argument is a variable, so [f]'s result written without a mode would
   read back as a partial application that may be [local], with an unbounded
   curry: it is written with its mode. *)
let%expect_test "a returned function value re-exported from another module" =
  round_trip_two
    ~a:
      {|
let g (y : int) = y
let r : ptr[int -> int] = Ptr.make g
let k (x : int) = r.*
|}
    ~b:{|
let f = A.k
let applied (x : int) = A.k x
|};
  [%expect
    {|
    val g : int @ _ -> int @ _ @@ const
    val r : ptr[int -> int]
    val k : int @ _ -> (int -> int) @ global @@ const
    default @@ const
    val f : int @ _ -> (int -> int) @ global
    val applied : int @ _ -> (int -> int) @ global
    sealed
    |}]
;;

(* Of arguments at points, the partial application is known: written without a
   mode, the result reads back as it is. *)
let%expect_test "a returned function value of a point-moded argument \
                 re-exported from another module"
  =
  round_trip_two
    ~a:
      {|
let g (y : int) = y
let r : ptr[int -> int] = Ptr.make g
let k : int -> (int -> int) @ global = fun x -> r.*
let l : int -> int -> int = fun x y -> x
let m : int @ local -> int -> int = fun x y -> y
|}
    ~b:{|
let f = A.k
let f2 = A.l
let f3 = A.m
|};
  [%expect
    {|
    default @@ const
    val g : int @ _ -> int @ _
    val r : ptr[int -> int] @@ nonportable
    val k : int -> int -> int
    val l : int -> int -> int
    val m : int @ local -> int -> int
    default @@ const
    val f : int -> int -> int
    val f2 : int -> int -> int
    val f3 : int @ local -> int -> int
    sealed
    |}]
;;

let%expect_test "a returned function value in an option and other non-spine \
                 positions"
  =
  round_trip
    ~as_general:true
    {|
let g (y : int) = y
let r : ptr[int -> int] = Ptr.make g
let f9 (x : int) = Some r.*
let f_tup (x : int) = (Some r.*, 1)
let f_arrow_ro (x : option[int -> (int -> int) @ read_only]) = x
let f_code_ro (p : ptr[<int @ read_only>{}]) = p
let f_code_top (c : <int @ read_only>{}) = c
let mut m_fn : int -> (int -> int) @ read_only = fun (x : int) -> fun (y : int) -> y
let mut m_code : <int @ read_only>{} = .< 1 >.
module type S = sig
  val f : int @ 'm -> int with 'm <= global gc writable
end
|};
  [%expect
    {|
    default @@ const
    val g : int @ _ -> int @ _
    val r : ptr[int -> int] @@ nonportable
    val f9 : int @ _ -> option[int @ 'm0 -> int @ 'm1] with 'm0 <= global gc writable and nonportable gc <= 'm1
    val f_tup : int @ _ -> option[int @ 'm0 -> int @ 'm1] * int with 'm0 <= global gc writable and nonportable gc <= 'm1
    val f_arrow_ro : option[int -> (int -> int) @ read_only] @ 'm0 -> option[int -> (int -> int) @ read_only] @ exclave('m0)
    val f_code_ro : ptr[<int @ read_only>{}] @ 'm0 -> ptr[<int @ read_only>{}] @ exclave('m0)
    val f_code_top : <int>{} @ 'm0 -> <int>{} @ exclave('m0)
    val mut m_fn : int -> (int -> int) @ read_only @@ static
    val mut m_code : <int @ read_only>{} @@ static
    module type S = sig
      val f : int @ (<= global gc writable) -> int
    end
    sealed
    as general
    |}]
;;

let%expect_test "shared inner partial-application variables round-trip and \
                 remain callable"
  =
  round_trip
    ~as_general:true
    {|
let k9_fixed (f : int -> (int -> int) @ global) (x : int) = f
let k9_arg_only (f : int -> int -> int) = f 1 2
|};
  (* [k9], [k9_poly], [k9_local], [k9_3], [k9_pair], [k9_arg_local] and [k9_var]
     omit [~as_general:true]: the implementation shares a polymorphic curry
     variable between parameter and result, which surface signature syntax can't
     express. *)
  let source =
    {|
let k9 (f : int -> int -> int) (x : int) = f
let k9_poly (f : 'a -> 'b -> 'c) (x : int) = f
let k9_local (f : string @ local -> int -> int) (x : int) = f
let k9_3 (f : int -> int -> int -> int) (x : int) = f
let k9_fixed (f : int -> (int -> int) @ global) (x : int) = f
let k9_pair (f : int -> int -> int) = (f, f)
let k9_arg_local (f : string @ local -> int -> int) (x : int) = (f, f)
let k9_var (f : string @ 'm -> int -> int) (x : int) = f
let k9_arg_only (f : int -> int -> int) = f 1 2
|}
  in
  round_trip source;
  let check files =
    let files =
      List.map files ~f:(fun (path, contents) -> { Source_file.path; contents })
    in
    Driver.check_files ~interpreter:Treewalk.interpreter files
    |> Result.map_error ~f:(fun errors ->
      List.map errors ~f:(fun error ->
        Diagnostic.to_string_hum
          ~contents:(fun path ->
            List.find_map files ~f:(fun (file : Source_file.t) ->
              Option.some_if (String.equal file.path path) file.contents))
          (Diagnostic.of_driver_error error)))
  in
  let interface =
    match check [ "a.stag", source ] with
    | Error errors -> failwith (String.concat errors)
    | Ok driver ->
      Option.value_exn
        (Stag_driver.Interface_file.print (Driver.checked driver) ~path:[ "A" ])
  in
  let user =
    {|
let f1 (a : int) (b : int) = a
let f3 (a : int) (b : int) (c : int) = a
let f_loc (s : string @ local) (b : int) = Int.add (String.length s) b
let r1 = A.k9 f1 1 2 3
let r2 = A.k9_poly f1 1 2 3
let r3 (s : string @ local) = A.k9_local f_loc 1 s 2 [@nontail]
let r4 = A.k9_3 f3 1 2 3 4
let r5 = A.k9_fixed (fun (a : int) -> let g (b : int) = b in g) 1 2 3
let r6 = A.k9_pair f1
let r7 = A.k9_arg_local f_loc 1
let r8 = A.k9_var f_loc 1
let r9 = A.k9_arg_only f1
|}
  in
  (match check [ "a.stag", source; "a.stagi", interface; "b.stag", user ] with
   | Ok (_ : Driver.t) -> print_endline "client checked"
   | Error errors -> List.iter errors ~f:print_string);
  [%expect
    {|
    default @@ const
    val k9_fixed : (int -> (int -> int) @ global) @ 'm0 -> int @ _ -> (int -> (int -> int) @ global) @ exclave('m0)
    val k9_arg_only : (int -> int -> int) @ _ -> int @ _
    sealed
    as general
    default @@ const
    val k9 : (int -> (int -> int) @ 'm1) @ 'm0 -> int @ _ -> (int -> (int -> int) @ 'm1) @ exclave('m0) with nonportable gc <= 'm1 and 'm1 <= global gc
    val k9_poly : ('a -> ('b -> 'c) @ 'm1) @ 'm0 -> int @ _ -> ('a -> ('b -> 'c) @ 'm1) @ exclave('m0) with nonportable gc <= 'm1 and 'm1 <= global gc
    val k9_local : (string @ local -> (int -> int) @ 'm1) @ 'm0 -> int @ _ -> (string @ local -> (int -> int) @ 'm1) @ exclave('m0) with local nonportable gc <= 'm1 and 'm1 <= gc
    val k9_3 : (int -> (int -> (int -> int) @ 'm2) @ 'm1) @ 'm0 -> int @ _ -> (int -> (int -> (int -> int) @ 'm2) @ 'm1) @ exclave('m0) with nonportable gc <= 'm2 and 'm2 <= global gc and nonportable gc <= 'm1 and 'm1 <= global gc
    val k9_fixed : (int -> (int -> int) @ global) @ 'm0 -> int @ _ -> (int -> (int -> int) @ global) @ exclave('m0)
    val k9_pair : (int -> (int -> int) @ 'm1) @ 'm0 -> (int -> (int -> int) @ 'm1) * (int -> (int -> int) @ 'm1) @ exclave('m0) with nonportable gc <= 'm1 and 'm1 <= global gc
    val k9_arg_local : (string @ local -> (int -> int) @ 'm1) @ 'm0 -> int @ _ -> (string @ local -> (int -> int) @ 'm1) * (string @ local -> (int -> int) @ 'm1) @ exclave('m0) with local nonportable gc <= 'm1 and 'm1 <= gc
    val k9_var : (string @ 'm1 -> (int -> int) @ 'm2) @ 'm0 -> int @ _ -> (string @ 'm1 -> (int -> int) @ 'm2) @ exclave('m0) with stage('m1) <= stage('m2) and provenance('m1) <= provenance('m2) and release(locality('m1)) <= locality('m2) and gc <= 'm2
    val k9_arg_only : (int -> int -> int) @ _ -> int @ _
    sealed
    client checked
    |}]
;;

let%expect_test "curry3 and flip accept local curried callbacks and reject \
                 local function values"
  =
  let source =
    {|
let curry3 f x y = f x y
let flip f x y = f y x
let app3 f x y z = f x y z
let cb_partial (g : string @ 'm -> int -> int) (x : string @ 'm) (y : int) = g x y
let cb_nontail (g : string @ 'm -> int -> int) (x : string @ 'm) =
  let p = g x in
  let r = p 1 in
  r
let shared b f g x y = (match b with true -> f | false -> g) x y
let regional_cb f x y =
  let g = f x in
  g y
|}
  in
  round_trip ~as_general:true source;
  let check files =
    let files =
      List.map files ~f:(fun (path, contents) -> { Source_file.path; contents })
    in
    Driver.check_files ~interpreter:Treewalk.interpreter files
    |> Result.map_error ~f:(fun errors ->
      List.map errors ~f:(fun error ->
        Diagnostic.to_string_hum
          ~contents:(fun path ->
            List.find_map files ~f:(fun (file : Source_file.t) ->
              Option.some_if (String.equal file.path path) file.contents))
          (Diagnostic.of_driver_error error)))
  in
  let interface =
    match check [ "a.stag", source ] with
    | Error errors -> failwith (String.concat errors)
    | Ok driver ->
      Option.value_exn
        (Stag_driver.Interface_file.print (Driver.checked driver) ~path:[ "A" ])
  in
  let ok_user =
    {|
let test_int (_ : unit) =
  let a : int @ local = 1 in
  A.curry3 (fun (x : int @ local) y -> y) a 2

let test_str (a : string @ local) =
  A.curry3 (fun (x : string @ local) y -> y) a 2

let test_box (a : box[int] @ local) =
  A.curry3 (fun (x : box[int] @ local) y -> y) a 2

let test_flip_str (a : string @ local) =
  A.flip (fun (x : string @ local) y -> y) 2 a

let test_flip_box (a : box[int] @ local) =
  A.flip (fun (x : box[int] @ local) y -> y) 2 a

let test_app3 (a : string @ local) (b : box[int] @ local) =
  A.app3 (fun (x : string @ local) (y : box[int] @ local) z -> z) a b 3

let test_global_fn_val (a : int) =
  let f (x : int) = let g (y : int) = y in g in
  A.curry3 f a 2

let test_cb_partial (a : string @ local) =
  A.cb_partial (fun (x : string @ local) y -> Int.add (String.length x) y) a 2

let test_cb_nontail_local_fn_val (a : string @ local) =
  let g (s : string @ local) = exclave_ stack_ (fun (y : int) -> Int.add (String.length s) y) in
  A.cb_nontail g a [@nontail]

let test_option_equal (a : option[string] @ local) (b : option[string] @ local) =
  Core.Option.equal (fun (x : string @ local) (y : string @ local) -> String.equal x y) a b
|}
  in
  (match
     check [ "a.stag", source; "a.stagi", interface; "ok.stag", ok_user ]
   with
   | Ok (_ : Driver.t) -> print_endline "ok_user checked"
   | Error errors -> List.iter errors ~f:print_string);
  let bad_local_fn_val =
    {|
let bad (a : string @ local) =
  let f (x : string @ local) = exclave_ stack_ (fun (y : int) -> y) in
  A.curry3 f a 2 [@nontail]
|}
  in
  (match
     check
       [ "a.stag", source; "a.stagi", interface; "bad.stag", bad_local_fn_val ]
   with
   | Ok (_ : Driver.t) -> print_endline "unexpectedly accepted local fn val"
   | Error errors -> List.iter errors ~f:print_string);
  let bad_regional_cb =
    {|
let bad (a : string @ local) =
  A.regional_cb (fun (x : string @ local) y -> y) a 2 [@nontail]
|}
  in
  (match
     check
       [ "a.stag", source; "a.stagi", interface; "bad.stag", bad_regional_cb ]
   with
   | Ok (_ : Driver.t) -> print_endline "unexpectedly accepted regional cb"
   | Error errors -> List.iter errors ~f:print_string);
  [%expect
    {|
    default @@ const
    val curry3 : ('a @ ('m0 <= regional >= portable) -> @(_) 'b @ ('m1 <= regional >= portable) -> 'c @ 'm2) @ _ -> 'a @ 'm0 -> 'b @ 'm1 -> 'c @ 'm2
    val flip : ('a @ ('m0 <= regional >= portable) -> @(_) 'b @ ('m1 <= regional >= portable) -> 'c @ 'm2) @ _ -> 'b @ 'm1 -> 'a @ 'm0 -> 'c @ 'm2
    val app3 : ('a @ ('m0 <= regional >= portable) -> @(_) 'b @ ('m1 <= regional >= portable) -> @(_) 'c @ ('m2 <= regional >= portable) -> 'd @ 'm3) @ _ -> 'a @ 'm0 -> 'b @ 'm1 -> 'c @ 'm2 -> 'd @ 'm3
    val cb_partial : (string @ 'm0 -> int -> int) @ _ -> string @ 'm0 -> int @ _ -> int @ _ with portable <= 'm0
    val cb_nontail : (string @ 'm0 -> (int -> int) @ 'm1) @ _ -> string @ 'm0 -> int @ _ with portable <= 'm0 and stage('m0) <= stage('m1) and provenance('m0) <= provenance('m1) and release(locality('m0)) <= locality('m1) and gc <= 'm1
    val shared : bool @ _ -> ('a @ ('m0 <= regional >= portable) -> ('b @ ('m1 <= regional >= portable) -> 'c @ 'm2) @ (<= regional)) @ _ -> ('a @ ('m0 <= regional >= portable) -> ('b @ ('m1 <= regional >= portable) -> 'c @ 'm2) @ (<= regional)) @ _ -> 'a @ 'm0 -> 'b @ 'm1 -> 'c @ 'm2
    val regional_cb : ('a @ ('m0 <= regional >= portable) -> ('b @ ('m2 <= regional >= portable) -> 'c @ 'm3) @ 'm1) @ _ -> 'a @ 'm0 -> 'b @ 'm2 -> 'c @ 'm3 with stage('m1) <= stage('m3) and 'm1 <= regional
    sealed
    as general
    ok_user checked
    File "bad.stag", line 4, characters 11-12:
    4 |   A.curry3 f a 2 [@nontail]
                   ^
    Error: This expression has type string @ local -> (int -> int) @ local but an expression was expected of type string @ regional -> int -> int
    Their modes differ: This is local, because it is allocated by [stack_] (at bad.stag:3:40-67), then it is part of the value (at bad.stag:3:40-67), then the function returns it (at bad.stag:3:31-67), then it is a curried arrow's partial application (at a.stagi:2:54-55), then the function types are unified, including whether their results may take arguments after the region ends (not printed), but must be at most regional, because the function returns a function value, not the closure of a partial application (at bad.stag:3:2-4:27)
    File "bad.stag", line 3, characters 16-49:
    3 |   A.regional_cb (fun (x : string @ local) y -> y) a 2 [@nontail]
                        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: This is local, because it is annotated local (at bad.stag:3:35-40), then a partial application holds it (at bad.stag:3:16-49), then the partial application is made (at bad.stag:3:16-49), but must be at most regional, because it is annotated 'm1 <= regional (at a.stagi:8:187-202)
    |}]
;;

let%expect_test "function value cannot seal against curried arrow with \
                 variable argument or partial mode"
  =
  let check files =
    let files =
      List.map files ~f:(fun (path, contents) -> { Source_file.path; contents })
    in
    match Driver.check_files ~interpreter:Treewalk.interpreter files with
    | Ok (_ : Driver.t) -> print_endline "unexpectedly accepted"
    | Error errors ->
      List.iter errors ~f:(fun error ->
        print_string
          (Diagnostic.to_string_hum
             ~contents:(fun path ->
               List.find_map files ~f:(fun (file : Source_file.t) ->
                 Option.some_if (String.equal file.path path) file.contents))
             (Diagnostic.of_driver_error error)))
  in
  (* 1. Bare curried arrow [string @ _ -> int -> int] vs function value leaking
        [global] argument. *)
  check
    [ ( "a.stag"
      , {|
let mut leak = ""
let f (x : string @ global) =
  leak <- x;
  let g (y : int) = y in
  g
|}
      )
    ; "a.stagi", "val f : string @ _ -> int -> int\n"
    ];
  (* 2. Explicit curried arrow [int @ _ -> @(_) int -> int] vs function value. *)
  check
    [ "a.stag", "let f (x : int) = let g (y : int) = y in g\n"
    ; "a.stagi", "val f : int @ _ -> @(_) int -> int @@ const\n"
    ];
  (* 3. Functor signature matching path ([compiled_sig_elab.ml]). *)
  check
    [ ( "a.stag"
      , {|
module type S = sig
  val f : string @ _ -> int -> int
end
module type T = sig
  val f : string @ global -> (int -> int) @ global
end
module F (X : S) = struct
  let x = X.f
end
module G (Y : T) = struct
  module M = F(Y)
end
|}
      )
    ];
  check
    [ ( "a.stag"
      , {|
module type S = sig
  val f : int @ _ -> @(_) int -> int @@ const
end
module type T = sig
  val f : int @ _ -> (int -> int) @ global @@ const
end
module F (X : S) = struct
  let x = X.f
end
module G (Y : T) = struct
  module M = F(Y)
end
|}
      )
    ];
  (* 4. Functor application inside a module type ([compiled_sig_elab.ml]). *)
  check
    [ ( "a.stag"
      , {|
module type S = sig
  val f : string @ _ -> int -> int
end
module type T = sig
  val f : string @ global -> (int -> int) @ global
end
module type U = sig
  module F : functor (X : S) -> sig type t end
  module Y : T
  val x : F(Y).t
end
|}
      )
    ];
  check
    [ ( "a.stag"
      , {|
module type S = sig
  val f : int @ _ -> @(_) int -> int @@ const
end
module type T = sig
  val f : int @ _ -> (int -> int) @ global @@ const
end
module type U = sig
  module F : functor (X : S) -> sig type t end
  module Y : T
  val x : F(Y).t
end
|}
      )
    ];
  [%expect
    {|
    File "a.stagi", line 1, characters 0-32:
    1 | val f : string @ _ -> int -> int
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: The value f returns a function value that may be local, but the signature's curried arrow lets a tail call give it further arguments: write the mode of the function value it returns, as in string -> (int -> int) @ global
    File "a.stag", lines 3-6, characters 0-3:
    3 | let f (x : string @ global) =
    4 |   leak <- x;
    5 |   let g (y : int) = y in
    6 |   g
    Note: The module defines it here
    File "a.stagi", line 1, characters 0-43:
    1 | val f : int @ _ -> @(_) int -> int @@ const
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: The value f returns a function value that may be local, but the signature's curried arrow lets a tail call give it further arguments: write the mode of the function value it returns, as in int -> (int -> int) @ global
    File "a.stag", line 1, characters 0-42:
    1 | let f (x : int) = let g (y : int) = y in g
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Note: The module defines it here
    File "a.stag", line 12, characters 13-14:
    12 |   module M = F(Y)
                      ^
    Error: The argument for the parameter X of A.F does not match its signature: The value f returns a function value that may be local, but the signature's curried arrow lets a tail call give it further arguments: write the mode of the function value it returns, as in string -> (int -> int) @ global
    File "a.stag", line 12, characters 13-14:
    12 |   module M = F(Y)
                      ^
    Error: The argument for the parameter X of A.F does not match its signature: The value f returns a function value that may be local, but the signature's curried arrow lets a tail call give it further arguments: write the mode of the function value it returns, as in int -> (int -> int) @ global
    File "a.stag", line 11, characters 10-16:
    11 |   val x : F(Y).t
                   ^^^^^^
    Error: The argument for the parameter X of F does not match its signature: The value f has type string -> int -> int, which is not as general as the type string -> int -> int of the signature
    File "a.stag", line 11, characters 10-16:
    11 |   val x : F(Y).t
                   ^^^^^^
    Error: The argument for the parameter X of F does not match its signature: The value f has type int -> int -> int, which is not as general as the type int -> int -> int of the signature
    |}]
;;

let%expect_test "stagi round trip for type t : unsized and with 'a : unsized" =
  let check files =
    let files =
      List.map files ~f:(fun (path, contents) -> { Source_file.path; contents })
    in
    match Driver.check_files ~interpreter:Treewalk.interpreter files with
    | Ok (_ : Driver.t) -> print_endline "OK"
    | Error errors ->
      List.iter errors ~f:(fun error ->
        print_endline (Diagnostic.of_driver_error error).message)
  in
  print_endline "=== valid stagi with type t : unsized and 'a : unsized ===";
  check
    [ ( "a.stagi"
      , {|
type t : unsized
val make : unit -> box[t]
val id_ptr : ptr['a] -> ptr['a] with 'a : unsized
|}
      )
    ; ( "a.stag"
      , {|
type t = int * int
let make (_ : unit) = Box.make (1, 2)
let id_ptr (p : ptr['a]) : ptr['a] with 'a : unsized = p
|}
      )
    ; ( "b.stag"
      , {|
let ok (_ : unit) =
  let b = A.make () in
  let _ = &(b.*) in
  ()
|}
      )
    ];
  print_endline "=== consumer dereferencing A.t from stagi rejected ===";
  check
    [ "a.stagi", {|
type t : unsized
val make : unit -> box[t]
|}
    ; "a.stag", {|
type t = int * int
let make (_ : unit) = Box.make (1, 2)
|}
    ; "b.stag", {|
let bad (_ : unit) = (A.make ()).*
|}
    ];
  print_endline "=== sized impl rejected against unsized stagi ===";
  check
    [ "a.stagi", {|
val id_ptr : ptr['a] -> ptr['a] with 'a : unsized
|}
    ; "a.stag", {|
let id_ptr (p : ptr['a]) : ptr['a] = p
|}
    ];
  [%expect
    {|
    === valid stagi with type t : unsized and 'a : unsized ===
    OK
    === consumer dereferencing A.t from stagi rejected ===
    The type `A.t` is unsized (contains an abstract type from an unpacked first-class module); wrap it in `box[...]` or `ptr[...]`
    === sized impl rejected against unsized stagi ===
    The value id_ptr has type ptr['a] @ 'm0 -> ptr['a] @ exclave('m0), which is not as general as the type ptr['a] -> ptr['a] with 'a : unsized of the signature
    |}]
;;

let%expect_test "M3 audit: multi-unit Type_env.Slice propagates \
                 has_unsized_seal"
  =
  let check files =
    let files =
      List.map files ~f:(fun (path, contents) -> { Source_file.path; contents })
    in
    match Driver.check_files ~interpreter:Treewalk.interpreter files with
    | Ok (_ : Driver.t) -> print_endline "OK"
    | Error errors ->
      List.iter errors ~f:(fun err ->
        print_endline (Diagnostic.of_driver_error err).message)
  in
  print_endline
    "=== consumer without own seals rejects deref of A.M.b (no stagi, via \
     Slice) ===";
  check
    [ ( "a.stag"
      , {|
module M : sig
  type t : unsized
  val b : box[t]
end = struct
  type t = int * int
  let b = Box.make (1, 2)
end
|}
      )
    ; "b.stag", {|
let bad (_ : unit) = A.M.b.*
|}
    ];
  [%expect
    {|
    === consumer without own seals rejects deref of A.M.b (no stagi, via Slice) ===
    The type `A.M.t` is unsized (contains an abstract type from an unpacked first-class module); wrap it in `box[...]` or `ptr[...]`
    |}]
;;
