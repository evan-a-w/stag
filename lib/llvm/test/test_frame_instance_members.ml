open! Import
open Test_helpers

(* A coroutine literal in a function with implicit parameters holds, of each
   parameter, only the values its body reaches through it: by name ([C.copy]),
   or by an implicit argument chosen as the parameter (all of it) or as one of
   its modules (what it has). The generic check decides it once its body's
   implicit arguments are chosen, and every specialisation replays that, so
   frames are laid out alike in each. Frame sizes differ by backend, so these
   compare them. *)

let prelude =
  {|
type counted = { id : int }
implicit module Counted : Copy with type t = counted = struct
  type t = counted
  let free (_ : t @ local) = ()
  let copy (x : t) = { id = Int.add x.id 10 }
end
let size_of_val (_ : 'a) : int = Stag.Layout.size_of (type 'a : Stag.Type.t['a])
let show (name : string) (b : bool) =
  print_endline (String.append name (match b with true -> ": yes" | false -> ": no"))
let finish (co : (unit =[int]=> int)['k]) =
  let mut co = co in
  let _ = resume (&co) () in
  match resume (&co) () with
  | Return v -> print_endline (Int.to_string v)
  | Yield _ -> ()
|}
;;

let%expect_test "recursive evidence is supplied by the invocation that created \
                 it"
  =
  diff_source
    ~js:true
    (prelude
     ^ {|
let f {C : Copy with type t = counted} (x : counted) (n : int) =
  (match n with
   | 0 -> ()
   | _ ->
     let implicit module L : Copy with type t = counted = struct
       type t = counted
       let free (_ : t @ local) = ()
       let copy (x : t) = { id = Int.add x.id n }
     end in
     let mut co = f x (match n with 2 -> 1 | _ -> 0) in
     let _ = resume (&co) () in
     let mut co2 = copy co in
     let a = match resume (&co) () with Return v -> v | Yield v -> v in
     let b = match resume (&co2) () with Return v -> v | Yield v -> v in
     free co2;
     print_endline (Int.to_string (Int.add a b)));
  fun (_ : unit) => (yield 0; C.free x; x.id)
let _ =
  let mut co = f { id = 1 } 3 in
  let _ = resume (&co) () in
  let mut co2 = copy co in
  let a = match resume (&co) () with Return v -> v | Yield v -> v in
  let b = match resume (&co2) () with Return v -> v | Yield v -> v in
  free co2;
  print_endline (Int.to_string (Int.add a b));
  finish (f { id = 1 } 2)
|}
    );
  [%expect {|
    5
    12
    3
    4
    1
  |}]
;;

let%expect_test "each recursive call passes its own copy closure" =
  diff_source
    ~js:true
    (prelude
     ^ {|
let f {C : Copy with type t = counted} (x : counted) (n : int) =
  let y = C.copy x in
  print_endline (Int.to_string y.id);
  match n with
  | 0 -> ()
  | _ ->
    let implicit module L : Copy with type t = counted = struct
      type t = counted
      let free (_ : t @ local) = ()
      let copy (x : t) = { id = Int.add x.id n }
    end in
    f x (Int.sub n 1)
let _ = f { id = 1 } 3
|}
    );
  [%expect {|
    11
    4
    3
    2
  |}]
;;

let show_prelude =
  {|
module type Show = sig
  type t
  val show : t -> string
end
implicit module Int_show : Show with type t = int = struct
  type t = int
  let show (x : int) = Int.to_string x
end
|}
;;

let%expect_test "row evidence survives direct and partial recursive calls" =
  let test call =
    diff_source
      ~js:true
      (show_prelude
       ^ {|
let f {S : Show} (x : S.t) (n : int) (r : {`a : int; ..'r} with ..'r : Copy) =
  let _ = copy r in
  print_endline (S.show x);
  match n with
  | 0 -> ()
  | _ ->
    let implicit module L : Show with type t = int = struct
      type t = int
      let show (x : t) = Int.to_string (Int.add x n)
    end in
|}
       ^ call
       ^ {|
let _ = f 10 3 {`a = 0; `b = 2}
|})
  in
  test "f 10 (Int.sub n 1) r";
  test "let g = f 10 in g (Int.sub n 1) r";
  [%expect {|
    10
    13
    12
    11
    10
    13
    12
    11
  |}]
;;

let%expect_test "the transparent alias of a fixed argument stabilises" =
  diff_source
    ~js:true
    (show_prelude
     ^ {|
let f {S : Show with type t = int} (x : S.t) (n : int) =
  print_endline (S.show x);
  match n with
  | 0 -> ()
  | _ ->
    let implicit module L : Show with type t = S.t = struct
      type t = S.t
      let show (x : t) = Int.to_string n
    end in
    f x (Int.sub n 1)
let _ = f 10 3
|}
    );
  [%expect {|
    10
    3
    2
    1
  |}]
;;

let%expect_test "quantified members can be unused or instantiated independently"
  =
  let test use =
    diff_source
      ~js:true
      ({|
module type Show = sig
  type t
  val id : 'a -> 'a
  val show : t -> string
end
implicit module Int_show : Show with type t = int = struct
  type t = int
  let id x = x
  let show (x : int) = Int.to_string x
end
let f {S : Show} (x : S.t) (n : int) =
|}
       ^ use
       ^ {|
  print_endline (S.show x);
  match n with
  | 0 -> ()
  | _ ->
    let implicit module L : Show with type t = int = struct
      type t = int
      let id x = print_endline (Int.to_string n); x
      let show (x : t) = Int.to_string (Int.add x n)
    end in
    let g = f 10 in
    g (Int.sub n 1)
let _ = f 10 3
|}
      )
  in
  test "";
  test "print_endline (Int.to_string (S.id 7)); print_endline (S.id \"ok\");";
  test
    "let _ = (match n with 1 -> f x 0 | _ -> ()) in print_endline \
     (Int.to_string (S.id 7));";
  [%expect
    {|
    10
    13
    12
    11
    7
    ok
    10
    3
    7
    3
    ok
    13
    2
    7
    2
    ok
    12
    1
    7
    1
    ok
    11
    7
    10
    3
    7
    13
    2
    7
    12
    2
    7
    12
    1
    7
    11
  |}]
;;

let forwarding =
  {|
module type Id = sig
  type t
  val id : 'a -> 'a
end
implicit module Int_id : Id with type t = int = struct
  type t = int
  let id x = x
end
let start (n : int) =
  let implicit module Local : Id with type t = int = struct
    type t = int
    let id x = print_endline (Int.to_string n); x
  end in
  f 7 2
let _ = start 4
|}
;;

let%expect_test "nested quantified call waits for an outer constraint" =
  diff_source
    ~js:true
    {|
module type Id = sig
  type t
  val id : 'a -> 'a
end
let relay {S : Id} (x : S.t) = S.id x
let g {S : Id} (x : S.t) = relay x
let start (n : int) x =
  let implicit module Local : Id with type t = int = struct
    type t = int
    let id x = print_endline (Int.to_string n); x
  end in
  let f {S : Id} (a : S.t) = let _ = S.id a in g x in
  let y = f 7 in
  print_endline (Int.to_string (Int.add x y))
let _ = start 7 2
|};
  [%expect {|
    7
    7
    4
  |}]
;;

let%expect_test "quantified evidence forwarded through a recursive component" =
  diff_source
    ~js:true
    (forwarding
     ^ {|
let f {S : Id} (x : S.t) (n : int) =
  print_endline (Int.to_string (S.id n));
  match n with 0 -> () | _ -> g x (Int.sub n 1)
let g {S : Id} (x : S.t) (n : int) = f x n
|}
    );
  [%expect {|
    4
    2
    4
    1
    4
    0
  |}]
;;

let%expect_test "a local helper generalises over a quantified member" =
  diff_source
    ~js:true
    (forwarding
     ^ {|
let f {S : Id} (_ : S.t) (_ : int) =
  let h x = S.id x in
  print_endline (Int.to_string (h 7));
  print_endline (h "ok")
|}
    );
  [%expect {|
    4
    7
    4
    ok
  |}]
;;

let%expect_test "late uses travel through two forwarding functions" =
  diff_source
    ~js:true
    (forwarding
     ^ {|
let f {S : Id} (x : S.t) (n : int) =
  let _ = (match n with 0 -> () | _ -> g x (Int.sub n 1)) in
  let h x = let y = S.id x in y in
  print_endline (Int.to_string (h n));
  print_endline (h "ok")
let g {S : Id} (x : S.t) (n : int) = relay x n
let relay {S : Id} (x : S.t) (n : int) = f x n
|}
    );
  [%expect
    {|
    4
    0
    4
    ok
    4
    1
    4
    ok
    4
    2
    4
    ok
  |}]
;;

let%expect_test "late polymorphic uses reach each recursive instance through \
                 two helpers"
  =
  diff_source
    ~js:true
    (forwarding
     ^ {|
let f {S : Id} (x : S.t) (n : int) =
  let _ =
    match n with
    | 0 -> ()
    | _ ->
      let implicit module Next : Id with type t = int = struct
        type t = int
        let id a = print_endline (Int.to_string n); a
      end in
      g 7 (Int.sub n 1)
  in
  let h a = S.id a in
  print_endline (Int.to_string (h n));
  print_endline (h "ok")
let g {S : Id} (x : S.t) (n : int) = relay x n
let relay {S : Id} (x : S.t) (n : int) = f x n
|}
    );
  [%expect
    {|
    1
    0
    1
    ok
    2
    1
    2
    ok
    4
    2
    4
    ok
  |}]
;;

let%expect_test "a frame holds only the members its body reaches" =
  diff_source
    ~js:true
    (prelude
     ^ {|
let plain (_ : unit) = fun (_ : unit) => (yield 0; 1)
let uses_none {C : Copy} (_ : C.t) = fun (_ : unit) => (yield 0; 2)
let uses_copy {C : Copy} (x : C.t) =
  fun (_ : unit) => (yield 0; let y = C.copy x in C.free y; 3)
let uses_free {C : Copy} (x : C.t) =
  fun (_ : unit) => (yield 0; C.free x; 4)
let uses_whole {C : Copy} (x : C.t) =
  fun (_ : unit) => (yield 0; let y = copy x in free y; 5)
let holding_x (_ : unit) =
  let x = { id = 0 } in
  fun (_ : unit) => (yield 0; let _ = x in 6)

let _ =
  let c = { id = 1 } in
  let base_size = size_of_val (plain ()) in
  show "none holds nothing" (Int.equal (size_of_val (uses_none c)) base_size);
  show "free holds less than copy"
    (Int.lt (size_of_val (uses_free c)) (size_of_val (uses_copy c)));
  show "free holds more than x"
    (Int.lt (size_of_val (holding_x ())) (size_of_val (uses_free c)));
  show "an implicit argument holds the whole parameter"
    (Int.equal (size_of_val (uses_whole c)) (size_of_val (uses_copy c)));
  finish (uses_none c);
  finish (uses_copy c);
  finish (uses_free c);
  finish (uses_whole c);
  let base = 5 in
  let implicit module Local : Copy with type t = counted = struct
    type t = counted
    let free (_ : t @ local) = ()
    let copy (x : t) = { id = Int.add x.id base }
  end in
  show "local: none holds nothing" (Int.equal (size_of_val (uses_none c)) base_size);
  show "local: free is smaller than copy"
    (Int.lt (size_of_val (uses_free c)) (size_of_val (uses_copy c)));
  show "local: whole is copy"
    (Int.equal (size_of_val (uses_whole c)) (size_of_val (uses_copy c)));
  finish (uses_copy c);
  finish (uses_free c);
  finish (uses_whole c)
|}
    );
  [%expect
    {|
    none holds nothing: yes
    free holds less than copy: yes
    free holds more than x: yes
    an implicit argument holds the whole parameter: yes
    2
    3
    4
    5
    local: none holds nothing: yes
    local: free is smaller than copy: yes
    local: whole is copy: yes
    3
    4
    5
    |}]
;;

let%expect_test "the frame sizes on native backends" =
  diff_source
    (prelude
     ^ {|
module type Two = sig
  type t
  val a : t -> int
  module Sub : sig
    val b : t -> int
    val c : t -> int
  end
end
module Int_two = struct
  type t = int
  let a (x : t) = Int.add x 1
  module Sub = struct
    let b (x : t) = Int.add x 2
    let c (x : t) = Int.add x 3
  end
end
let one_sub {T : Two} (x : T.t) = fun (_ : unit) => (yield 0; T.Sub.c x)
let nested {T : Two} (x : T.t) =
  fun (_ : unit) =>
    (yield 0;
     let mut inner = fun (_ : unit) => (yield 0; T.Sub.b x) in
     let _ = resume (&inner) () in
     match resume (&inner) () with Return v -> v | Yield v -> v)
let uses_none {C : Copy} (_ : C.t) = fun (_ : unit) => (yield 0; 2)
let uses_free {C : Copy} (x : C.t) =
  fun (_ : unit) => (yield 0; C.free x; 4)
let uses_whole {C : Copy} (x : C.t) =
  fun (_ : unit) => (yield 0; let y = copy x in free y; 5)
let _ =
  let c = { id = 1 } in
  print_endline (Int.to_string (size_of_val (uses_none c)));
  print_endline (Int.to_string (size_of_val (uses_free c)));
  print_endline (Int.to_string (size_of_val (uses_whole c)));
  print_endline (Int.to_string (size_of_val (one_sub {Int_two} 1)));
  print_endline (Int.to_string (size_of_val (nested {Int_two} 1)))
|}
    );
  [%expect {|
    16
    32
    40
    32
    32
    |}]
;;

let%expect_test "an implicit argument whose type is the function's variable, \
                 chosen once the function generalises"
  =
  diff_source
    ~js:true
    (prelude
     ^ {|
let poly {C : Copy with type t = 'a} (x : 'a) =
  fun (_ : unit) => (yield 0; let y = copy x in free y; 7)
let poly_none {C : Copy with type t = 'a} (_ : 'a) =
  fun (_ : unit) => (yield 0; 8)
let uses_copy {C : Copy} (x : C.t) =
  fun (_ : unit) => (yield 0; let y = C.copy x in C.free y; 3)
let _ =
  let c = { id = 1 } in
  show "poly holds the parameter"
    (Int.equal (size_of_val (poly c)) (size_of_val (uses_copy c)));
  show "poly_none holds none of it"
    (Int.lt (size_of_val (poly_none c)) (size_of_val (poly c)));
  finish (poly c);
  finish (poly_none c)
|}
    );
  [%expect
    {|
    poly holds the parameter: yes
    poly_none holds none of it: yes
    7
    8
    |}]
;;

let%expect_test "members of a parameter's modules, nested literals and local \
                 functions"
  =
  diff_source
    ~js:true
    (prelude
     ^ {|
module type Two = sig
  type t
  val a : t -> int
  module Sub : sig
    val b : t -> int
    val c : t -> int
  end
end
module Int_two = struct
  type t = int
  let a (x : t) = Int.add x 1
  module Sub = struct
    let b (x : t) = Int.add x 2
    let c (x : t) = Int.add x 3
  end
end
let one_sub {T : Two} (x : T.t) = fun (_ : unit) => (yield 0; T.Sub.c x)
let all {T : Two} (x : T.t) =
  fun (_ : unit) => (yield 0; Int.add (T.a x) (Int.add (T.Sub.b x) (T.Sub.c x)))
let nested {T : Two} (x : T.t) =
  fun (_ : unit) =>
    (yield 0;
     let mut inner = fun (_ : unit) => (yield 0; T.Sub.b x) in
     let _ = resume (&inner) () in
     match resume (&inner) () with Return v -> v | Yield v -> v)
let in_local {T : Two} (x : T.t) =
  let get (y : T.t) = T.a y in
  fun (_ : unit) => (yield 0; get x)
let _ =
  show "one of three"
    (Int.lt (size_of_val (one_sub {Int_two} 1)) (size_of_val (all {Int_two} 1)));
  show "nested holds only what the inner literal uses"
    (Int.lt (size_of_val (nested {Int_two} 1)) (size_of_val (all {Int_two} 1)));
  finish (one_sub {Int_two} 10);
  finish (all {Int_two} 10);
  finish (nested {Int_two} 10);
  finish (in_local {Int_two} 10)
|}
    );
  [%expect
    {|
    one of three: yes
    nested holds only what the inner literal uses: yes
    13
    36
    12
    11
    |}]
;;

let%expect_test "a generic function copying its own literal's frame" =
  diff_source
    ~js:true
    (prelude
     ^ {|
let twice {C : Copy with type t = counted} (x : counted) =
  let mut co = fun (_ : unit) => (yield 0; let y = C.copy x in C.free y; y.id) in
  let _ = resume (&co) () in
  let mut co2 = copy co in
  let a = match resume (&co) () with Return v -> v | Yield v -> v in
  let b = match resume (&co2) () with Return v -> v | Yield v -> v in
  free co2;
  Int.add a b
let _ = print_endline (Int.to_string (twice { id = 1 }))
|}
    );
  [%expect {| 32 |}]
;;

let%expect_test "a frame holds the members a generalised local it reaches \
                 refers to or chooses"
  =
  diff_source
    ~js:true
    (prelude
     ^ {|
let by_name {C : Copy with type t = counted} (x : counted) =
  let k tag (z : counted) = let _ = tag in let w = C.copy z in w.id in
  fun (_ : unit) => (yield 0; let a = k 1 x in let b = k "s" x in Int.add a b)
let by_choice {C : Copy with type t = counted} (x : counted) =
  let k tag (z : counted) = let _ = tag in let w = copy z in w.id in
  fun (_ : unit) => (yield 0; let a = k 1 x in let b = k "s" x in Int.add a b)
let neither {C : Copy with type t = counted} (x : counted) =
  let k tag (z : counted) = let _ = tag in z.id in
  fun (_ : unit) => (yield 0; let a = k 1 x in let b = k "s" x in Int.add a b)
let _ =
  let c = { id = 1 } in
  show "by name holds more than neither"
    (Int.lt (size_of_val (neither c)) (size_of_val (by_name c)));
  show "by choice holds more than neither"
    (Int.lt (size_of_val (neither c)) (size_of_val (by_choice c)));
  finish (by_name c);
  finish (by_choice c);
  finish (neither c);
  let base = 5 in
  let implicit module Local : Copy with type t = counted = struct
    type t = counted
    let free (_ : t @ local) = ()
    let copy (x : t) = { id = Int.add x.id base }
  end in
  finish (by_name c);
  finish (by_choice c);
  finish (neither c)
|}
    );
  [%expect
    {|
    by name holds more than neither: yes
    by choice holds more than neither: yes
    22
    22
    2
    12
    12
    2
    |}]
;;

let%expect_test "sibling implicit calls wait for independent outer constraints" =
  let source =
    {|
module type Id = sig
  type t
  val id : 'a -> 'a
end
let use {S : Id} (x : S.t) = S.id x
let start n x y =
  let implicit module Local : Id with type t = int = struct
    type t = int
    let id x = print_endline (Int.to_string n); x
  end in
  let f {S : Id} (a : S.t) = let _ = S.id a in (use x, use y) in
  let pair = f 7 in
|}
  in
  diff_source
    ~js:true
    (source
     ^ {|
  let _ : int = x in
  let _ : int = y in
  match pair with (a, b) -> print_endline (Int.to_string (Int.add a b))
let _ = start 7 2 3
|}
    );
  [%expect {|
    7
    7
    7
    5
  |}];
  print_check_errors
    (source
     ^ {|
  let _ : int = x in
  let _ : string = y in
  pair
let _ = start 7 2 "missing"
|}
    );
  [%expect {| No implicit `Id` found for string |}]
;;

let%expect_test "missing implicit arguments in ordinary and generic calls" =
  let source =
    {|
module type Id = sig
  type t
  val id : 'a -> 'a
end
let both {A : Id} {B : Id} (x : A.t) (y : B.t) = (A.id x, B.id y)
|}
  in
  let test call =
    print_check_errors
      (source
       ^ {|
let start (n : int) x y =
  let implicit module Local : Id with type t = int = struct
    type t = int
    let id x = print_endline (Int.to_string n); x
  end in
  let pair = |}
       ^ call
       ^ {| in
  let _ : string = x in
  let _ : bool = y in
  pair
let _ = start 7 "first" true
|}
      )
  in
  test "both x y";
  [%expect
    {|
    No implicit `Id` found for string
    No implicit `Id` found for bool
    |}];
  test "let f {S : Id} (a : S.t) = let _ = S.id a in both x y in f 7";
  [%expect
    {|
    No implicit `Id` found for string
    No implicit `Id` found for bool
    |}]
;;
