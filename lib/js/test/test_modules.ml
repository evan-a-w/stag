open! Import
open Test_helpers

let%expect_test "nested modules, functors, and modular implicits" =
  check_same
    {|
module type Monoid = sig
  type t
  val empty : t
  val combine : t -> t -> t
end

module Fold (M : Monoid) = struct
  let fold_list xs =
    let loop acc ys =
      match ys with
      | Nil -> acc
      | Cons *(y, rest) -> loop (M.combine acc y) rest
    in
    loop M.empty xs
end

module Int_sum = struct
  type t = int
  let empty = 0
  let combine a b = Int.add a b
end

module Sum_fold = Fold (Int_sum)

type point = { x : int; y : int }

implicit module Point_eq : Eq with type t = point = struct
  type t = point
  let equal a b =
    match Int.equal a.x b.x with
    | true -> Int.equal a.y b.y
    | false -> false
end

implicit module Point_show : Show with type t = point = struct
  type t = point
  let show p =
    String.append "("
      (String.append (Int.to_string p.x)
         (String.append "," (String.append (Int.to_string p.y) ")")))
end

let _ =
  print_endline (Int.to_string (Sum_fold.fold_list [1; 2; 3; 4; 5]));
  let p1 = { x = 1; y = 2 } in
  let p2 = { x = 1; y = 2 } in
  let p3 = { x = 1; y = 3 } in
  print_endline (show p1);
  print_endline (match equal p1 p2 with true -> "eq" | false -> "neq");
  print_endline (match equal p1 p3 with true -> "eq" | false -> "neq")
|};
  [%expect {|
    15
    (1,2)
    eq
    neq
    |}]
;;

let%expect_test "first-class modules: Val, Mut, Exn, Package_addr on Val & \
                 Mut, aliasing"
  =
  check_same
    {|
module type Counter = sig
  val init : int
  val mut count : int
  exception Limit of int
  val bump : unit -> int
end

let make_counter start limit : (module Counter) =
  let module C = struct
    let init = start
    let mut count = start
    exception Limit of int
    let bump _ =
      match Int.ge count limit with
      | true -> raise (Limit count)
      | false ->
        count <- Int.add count 1;
        count
  end in
  (module C : Counter)

let _ =
  let pkg = make_counter 10 12 in
  let module C1 = (val pkg : Counter) in
  let module C2 = (val pkg : Counter) in
  (* Package_addr on Val and Mut *)
  let p_init = &C1.init in
  let p_count = &C1.count in
  print_endline (Int.to_string p_init.*);
  print_endline (Int.to_string p_count.*);
  (* Mutation via C1.bump is visible through C2.count and p_count *)
  print_endline (Int.to_string (C1.bump ()));
  print_endline (Int.to_string C2.count);
  p_count.* <- 12;
  print_endline (Int.to_string C1.count);
  (* Exception slot inside package *)
  let caught =
    match C1.bump () with
    | n -> Int.to_string n
    | exception C2.Limit n -> String.append "limit:" (Int.to_string n)
  in
  print_endline caught
|};
  [%expect {|
    10
    10
    11
    11
    12
    limit:12
    |}]
;;
