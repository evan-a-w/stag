open! Import

(* A program using a functor is accepted, and prints the same, as the program
   with the functor's body written out for each instance, its parameter a module
   sealed by the parameter's signature with the argument's types. Prints the
   outcome of the functor's program, and the written out one's where they
   differ. *)
let paired ~functor_ ~written_out =
  let outcome source =
    match Mode_helpers.located_errors source with
    | Error errors -> sprintf "rejected (%d errors)" (List.length errors)
    | Ok () ->
      Source_helpers.run source;
      let output = [%expect.output] in
      "accepted: " ^ String.strip output
  in
  let functor_ = outcome functor_ in
  let written_out = outcome written_out in
  if String.equal functor_ written_out
  then print_endline functor_
  else print_s [%message "differ" functor_ written_out]
;;

let cell_functor =
  {|
module F (X : sig end) = struct
  let mut cell = None
  let store x = cell <- Some x
  let get u = cell
end
module I = F (struct end)
|}
;;

let cell_written_out =
  {|
module I = struct
  let mut cell = None
  let store x = cell <- Some x
  let get u = cell
end
|}
;;

let%expect_test "a local value stored in a weak cell" =
  let uses =
    {|
let fill (y : int) = let p = stack_ (Ptr.make y) in I.store p [@nontail]
let main = fill 5; match I.get () with Some p -> p.* | None -> 0
|}
  in
  paired ~functor_:(cell_functor ^ uses) ~written_out:(cell_written_out ^ uses);
  [%expect {| rejected (1 errors) |}]
;;

let%expect_test "a global value stored in a weak cell" =
  let uses =
    {|
let fill (y : int) = I.store (Ptr.make y)
let main = fill 5; match I.get () with Some p -> p.* | None -> 0
|}
  in
  paired ~functor_:(cell_functor ^ uses) ~written_out:(cell_written_out ^ uses);
  [%expect {| accepted: (main 5) |}]
;;

let%expect_test "a pointer-free value stored in a weak cell" =
  let uses =
    {|
let fill (y : int) = I.store y
let main = fill 5; match I.get () with Some n -> n | None -> 0
|}
  in
  paired ~functor_:(cell_functor ^ uses) ~written_out:(cell_written_out ^ uses);
  [%expect {| accepted: (main 5) |}]
;;

let%expect_test "a nonportable value of a weak cell used as portable" =
  let uses =
    {|
let fill (f : int -> int) = I.store f
let use u = match I.get () with Some f -> let g @ portable = f in g 1 | None -> 0
|}
  in
  paired ~functor_:(cell_functor ^ uses) ~written_out:(cell_written_out ^ uses);
  [%expect {| rejected (1 errors) |}]
;;

let%expect_test "a read_only value of a weak cell written through" =
  let uses =
    {|
let fill (p : ptr[int] @ read_only) = I.store p
let main = match I.get () with Some p -> p.* <- 1 | None -> ()
|}
  in
  paired ~functor_:(cell_functor ^ uses) ~written_out:(cell_written_out ^ uses);
  [%expect {| rejected (1 errors) |}]
;;

let%expect_test "two instances, each with its own uses" =
  let functor_ =
    cell_functor
    ^ {|
module J = F (struct end)
let a (y : int) = I.store y
let b (y : int) = J.store (Ptr.make y)
let main = a 1; b 2; (I.get (), match J.get () with Some p -> p.* | None -> 0)
|}
  in
  let written_out =
    cell_written_out
    ^ {|
module J = struct
  let mut cell = None
  let store x = cell <- Some x
  let get u = cell
end
let a (y : int) = I.store y
let b (y : int) = J.store (Ptr.make y)
let main = a 1; b 2; (I.get (), match J.get () with Some p -> p.* | None -> 0)
|}
  in
  paired ~functor_ ~written_out;
  [%expect {| accepted: (main ((Some 1) 2)) |}]
;;

let sealed_arg =
  {|
module type T = sig
  type t
  val v : t
  val show : t -> string
end
module A = struct
  type t = string
  let v = "hello"
  let show (s : string) = s
end
module V : T = A
|}
;;

let%expect_test "a sealed argument" =
  let functor_ =
    sealed_arg
    ^ {|
module F (X : T) = struct
  let mut r = None
  let set x = r <- Some x
  let init = set X.v
  let shown u = match r with Some x -> X.show x | None -> ""
end
module I = F (V)
let main = I.shown ()
|}
  in
  let written_out =
    sealed_arg
    ^ {|
module I = struct
  module X : T with type t = V.t = V
  let mut r = None
  let set x = r <- Some x
  let init = set X.v
  let shown u = match r with Some x -> X.show x | None -> ""
end
let main = I.shown ()
|}
  in
  paired ~functor_ ~written_out;
  [%expect {| accepted: (main hello) |}];
  let uses = {|
let bad = I.set "str"
|} in
  paired ~functor_:(functor_ ^ uses) ~written_out:(written_out ^ uses);
  [%expect {| rejected (1 errors) |}]
;;

let poly_arg =
  {|
module type T = sig
  type t
  val g : t -> t
end
module A = struct
  type t = int
  let g x = x
end
|}
;;

let%expect_test "an argument's values have the parameter's types" =
  let functor_ =
    poly_arg
    ^ {|
module F (O : T) = struct
  let h = O.g
end
module M = F (A)
|}
  in
  let written_out =
    poly_arg
    ^ {|
module M = struct
  module O : T with type t = A.t = A
  let h = O.g
end
|}
  in
  let int_use = {|
let main = M.h 1
|} in
  paired ~functor_:(functor_ ^ int_use) ~written_out:(written_out ^ int_use);
  [%expect {| accepted: (main 1) |}];
  let str_use = {|
let main = M.h "str"
|} in
  paired ~functor_:(functor_ ^ str_use) ~written_out:(written_out ^ str_use);
  [%expect {| rejected (1 errors) |}]
;;

let%expect_test "a parameter's signature giving a value a stricter mode" =
  let arg =
    {|
module type T = sig
  val f : ptr[int] @ global -> int
end
module A = struct
  let f (p : ptr[int]) = p.*
end
|}
  in
  let functor_ =
    arg
    ^ {|
module F (O : T) = struct
  let call (p : ptr[int]) = O.f p
end
module M = F (A)
let main (y : int) = let p = stack_ (Ptr.make y) in A.f p
|}
  in
  let written_out =
    arg
    ^ {|
module M = struct
  module O : T = A
  let call (p : ptr[int]) = O.f p
end
let main (y : int) = let p = stack_ (Ptr.make y) in A.f p
|}
  in
  let use =
    {|
let local (y : int) = let p = stack_ (Ptr.make y) in M.call p
|}
  in
  paired ~functor_:(functor_ ^ use) ~written_out:(written_out ^ use);
  [%expect {| rejected (1 errors) |}]
;;
