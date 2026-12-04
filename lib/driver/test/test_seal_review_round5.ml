open! Import

let show source =
  match Mode_helpers.signature source with
  | Ok signature -> print_string signature
  | Error errors -> List.iter errors ~f:print_endline
;;

let%expect_test "two views of a hidden module take the same exception's \
                 arguments"
  =
  (* Implied views. *)
  show
    {|
module M : sig
  module I : sig type a val x : a exception E of a end
  module J : sig type a = int exception E of a end
end = struct
  module T = struct type a = int let x = 42 exception E of a end
  module I = T
  module J = T
end
let reveal (v : M.I.a) : int = match M.I.E v with M.J.E n -> n | _ -> 0
|};
  [%expect
    {| The exception M.J.E takes other arguments than M.I.E, the same exception, as seen from the root: one would make values of the other's types. To share the types, declare `module J = I` in the signature |}];
  (* Sealed aliases. *)
  show
    {|
module M : sig
  module I : sig type a val x : a exception E of a end
  module J : sig type a = int exception E of a end
end = struct
  module T = struct type a = int let x = 42 exception E of a end
  module I : sig type a val x : a exception E of a end = T
  module J : sig type a = int exception E of a end = T
end
|};
  [%expect
    {| The exception M.J.E takes other arguments than M.I.E, the same exception, as seen from the root: one would make values of the other's types. To share the types, define `module J = I` |}];
  (* One sealed, one implied. *)
  show
    {|
module M : sig
  module I : sig type a val x : a exception E of a end
  module J : sig type a = int exception E of a end
end = struct
  module T = struct type a = int let x = 42 exception E of a end
  module I : sig type a val x : a exception E of a end = T
  module J = T
end
|};
  [%expect
    {| The exception M.J.E takes other arguments than M.I.E, the same exception, as seen from the root: one would make values of the other's types. To share the types, declare `module J = I` in the signature |}];
  (* Inside an outer seal: checked from outside it. *)
  show
    {|
module Outer : sig
  module M : sig
    module I : sig type a val x : a exception E of a end
    module J : sig type a = int exception E of a end
  end
end = struct
  module M = struct
    module T = struct type a = int let x = 42 exception E of a end
    module I = T
    module J = T
  end
end
|};
  [%expect
    {| The exception Outer.M.J.E takes other arguments than Outer.M.I.E, the same exception, as seen from the root: one would make values of the other's types. To share the types, declare `module J = I` in the signature |}];
  (* A view of a hidden view, and the module itself. *)
  show
    {|
module M : sig
  module T : sig type a = int exception E of a end
  module J : sig type a val x : a exception E of a end
end = struct
  module T = struct type a = int let x = 42 exception E of a end
  module I : sig type a val x : a exception E of a end = T
  module J = I
end
|};
  [%expect
    {| The exception M.J.E takes other arguments than M.T.E, the same exception, as seen from the root: one would make values of the other's types. To share the types, declare `module J = T` in the signature |}];
  (* The module declaring both views may convert: it wrote both signatures. *)
  show
    {|
module T = struct type a = int let x = 42 exception E of a end
module I : sig type a val x : a exception E of a end = T
module J : sig type a = int exception E of a end = T
|};
  [%expect
    {|
    module T : sig
      type a = int
      val x : int
      exception E of a
    end
    module I : sig
      type a
      val x : a
      exception E of a
    end
    module J : sig
      type a = int
      exception E of a
    end
    |}]
;;

let%expect_test "views whose exception's arguments are concrete and the same \
                 may differ nominally"
  =
  show
    {|
module M : sig
  module I : sig type b = Box of int | Empty exception E of b end
  module J : sig type b = Box of int | Empty exception E of b end
end = struct
  module I = struct type b = Box of int | Empty exception E of b end
  module J = I
end
let convert (b : M.I.b) : M.J.b =
  match M.I.E b with M.J.E b -> b | _ -> M.J.Empty
|};
  [%expect
    {|
    module M : sig
      module I : sig
        type b = Box of int | Empty
        exception E of b
      end
      module J : sig
        type b = Box of int | Empty
        exception E of b
      end
    end
    val convert : M.I.b @ _ -> M.J.b @ _
    |}];
  (* Records, and parameters, recursively. *)
  show
    {|
module M : sig
  module I : sig
    type r['a] = { x : 'a; next : list[r['a]] }
    exception E of r[int] * (int -> int)
  end
  module J : sig
    type r['a] = { x : 'a; next : list[r['a]] }
    exception E of r[int] * (int -> int)
  end
end = struct
  module I = struct
    type r['a] = { x : 'a; next : list[r['a]] }
    exception E of r[int] * (int -> int)
  end
  module J = I
end
|};
  [%expect
    {|
    module M : sig
      module I : sig
        type r['a] = { x : 'a; next : list[r['a]] }
        exception E of r[int] * (int -> int)
      end
      module J : sig
        type r['a] = { x : 'a; next : list[r['a]] }
        exception E of r[int] * (int -> int)
      end
    end
    |}];
  (* An abstract type inside a nominal one: converting would reveal it. *)
  show
    {|
module M : sig
  module I : sig type a type b = Box of a exception E of b end
  module J : sig type a = int type b = Box of a exception E of b end
end = struct
  module I = struct type a = int type b = Box of a exception E of b end
  module J = I
end
|};
  [%expect
    {| The exception M.J.E takes other arguments than M.I.E, the same exception, as seen from the root: one would make values of the other's types. To share the types, declare `module J = I` in the signature |}];
  show
    {|
module M : sig
  module I : sig type a type b['x] = Box of 'x exception E of b[a] end
  module J : sig type a = int type b['x] = Box of 'x exception E of b[a] end
end = struct
  module I = struct type a = int type b['x] = Box of 'x exception E of b[a] end
  module J = I
end
|};
  [%expect
    {| The exception M.J.E takes other arguments than M.I.E, the same exception, as seen from the root: one would make values of the other's types. To share the types, declare `module J = I` in the signature |}];
  (* The workaround the error names. *)
  show
    {|
module M : sig
  module I : sig type a type b = Box of a exception E of b end
  module J = I
end = struct
  module I = struct type a = int type b = Box of a exception E of b end
  module J = I
end
|};
  [%expect
    {|
    module M : sig
      module I : sig
        type a
        type b = Box of a
        exception E of b
      end
      module J = I
    end
    |}]
;;

let%expect_test "a signature's mode argument doesn't match a weak one" =
  let cell =
    {|
type cell['p : mode] = { f : string @ 'p -> unit }
let need (x : string @ portable) = ()
|}
  in
  show
    (cell
     ^ {|
module M : sig val mut c : cell['m] @@ nonportable end = struct
  let mut c = { f = fun x -> () }
end
let set _ = M.c <- { f = fun x -> need x }
let use (x : string @ nonportable) = M.c.f x
|}
    );
  [%expect
    {| The value c has type cell[external], which is not as general as the type cell['m0] of the signature |}];
  (* Nested in a type's argument, and through an immutable [val]: [cell] is
     contravariant in its mode argument, so [list[cell[nonportable external]]]
     (top) genuinely matches [list[cell['m]]], while a non-top fixed mode
     ([portable]) or an invariant mode argument ([ptr]) does not. *)
  show
    (cell
     ^ {|
module M : sig val c : list[cell['m]] end = struct
  let mut r = { f = fun x -> () }
  let c = [r]
end
|}
    );
  [%expect
    {|
    type cell['m0 : mode] = { f : string @ 'm0 -> unit }
    val need : string @ 'm0 -> unit @ _ with portable <= 'm0 and 'm0 <= portable
    module M : sig
      val c : list[cell[_]]
    end
    |}];
  show
    (cell
     ^ {|
module M : sig val c : list[cell['m]] end = struct
  let mut r = { f = fun x -> need x }
  let c = [r]
end
|}
    );
  [%expect
    {| The value c has type list[cell[portable external]], which is not as general as the type list[cell['m0]] of the signature |}];
  show
    {|
module M : sig val c : list[ptr[string @@ 'm]] end = struct
  let mut r = Ptr.make "a"
  let c = [r]
end
|};
  [%expect
    {| The value c has type list[ptr[string]], which is not as general as the type list[ptr[string @@ 'm0]] of the signature |}];
  (* Without the seal, the definition fixes it. *)
  show
    (cell
     ^ {|
module M = struct let mut c = { f = fun x -> () } end
let set _ = M.c <- { f = fun x -> need x }
|}
    );
  [%expect
    {| This is nonportable, because M.c is not generalized, so its type's mode arguments are fixed by its definition, then the types are unified, then x is passed to the function (at t.stag:6:25-40), then x is used (at t.stag:6:39-40), then it is passed to a function (at t.stag:6:34-40), but must be at most portable, because it is annotated portable (at t.stag:3:23-31) |}];
  (* The mode it is fixed to, or a generalized value, match. *)
  show
    (cell
     ^ {|
module M : sig val mut c : cell[external] end = struct
  let mut c = { f = fun x -> () }
end
module N : sig val c : cell['m] end = struct let c = { f = fun x -> () } end
let use (x : string @ portable) = N.c.f x
|}
    );
  [%expect
    {|
    type cell['m0 : mode] = { f : string @ 'm0 -> unit }
    val need : string @ 'm0 -> unit @ _ with portable <= 'm0 and 'm0 <= portable
    module M : sig
      val mut c : cell[external]
    end
    module N : sig
      val c : cell[_]
    end
    val use : string @ 'm0 -> unit @ _ with portable <= 'm0 and 'm0 <= global portable
    |}]
;;

let%expect_test "a signature's arrows have the default curry" =
  let f =
    {|
module M : sig val f : int -> (int -> int) @ local end = struct
  let f (x : int) = exclave_ stack_ (fun (y : int) -> Int.add x y)
end
|}
  in
  show (f ^ "let call (a : int) = M.f a 2");
  [%expect
    {| This is local, because it is annotated local (at t.stag:2:45-50), then a tail call gives it further arguments, after the current region has ended (mark the call [@nontail]) (at t.stag:5:21-26), but must be at most regional, because a function type fixes it, as the function types are unified |}];
  (* Without the seal. *)
  show
    {|
module M = struct
  let f (x : int) = exclave_ stack_ (fun (y : int) -> Int.add x y)
end
let call (a : int) = M.f a 2
|};
  [%expect
    {| This is local, because it is allocated by [stack_] (at t.stag:3:29-66), then it is part of the value (at t.stag:3:29-66), then the function returns it (at t.stag:3:20-66), then a tail call gives it further arguments, after the current region has ended (mark the call [@nontail]) (at t.stag:5:21-26), but must be at most regional, because the function returns a function value, not the closure of a partial application (at t.stag:3:20-66), then the function types are unified, including whether their results may take arguments after the region ends (not printed) |}];
  show (f ^ "let call (a : int) = M.f a 2 [@nontail]");
  [%expect
    {|
    module M : sig
      val f : int -> (int -> int) @ local
    end
    val call : int @ _ -> int @ _
    |}];
  (* Through a [val mut]. *)
  show
    {|
module M : sig val mut f : int -> (int -> int) @ local end = struct
  let mut f = fun (x : int) -> exclave_ stack_ (fun (y : int) -> Int.add x y)
end
let call (a : int) = M.f a 2
|};
  [%expect
    {| This is local, because it is annotated local (at t.stag:2:49-54), then a tail call gives it further arguments, after the current region has ended (mark the call [@nontail]) (at t.stag:5:21-26), but must be at most regional, because a function type fixes it, as the function types are unified |}];
  (* A curried function's tail calls are as without the seal. *)
  show
    {|
module M : sig val add : int -> int -> int end = struct
  let add (x : int) (y : int) = Int.add x y
end
let call (a : int) = M.add a 2
|};
  [%expect
    {|
    module M : sig
      val add : int -> int -> int
    end
    val call : int @ _ -> int @ _
    |}]
;;

let%expect_test "inside the seal, a described alias's types are its target's" =
  show
    {|
module M : sig
  module I : sig type b = Box of int | Empty val get : b -> int end
  module J : sig type b = Box of int | Empty end
  val use : int
end = struct
  module I = struct
    type b = Box of int | Empty
    let get (x : b) : int = match x with Box n -> n | Empty -> 0
  end
  module J = I
  let use = I.get (J.Box 3)
  let back (x : I.b) : J.b = x
end
let outside_differs = M.I.get (M.J.Box 3)
|};
  [%expect
    {| This expression has type M.J.b but an expression was expected of type M.I.b |}];
  (* Within a nested module of the seal too, but not past an inner seal. *)
  show
    {|
module M : sig
  module I : sig type b = Box of int end
  module J : sig type b = Box of int end
end = struct
  module I = struct type b = Box of int end
  module J = I
  module K = struct let k (x : I.b) : J.b = x end
end
module N : sig
  module I : sig type b = Box of int end
  module J : sig type b = Box of int end
end = struct
  module I = struct type b = Box of int end
  module J : sig type b = Box of int end = I
  let k (x : I.b) : J.b = x
end
|};
  [%expect
    {| This expression has type N.I.b but an expression was expected of type N.J.b |}]
;;

let%expect_test "through a signature, a curried function with a local partial \
                 application takes no further arguments in a tail call"
  =
  (* The signature can't tell it from a function returning a local closure. *)
  show
    {|
module M : sig val h : int @ local -> int -> int end = struct
  let h (x @ local) (y : int) = Int.add y 1
end
let call (a : int) = M.h a 2
let call_nontail (a : int) = M.h a 2 [@nontail]
module N = struct let h (x @ local) (y : int) = Int.add y 1 end
let call_unsealed (a : int) = N.h a 2
|};
  [%expect
    {|
    module M : sig
      val h : int @ local -> int -> int
    end
    val call : int @ _ -> int @ _
    val call_nontail : int @ _ -> int @ _
    module N : sig
      val h : 'a @ 'm0 -> (int @ _ -> int @ _) @ 'm1 with local <= 'm0 and 'm0 <= 'm1 and gc <= 'm1
    end
    val call_unsealed : int @ _ -> int @ _
    |}]
;;
