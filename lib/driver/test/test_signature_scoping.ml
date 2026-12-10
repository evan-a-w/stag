open! Import

(* How paths in signatures are found: their own modules and aliases first, a
   module type seeing only the modules declared before it, and module types
   compared up to abbreviations. *)

let%expect_test "a path through an alias of a signature's module" =
  File_check.check
    {|module type S = sig
  module A : sig type t = int end
  module M = A
  type z = M.t
end
module X : sig
  module A : sig type t = int end
  module M = A
  type z = M.t
  val z : z
end = struct
  module A = struct type t = int end
  module M = A
  type z = M.t
  let z : z = 1
end
let n : int = X.z|};
  [%expect
    {|
    module A : sig
      module type S = sig
        module A : sig
          type t = int
        end
        module M = A
        type z = A.t
      end
      module X : sig
        module A : sig
          type t = int
        end
        module M = A
        type z = A.t
        val z : z
      end
      val n : int
    end
    |}]
;;

let%expect_test "a path through an alias, in an interface file" =
  let unit = {|module A : sig type t = int end
module M = A
type z = M.t|} in
  File_check.check_files
    [ "u.stag", {|module A = struct type t = int end
module M = A
type z = M.t|}
    ; "u.stagi", unit
    ];
  [%expect
    {|
    module U : sig
      module A : sig
        type t = int
      end
      module M = A
      type z = A.t
    end
    |}]
;;

let%expect_test "an interface is checked in its own order" =
  File_check.check_files
    [ ( "u.stag"
      , {|module A = struct type t = int end
module type S = sig type w = A.t end
module B = struct type u = A.t end|}
      )
    ; ( "u.stagi"
      , {|module type S = sig type w = A.t end
module B : sig type u = A.t end
module A : sig type t = int end|}
      )
    ];
  [%expect
    {|
    File "u.stagi", line 1, characters 29-30:
    1 | module type S = sig type w = A.t end
                                     ^
    Error: Unbound module A
    File "u.stagi", line 2, characters 24-25:
    2 | module B : sig type u = A.t end
                                ^
    Error: Unbound module A
    |}];
  File_check.check_files
    [ ( "u.stag"
      , {|module type S = sig type w = A.t end
module A = struct type t = int end
module B = struct type u = A.t end|}
      )
    ; ( "u.stagi"
      , {|module A : sig type t = int end
module type S = sig type w = A.t end
module B : sig type u = A.t end|}
      )
    ];
  [%expect
    {|
    File "u.stag", line 1, characters 29-30:
    1 | module type S = sig type w = A.t end
                                     ^
    Error: Unbound module A
    |}]
;;

let%expect_test "module types are compared up to abbreviations" =
  File_check.check_files
    [ ( "u.stag"
      , {|module A = struct type t = int end
module type S = sig type w = A.t end
module type N = sig module type I = sig type w = A.t end end|}
      )
    ; ( "u.stagi"
      , {|module A : sig type t = int end
module type S = sig type w = int end
module type N = sig module type I = sig type w = int end end|}
      )
    ];
  [%expect
    {|
    module U : sig
      module A : sig
        type t = int
      end
      module type S = sig
        type w = int
      end
      module type N = sig
        module type I = sig
          type w = int
        end
      end
    end
    |}]
;;

let%expect_test "aliases of aliases, of enclosing signatures' modules, and \
                 cycles"
  =
  File_check.check
    {|module type S = sig
  module A : sig type t = int end
  module M = A
  module N = M
  type z = N.t
  module B : sig
    module K = A
    type u = K.t
    type v = N.t
  end
  module type T = sig type w = N.t end
end
module X : S = struct
  module A = struct type t = int end
  module M = A
  module N = M
  type z = N.t
  module B = struct
    module K = A
    type u = K.t
    type v = N.t
  end
  module type T = sig type w = N.t end
end
let n : int = Int.add (1 : X.z) (Int.add (1 : X.B.u) (1 : X.B.v))|};
  [%expect
    {|
    module A : sig
      module type S = sig
        module A : sig
          type t = int
        end
        module M = A
        module N = A
        type z = A.t
        module B : sig
          module K = A
          type u = A.t
          type v = A.t
        end
        module type T = sig
          type w = A.t
        end
      end
      module X : sig
        module A : sig
          type t = int
        end
        module M = A
        module N = X.M
        type z = A.t
        module B : sig
          module K = A
          type u = A.t
          type v = A.t
        end
        module type T = sig
          type w = A.t
        end
      end
      val n : int
    end
    |}];
  File_check.check
    {|module type S = sig
  module M = N
  module N = M
  type z = N.t
end|};
  [%expect
    {|
    File "a.stag", line 2, characters 13-14:
    2 |   module M = N
                     ^
    Error: The module alias A.S.M is cyclic
    |}]
;;

let%expect_test "an alias of a module outside the signature" =
  File_check.check
    {|module O = struct type t = string end
module type S = sig
  module M = O
  type z = M.t
  module B : sig type u = M.t end
  module type T = sig type w = M.t end
end
module X : S = struct
  module M = O
  type z = M.t
  module B = struct type u = M.t end
  module type T = sig type w = string end
end
let s : string = ("s" : X.B.u)|};
  [%expect
    {|
    module A : sig
      module O : sig
        type t = string
      end
      module type S = sig
        module M = O
        type z = O.t
        module B : sig
          type u = O.t
        end
        module type T = sig
          type w = O.t
        end
      end
      module X : sig
        module M = O
        type z = O.t
        module B : sig
          type u = O.t
        end
        module type T = sig
          type w = O.t
        end
      end
      val s : string
    end
    |}]
;;

let%expect_test "a signature's module type sees only the modules before it" =
  File_check.check
    {|module Q = struct type t = string end
module type S = sig
  module type T = sig type w = Q.t end
  module Q : sig type t = int end
  module type U = sig type w = Q.t end
end
module X : S = struct
  module type T = sig type w = string end
  module Q = struct type t = int end
  module type U = sig type w = int end
end|};
  [%expect
    {|
    module A : sig
      module Q : sig
        type t = string
      end
      module type S = sig
        module type T = sig
          type w = A.Q.t
        end
        module Q : sig
          type t = int
        end
        module type U = sig
          type w = Q.t
        end
      end
      module X : sig
        module type T = sig
          type w = A.Q.t
        end
        module Q : sig
          type t = int
        end
        module type U = sig
          type w = Q.t
        end
      end
    end
    |}];
  File_check.check
    {|module type S = sig
  module type T = sig module M = Q end
  module Q : sig end
end|};
  [%expect
    {|
    File "a.stag", line 2, characters 33-34:
    2 |   module type T = sig module M = Q end
                                         ^
    Error: Unbound module Q
    |}]
;;

let%expect_test "an interface's module type sees the modules outside it" =
  File_check.check_files
    [ "a.stag", {|type t = string|}
    ; ( "u.stag"
      , {|module type S = sig type w = A.t end
module A = struct type t = int end|}
      )
    ; ( "u.stagi"
      , {|module type S = sig type w = string end
module A : sig type t = int end|}
      )
    ];
  [%expect
    {|
    module A : sig
      type t = string
    end
    module U : sig
      module type S = sig
        type w = string
      end
      module A : sig
        type t = int
      end
    end
    |}]
;;

let%expect_test "module types compared up to abbreviations still differ" =
  File_check.check
    {|module A = struct type t = int  type p['a] = 'a * t end
module X : sig
  module type S = sig type w = string end
  module type P = sig type q['a] = 'a * int  exception E of A.t end
  module type R = sig type r['b]  type s = t  type t = int end
  module type V = sig val v : A.t end
end = struct
  module type S = sig type w = A.t end
  module type P = sig type q['b] = A.p['b]  exception E of int end
  module type R = sig type r['a]  type s = t  type t = A.t end
  module type V = sig val v : int end
end|};
  [%expect
    {|
    File "a.stag", line 3, characters 2-41:
    3 |   module type S = sig type w = string end
          ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: The module type S does not match its declaration in the signature
    File "a.stag", line 8, characters 2-38:
    8 |   module type S = sig type w = A.t end
          ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Note: The module defines it here
    |}]
;;

let%expect_test "values of module types compared up to abbreviations" =
  File_check.check
    {|module A = struct type t = int  type f = int -> int end
module X : sig
  module type Same = sig
    val v : A.t
    val f : A.f
    val g : int @ local -> int
    val mut m : A.t @@ portable
  end
  module type Poly = sig val f : 'a -> 'b end
  module type Mode = sig val g : int @ local -> int end
  module type Modality = sig val m : A.t @@ portable end
  module type Mut = sig val mut m : int end
end = struct
  module type Same = sig
    val v : int
    val f : int -> int
    val g : int @ local -> int
    val mut m : int @@ portable
  end
  module type Poly = sig val f : 'a -> 'a end
  module type Mode = sig val g : int -> int end
  module type Modality = sig val m : int end
  module type Mut = sig val m : int end
end|};
  [%expect
    {|
    File "a.stag", line 9, characters 2-45:
    9 |   module type Poly = sig val f : 'a -> 'b end
          ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: The module type Poly does not match its declaration in the signature
    File "a.stag", line 20, characters 2-45:
    20 |   module type Poly = sig val f : 'a -> 'a end
           ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Note: The module defines it here
    File "a.stag", line 10, characters 2-55:
    10 |   module type Mode = sig val g : int @ local -> int end
           ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: The module type Mode does not match its declaration in the signature
    File "a.stag", line 21, characters 2-47:
    21 |   module type Mode = sig val g : int -> int end
           ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Note: The module defines it here
    File "a.stag", line 11, characters 2-56:
    11 |   module type Modality = sig val m : A.t @@ portable end
           ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: The module type Modality does not match its declaration in the signature
    File "a.stag", line 22, characters 2-44:
    22 |   module type Modality = sig val m : int end
           ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Note: The module defines it here
    File "a.stag", line 12, characters 2-43:
    12 |   module type Mut = sig val mut m : int end
           ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: The module type Mut does not match its declaration in the signature
    File "a.stag", line 23, characters 2-39:
    23 |   module type Mut = sig val m : int end
           ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Note: The module defines it here
    |}]
;;

let%expect_test "values with type variables of module types compared up to \
                 abbreviations"
  =
  File_check.check
    {|module A = struct type l['a] = list['a]  type r[{..'r}] = {`a : int; ..'r} end
module X : sig
  module type Same = sig
    val head : A.l['a] -> 'a
    val get : A.r[{..'r}] -> {`a : int; ..'r}
    val pair : 'a -> 'b -> 'a * A.l['b]
  end
  module type Merged = sig val head : A.l['a] -> 'b end
  module type Swapped = sig val pair : 'a -> 'b -> 'a * A.l['b] end
end = struct
  module type Same = sig
    val head : list['b] -> 'b
    val get : {`a : int; ..'s} -> {`a : int; ..'s}
    val pair : 'b -> 'a -> 'b * list['a]
  end
  module type Merged = sig val head : list['a] -> 'a end
  module type Swapped = sig val pair : 'a -> 'b -> 'b * list['a] end
end|};
  [%expect
    {|
    File "a.stag", line 8, characters 2-55:
    8 |   module type Merged = sig val head : A.l['a] -> 'b end
          ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: The module type Merged does not match its declaration in the signature
    File "a.stag", line 16, characters 2-56:
    16 |   module type Merged = sig val head : list['a] -> 'a end
           ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Note: The module defines it here
    File "a.stag", line 9, characters 2-67:
    9 |   module type Swapped = sig val pair : 'a -> 'b -> 'a * A.l['b] end
          ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: The module type Swapped does not match its declaration in the signature
    File "a.stag", line 17, characters 2-68:
    17 |   module type Swapped = sig val pair : 'a -> 'b -> 'b * list['a] end
           ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Note: The module defines it here
    |}]
;;

let%expect_test "an alias of the prelude's module a later module shadows" =
  File_check.check_files
    [ ( "m.stag"
      , {|module B : sig module M = C end = struct module M = C end
module C = struct end|}
      )
    ];
  [%expect
    {|
    File "m.stag", line 1, characters 15-27:
    1 | module B : sig module M = C end = struct module M = C end
                       ^^^^^^^^^^^^
    Error: The module M does not match its declaration in the signature: it must be an alias of .C
    |}]
;;

let%expect_test "paths in module types that later items shadow are qualified" =
  File_check.check_files
    [ ( "m.stag"
      , {|type t = int
module A = struct type t = int end
module type S = sig
  val y : A.t
  module type T = sig val v : A.t  type w = t end
  module A : sig type t = string end
  type t = string
end
module O : sig
  module type T = sig val v : A.t end
  module A : sig type t = string end
end = struct
  module type T = sig val v : A.t end
  module A = struct type t = string end
end|}
      )
    ];
  [%expect
    {|
    module M : sig
      type t = int
      module A : sig
        type t = int
      end
      module type S = sig
        val y : M.A.t
        module type T = sig
          val v : M.A.t
          type w = t
        end
        module A : sig
          type t = string
        end
        type t = string
      end
      module O : sig
        module type T = sig
          val v : M.A.t
        end
        module A : sig
          type t = string
        end
      end
    end
    |}]
;;

let%expect_test "a signature's module sees only the modules before it" =
  File_check.check_files
    [ ( "m.stag"
      , {|module type S = sig
  module B : sig type u = A.t end
  module A : sig type t = int end
end|}
      )
    ];
  [%expect
    {|
    File "m.stag", line 2, characters 26-27:
    2 |   module B : sig type u = A.t end
                                  ^
    Error: Unbound module A
    |}];
  File_check.check_files
    [ ( "m.stag"
      , {|module A = struct type t = string end
module type S = sig
  module B : sig type u = A.t end
  module A : sig type t = int end
  module C : sig type u = A.t end
end
module X : S = struct
  module B = struct type u = string end
  module A = struct type t = int end
  module C = struct type u = int end
end|}
      )
    ];
  [%expect
    {|
    module M : sig
      module A : sig
        type t = string
      end
      module type S = sig
        module B : sig
          type u = M.A.t
        end
        module A : sig
          type t = int
        end
        module C : sig
          type u = A.t
        end
      end
      module X : sig
        module B : sig
          type u = M.A.t
        end
        module A : sig
          type t = int
        end
        module C : sig
          type u = A.t
        end
      end
    end
    |}]
;;

let%expect_test "an interface in another valid order" =
  File_check.check_files
    [ ( "u.stag"
      , {|module A = struct type t = int end
module type S = sig type w = A.t end
module C = struct type c = A.t end|}
      )
    ; ( "u.stagi"
      , {|module A : sig type t = int end
module C : sig type c = int end
module type S = sig type w = int end|}
      )
    ];
  [%expect
    {|
    module U : sig
      module A : sig
        type t = int
      end
      module C : sig
        type c = int
      end
      module type S = sig
        type w = int
      end
    end
    |}]
;;

let%expect_test "a module signature can name its own types and earlier \
                 submodules"
  =
  (* A nested module shadowing [type t] can still name the enclosing sealed
     module's [t], and an earlier submodule via the sealed module's name. *)
  File_check.check_files
    [ ( "u.stag"
      , {|type t = A of int | B of list[t]
module Sub = struct
  type s = string
end
module Inner = struct
  type t = { outer : U.t; sub : U.Sub.s }
  let make outer sub = { outer = outer; sub = sub }
end|}
      )
    ; ( "u.stagi"
      , {|type t = A of int | B of list[t]
module Sub : sig
  type s = string
end
module Inner : sig
  type t = { outer : U.t; sub : U.Sub.s }
  val make : U.t -> U.Sub.s -> t
end|}
      )
    ];
  [%expect
    {|
    module U : sig
      type t = A of int | B of list[t]
      module Sub : sig
        type s = string
      end
      module Inner : sig
        type t = { outer : U.t; sub : Sub.s }
        val make : U.t -> Sub.s -> t
      end
    end
    |}];
  (* A submodule declared later is still not visible via the module's own name. *)
  File_check.check_files
    [ ( "u.stag"
      , {|module Early = struct type u = int end
module Late = struct type t = int end|}
      )
    ; ( "u.stagi"
      , {|module Early : sig type u = U.Late.t end
module Late : sig type t = int end|}
      )
    ];
  [%expect
    {|
    File "u.stagi", line 1, characters 28-29:
    1 | module Early : sig type u = U.Late.t end
                                    ^
    Error: Unbound module U
    |}];
  (* When an outer module has the same name, types not declared by the inner
     module still resolve to the outer module. *)
  File_check.check
    {|module Q = struct type t = string end
module type S = sig
  module Q : sig type u = Q.t end
end
module X : S = struct
  module Q = struct type u = string end
end|};
  [%expect
    {|
    module A : sig
      module Q : sig
        type t = string
      end
      module type S = sig
        module Q : sig
          type u = A.Q.t
        end
      end
      module X : sig
        module Q : sig
          type u = A.Q.t
        end
      end
    end
    |}];
  (* An inner self-module shadows an outer signature's module of the same name,
     while members not declared in the inner self-module still fall back to the
     outer one. *)
  File_check.check
    {|module Outer : sig
  module Q : sig
    type t = string
    type u = bool
  end
  module A : sig
    module Q : sig
      type t = int
      module Inner : sig
        type t = bool
        val f : Q.t -> int
        val g : Q.u -> bool
      end
    end
  end
end = struct
  module Q = struct
    type t = string
    type u = bool
  end
  module A = struct
    module Q = struct
      type t = int
      module Inner = struct
        type t = bool
        let f (x : int) = x
        let g (b : bool) = b
      end
    end
  end
end|};
  [%expect
    {|
    module A : sig
      module Outer : sig
        module Q : sig
          type t = string
          type u = bool
        end
        module A : sig
          module Q : sig
            type t = int
            module Inner : sig
              type t = bool
              val f : Q.t -> int
              val g : Outer.Q.u -> bool
            end
          end
        end
      end
    end
    |}];
  (* A local module type expanded inside a module signature does not treat the
     module type's name as a self-module. *)
  File_check.check
    {|module M : sig
  module type S = sig
    type t
    val x : S.t
  end
  module N : S
end = struct
  module type S = sig
    type t
    val x : int
  end
  module N = struct
    type t = int
    let x = 1
  end
end|};
  [%expect
    {|
    File "a.stag", line 4, characters 12-13:
    4 |     val x : S.t
                    ^
    Error: Unbound module S
    |}]
;;
