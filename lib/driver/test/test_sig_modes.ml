open! Import

let show source =
  match Mode_helpers.signature source with
  | Ok signature -> print_string signature
  | Error errors -> List.iter errors ~f:print_endline
;;

let%expect_test "a sig's vals take mode variables and constraints" =
  show
    {|
module M : sig
  val id : string @ 'm -> string @ 'n
    with 'm <= 'n and release(locality('m)) <= locality('n)
  val poly : string @ local -> string @ local
  val k : int @@ const
  val local_arg : string @ local -> int
end = struct
  let id (x : string @ 'm) : string @ 'n with 'm <= 'n = x
  let poly (x : string @ 'm) : string @ 'm = x
  let k @ const = 1
  let local_arg (_ @ local) = 1
end
let keep (s @ local) = exclave_ M.id s
let c @ const = M.k
|};
  [%expect
    {|
    module M : sig
      val id : string @ 'm0 -> string @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
      val poly : string @ local -> string @ local
      val k : int
      val local_arg : string @ local -> int
    end
    val keep : string @ 'm0 -> string @ 'm1 with local <= 'm0 and 'm0 <= 'm1
    val c : int
    |}]
;;

let%expect_test "an implementation less general than its sig's modes" =
  show
    {|
module M : sig
  val fixed : string @ 'm -> string @ 'm
  val related : string @ 'm -> string @ 'n
end = struct
  let fixed (x : string @ global) : string @ global = x
  let related (x : string @ 'm) : string @ 'm = x
end
|};
  [%expect
    {|
    The value fixed has type string @ 'm0 -> string @ 'm1 with stage('m0) <= stage('m1) and provenance('m0) <= provenance('m1) and 'm0 <= global and 'm1 <= global, which is not as general as the type string @ 'm0 -> string @ 'm0 of the signature
    The value related has type string @ 'm0 -> string @ 'm0 with release(locality('m0)) <= locality('m0), which is not as general as the type string @ 'm0 -> string @ 'm1 of the signature
    |}]
;;

let%expect_test "mode-polymorphic vals in nested modules and module types" =
  show
    {|
module type S = sig
  type r = {s : string @@ gc}
  val field : r @ 'm -> string @ 'n
    with stage('m) <= stage('n) and meet(provenance('m), gc) <= provenance('n)
      and release(locality('m)) <= locality('n)
end
module M : sig
  module N : S
end = struct
  module N = struct
    type r = {s : string @@ gc}
    let field (r : r) = r.s
  end
end
let f (r : M.N.r) = M.N.field r
|};
  [%expect
    {|
    module type S = sig
      type r = {s : string @@ gc}
      val field :
        r @ 'm -> string @ 'n
          with stage('m) <= stage('n)
          and meet(provenance('m), gc) <= provenance('n)
          and release(locality('m)) <= locality('n)
    end
    module M : sig
      module N : sig
        type r = { s : string @@ gc }
        val field : r @ 'm0 -> string @ 'm1 with stage('m0) <= stage('m1) and meet(provenance('m0), gc) <= provenance('m1) and release(locality('m0)) <= locality('m1)
      end
    end
    val f : M.N.r @ 'm0 -> string @ 'm1 with stage('m0) <= stage('m1) and meet(provenance('m0), gc) <= provenance('m1) and release(locality('m0)) <= locality('m1)
    |}]
;;

let%expect_test "C1: meet in sig cannot be satisfied by stronger edge in impl" =
  show
    {|
module M : sig
  val leak : ptr[int] @ global 'm -> (int @ global 'n -> ptr[int] @ global 'o) @ global 'c
    with meet('m, 'n) <= 'o and 'm <= 'c and gc <= 'c
end = struct
  let leak x _ = x
end
|};
  [%expect
    {| The value leak has type 'a @ 'm0 -> @('m1) 'b @ _ -> 'a @ 'm2 with stage('m0) <= stage('m1) and provenance('m0) <= provenance('m1) and release(locality('m0)) <= locality('m1) and 'm0 <= 'm2 and release(locality('m0)) <= locality('m2) and gc <= 'm1, which is not as general as the type ptr[int] @ global 'm0 -> (int @ global 'm2 -> ptr[int] @ global 'm3) @ global 'm1 with 'm0 <= 'm1 and meet(stage('m0), stage('m2)) <= stage('m3) and meet(provenance('m0), provenance('m2)) <= provenance('m3) and meet(access('m0), access('m2)) <= access('m3) and gc <= 'm1 of the signature |}];
  show
    {|
module M : sig
  val leak : ((unit -> ptr[int] @ 'm) * (unit -> int @ 'n)) @ local -> ptr[int] @ 'o
    with meet('m, 'n) <= 'o and nonportable <= 'o
end = struct
  let leak pair = match pair with | (f, _) -> exclave_ f ()
end
|};
  [%expect
    {|
    The value leak has type (unit @ _ -> 'a @ 'm1) * 'b @ 'm0 -> 'a @ 'm2 with stage('m0) <= stage('m2) and 'm1 <= 'm2, which is not as general as the type (unit -> ptr[int] @ 'm0) * (unit -> int @ 'm1) @ local -> ptr[int] @ 'm2 with nonportable <= 'm2 and meet(provenance('m0), provenance('m1)) <= provenance('m2) and meet(locality('m0), locality('m1)) <= locality('m2) and meet(access('m0), access('m1)) <= access('m2) of the signature
    |}]
;;

let%expect_test "C5: meet coupling sig var to weak outer variable is rejected" =
  show
    {|
type r = { f : string }
let pure_meet (_ : ptr[r @@ 'a]) (_ : offset[r, string @@ 'b]) : string @ 'c
  with meet(provenance('a), provenance('b)) <= provenance('c) = "ok"
module M : sig
  val check : ptr[r @@ 'a] -> string @ gc
  val mut saved : option[offset[r, string @@ external]]
end = struct
  let mut saved = None
  let check (p : ptr[r @@ 'a]) =
    match saved with
    | None -> "ok"
    | Some o -> let s @ gc = pure_meet p o in s
end
|};
  [%expect
    {| The value check has type ptr[r @@ _] @ _ -> string @ 'm0 with nonportable gc <= 'm0, which is not as general as the type ptr[r @@ 'm0] -> string of the signature (a mode variable is constrained by an outer binding: it is annotated meet(provenance('a), provenance('b)) <= provenance('c) (at t.stag:4:23-60)) |}]
;;

let%expect_test "S2: type declaration mode parameter constraints added by impl \
                 are rejected"
  =
  show
    {|
type res['p : mode] = unit -> string @ 'p
type ignore_res['a] = int
module M : sig
  type f['p : mode] = int
end = struct
  type f['p : mode] = ignore_res[res['p]]
end
|};
  [%expect {| The type f does not match its declaration in the signature |}]
;;

let%expect_test "R4.6: generality error mentions outer binding constraint" =
  show
    {|
module M : sig
  val stash : ptr[int] @ global 'm -> unit
end = struct
  let mut cell = None
  let stash (p : ptr[int] @ global 'm) = cell <- Some p
end
|};
  [%expect
    {| The value stash has type ptr[int] @ 'm0 -> unit @ _ with 'm0 <= global, which is not as general as the type ptr[int] @ global 'm0 -> unit of the signature (a mode variable is constrained by an outer binding: p is passed to the function (at t.stag:6:41-55), then p is used (at t.stag:6:54-55), then it is held (at t.stag:6:54-55), then it is assigned to M.cell (at t.stag:6:41-55)) |}]
;;

let%expect_test "curried mode propagation through -> @(mode) and parenthesized \
                 moded arrows"
  =
  show
    {|
module M2 : sig
  val f : string @ local -> @(local) int -> int -> int
end = struct
  let f (s : string @ local) (n : int) (k : int) : int =
    Int.add (Int.add (String.length s) n) k
end
|};
  [%expect
    {|
    module M2 : sig
      val f : string @ local -> int -> int -> int
    end
    |}];
  show
    {|
module M3 : sig
  val f : int -> @(local) int -> int -> int
  val g : string @ local -> (int -> int -> int) @ local
  val h : string @ local -> (int -> int -> int) @ global
end = struct
  let f (a : int) (b : int) (c : int) : int = Int.add (Int.add a b) c
  let g (s : string @ local) (n : int) (k : int) : int =
    Int.add (Int.add (String.length s) n) k
  let h (s : string @ local) : (int -> int -> int) @ global =
    let len = String.length s in
    fun (n : int) (k : int) -> Int.add (Int.add len n) k
end
|};
  [%expect
    {|
    module M3 : sig
      val f : int -> (int -> int -> int) @ local
      val g : string @ local -> (int -> int -> int) @ local
      val h : string @ local -> (int -> int -> int) @ global
    end
    |}]
;;

let%expect_test "equivalent module types compare curried arrow modes across \
                 type abbreviations"
  =
  show
    {|
type my_int = int
module M : sig
  module type S = sig val f : int -> @(local) int -> int end
end = struct
  module type S = sig val f : my_int -> @(local) int -> int end
end
|};
  [%expect
    {|
    type my_int = int
    module M : sig
      module type S = sig
        val f : int -> @(local) int -> int
      end
    end
    |}];
  show
    {|
type my_int = int
module M : sig
  module type S = sig val f : int -> @(local) int -> int end
end = struct
  module type S = sig val f : my_int -> @(global) int -> int end
end
|};
  [%expect
    {| The module type S does not match its declaration in the signature |}];
  show
    {|
type my_int = int
module M : sig
  module type S = sig val f : int -> @(local) int -> int end
end = struct
  module type S = sig val f : my_int -> (int -> int) @ local end
end
|};
  [%expect
    {| The module type S does not match its declaration in the signature |}];
  (* Implicit fresh presence vars in code contexts must not unify with
     mut/immut. *)
  show
    {|
type u = int
module M : sig
  module type S = sig val c : <u>{z : int} end
end = struct
  module type S = sig val c : <int>{z : mut int} end
end
|};
  [%expect
    {| The module type S does not match its declaration in the signature |}];
  show
    {|
type u = int
module M : sig
  module type S = sig val c : <u>{z : int} end
end = struct
  module type S = sig val c : <int>{z : immut int} end
end
|};
  [%expect
    {| The module type S does not match its declaration in the signature |}];
  show
    {|
type u = int
module M : sig
  module type S = sig val c : <u>{z : int} end
end = struct
  module type S = sig val c : <int>{z : int} end
end
|};
  [%expect
    {|
    type u = int
    module M : sig
      module type S = sig
        val c : <u>{z : int}
      end
    end
    |}];
  (* Implicit fresh curry mode vars in code contexts must not collapse to Fixed
     global. *)
  show
    {|
type fn = int @ local -> int -> int
module M : sig
  module type S = sig val c : <int>{f : immut (int @ local -> int -> int)} end
end = struct
  module type S = sig val c : <int>{f : immut fn} end
end
|};
  [%expect
    {| The module type S does not match its declaration in the signature |}];
  show
    {|
type fn = int @ local -> int -> int
module M : sig
  module type S = sig val c : <int>{f : immut fn} end
end = struct
  module type S = sig val c : <int>{f : immut (int @ local -> int -> int)} end
end
|};
  [%expect
    {| The module type S does not match its declaration in the signature |}];
  show
    {|
type u = int
module M : sig
  module type S = sig val c : <u>{f : immut (int @ local -> int -> int)} end
end = struct
  module type S = sig val c : <int>{f : immut (int @ local -> int -> int)} end
end
|};
  [%expect
    {|
    type u = int
    module M : sig
      module type S = sig
        val c : <u>{f : immut int @ local -> int -> int}
      end
    end
    |}];
  (* matches_type_decl uses declaration elaboration: unmarked context entry is
     immut, not mut. *)
  show
    {|
type u = int
module M : sig
  type t = <u>{z : int}
end = struct
  type t = <int>{z : mut int}
end
|};
  [%expect {| The type t does not match its declaration in the signature |}];
  show
    {|
type u = int
module M : sig
  type t = <u>{z : int}
end = struct
  type t = <int>{z : immut int}
end
|};
  [%expect
    {|
    type u = int
    module M : sig
      type t = <u>{z : immut int}
    end
    |}]
;;

let%expect_test "unsatisfiable curried arrow in functor parameter signature \
                 points to the user's val, not <interface stub>"
  =
  let source =
    {|module type S = sig
  val f : string @ local -> @(global) int -> int
end
module F (X : S) = struct
  let g (s : string @ local) : int -> int = X.f s
end
|}
  in
  (match
     Driver.check_files
       ~interpreter:Treewalk.interpreter
       [ { Source_file.path = "t.stag"; contents = source } ]
   with
   | Ok _ -> print_endline "ok"
   | Error errors ->
     List.iter errors ~f:(fun error ->
       print_string
         (Diagnostic.to_string_hum
            ~contents:(fun path ->
              Option.some_if (String.equal path "t.stag") source)
            (Diagnostic.of_driver_error error))));
  [%expect
    {|
    File "t.stag", line 2, characters 2-48:
    2 |   val f : string @ local -> @(global) int -> int
          ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: This is local, because it is annotated local (at t.stag:2:19-24), then a partial application holds it (at t.stag:2:2-48), then the partial application is made (at t.stag:2:2-48), but must be at most global, because it is annotated global (at t.stag:2:30-36)
    |}]
;;

let%expect_test "equivalent module types relate pointer_free constraints by \
                 their variables"
  =
  show
    {|
module M : sig
  module type S = sig val f : 'a -> 'b -> 'a with 'a : pointer_free end
end = struct
  module type S = sig val f : 'c -> 'd -> 'c with 'c : pointer_free end
end
|};
  show
    {|
module M : sig
  module type S = sig val f : 'a -> 'b -> 'a with 'a : pointer_free end
end = struct
  module type S = sig val f : 'a -> 'b -> 'a with 'b : pointer_free end
end
|};
  [%expect
    {|
    module M : sig
      module type S = sig
        val f : 'a -> 'b -> 'a with 'a : pointer_free
      end
    end
    The module type S does not match its declaration in the signature
    |}]
;;

let%expect_test "equivalent module types relate pointer_free row variables, \
                 apart from type variables"
  =
  show
    {|
module M : sig
  module type S = sig val f : {..'r} -> {..'r} with ..'r : pointer_free end
end = struct
  module type S = sig val f : {..'s} -> {..'s} with ..'s : pointer_free end
end
|};
  show
    {|
module M : sig
  module type S = sig val f : <'a>{..'a} -> 'a with 'a : pointer_free end
end = struct
  module type S = sig val f : <'a>{..'a} -> 'a with ..'a : pointer_free end
end
|};
  [%expect
    {|
    module M : sig
      module type S = sig
        val f : {..'r} -> {..'r} with ..'r : pointer_free
      end
    end
    The module type S does not match its declaration in the signature
    |}]
;;

let%expect_test "a pointer_free constraint names a variable of its type" =
  show {| let f (x : 'a with ..'a : pointer_free) = x |};
  show {| let f (x : {..'a} with 'a : pointer_free) = x |};
  show {| let f (x : 'a with 'b : pointer_free) = x |};
  show {| let f (x : 'a) (y : 'b with 'a : pointer_free) = y |};
  show {| module type S = sig val f : 'a -> 'a with ..'a : pointer_free end |};
  show
    {| module M : sig val f : 'a -> 'a with ..'a : pointer_free end = struct let f x = x end |};
  [%expect
    {|
    The constrained variable ..'a is not in the type: 'a is a type variable, constrained as 'a : pointer_free
    The constrained variable 'a is not in the type: ..'a is a row variable, constrained as ..'a : pointer_free
    The constrained variable 'b is not in the type
    val f : 'a @ 'm0 -> ('b @ 'm2 -> 'b @ 'm3) @ 'm1 with 'a : pointer_free and 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and 'm2 <= 'm3 and release(locality('m2)) <= locality('m3) and gc <= 'm1
    The constrained variable ..'a is not in the type: 'a is a type variable, constrained as 'a : pointer_free
    The constrained variable ..'a is not in the type: 'a is a type variable, constrained as 'a : pointer_free
    |}]
;;
