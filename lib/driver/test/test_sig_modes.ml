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
    The value fixed has type string @ 'm0[<= global] -> string @ _[<= global, >= stage('m0), >= provenance('m0)], which is not as general as the type string @ 'm0 -> string @ 'm0 of the signature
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
      type r = { s : string @@ gc }
      val field : r @ 'm0 -> string @ 'm1[>= stage('m0)] with meet(provenance('m0), gc) <= provenance('m1) and release(locality('m0)) <= locality('m1)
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
    {| The value leak has type 'a @ 'm0 -> 'b @ _ -> 'a @ exclave('m0), which is not as general as the type ptr[int] @ global 'm0 -> (int @ global 'm1 -> ptr[int] @ global 'm2) @ global 'm3 with 'm0 <= 'm3 and meet(stage('m0), stage('m1)) <= stage('m2) and meet(provenance('m0), provenance('m1)) <= provenance('m2) and meet(access('m0), access('m1)) <= access('m2) and meet(ownership('m0), ownership('m1)) <= ownership('m2) and gc <= 'm3 of the signature |}];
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
    {| The value leak has type (unit @ _ -> 'a @ 'm0) * 'b @ 'm1 -> 'a @ _[>= 'm0, >= stage('m1)], which is not as general as the type (unit -> ptr[int] @ 'm0) * (unit -> int @ 'm1) @ local -> ptr[int] @ 'm2[>= nonportable] with meet(provenance('m0), provenance('m1)) <= provenance('m2) and meet(locality('m0), locality('m1)) <= locality('m2) and meet(access('m0), access('m1)) <= access('m2) and meet(ownership('m0), ownership('m1)) <= ownership('m2) of the signature |}]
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
    {| The value check has type ptr[r @@ _] @ _ -> string @ _[>= nonportable gc], which is not as general as the type ptr[r @@ 'm0] -> string of the signature (a mode variable is constrained by an outer binding: it is annotated meet(provenance('a), provenance('b)) <= provenance('c) (at t.stag:4:23-60)) |}]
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
    {| The value stash has type ptr[int] @ _[<= global] -> unit @ _, which is not as general as the type ptr[int] @ global 'm0 -> unit of the signature (a mode variable is constrained by an outer binding: p is passed to the function (at t.stag:6:41-55), then p is used (at t.stag:6:54-55), then it is held (at t.stag:6:54-55), then it is assigned to M.cell (at t.stag:6:41-55)) |}]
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
        val f : {..'a} -> {..'a} with ..'a : pointer_free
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
    val f : 'a @ _ -> 'b @ 'm0 -> 'b @ 'm1 with 'a : pointer_free and 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
    The constrained variable ..'a is not in the type: 'a is a type variable, constrained as 'a : pointer_free
    The constrained variable ..'a is not in the type: 'a is a type variable, constrained as 'a : pointer_free
    |}]
;;

(* [exclave(m)], inline bounds and [default %apply.Stag.Sig.const_vals]. The
   implementations are stdlib/core/option.stag's. *)

let option_impls =
  {|
  let some x = Some x
  let value_exn o =
    match o with
    | Some x -> x
    | None -> raise (Failure "Option.value_exn: None")
  let iter f o =
    match o with
    | Some x -> f x
    | None -> ()
  let both o1 o2 =
    match (o1, o2) with
    | Some x, Some y ->
      let p = (x, y) in
      Some p
    | _ -> None
  let to_list o =
    match o with
    | Some x -> [x]
    | None -> []
|}
;;

let%expect_test "exclave and bounds against the implementations" =
  show
    (sprintf
       {|
module O : sig
  default %%apply.Stag.Sig.const_vals
  val some : 'a @ 'm -> option['a] @ exclave('m)
  val value_exn : option['a] @ 'm -> 'a @ (exclave('m) >= nonportable gc)
  val to_list : option['a] @ ('m <= global) -> list['a] @ ('m >= gc)
  val iter : ('a @ ('m <= regional >= portable) -> unit @ _) @ _ -> option['a] @ 'm -> unit @ _
  val both : option['a] @ 'm -> option['b] @ 'm -> option['a * 'b] @ exclave('m)
end = struct %s end
|}
       option_impls);
  [%expect
    {|
    module O : sig
      val some : 'a @ 'm0 -> option['a] @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
      val value_exn : option['a] @ 'm0 -> 'a @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and nonportable gc <= 'm1
      val to_list : option['a] @ 'm0 -> list['a] @ 'm1 with 'm0 <= 'm1 and 'm0 <= global and gc <= 'm1
      val iter : ('a @ 'm0 -> unit @ _) @ _ -> option['a] @ 'm1 -> unit @ _ with portable <= 'm0 and stage('m1) <= stage('m0) and provenance('m1) <= provenance('m0) and meet(locality('m1), regional) <= locality('m0) and access('m1) <= access('m0) and ownership('m1) <= ownership('m0)
      val both : option['a] @ 'm0 -> option['b] @ 'm0 -> option['a * 'b] @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
    end
    |}]
;;

(* Whether vals [a] and [b] are equivalent, each direction checked by matching a
   module type of one against the other's. *)
let equivalent ~label a b =
  let matches a b =
    match
      Mode_helpers.signature
        (sprintf
           {|
type t
module X : sig
  module type T = sig %s end
end = struct
  module type T = sig %s end
end
|}
           a
           b)
    with
    | Ok _ -> true
    | Error _ -> false
  in
  print_s
    [%message
      label
        ~new_matches_old:(matches a b : bool)
        ~old_matches_new:(matches b a : bool)]
;;

let%expect_test "the new forms against the stdlib's with-forms" =
  equivalent
    ~label:"to_string"
    "default %apply.Stag.Sig.const_vals val to_string : t @ (<= global) -> \
     string"
    "val to_string : t @ 'm0 -> string @ 'm1 @@ const with 'm0 <= global and \
     nonportable gc <= 'm1";
  equivalent
    ~label:"to_string, its result bounded"
    "default %apply.Stag.Sig.const_vals val to_string : t @ (<= global) -> \
     string @ (>= nonportable gc)"
    "val to_string : t @ 'm0 -> string @ 'm1 @@ const with 'm0 <= global and \
     nonportable gc <= 'm1";
  equivalent
    ~label:"some"
    "default %apply.Stag.Sig.const_vals val some : 'a @ 'm -> option['a] @ \
     exclave('m)"
    "val some : 'a @ 'm0 -> option['a] @ 'm1 @@ const with 'm0 <= 'm1 and \
     release(locality('m0)) <= locality('m1)";
  equivalent
    ~label:"value_exn"
    "default %apply.Stag.Sig.const_vals val value_exn : option['a] @ 'm -> 'a \
     @ (exclave('m) >= nonportable gc)"
    "val value_exn : option['a] @ 'm0 -> 'a @ 'm1 @@ const with 'm0 <= 'm1 and \
     release(locality('m0)) <= locality('m1) and nonportable gc <= 'm1";
  equivalent
    ~label:"to_list"
    "default %apply.Stag.Sig.const_vals val to_list : option['a] @ ('m <= \
     global) -> list['a] @ ('m >= gc)"
    "val to_list : option['a] @ 'm0 -> list['a] @ 'm1 @@ const with 'm0 <= 'm1 \
     and 'm0 <= global and gc <= 'm1";
  equivalent
    ~label:"iter"
    "default %apply.Stag.Sig.const_vals val iter : ('a @ ('m <= regional >= \
     portable) -> unit @ _) @ _ -> option['a] @ 'm -> unit @ _"
    "val iter : ('a @ 'm1 -> unit @ _) @ 'm0 -> @('m2) option['a] @ 'm3 -> \
     unit @ _ @@ const with 'm0 <= 'm2 and release(locality('m0)) <= \
     locality('m2) and portable <= 'm1 and gc <= 'm2 and stage('m3) <= \
     stage('m1) and provenance('m3) <= provenance('m1) and meet(locality('m3), \
     regional) <= locality('m1) and access('m3) <= access('m1)";
  equivalent
    ~label:"iter, its curry written"
    "default %apply.Stag.Sig.const_vals val iter : ('a @ ('m <= regional >= \
     portable) -> unit @ _) @ 'f -> @('c) option['a] @ 'm -> unit @ _ with 'f \
     <= 'c and release(locality('f)) <= locality('c) and gc <= 'c"
    "val iter : ('a @ 'm1 -> unit @ _) @ 'm0 -> @('m2) option['a] @ 'm3 -> \
     unit @ _ @@ const with 'm0 <= 'm2 and release(locality('m0)) <= \
     locality('m2) and portable <= 'm1 and gc <= 'm2 and stage('m3) <= \
     stage('m1) and provenance('m3) <= provenance('m1) and meet(locality('m3), \
     regional) <= locality('m1) and access('m3) <= access('m1)";
  equivalent
    ~label:"both"
    "default %apply.Stag.Sig.const_vals val both : option['a] @ 'm -> \
     option['b] @ 'm -> option['a * 'b] @ exclave('m)"
    "val both : option['a] @ 'm0 -> @('m1) option['b] @ 'm2 -> option['a * 'b] \
     @ 'm3 @@ const with 'm0 <= 'm1 and release(locality('m0)) <= \
     locality('m1) and 'm0 <= 'm3 and release(locality('m0)) <= locality('m3) \
     and gc <= 'm1 and 'm2 <= 'm3 and release(locality('m2)) <= locality('m3)";
  [%expect
    {|
    (to_string (new_matches_old false) (old_matches_new false))
    ("to_string, its result bounded" (new_matches_old true)
     (old_matches_new true))
    (some (new_matches_old true) (old_matches_new true))
    (value_exn (new_matches_old true) (old_matches_new true))
    (to_list (new_matches_old true) (old_matches_new true))
    (iter (new_matches_old false) (old_matches_new false))
    ("iter, its curry written" (new_matches_old false) (old_matches_new false))
    (both (new_matches_old false) (old_matches_new false))
    |}]
;;

let%expect_test "where a side is, which way its mode bounds it" =
  (* A side giving a value out (a result, an argument of an argument) is at
     least the mode written, one taking a value in at most; both where it is
     either (a [ptr]'s contents). [exclave('m)] at most is
     [meet(_, regional) <= 'm], [release]'s adjoint. *)
  show
    {|
module type S = sig
  val arg : string @ ('m <= global) -> string @ 'm
  val res : string @ 'm -> string @ ('m >= gc)
  val callback : (string @ exclave('m) -> unit) -> string @ 'm -> unit
  val alone : unit -> string @ (<= global)
  val exclave_arg : string @ exclave('m) -> string @ 'm
  val both_ways : ptr[string -> string @ ('m <= global)] -> string @ 'm
end
|};
  [%expect
    {|
    module type S = sig
      val arg : string @ 'm0[<= global] -> string @ ('m0 >= portable)
      val res : string @ 'm0 -> string @ ('m0 >= gc)
      val callback : (string @ exclave('m0) -> unit) -> string @ 'm0 -> unit
      val alone : unit -> string @ _[>= nonportable external read_only borrowed]
      val exclave_arg : string @ 'm0 -> string @ ('m0 <= regional)
      val both_ways : ptr[string -> string @ 'm0[<= global]] -> string @ 'm1[>= 'm0] with stage('m1) <= stage('m0) and provenance('m1) <= provenance('m0) and access('m1) <= access('m0) and ownership('m1) <= ownership('m0)
    end
    |}];
  show "let f (x : string @ ('m >= gc)) = x";
  show "module type S = sig val f : ptr[string -> string @ ('m >= gc)] end";
  show "type r = { f : string -> string @ exclave('m) }";
  [%expect
    {|
    This mode is invalid: `exclave(...)` and bounds like `('m <= global)` are only the mode of a function type's argument or result, as in `t @ 'm -> u @ exclave('m)`
    This mode is invalid: `('m >= gc)` can't be the mode here: it would bound a mode from above by a mode variable joined with a mode, which no constraint can say; write `>=` with a variable only in a mode a value of the type gives out, as a function's result's
    This mode is invalid: a declaration's mode is not `exclave(...)` or bounded: write the mode it is
    |}]
;;

let%expect_test "default %apply modality is lexical to its signature" =
  show
    {|
module type Inc = sig
  val g : string -> string
end
module M : sig
  val before : string -> string
  default %apply.Stag.Sig.const_vals
  val f : string -> string
  val own : string -> string @@ portable
  module N : sig
    val nested : string -> string
  end
  include Inc
  default %apply.(Stag.Sig.modality ["portable"])
  val later : string -> string
end = struct
  let before s = s
  let f s = s
  let own s = s
  module N = struct let nested s = s end
  let g s = s
  let later s = s
end
let before @ const = M.before
let f @ const = M.f
let own @ portable = M.own
let own_const @ const = M.own
let nested @ const = M.N.nested
let g @ const = M.g
let later @ portable = M.later
let later_const @ const = M.later
|};
  [%expect
    {|
    This is nonportable, because the signature gives M.before mode nonportable (at t.stag:6:15-31), then M.before is used (at t.stag:24:21-29), but must be at most const, because it is annotated const (at t.stag:24:13-18), then it is bound by an annotated let (at t.stag:24:13-18)
    This is portable, because the signature gives M.own mode portable (at t.stag:9:32-40), then M.own is used (at t.stag:27:24-29), but must be at most const, because it is annotated const (at t.stag:27:16-21), then it is bound by an annotated let (at t.stag:27:16-21)
    This is nonportable, because the signature gives M.N.nested mode nonportable (at t.stag:11:17-33), then M.N.nested is used (at t.stag:28:21-31), but must be at most const, because it is annotated const (at t.stag:28:13-18), then it is bound by an annotated let (at t.stag:28:13-18)
    This is nonportable, because the signature gives M.g mode nonportable (at t.stag:3:10-26), then M.g is used (at t.stag:29:16-19), but must be at most const, because it is annotated const (at t.stag:29:8-13), then it is bound by an annotated let (at t.stag:29:8-13)
    This is portable, because the signature gives M.later mode portable (at t.stag:14:2-49), then M.later is used (at t.stag:31:26-33), but must be at most const, because it is annotated const (at t.stag:31:18-23), then it is bound by an annotated let (at t.stag:31:18-23)
    |}];
  show "module type S = sig val x : string @@ exclave(const) end";
  [%expect
    {|
    This mode is invalid: `exclave(...)` and bounds like `('m <= global)` are only the mode of a function type's argument or result, as in `t @ 'm -> u @ exclave('m)`
    |}]
;;

let%expect_test "default %apply modality in an interface file" =
  File_check.check_files
    [ "a.stag", {|let f s = s
let g s = s|}
    ; ( "a.stagi"
      , {|val f : string -> string
default %apply.Stag.Sig.const_vals
val g : string -> string|}
      )
    ; "b.stag", {|let h @ const = A.g
let i @ const = A.f|}
    ];
  [%expect
    {|
    File "b.stag", line 2, characters 16-19:
    2 | let i @ const = A.f
                        ^^^
    Error: This is nonportable, because the signature gives A.f mode nonportable (at a.stagi:1:8-24), then A.f is used (at b.stag:2:16-19), but must be at most const, because it is annotated const (at b.stag:2:8-13), then it is bound by an annotated let (at b.stag:2:8-13)
    |}]
;;

let%expect_test "an unwritten curried result is the partial application \
                 holding the arguments before it"
  =
  Mode_helpers.round_trip
    ~show:`Signature
    {|
let plus (a : int) (b : int) = Int.add a b
let first (a : string) (b : string) = a
let plus3 (a : int) (b : int) (c : int) = Int.add (Int.add a b) c
let apply2 f x y = f x y
let fold o init f =
  match o with
  | Some x -> f init x
  | None -> init
let returned (a : int) = fun (b : int) -> Int.add a b
|};
  [%expect
    {|
    val plus : int @ _ -> int @ _ -> int @ _
    val first : string @ 'm0 -> string @ _ -> string @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
    val plus3 : int @ _ -> int @ _ -> int @ _ -> int @ _
    val apply2 : ('a @ 'm0 -> ('b @ 'm1 -> 'c @ 'm2) @ _) @ _ -> 'a @ 'm3 -> 'b @ 'm4 -> 'c @ 'm5 with portable <= 'm0 and portable <= 'm1 and 'm2 <= 'm5 and stage('m3) <= stage('m0) and provenance('m3) <= provenance('m0) and meet(locality('m3), regional) <= locality('m0) and access('m3) <= access('m0) and ownership('m3) <= ownership('m0) and stage('m4) <= stage('m1) and provenance('m4) <= provenance('m1) and meet(locality('m4), regional) <= locality('m1) and access('m4) <= access('m1) and ownership('m4) <= ownership('m1)
    val fold : option['a] @ 'm0 -> 'b @ 'm1 -> ('b @ 'm2 -> ('a @ 'm3 -> 'b @ 'm4) @ _) @ _ -> 'b @ 'm5 with stage('m0) <= stage('m3) and provenance('m0) <= provenance('m3) and meet(locality('m0), regional) <= locality('m3) and access('m0) <= access('m3) and ownership('m0) <= ownership('m3) and stage('m0) <= stage('m5) and stage('m1) <= stage('m2) and provenance('m1) <= provenance('m2) and meet(locality('m1), regional) <= locality('m2) and access('m1) <= access('m2) and ownership('m1) <= ownership('m2) and 'm1 <= 'm5 and release(locality('m1)) <= locality('m5) and portable <= 'm2 and portable <= 'm3 and 'm4 <= 'm5
    val returned : int @ _ -> int @ _ -> int @ _
    |}]
;;

let%expect_test "an elided curried result reads back as written" =
  show
    {|
module M : sig
  val add : int -> int -> int
  val first : string @ 'm -> string -> string @ exclave('m)
  val apply2 : ('a -> 'b -> 'c) -> 'a -> 'b -> 'c
  val add3 : int -> int -> int -> int
end = struct
  let add (a : int) (b : int) = Int.add a b
  let first (a : string) (b : string) = a
  let apply2 f x y = f x y
  let add3 (a : int) (b : int) (c : int) = Int.add (Int.add a b) c
end
let partial = M.add 1
let applied = M.apply2 (fun (x : int) (y : int) -> Int.add x y) 1 2
let applied_partially = M.apply2 M.add 1
let local_partial (s @ local) = M.first s "b"
|};
  [%expect
    {|
    module M : sig
      val add : int -> int -> int
      val first : string @ 'm0 -> string -> string @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
      val apply2 : ('a -> 'b -> 'c) -> 'a -> 'b -> 'c
      val add3 : int -> int -> int -> int
    end
    val partial : int -> int
    val applied : int
    val applied_partially : int -> int
    val local_partial : string @ 'm0 -> string @ 'm1 with local <= 'm0 and 'm0 <= 'm1
    |}]
;;

let%expect_test "a curried result keeps its mode only if it is more than it \
                 holds"
  =
  show
    {|
module M : sig
  val bounded : string @ 'm -> @('c) string -> string with 'm <= 'c and release(locality('m)) <= locality('c) and gc <= 'c and 'c <= global
  val raised : string @ 'm -> @('c) string -> string with 'm <= 'c and release(locality('m)) <= locality('c) and nonportable gc <= 'c
  val holds_access : string @ 'm -> @('c) string -> string with 'm <= 'c and release(locality('m)) <= locality('c) and portable gc <= 'c
  val exact : string @ 'm -> @('c) string -> string with stage('m) <= stage('c) and provenance('m) <= provenance('c) and release(locality('m)) <= locality('c) and portable gc <= 'c
end = struct
  let bounded (a : string) (b : string) = b
  let raised (a : string) (b : string) = b
  let holds_access (a : string) (b : string) = b
  let exact (a : string) (b : string) = b
end
|};
  [%expect
    {|
    module M : sig
      val bounded : string @ 'm0 -> (string -> string) @ 'm1 with 'm0 <= 'm1 and gc <= 'm1 and 'm1 <= global
      val raised : string @ 'm0 -> (string -> string) @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and nonportable gc <= 'm1
      val holds_access : string @ 'm0 -> (string -> string) @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and gc <= 'm1
      val exact : string @ _ -> string -> string
    end
    |}]
;;

(* Why [print-interface] keeps [both]'s arguments apart rather than writing them
   as one variable, their join: the partial application holds the first argument
   at the shared variable, so it is at least the second's mode too, which the
   separate form leaves free. A [global] partial application then takes no
   [local] second argument. *)
let%expect_test "sharing a variable between curried arguments is less general" =
  let check signature =
    show
      (sprintf
         {|
module M : sig
  %s
end = struct %s end
module N : sig
  val both : option['a] @ 'm -> option['b] @ 'n -> option['a * 'b] @ 'r with 'm <= 'r and release(locality('m)) <= locality('r) and 'n <= 'r and release(locality('n)) <= locality('r)
end = M
let partial = M.both (Some 1)
let use (y : string @ local) = exclave_ partial (Some y)
|}
         signature
         option_impls)
  in
  check
    "val both : option['a] @ 'm -> option['b] @ 'n -> option['a * 'b] @ 'r \
     with 'm <= 'r and release(locality('m)) <= locality('r) and 'n <= 'r and \
     release(locality('n)) <= locality('r)";
  check
    "val both : option['a] @ 'm -> option['b] @ 'm -> option['a * 'b] @ \
     exclave('m)";
  [%expect
    {|
    module M : sig
      val both : option['a] @ 'm0 -> option['b] @ 'm1 -> option['a * 'b] @ 'm2 with 'm0 <= 'm2 and release(locality('m0)) <= locality('m2) and 'm1 <= 'm2 and release(locality('m1)) <= locality('m2)
    end
    module N : sig
      val both : option['a] @ 'm0 -> option['b] @ 'm1 -> option['a * 'b] @ 'm2 with 'm0 <= 'm2 and release(locality('m0)) <= locality('m2) and 'm1 <= 'm2 and release(locality('m1)) <= locality('m2)
    end
    val partial : option[string] @ '_m0 -> option[int * string] @ '_m1 with local portable <= '_m0 and '_m0 <= '_m1
    val use : string @ 'm0 -> option[int * string] @ 'm1 with local <= 'm0 and 'm0 <= 'm1
    The value both has type option['a] @ 'm0 -> option['b] @ 'm0 -> option['a * 'b] @ exclave('m0), which is not as general as the type option['a] @ 'm0 -> option['b] @ 'm1 -> option['a * 'b] @ 'm2[>= 'm0, >= 'm1] with release(locality('m0, 'm1)) <= locality('m2) of the signature
    This is local, because it is annotated local (at t.stag:29:22-27), then y is passed to the function (at t.stag:29:31-56), then y is used (at t.stag:29:54-55), then it is held (at t.stag:29:54-55), then it is passed to a function (at t.stag:29:40-56), but must be at most global, because partial is a toplevel (at t.stag:28:14-29), then the function returns it (at t.stag:28:14-29), then it is a partial application, written without a mode, holding the arguments before it (at t.stag:3:32-80)
    |}]
;;

let%expect_test "the short forms against the implementations, the curry \
                 unwritten"
  =
  show
    (sprintf
       {|
module O : sig
  default %%apply.Stag.Sig.const_vals
  val iter : ('a @ ('m <= regional >= portable) -> unit @ _) @ _ -> option['a] @ 'm -> unit @ _
  val both : option['a] @ 'm -> option['b] @ 'm -> option['a * 'b] @ exclave('m)
end = struct %s end
module P : sig
  default %%apply.Stag.Sig.const_vals
  val both : option['a] @ 'm -> option['b] @ 'n -> option['a * 'b] @ 'r with 'm <= 'r and release(locality('m)) <= locality('r) and 'n <= 'r and release(locality('n)) <= locality('r)
end = struct %s end
let pair (a @ local) (b @ local) = exclave_ O.both (Some a) (Some b)
let pair' (a @ local) b = exclave_ P.both (Some a) (Some b)
let partial = O.both (Some 1)
|}
       option_impls
       option_impls);
  [%expect
    {|
    module O : sig
      val iter : ('a @ 'm0 -> unit @ _) @ _ -> option['a] @ 'm1 -> unit @ _ with portable <= 'm0 and stage('m1) <= stage('m0) and provenance('m1) <= provenance('m0) and meet(locality('m1), regional) <= locality('m0) and access('m1) <= access('m0) and ownership('m1) <= ownership('m0)
      val both : option['a] @ 'm0 -> option['b] @ 'm0 -> option['a * 'b] @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
    end
    module P : sig
      val both : option['a] @ 'm0 -> option['b] @ 'm1 -> option['a * 'b] @ 'm2 with 'm0 <= 'm2 and release(locality('m0)) <= locality('m2) and 'm1 <= 'm2 and release(locality('m1)) <= locality('m2)
    end
    val pair : 'a @ 'm0 -> 'b @ 'm1 -> option['a * 'b] @ 'm2 with local <= 'm0 and 'm0 <= 'm2 and local <= 'm1 and 'm1 <= 'm2
    val pair' : 'a @ 'm0 -> 'b @ 'm1 -> option['a * 'b] @ 'm2 with local <= 'm0 and 'm0 <= 'm2 and 'm1 <= 'm2
    val partial : option['_a] @ '_m0 -> option[int * '_a] @ '_m1 with '_m0 <= '_m1 and '_m0 <= global
    |}]
;;
