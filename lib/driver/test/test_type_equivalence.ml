open! Import

let agree source =
  Option.iter
    (Source_helpers.typecheck source)
    ~f:(fun (_ : Source_helpers.t) -> print_endline "ok")
;;

let mt ?(pre = "") a b =
  agree
    (sprintf
       {|%s
module X : sig
  module type T = sig %s end
end = struct
  module type T = sig %s end
end
|}
       pre
       a
       b)
;;

let%expect_test "row bounds" =
  mt
    "val f : <int>{..'b} -> <int>{..'c} where ..'b <= {..'c}"
    "val f : <int>{..'b} -> <int>{..'c}";
  [%expect
    {|
    ((Signature_module_type_mismatch (name T) (defined_at t.stag:5:2-60)) @
     t.stag:3:2-81)
    |}];
  mt
    "val f : <int>{..'b} -> <int>{..'c}"
    "val f : <int>{..'b} -> <int>{..'c} where ..'b <= {..'c}";
  [%expect
    {|
    ((Signature_module_type_mismatch (name T) (defined_at t.stag:5:2-81)) @
     t.stag:3:2-60)
    |}]
;;

let%expect_test "layouts" =
  mt "val id : 'a -> 'a with 'a : pointer_free" "val id : 'a -> 'a";
  [%expect
    {|
    ((Signature_module_type_mismatch (name T) (defined_at t.stag:5:2-43)) @
     t.stag:3:2-66)
    |}];
  mt "val id : 'a -> 'a" "val id : 'a -> 'a with 'a : pointer_free";
  [%expect
    {|
    ((Signature_module_type_mismatch (name T) (defined_at t.stag:5:2-66)) @
     t.stag:3:2-43)
    |}]
;;

let%expect_test "vars" =
  mt ~pre:"type l['a] = list['a]" "val f : 'a -> l['b]" "val f : 'a -> list['a]";
  [%expect
    {|
    ((Signature_module_type_mismatch (name T) (defined_at t.stag:5:2-48)) @
     t.stag:3:2-45)
    |}];
  mt ~pre:"type l['a] = list['a]" "val f : 'a -> l['a]" "val f : 'b -> list['b]";
  [%expect {| ok |}];
  mt ~pre:"type k['a] = int" "val f : k['a] -> 'b" "val f : int -> 'b";
  [%expect {| ok |}];
  mt ~pre:"type k['a] = int" "val f : k['a] -> 'a" "val f : int -> 'a";
  [%expect {| ok |}];
  mt ~pre:"type k['a] = int" "val f : k['a] -> 'b" "val f : k['b] -> 'a";
  [%expect {| ok |}];
  mt "val f : {`x : int; ..'r} -> int" "val f : {`x : int} -> int";
  [%expect
    {|
    ((Signature_module_type_mismatch (name T) (defined_at t.stag:5:2-51)) @
     t.stag:3:2-57)
    |}];
  mt "val f : {`x : int; -`y} -> int" "val f : {`x : int} -> int";
  [%expect {| ok |}];
  (* Types are not equi-recursive: an [as] type is an error where it is used
     (["occurs inside its own definition"]), here only the written forms are
     compared. *)
  mt "val f : ('a -> 'a as 'a) -> int" "val f : ('b -> 'b as 'b) -> int";
  [%expect
    {|
    ((Unification_error (Occurs_check_failed (ATy (TVar (Unbound 2 1))))) @
     t.stag:3:30-46)
    ((Unification_error (Occurs_check_failed (ATy (TVar (Unbound 23 1))))) @
     t.stag:5:30-46)
    |}];
  mt
    "val f : ('a -> 'a as 'a) -> int"
    "val f : (('a -> 'a) -> ('a -> 'a) as 'a) -> int";
  [%expect
    {|
    ((Unification_error (Occurs_check_failed (ATy (TVar (Unbound 2 1))))) @
     t.stag:3:30-46)
    ((Unification_error (Occurs_check_failed (ATy (TVar (Unbound 23 1))))) @
     t.stag:5:30-62)
    |}];
  mt "val f : 'a @ 'm -> 'a @ 'n" "val f : 'a @ 'm -> 'a @ 'm";
  [%expect
    {|
    ((Signature_module_type_mismatch (name T) (defined_at t.stag:5:2-52)) @
     t.stag:3:2-52)
    |}];
  mt "val f : 'a @ 'm -> 'a @ 'n with 'm <= 'n" "val f : 'a @ 'm -> 'a @ 'n";
  [%expect
    {|
    ((Signature_module_type_mismatch (name T) (defined_at t.stag:5:2-52)) @
     t.stag:3:2-66)
    |}];
  mt
    "val f : 'a @ 'm -> 'a @ 'n with 'm <= 'n"
    "val f : 'a @ 'n -> 'a @ 'm with 'n <= 'm";
  [%expect {| ok |}];
  mt "val f : int -> int @ local" "val f : int -> int";
  [%expect
    {|
    ((Signature_module_type_mismatch (name T) (defined_at t.stag:5:2-44)) @
     t.stag:3:2-52)
    |}];
  mt "val f : <'a>{x : 'b; ..'r} -> 'a" "val f : <'a>{x : 'b; ..'s} -> 'a";
  [%expect {| ok |}];
  mt "val f : <'a>{x?'p : int} -> 'a" "val f : <'a>{x?'q : int} -> 'a";
  [%expect {| ok |}];
  mt
    "val f : <'a>{x?'p : int; y?'p : int} -> 'a"
    "val f : <'a>{x?'p : int; y?'q : int} -> 'a";
  [%expect
    {|
    ((Signature_module_type_mismatch (name T) (defined_at t.stag:5:2-68)) @
     t.stag:3:2-68)
    |}]
;;

let views ?(decls = "") arg_i arg_j =
  agree
    (sprintf
       {|
module M : sig
  module I : sig %s exception E of %s end
  module J : sig %s exception E of %s end
end = struct
  module I = struct %s exception E of %s end
  module J = I
end
|}
       decls
       arg_i
       decls
       arg_j
       decls
       arg_i)
;;

let%expect_test "exception views" =
  views "array[{`x : int}]" "array[{`x : int}]";
  [%expect {| ok |}];
  views "ptr[{`x : int}]" "ptr[{`x : int}]";
  [%expect {| ok |}];
  views "list[{`x : int}]" "list[{`x : int}]";
  [%expect {| ok |}];
  views "{`x : int}" "{`x : string}";
  [%expect
    {|
    ((Signature_exception_mismatch (name E) (defined_at t.stag:6:21-46)) @
     t.stag:4:18-46)
    ((Exception_views_differ (name M.J.E) (other M.I.E) (viewpoint "")
      (described true))
     @ t.stag:4:28-29)
    |}];
  views "{`x : int; `y : int}" "{`x : int}";
  [%expect
    {|
    ((Signature_exception_mismatch (name E) (defined_at t.stag:6:21-56)) @
     t.stag:4:18-43)
    ((Exception_views_differ (name M.J.E) (other M.I.E) (viewpoint "")
      (described true))
     @ t.stag:4:28-29)
    |}];
  views "[`A of int | `B]" "[`B | `A of int]";
  [%expect {| ok |}];
  views "{`x : int -> int}" "{`x : int -> int @ local}";
  [%expect
    {|
    ((Signature_exception_mismatch (name E) (defined_at t.stag:6:21-53)) @
     t.stag:4:18-58)
    ((Exception_views_differ (name M.J.E) (other M.I.E) (viewpoint "")
      (described true))
     @ t.stag:4:28-29)
    |}];
  views
    ~decls:"type t['m : mode] = A of int @@ 'm"
    "t[portable]"
    "t[nonportable]";
  [%expect
    {|
    ((Signature_exception_mismatch (name E) (defined_at t.stag:6:55-81)) @
     t.stag:4:52-81)
    ((Exception_views_differ (name M.J.E) (other M.I.E) (viewpoint "")
      (described true))
     @ t.stag:4:62-63)
    |}];
  views ~decls:"type t['a, 'b] = A of 'a * 'b" "t[int, string]" "t[string, int]";
  [%expect
    {|
    ((Signature_exception_mismatch (name E) (defined_at t.stag:6:50-79)) @
     t.stag:4:47-76)
    ((Exception_views_differ (name M.J.E) (other M.I.E) (viewpoint "")
      (described true))
     @ t.stag:4:57-58)
    |}];
  views
    ~decls:"type t[{..'r}] = A of {`a : int; ..'r}"
    "t[{`x : int}]"
    "t[{`y : int}]";
  [%expect
    {|
    ((Signature_exception_mismatch (name E) (defined_at t.stag:6:59-87)) @
     t.stag:4:56-84)
    ((Exception_views_differ (name M.J.E) (other M.I.E) (viewpoint "")
      (described true))
     @ t.stag:4:66-67)
    |}]
;;

let%expect_test "decls" =
  mt "type t['a, 'b] = 'a * 'b" "type t['b, 'a] = 'a * 'b";
  [%expect
    {|
    ((Signature_module_type_mismatch (name T) (defined_at t.stag:5:2-50)) @
     t.stag:3:2-50)
    |}];
  mt "type t['a, 'b] = 'a * 'a" "type t['a, 'b] = 'a * 'a";
  [%expect {| ok |}];
  mt "type t['a, 'b] = 'a" "type t['a, 'b] = 'b";
  [%expect
    {|
    ((Signature_module_type_mismatch (name T) (defined_at t.stag:5:2-45)) @
     t.stag:3:2-45)
    |}];
  mt "type t['m : mode] = A of int @@ 'm" "type t['m : mode] = A of int";
  [%expect
    {|
    ((Signature_module_type_mismatch (name T) (defined_at t.stag:5:2-54)) @
     t.stag:3:2-60)
    |}];
  mt
    "type t['m : mode, 'n : mode] = A of int @@ 'm"
    "type t['m : mode, 'n : mode] = A of int @@ 'n";
  [%expect
    {|
    ((Signature_module_type_mismatch (name T) (defined_at t.stag:5:2-71)) @
     t.stag:3:2-71)
    |}];
  mt "type t[{..'r}] = {`a : int; ..'r}" "type t[{..'s}] = {`a : int; ..'s}";
  [%expect {| ok |}];
  mt
    "type t[{..'r}, {..'s}] = {`a : int; ..'r}"
    "type t[{..'r}, {..'s}] = {`a : int; ..'s}";
  [%expect
    {|
    ((Signature_module_type_mismatch (name T) (defined_at t.stag:5:2-67)) @
     t.stag:3:2-67)
    |}];
  mt "type t['a] = int -> 'a" "type t['a] = int -> 'a @ local";
  [%expect
    {|
    ((Signature_module_type_mismatch (name T) (defined_at t.stag:5:2-56)) @
     t.stag:3:2-48)
    |}]
;;

let%expect_test "exploit" =
  agree
    {|
module X : sig
  module type T = sig val addr : array['a] -> ptr['a] with 'a : pointer_free end
  module Use (M : T) : sig val run : unit -> ptr[string] end
end = struct
  module type T = sig val addr : array['a] -> ptr['a] end
  module Use (M : T) = struct let run (u : unit) = M.addr [| "s" |] end
end
module P = struct let addr (a : array['a]) = &a.[0] end
module U = X.Use(P)
|};
  [%expect
    {|
    ((Signature_module_type_mismatch (name T) (defined_at t.stag:6:2-57)) @
     t.stag:3:2-80)
    ((Functor_signature_param_mismatch (name Use) (param M) (impl_param M)
      (error
       (Signature_value_mismatch (name addr)
        (got "array['a] -> ptr['a] with 'a : pointer_free")
        (expected "array['a] -> ptr['a]") (defined_at t.stag:3:22-76))))
     @ t.stag:4:2-60)
    |}];
  agree
    {|
module X : sig
  module type T = sig val addr : array['a] -> ptr['a] with 'a : pointer_free end
  module Use (M : T) : sig val run : unit -> ptr[string] end
end = struct
  module type T = sig val addr : array['a] -> ptr['a] with 'a : pointer_free end
  module Use (M : T) = struct let run (u : unit) = M.addr [| "s" |] end
end
|};
  [%expect
    {|
    ((Unification_error
      (Bound_var
       ("Has pointers"
        (because
         (("its type turned out to be string, which has pointers" t.stag:7:61-64)))
        (bound
         ((reason ("it is annotated 'a : pointer_free" t.stag:6:33-76))
          (instance (t.stag:7:51-57)))))))
     @ t.stag:7:51-57)
    |}]
;;

let%expect_test "arity" =
  mt "type t['a] = int" "type t = int";
  [%expect
    {|
    ((Signature_module_type_mismatch (name T) (defined_at t.stag:5:2-38)) @
     t.stag:3:2-42)
    |}];
  mt "type t['a] = int" "type t[{..'r}] = int";
  [%expect
    {|
    ((Signature_module_type_mismatch (name T) (defined_at t.stag:5:2-46)) @
     t.stag:3:2-42)
    |}];
  views
    ~decls:"type t[{..'r}] = A of {`a : int; ..'r}"
    "t[{`x : int; -`y}]"
    "t[{`x : int}]";
  [%expect {| ok |}]
;;

let%expect_test "row arg order" =
  views
    ~decls:"type t[{..'r}] = A of {`a : int; ..'r}"
    "t[{`x : int; `y : int}]"
    "t[{`y : int; `x : int}]";
  [%expect {| ok |}];
  views "<int>{x : int; y : int}" "<int>{y : int; x : int}";
  [%expect {| ok |}]
;;

let%expect_test "layouts reached through other variables" =
  mt
    "val id : 'a -> 'b -> 'a with 'a : pointer_free"
    "val id : 'a -> 'b -> 'a with 'b : pointer_free";
  [%expect
    {|
    ((Signature_module_type_mismatch (name T) (defined_at t.stag:5:2-72)) @
     t.stag:3:2-72)
    |}];
  mt
    "val id : 'a -> 'b -> 'a with 'b : pointer_free"
    "val id : 'a -> 'b -> 'a with 'a : pointer_free";
  [%expect
    {|
    ((Signature_module_type_mismatch (name T) (defined_at t.stag:5:2-72)) @
     t.stag:3:2-72)
    |}];
  mt "val id : 'a -> 'b -> 'a" "val id : 'a -> 'b -> 'a with 'b : pointer_free";
  [%expect
    {|
    ((Signature_module_type_mismatch (name T) (defined_at t.stag:5:2-72)) @
     t.stag:3:2-49)
    |}];
  mt "val id : 'a -> 'b -> 'a with 'b : pointer_free" "val id : 'a -> 'b -> 'a";
  [%expect
    {|
    ((Signature_module_type_mismatch (name T) (defined_at t.stag:5:2-49)) @
     t.stag:3:2-72)
    |}];
  mt
    "val id : 'a -> 'b -> unit with 'a : pointer_free"
    "val id : 'a -> 'b -> unit with 'b : pointer_free";
  [%expect
    {|
    ((Signature_module_type_mismatch (name T) (defined_at t.stag:5:2-74)) @
     t.stag:3:2-74)
    |}];
  mt "val id : 'a -> 'a -> 'a with 'a : pointer_free" "val id : 'a -> 'a -> 'a";
  [%expect
    {|
    ((Signature_module_type_mismatch (name T) (defined_at t.stag:5:2-49)) @
     t.stag:3:2-72)
    |}]
;;

let%expect_test "a value against its signature, layouts reached through other \
                 variables"
  =
  agree
    {|
module M : sig val id : 'a -> 'b -> 'a with 'a : pointer_free end = struct
  let id (x : 'a) (y : 'b) = let a = [| y |] in let p = &a.[0] in x
end
|};
  [%expect
    {|
    ((Signature_value_mismatch (name id)
      (got
       "'a @ 'm0 -> @('m1) 'b @ _ -> 'a @ 'm2 with 'b : pointer_free and stage('m0) <= stage('m1) and provenance('m0) <= provenance('m1) and release(locality('m0)) <= locality('m1) and 'm0 <= 'm2 and release(locality('m0)) <= locality('m2) and gc <= 'm1 and nonportable <= 'm2")
      (expected "'a -> 'b -> 'a with 'a : pointer_free")
      (defined_at t.stag:3:2-67))
     @ t.stag:2:15-61)
    |}];
  agree
    {|
module M : sig val id : 'a -> 'b -> 'a end = struct
  let id (x : 'a) (y : 'b) = let a = [| y |] in let p = &a.[0] in x
end
|};
  [%expect
    {|
    ((Signature_value_mismatch (name id)
      (got
       "'a @ 'm0 -> @('m1) 'b @ _ -> 'a @ 'm2 with 'b : pointer_free and stage('m0) <= stage('m1) and provenance('m0) <= provenance('m1) and release(locality('m0)) <= locality('m1) and 'm0 <= 'm2 and release(locality('m0)) <= locality('m2) and gc <= 'm1 and nonportable <= 'm2")
      (expected "'a -> 'b -> 'a") (defined_at t.stag:3:2-67))
     @ t.stag:2:15-38)
    |}]
;;

(* Both views match the module, so only the comparison of the views can reject:
   [a] is abstract in [I] and [int] in [J], wherever it is in the argument. *)
let abstract_in_one_view arg =
  agree
    (sprintf
       {|
module M : sig
  module I : sig type a exception E of %s end
  module J : sig type a = int exception E of %s end
end = struct
  module I = struct type a = int exception E of %s end
  module J = I
end
|}
       arg
       arg
       arg)
;;

let%expect_test "exception views differing only by an abstract type" =
  abstract_in_one_view "a";
  abstract_in_one_view "{`x : a}";
  abstract_in_one_view "[`A of a | `B]";
  abstract_in_one_view "list[{`x : a}]";
  abstract_in_one_view "<a>{}";
  abstract_in_one_view "<int>{x : a}";
  abstract_in_one_view "array[a]";
  [%expect
    {|
    ((Exception_views_differ (name M.J.E) (other M.I.E) (viewpoint "")
      (described true))
     @ t.stag:4:40-41)
    ((Exception_views_differ (name M.J.E) (other M.I.E) (viewpoint "")
      (described true))
     @ t.stag:4:40-41)
    ((Exception_views_differ (name M.J.E) (other M.I.E) (viewpoint "")
      (described true))
     @ t.stag:4:40-41)
    ((Exception_views_differ (name M.J.E) (other M.I.E) (viewpoint "")
      (described true))
     @ t.stag:4:40-41)
    ((Exception_views_differ (name M.J.E) (other M.I.E) (viewpoint "")
      (described true))
     @ t.stag:4:40-41)
    ((Exception_views_differ (name M.J.E) (other M.I.E) (viewpoint "")
      (described true))
     @ t.stag:4:40-41)
    ((Exception_views_differ (name M.J.E) (other M.I.E) (viewpoint "")
      (described true))
     @ t.stag:4:40-41)
    |}]
;;

(* As above, with an abbreviation on one side so that the types are compared
   elaborated rather than as written. *)
let%expect_test "layouts reached through other variables, elaborated" =
  let pre = "type l['a] = 'a" in
  mt
    ~pre
    "val id : 'a -> 'b -> 'a with 'a : pointer_free"
    "val id : l['a] -> 'b -> 'a with 'b : pointer_free";
  mt
    ~pre
    "val id : 'a -> 'b -> 'a with 'b : pointer_free"
    "val id : l['a] -> 'b -> 'a with 'a : pointer_free";
  mt
    ~pre
    "val id : 'a -> 'b -> unit with 'a : pointer_free"
    "val id : l['a] -> 'b -> unit with 'b : pointer_free";
  mt
    ~pre
    "val id : 'a -> 'b -> unit with 'b : pointer_free"
    "val id : l['a] -> 'b -> unit with 'a : pointer_free";
  mt
    ~pre
    "val id : 'a -> 'b -> unit with 'b : pointer_free"
    "val id : l['a] -> 'b -> unit with 'b : pointer_free";
  mt
    ~pre
    "val f : {..'r} -> unit with ..'r : pointer_free"
    "val f : l[{..'s}] -> unit with ..'s : pointer_free";
  [%expect
    {|
    ((Signature_module_type_mismatch (name T) (defined_at t.stag:5:2-75)) @
     t.stag:3:2-72)
    ((Signature_module_type_mismatch (name T) (defined_at t.stag:5:2-75)) @
     t.stag:3:2-72)
    ((Signature_module_type_mismatch (name T) (defined_at t.stag:5:2-77)) @
     t.stag:3:2-74)
    ((Signature_module_type_mismatch (name T) (defined_at t.stag:5:2-77)) @
     t.stag:3:2-74)
    ok
    ok
    |}]
;;

let%expect_test "row and presence layouts, elaborated" =
  let pre = "type l['a] = 'a" in
  mt
    ~pre
    "val f : {..'r} -> unit with ..'r : pointer_free"
    "val f : l[{..'s}] -> unit";
  mt
    ~pre
    "val f : {..'r} -> unit"
    "val f : l[{..'s}] -> unit with ..'s : pointer_free";
  mt
    ~pre
    "val f : {..'r} -> {..'q} -> unit with ..'r : pointer_free"
    "val f : l[{..'r}] -> {..'q} -> unit with ..'q : pointer_free";
  mt
    ~pre
    "val f : <int>{x?'p : int} -> unit"
    "val f : <int>{x?'p : l[int]} -> unit";
  mt
    ~pre
    "val f : 'a -> 'b -> unit with 'a : pointer_free and 'b : pointer_free"
    "val f : l['b] -> 'a -> unit with 'a : pointer_free and 'b : pointer_free";
  mt
    ~pre
    "val f : ('a * 'b) -> unit with 'a : pointer_free"
    "val f : (l['a] * 'b) -> unit with 'b : pointer_free";
  [%expect
    {|
    ((Signature_module_type_mismatch (name T) (defined_at t.stag:5:2-51)) @
     t.stag:3:2-73)
    ((Signature_module_type_mismatch (name T) (defined_at t.stag:5:2-76)) @
     t.stag:3:2-48)
    ((Signature_module_type_mismatch (name T) (defined_at t.stag:5:2-86)) @
     t.stag:3:2-83)
    ok
    ok
    ((Signature_module_type_mismatch (name T) (defined_at t.stag:5:2-77)) @
     t.stag:3:2-74)
    |}]
;;

let%expect_test "a value against its signature, row layouts" =
  agree
    {|
module M : sig val f : {..'r} -> {..'r} end = struct
  let f (x : {..'r}) : {..'r} = x
end
|};
  [%expect {| ok |}];
  agree
    {|
module M : sig val f : {..'r} -> unit with ..'r : pointer_free end = struct
  let f (x : {..'r}) = ()
end
|};
  [%expect {| ok |}];
  agree
    {|
module M : sig val f : {..'r} -> unit end = struct
  let f (x : {..'r} with ..'r : pointer_free) = ()
end
|};
  [%expect
    {|
    ((Signature_value_mismatch (name f)
      (got "{..'a} @ _ -> unit @ _ with ..'a : pointer_free")
      (expected "{..'a} -> unit") (defined_at t.stag:3:2-50))
     @ t.stag:2:15-37)
    |}]
;;
