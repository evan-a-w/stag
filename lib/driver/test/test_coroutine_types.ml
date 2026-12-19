open! Import

(* Coroutine type expressions, and the frames a signature seals. Coroutine
   literals are tested elsewhere: here implementations name frames by annotation
   (any type is a frame to the typechecker). *)

let check source = Source_helpers.check source
let check_files files = File_check.check_files files

let%expect_test "coroutine type expressions elaborate and print" =
  check
    {|
type t1['k] = (int @ local =[string]=> bool @ local)['k]
type t2['k] = (int => int)['k]
type t3['k] = (int =[string]=> bool)['k]
type t4['k] = ((int => int)['k] -> int)
type t5['k] = list[(int => int)['k]]
let f (c : (int => int)[_]) = 1
let g (c : (unit =[int]=> int)[_]) : int = 2
let h (c : (unit =[int]=> int)['k]) (d : (unit =[int]=> int)['k]) = [c; d]
|};
  [%expect
    {|
    type t1['a] = (int @ local =[string]=> bool @ local)['a]
    type t2['a] = (int => int)['a]
    type t3['a] = (int =[string]=> bool)['a]
    type t4['a] = (int => int)['a] -> int
    type t5['a] = list[(int => int)['a]]
    val f : (int => int)['a] -> int
    val g : (unit =[int]=> int)['a] -> int
    val h : (unit =[int]=> int)['a] -> (unit =[int]=> int)['a] -> list[(unit =[int]=> int)['a]]
    |}]
;;

let%expect_test "a frame wildcard is not allowed in a type declaration" =
  check {|type t = (int => int)[_]|};
  [%expect {| (Frame_wildcard_in_declaration @ t.stag:1:9-24) |}];
  check {|type t = int =[int]=> int|};
  [%expect {| (Frame_wildcard_in_declaration @ t.stag:1:9-25) |}]
;;

let%expect_test "frames are invariant and distinct type variables" =
  check
    {|
let h (c : (unit =[int]=> int)['k]) (d : (unit =[int]=> int)['j]) = [c; d]
let bad (c : (unit =[int]=> int)[int]) (d : (unit =[int]=> int)[string]) =
  [c; d]
|};
  [%expect
    {|
    ((Unification_error
      (Type_mismatch (TCon string ()) (TCon int ())
       (Base_types_not_equal string int)))
     @ t.stag:4:2-8)
    |}]
;;

let%expect_test "the incr.md read coroutine in a val" =
  check_files
    [ ( "a.stag"
      , {|type req = Req
let run (c : (unit =[req]=> ptr['a] @ local read_only)['k]) = ()|}
      )
    ; ( "a.stagi"
      , {|type req = Req
val run : (unit =[req]=> ptr['a] @ local read_only)['k] -> unit|}
      )
    ];
  [%expect
    {|
    module A : sig
      type req = Req
      val run : (unit =[req]=> ptr['b] @ local read_only)['a] -> unit
    end
    |}]
;;

let%expect_test "an unsized frame type" =
  check
    {|
module type RUNNER = sig
  type k : unsized
  val mut co : (unit =[int]=> int)[k]
end
let size (p : ptr[(unit =[int]=> int)['k]]) = p
|};
  [%expect
    {|
    module type RUNNER = sig
      type k : unsized
      val mut co : (unit =[int]=> int)[k]
    end
    val size : ptr[(unit =[int]=> int)['a]] -> ptr[(unit =[int]=> int)['a]]
    |}]
;;

let%expect_test "a sized abstract frame type makes a sized coroutine" =
  check
    {|
module type RUNNER = sig
  type k
  val co : (unit =[int]=> int)[k]
end
|};
  [%expect
    {|
    module type RUNNER = sig
      type k
      val co : (unit =[int]=> int)[k]
    end
    |}]
;;

let%expect_test "a frame [_] in a signature: polymorphic when only taken in" =
  check_files
    [ "a.stag", {|let run (c : (unit =[int]=> int)[_]) = 1|}
    ; "a.stagi", {|val run : (unit =[int]=> int)[_] -> int|}
    ; ( "b.stag"
      , {|let x (c : (unit =[int]=> int)[int]) (d : (unit =[int]=> int)[string]) =
  Int.add (A.run c) (A.run d)|}
      )
    ];
  [%expect
    {|
    module A : sig
      val run : (unit =[int]=> int)['a] -> int
    end
    module B : sig
      val x : (unit =[int]=> int)[int] -> (unit =[int]=> int)[string] -> int
    end
    |}]
;;

let make_impl =
  {|let make (n : int) : (unit =[int]=> int)[int] = make n
let make2 (n : int) : (unit =[int]=> int)[int] = make n|}
;;

let make_intf =
  {|val make : int -> (unit =[int]=> int)[_]
val make2 : int -> (unit =[int]=> int)[_]|}
;;

let%expect_test "a frame [_] in a signature: sealed when given out" =
  check_files
    [ "a.stag", make_impl
    ; "a.stagi", make_intf
    ; "b.stag", {|let both = [A.make 1; A.make 2]|}
    ];
  [%expect
    {|
    module A : sig
      val make : int -> (unit =[int]=> int)[<frame 0 of A.make>]
      val make2 : int -> (unit =[int]=> int)[<frame 0 of A.make2>]
    end
    module B : sig
      val both : list[(unit =[int]=> int)[<frame 0 of A.make>]]
    end
    |}];
  (* Not the frame it hides... *)
  check_files
    [ "a.stag", make_impl
    ; "a.stagi", make_intf
    ; "b.stag", {|let x : (unit =[int]=> int)[int] = A.make 1|}
    ];
  [%expect
    {|
    File "b.stag", line 1, characters 35-43:
    1 | let x : (unit =[int]=> int)[int] = A.make 1
                                           ^^^^^^^^
    Error: This expression has type <frame 0 of A.make> but an expression was expected of type int
    |}];
  (* ...nor another value's. *)
  check_files
    [ "a.stag", make_impl
    ; "a.stagi", make_intf
    ; "b.stag", {|let both = [A.make 1; A.make2 2]|}
    ];
  [%expect
    {|
    File "b.stag", line 1, characters 20-32:
    1 | let both = [A.make 1; A.make2 2]
                            ^^^^^^^^^^^^
    Error: This expression has type <frame 0 of A.make2> but an expression was expected of type <frame 0 of A.make>
    They are the frames of different coroutines, a coroutine A.make returns and a coroutine A.make2 returns: each coroutine literal has a frame type of its own.
    |}]
;;

let%expect_test "a sealed frame's arguments are the value's type variables" =
  check_files
    [ "a.stag", {|let read (x : 'a) : (unit =[int]=> 'a)[list['a]] = read x|}
    ; "a.stagi", {|val read : 'a -> (unit =[int]=> 'a)[_]|}
    ; ( "b.stag"
      , {|let ok = [A.read 1; A.read 2]
let bad = [A.read 1; A.read "s"]|} )
    ];
  [%expect
    {|
    File "b.stag", line 2, characters 28-31:
    2 | let bad = [A.read 1; A.read "s"]
                                    ^^^
    Error: This expression has type string but an expression was expected of type int
    |}]
;;

let%expect_test "a sealed frame the implementation does not determine" =
  (* Polymorphic in the frame: no one frame to hide. *)
  check_files
    [ "a.stag", {|let make (n : int) : (unit =[int]=> int)['k] = make n|}
    ; "a.stagi", {|val make : int -> (unit =[int]=> int)[_]|}
    ];
  [%expect
    {|
    File "a.stagi", line 1, characters 0-40:
    1 | val make : int -> (unit =[int]=> int)[_]
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: The implementation of make does not give the frame of its coroutine type number 1 written [_] one type, over the value's type variables: the signature seals it, so it is the same frame wherever make is used
    |}];
  (* A frame the implementation gives as its argument's type, which the
     signature instantiates: determined. *)
  check_files
    [ "a.stag", {|let make (n : 'a) : (unit =[int]=> int)['a] = make n|}
    ; "a.stagi", {|val make : int -> (unit =[int]=> int)[_]|}
    ];
  [%expect
    {|
    module A : sig
      val make : int -> (unit =[int]=> int)[<frame 0 of A.make>]
    end
    |}]
;;

let%expect_test "an abstract frame type is inferred from the first value" =
  check_files
    [ ( "a.stag"
      , {|let read (x : 'a) : (unit =[int]=> 'a)[list['a]] = read x
let again (x : 'b) : (unit =[int]=> 'b)[list['b]] = read x|}
      )
    ; ( "a.stagi"
      , {|type read_k['a]
val read : 'a -> (unit =[int]=> 'a)[read_k['a]]
val again : 'a -> (unit =[int]=> 'a)[read_k['a]]|}
      )
    ; ( "b.stag"
      , {|let ok = [A.read 1; A.again 2]
let bad : (unit =[int]=> int)[list[int]] = A.read 1|}
      )
    ];
  [%expect
    {|
    File "b.stag", line 2, characters 43-51:
    2 | let bad : (unit =[int]=> int)[list[int]] = A.read 1
                                                   ^^^^^^^^
    Error: This expression has type A.read_k[int] but an expression was expected of type list[int]
    |}]
;;

let%expect_test "an abstract frame type inferred inconsistently" =
  check_files
    [ ( "a.stag"
      , {|let read (x : 'a) : (unit =[int]=> 'a)[list['a]] = read x
let again (x : 'b) : (unit =[int]=> 'b)[int] = again x|}
      )
    ; ( "a.stagi"
      , {|type read_k['a]
val read : 'a -> (unit =[int]=> 'a)[read_k['a]]
val again : 'a -> (unit =[int]=> 'a)[read_k['a]]|}
      )
    ];
  [%expect
    {|
    File "a.stagi", line 3, characters 0-48:
    3 | val again : 'a -> (unit =[int]=> 'a)[read_k['a]]
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: The value again has type 'a -> (unit =[int]=> 'a)[int], which is not as general as the type 'a -> (unit =[int]=> 'a)[list['a]] of the signature
    File "a.stag", line 2, characters 0-54:
    2 | let again (x : 'b) : (unit =[int]=> 'b)[int] = again x
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Note: The module defines it here
    |}];
  (* Its arguments must be distinct variables. *)
  check_files
    [ "a.stag", {|let read (x : int) : (unit =[int]=> int)[int] = read x|}
    ; ( "a.stagi"
      , {|type read_k['a]
val read : int -> (unit =[int]=> int)[read_k[int]]|} )
    ];
  [%expect
    {|
    File "a.stagi", line 2, characters 0-50:
    2 | val read : int -> (unit =[int]=> int)[read_k[int]]
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: The implementation does not define type read_k, and the signature's value read, the first to mention it, does not give it one definition over its parameters (which must be distinct type variables there)
    |}];
  (* No value determines it. *)
  check_files
    [ "a.stag", {|let x = 1|}; "a.stagi", {|type read_k['a]
val x : int|} ];
  [%expect
    {|
    File "a.stagi", line 1, characters 5-11:
    1 | type read_k['a]
             ^^^^^^
    Error: The type read_k of the signature is not defined by the module
    |}]
;;

let%expect_test "an unsized abstract frame type" =
  check_files
    [ "a.stag", {|let co (n : int) : ptr[(unit =[int]=> int)[int]] = co n|}
    ; ( "a.stagi"
      , {|type k : unsized
val co : int -> ptr[(unit =[int]=> int)[k]]|} )
    ];
  [%expect
    {|
    module A : sig
      val co : int -> ptr[(unit =[int]=> int)[k]]
    end
    |}]
;;

let%expect_test "sealed frames through a signature ascription and a functor" =
  check
    {|
module type S = sig
  val make : int -> (unit =[int]=> int)[_]
end
module M : S = struct
  let make (n : int) : (unit =[int]=> int)[int] = make n
end
let same = [M.make 1; M.make 2]
module F (X : sig end) : S = struct
  let make (n : int) : (unit =[int]=> int)[int] = make n
end
module F1 = F (struct end)
let f1 = [F1.make 1; F1.make 2]
|};
  [%expect
    {|
    module type S = sig
      val make : int -> (unit =[int]=> int)[_]
    end
    module M : sig
      val make : int -> (unit =[int]=> int)[<frame 0 of M.make>]
    end
    val same : list[(unit =[int]=> int)[<frame 0 of M.make>]]
    module F (X : sig end) : sig
      val make : int -> (unit =[int]=> int)[<frame 0 of F.make>]
    end
    module F1 : sig
      val make : int -> (unit =[int]=> int)[<frame 0 of F(F1#1).make>]
    end
    val f1 : list[(unit =[int]=> int)[<frame 0 of F(F1#1).make>]]
    |}];
  check
    {|
module type S = sig
  val make : int -> (unit =[int]=> int)[_]
end
module M : S = struct
  let make (n : int) : (unit =[int]=> int)[int] = make n
end
module N : S = struct
  let make (n : int) : (unit =[int]=> int)[int] = make n
end
let different = [M.make 1; N.make 2]
|};
  [%expect
    {|
    ((Unification_error
      (Type_mismatch
       (TFrame (Sealed (value M.make) (index 0) (ability Opaque)) ())
       (TFrame (Sealed (value N.make) (index 0) (ability Opaque)) ())
       (Distinct_coroutine_frames
        (Sealed (value M.make) (index 0) (ability Opaque))
        (Sealed (value N.make) (index 0) (ability Opaque)))))
     @ t.stag:11:25-36)
    |}]
;;

let%expect_test "first-class modules: each unpack seals its own frame" =
  check
    {|
module type S = sig
  val make : int -> (unit =[int]=> int)[_]
end
let f (p : (module S)) (q : (module S)) =
  let module P = (val p) in
  let module Q = (val q) in
  [P.make 1; Q.make 2]
|};
  [%expect
    {|
    ((Unification_error
      (Type_mismatch
       (TFrame (Sealed (value #self1.make) (index 0) (ability Opaque)) ())
       (TFrame (Sealed (value #self2.make) (index 0) (ability Opaque)) ())
       (Distinct_coroutine_frames
        (Sealed (value #self1.make) (index 0) (ability Opaque))
        (Sealed (value #self2.make) (index 0) (ability Opaque)))))
     @ t.stag:8:11-22)
    |}]
;;

let round_trip source =
  match Source_helpers.check_files [ "a.stag", source ] with
  | None -> ()
  | Some t ->
    let interface =
      Option.value_exn
        (Stag_driver.Interface_file.print
           (Source_helpers.checked t)
           ~path:[ "A" ])
    in
    print_string interface;
    check_files
      [ "a.stag", source
      ; "a.stagi", interface
      ; "b.stag", {|let used = [A.make 1; A.make 2]|}
      ]
;;

let%expect_test "print-interface round-trips frames" =
  round_trip
    {|let make (n : int) : (unit =[int]=> int)[int] = make n
let run (c : (unit =[int]=> int)[_]) = 1
let both (c : (int @ local =[string]=> bool @ local)['k]) = c
let closure (c : (int => int)[_]) = c|};
  [%expect
    {|
    default %apply.Stag.Sig.const_vals
    val make : int @ _ -> (unit =[int]=> int)[int] @ _
    val run : (unit =[int]=> int)['a] @ _ -> int @ _
    val both : (int @ local =[string]=> bool @ local)['a] @ 'm0 -> (int @ local =[string]=> bool @ local)['a] @ exclave('m0)
    val closure : (int => int)['a] @ 'm0 -> (int => int)['a] @ exclave('m0)
    module A : sig
      val make : int -> (unit =[int]=> int)[int]
      val run : (unit =[int]=> int)['a] -> int
      val both : (int @ local =[string]=> bool @ local)['a] -> (int @ local =[string]=> bool @ local)['a]
      val closure : (int => int)['a] -> (int => int)['a]
    end
    module B : sig
      val used : list[(unit =[int]=> int)[int]]
    end
    |}]
;;

let%expect_test "an inferred abstract frame type is defined for what runs the \
                 program"
  =
  List.iter
    [ "treewalk", Treewalk.interpreter
    ; "runtime_eval", Stag_runtime_eval.interpreter
    ]
    ~f:(fun (name, interpreter) ->
      print_endline ("-- " ^ name);
      File_check.check_files
        ~interpreter
        ~run:true
        [ "a.stag", {|let read (x : 'a) = fun (_ : unit) => yield 7; x|}
        ; ( "a.stagi"
          , {|type read_k['a]
val read : 'a -> (unit =[int]=> 'a)[read_k['a]]|}
          )
        ; ( "b.stag"
          , {|let _ =
  let mut c = A.read "done" in
  (match c () with
   | Yield n -> print_endline (Int.to_string n)
   | Return s -> print_endline s);
  match c () with
  | Yield n -> print_endline (Int.to_string n)
  | Return s -> print_endline s|}
          )
        ]);
  [%expect
    {|
    -- treewalk
    module A : sig
      val read : 'a -> (unit =[int]=> 'a)[read_k['a]]
    end
    module B : sig
      val _ : unit
    end
    --- output ---
    7
    done
    -- runtime_eval
    module A : sig
      val read : 'a -> (unit =[int]=> 'a)[read_k['a]]
    end
    module B : sig
      val _ : unit
    end
    --- output ---
    7
    done
    |}]
;;
