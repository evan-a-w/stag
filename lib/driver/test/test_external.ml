open! Import
open Source_helpers

(* Checks [source] after the test prelude, printing its signature with modes or
   the messages of its errors. *)
let modes ?(const_toplevels = false) source =
  let stamps = Stamp_counter.create () in
  let interpreter = Interpreter.create Treewalk.interpreter ~stamps in
  Interpreter.set_limits interpreter limits;
  let typecheck = Typecheck.create ~stamps ~interpreter ~const_toplevels () in
  let prelude = program ~prelude:true "" in
  match Typecheck.typecheck typecheck ~program:(program source) with
  | Ok checked ->
    print_string
      (Signature.to_string_hum
         ~modes:true
         ~crosses_access:checked.crosses_access
         (List.drop checked.signature (List.length prelude)))
  | Error { errors; partial = _ } ->
    List.iter errors ~f:(fun error ->
      print_endline (Typecheck_error.message error))
;;

(* The [*48] functions are specified by POSIX, so give the same numbers
   everywhere. *)
let%expect_test "calling C functions" =
  run
    {|
external labs : int -> int = "labs"
external srand48 : int -> unit = "srand48"
external lrand48 : unit -> int = "lrand48"
let a = labs (Int.sub 0 42)
let r = srand48 7; let a = lrand48 () in let b = lrand48 () in (a, b)
|};
  [%expect
    {|
    val labs : int -> int
    val srand48 : int -> unit
    val lrand48 : unit -> int
    val a : int
    val r : int * int
    -- evaluated at compile time
    -- evaluated
    (labs <fun>)
    (srand48 <fun>)
    (lrand48 <fun>)
    (a 42)
    (r (Tuple 572184555 1464659504))
    |}]
;;

(* [lseek] fails, returning -1, on the bad file descriptor -1. *)
let%expect_test "an external of several arguments is curried" =
  run
    {|
external lseek : int -> int -> int -> int = "lseek"
let bad_fd = lseek (Int.sub 0 1)
let at = bad_fd 0
let failed = (at 0, bad_fd 5 1)
|};
  [%expect
    {|
    val lseek : int -> int -> int -> int
    val bad_fd : int -> int -> int
    val at : int -> int
    val failed : int * int
    -- evaluated at compile time
    -- evaluated
    (lseek <fun>)
    (bad_fd <fun>)
    (at <fun>)
    (failed (Tuple -1 -1))
    |}]
;;

let%expect_test "externals run at compile time, if allowed" =
  run
    ~compile_time_c_calls:Compile_time_c_calls.all
    {|
external labs : int -> int = "labs"
let code = .<labs (Int.sub 0 3)>.
let ran = .~code
let at_compile_time =
  .~(match labs (Int.sub 0 5) with 5 -> .<true>. | _ -> .<false>.)
|};
  [%expect
    {|
    val labs : int -> int
    val code : <int>{..'a}
    val ran : int
    val at_compile_time : bool
    -- evaluated at compile time
    (labs <fun>)
    (code
     (Code
      (App (Var (Persistent (Toplevel labs/4)) : "int -> int")
       (App
        (App (Var (Prim Int.sub) : "int -> int -> int") (Lit (Int 0) : int) :
         "int -> int")
        (Lit (Int 3) : int) : int)
       : int)))
    -- evaluated
    (labs <fun>)
    (code
     (Code
      (App (Var (Persistent (Toplevel labs/4)) : "int -> int")
       (App
        (App (Var (Prim Int.sub) : "int -> int -> int") (Lit (Int 0) : int) :
         "int -> int")
        (Lit (Int 3) : int) : int)
       : int)))
    (ran 3)
    (at_compile_time true)
    |}]
;;

let%expect_test "a missing symbol errs when called" =
  run
    {|
external missing : int -> int = "stag_no_such_symbol"
let partial = missing
let called = missing 1
|};
  [%expect
    {|
    val missing : int -> int
    val partial : int -> int
    val called : int
    -- evaluated at compile time
    -- evaluated
    (missing <fun>)
    (partial <fun>)
    ("The external stag_no_such_symbol could not be called: there is no such C symbol"
     @ t.stag:4:13-22)
    |}]
;;

let%expect_test "signatures with no C signature" =
  modes
    {|
type r = { x : int }
external a : int = "a"
external b : list[int] -> int = "b"
external c : int -> string = "c"
external d : (int -> int) -> int = "d"
external e : int -> unit -> int = "e"
external f : r -> int = "f"
external g : int -> int * int = "g"
external h : 'a -> int = "h"
external i : <int>{} -> int = "i"
external k : unit = "k"
external s : string -> int = "s"
external p : ptr[int] -> int = "p"
external q : int -> ptr[int] = "q"
|};
  [%expect
    {|
    The external a has no C signature: it must be a function
    The external b has no C signature: C functions can't take arguments of type list[int], only int, C integer types (C.int etc.), bool, char and string
    The external c has no C signature: string would be returned by C as a pointer, which is not supported yet
    The external d has no C signature: C functions can't take arguments of type int -> int, only int, C integer types (C.int etc.), bool, char and string
    The external e has no C signature: unit can only be the only argument, of a C function of no arguments
    The external f has no C signature: C functions can't take arguments of type r, only int, C integer types (C.int etc.), bool, char and string
    The external g has no C signature: C functions can't return values of type int * int, only int, C integer types (C.int etc.), bool, char and unit
    Unbound type variable 'a
    The external i has no C signature: C functions can't take arguments of type <int>{}, only int, C integer types (C.int etc.), bool, char and string
    The external k has no C signature: it must be a function
    The external p has no C signature: ptr[int] would be passed to C as a pointer, which is not supported yet
    The external q has no C signature: ptr[int] would be returned by C as a pointer, which is not supported yet
    |}]
;;

let%expect_test "every C type" =
  check
    {|
type t = int
external all : int -> bool -> char -> unit = "all"
external aliased : t -> t = "aliased"
external bools : bool -> bool = "bools"
external chars : char -> char = "chars"
external nothing : unit -> unit = "nothing"
|};
  [%expect
    {|
    type t = int
    val all : int -> bool -> char -> unit
    val aliased : t -> int
    val bools : bool -> bool
    val chars : char -> char
    val nothing : unit -> unit
    |}]
;;

(* Unwritten modes are a declaration's defaults, and written ones are trusted. *)
let%expect_test "an external's modes are as declared" =
  modes
    {|
external plain : int -> int = "labs"
external portable : int @ portable -> int @ portable = "labs"
let p @ portable = portable 1
|};
  [%expect
    {|
    val plain : int -> int
    val portable : int @ portable -> int @ portable
    val p : int
    |}];
  (* Its result is declared nonportable, but an int crosses modes. *)
  modes {|
external plain : int -> int = "labs"
let p @ portable = plain 1
|};
  [%expect {|
    val plain : int -> int
    val p : int
    |}];
  modes
    {|
external plain : int -> int = "labs"
let f : int -> int @ portable = plain
|};
  [%expect
    {|
    This expression has type int -> int but an expression was expected of type int -> int @ portable
    Their modes differ: This is nonportable, because a function type fixes it, as a function is used at a type with other modes, but must be at most portable, because it is annotated portable (at t.stag:3:21-29)
    |}];
  modes {|
external results : int @ local -> int @ external = "labs"
|};
  [%expect {| val results : int @ local -> int @ external |}];
  modes {|
external const_result : int -> int @ const = "labs"
|};
  [%expect {| This mode is invalid: the result of a function is never const |}];
  modes {|
external bad : int @ 'm -> int = "labs"
|};
  [%expect
    {| The mode variable 'm is not allowed in a declaration unless it is a parameter declared ['m : mode]: its arrows have fixed modes |}]
;;

let%expect_test "externals are const toplevels" =
  modes
    ~const_toplevels:true
    {|
external labs : int -> int = "labs"
let f = labs
let code = .<labs 1>.
|};
  [%expect
    {|
    val labs : int -> int
    val f : int -> int
    val code : <int @ 'm0>{..'a} with portable <= 'm0
    |}]
;;

(* Unsigned 64-bit C results >= 2^63 are out of the range of signed 64-bit
   [int]. *)
let%expect_test "a C result out of the range of int errs" =
  run
    {|
external labs : int -> int = "labs"
external strtoull : string -> C.ptr -> C.int -> C.uint64 = "strtoull"
let in_range = labs (-9223372036854775807)
let max_u64 = strtoull "9223372036854775807" (Unsafe.Raw_ptr.of_int 0) 10
let out_of_range = strtoull "9223372036854775808" (Unsafe.Raw_ptr.of_int 0) 10
|};
  [%expect
    {|
    val labs : int -> int
    val strtoull : string -> C.ptr -> int -> int
    val in_range : int
    val max_u64 : int
    val out_of_range : int
    -- evaluated at compile time
    -- evaluated
    (labs <fun>)
    (strtoull <fun>)
    (in_range 9223372036854775807)
    (max_u64 9223372036854775807)
    ("Uncaught exception Failure \"The external strtoull: returned value out of signed 64-bit int range\""
     @ t.stag:6:19-78)
    |}]
;;

let%expect_test "symbols must be non-empty, with no NUL character" =
  modes
    {|
external empty : int -> int = ""
external nul : int -> int = "labs\000junk"
external fine : int -> int = "labs"
|};
  [%expect
    {|
    The external symbol "" is invalid: it must be non-empty, with no NUL character
    The external symbol "labs\000junk" is invalid: it must be non-empty, with no NUL character
    |}]
;;

let%expect_test "an external's own mode is unconstrained" =
  modes
    ~const_toplevels:true
    {|
external labs : int -> int = "labs"
let k @ const = labs
let p @ portable = labs
|};
  [%expect
    {|
    val labs : int -> int
    val k : int -> int
    val p : int -> int
    |}]
;;

(* Outside a project, no library allows C calls at compile time. Calls at
   runtime are allowed, including those of code generated at compile time. *)
let%expect_test "C calls at compile time are denied by default" =
  run
    {|
external labs : int -> int = "labs"
let at_runtime = labs (Int.sub 0 1)
let code = .<labs (Int.sub 0 3)>.
let ran = .~code
|};
  [%expect
    {|
    val labs : int -> int
    val at_runtime : int
    val code : <int>{..'a}
    val ran : int
    -- evaluated at compile time
    (code
     (Code
      (App (Var (Persistent (Toplevel labs/4)) : "int -> int")
       (App
        (App (Var (Prim Int.sub) : "int -> int -> int") (Lit (Int 0) : int) :
         "int -> int")
        (Lit (Int 3) : int) : int)
       : int)))
    -- evaluated
    (labs <fun>)
    (at_runtime 1)
    (code
     (Code
      (App (Var (Persistent (Toplevel labs/4)) : "int -> int")
       (App
        (App (Var (Prim Int.sub) : "int -> int -> int") (Lit (Int 0) : int) :
         "int -> int")
        (Lit (Int 3) : int) : int)
       : int)))
    (ran 3)
    |}];
  run
    {|
external labs : int -> int = "labs"
let at_compile_time = .~(match labs 1 with 1 -> .<true>. | _ -> .<false>.)
|};
  [%expect
    {|
    ((Splice_evaluation_failed
      (code
       (Match
        (scrutinee
         (App (Var (Bound (Toplevel labs/4)) : "int -> int") (Lit (Int 1) : int)
          : int))
        (cases
         (((Lit (Int 1) : int)
           (Quote (Lit (Bool true) : bool) : "<bool @ const static>{}"))
          ((Any : int)
           (Quote (Lit (Bool false) : bool) : "<bool @ const static>{}"))))
        : "<bool @ const static>{}"))
      (error
       ("The external labs can't be called at compile time: C calls at compile time are only allowed in libraries that allow them"
        @ t.stag:3:31-37)))
     @ t.stag:3:22-74)
    |}]
;;

let%expect_test "the prelude's and core's externals may always be called at \
                 compile time"
  =
  let policies =
    [ "none", Compile_time_c_calls.none
    ; ( "denying Foo"
      , Compile_time_c_calls.of_libraries
          (String.Map.singleton
             "Foo"
             { Compile_time_c_calls.Library.name = "foo"; allowed = false }) )
    ]
  in
  List.iter policies ~f:(fun (name, t) ->
    List.iter
      [ "prelude.labs"; "prelude.Core.Int.labs"; "Foo.labs"; "Bar.labs" ]
      ~f:(fun external_ ->
        let policy =
          Compile_time_c_calls.policy
            t
            ~external_:(Canonical_form.canonical_name external_)
        in
        print_s
          [%message name external_ (policy : Compile_time_c_calls.Policy.t)]));
  [%expect
    {|
    (none prelude.labs (policy Allowed))
    (none prelude.Core.Int.labs (policy Allowed))
    (none Foo.labs (policy (Denied (external_ Foo.labs) (library ()))))
    (none Bar.labs (policy (Denied (external_ Bar.labs) (library ()))))
    ("denying Foo" prelude.labs (policy Allowed))
    ("denying Foo" prelude.Core.Int.labs (policy Allowed))
    ("denying Foo" Foo.labs
     (policy (Denied (external_ Foo.labs) (library (foo)))))
    ("denying Foo" Bar.labs (policy (Denied (external_ Bar.labs) (library ()))))
    |}]
;;

(* C's [abs] returns an [int]: read as an [int64_t], its sign would be lost, as
   [abs] of the least [int] is itself. *)
let%expect_test "C integer types are converted to and from int" =
  run
    {|
external abs : C.int -> C.int = "abs"
external atoi : string -> C.int = "atoi"
let least = abs (Int.sub (Int.sub 0 2147483647) 1)
let minus_one = atoi "-1"
external labs : C.long -> C.long = "labs"
external to_upper : C.int -> C.int = "toupper"
external narrow : C.int8 -> C.uint8 = "abs"
let negative = abs (Int.sub 0 7)
let small = labs (Int.sub 0 7)
let upper = to_upper 97
let widened = narrow (Int.sub 0 1)
|};
  [%expect
    {|
    val abs : int -> int
    val atoi : string -> int
    val least : int
    val minus_one : int
    val labs : int -> int
    val to_upper : int -> int
    val narrow : int -> int
    val negative : int
    val small : int
    val upper : int
    val widened : int
    -- evaluated at compile time
    -- evaluated
    (abs <fun>)
    (atoi <fun>)
    (least -2147483648)
    (minus_one -1)
    (labs <fun>)
    (to_upper <fun>)
    (narrow <fun>)
    (negative 7)
    (small 7)
    (upper 65)
    (widened 1)
    |}]
;;

(* Each case runs on its own, as an error stops the evaluation. *)
let%expect_test "C integer arguments out of range err" =
  List.iter
    [ "let max_int32 = abs 2147483647"
    ; "let too_big = abs 2147483648"
    ; "let too_small = abs (Int.sub (Int.sub 0 2147483647) 2)"
    ; "let negative_unsigned = byte (Int.sub 0 1)"
    ; "let too_big_byte = byte 256"
    ]
    ~f:(fun line ->
      run
        ({|
external abs : C.int -> C.int = "abs"
external byte : C.uint8 -> C.uint8 = "abs"
|}
         ^ line));
  [%expect
    {|
    val abs : int -> int
    val byte : int -> int
    val max_int32 : int
    -- evaluated at compile time
    -- evaluated
    (abs <fun>)
    (byte <fun>)
    (max_int32 2147483647)
    val abs : int -> int
    val byte : int -> int
    val too_big : int
    -- evaluated at compile time
    -- evaluated
    (abs <fun>)
    (byte <fun>)
    ("Uncaught exception Failure \"The external abs: argument 1 is out of range of C.int\""
     @ t.stag:4:14-28)
    val abs : int -> int
    val byte : int -> int
    val too_small : int
    -- evaluated at compile time
    -- evaluated
    (abs <fun>)
    (byte <fun>)
    ("Uncaught exception Failure \"The external abs: argument 1 is out of range of C.int\""
     @ t.stag:4:16-54)
    val abs : int -> int
    val byte : int -> int
    val negative_unsigned : int
    -- evaluated at compile time
    -- evaluated
    (abs <fun>)
    (byte <fun>)
    ("Uncaught exception Failure \"The external abs: argument 1 is out of range of C.uint8\""
     @ t.stag:4:24-42)
    val abs : int -> int
    val byte : int -> int
    val too_big_byte : int
    -- evaluated at compile time
    -- evaluated
    (abs <fun>)
    (byte <fun>)
    ("Uncaught exception Failure \"The external abs: argument 1 is out of range of C.uint8\""
     @ t.stag:4:19-27)
    |}]
;;

(* Full signed 64-bit [C.int64] results fit in [int]; [C.uint64] >= 2^63 errs. *)
let%expect_test "C results at 64-bit bounds" =
  List.iter
    [ {|let mid = atoll "4611686018427387904"|}
    ; {|let max = atoll "9223372036854775807"|}
    ; {|let min = atoll "-9223372036854775808"|}
    ]
    ~f:(fun line ->
      run ({|
external atoll : string -> C.int64 = "atoll"
|} ^ line));
  run
    {|
external strtoull : string -> C.ptr -> C.int -> C.uint64 = "strtoull"
let too_big = strtoull "18446744073709551615" (Unsafe.Raw_ptr.of_int 0) 10
|};
  [%expect
    {|
    val atoll : string -> int
    val mid : int
    -- evaluated at compile time
    -- evaluated
    (atoll <fun>)
    (mid 4611686018427387904)
    val atoll : string -> int
    val max : int
    -- evaluated at compile time
    -- evaluated
    (atoll <fun>)
    (max 9223372036854775807)
    val atoll : string -> int
    val min : int
    -- evaluated at compile time
    -- evaluated
    (atoll <fun>)
    (min -9223372036854775808)
    val strtoull : string -> C.ptr -> int -> int
    val too_big : int
    -- evaluated at compile time
    -- evaluated
    (strtoull <fun>)
    ("Uncaught exception Failure \"The external strtoull: returned value out of signed 64-bit int range\""
     @ t.stag:3:14-74)
    |}]
;;

let%expect_test "C arguments at 64-bit bounds" =
  run
    {|
external ffsll : C.int64 -> C.int = "ffsll"
external strnlen : string -> C.size_t -> C.size_t = "strnlen"
let min64 = Int.sub (-9223372036854775807) 1
let max64 = 9223372036854775807
let min_bit = ffsll min64
let max_bit = ffsll max64
let bounded_len = strnlen "abc" max64
|};
  List.iter
    [ "let neg_u64 = ffsll_u64 (-1)"
    ; "let min_u64 = ffsll_u64 (Int.sub (-9223372036854775807) 1)"
    ; {|let neg_size = strnlen "abc" (-1)|}
    ; {|let min_size = strnlen "abc" (Int.sub (-9223372036854775807) 1)|}
    ]
    ~f:(fun line ->
      run
        ({|
external ffsll_u64 : C.uint64 -> C.int = "ffsll"
external strnlen : string -> C.size_t -> C.size_t = "strnlen"
|}
         ^ line));
  [%expect
    {|
    val ffsll : int -> int
    val strnlen : string -> int -> int
    val min64 : int
    val max64 : int
    val min_bit : int
    val max_bit : int
    val bounded_len : int
    -- evaluated at compile time
    -- evaluated
    (ffsll <fun>)
    (strnlen <fun>)
    (min64 -9223372036854775808)
    (max64 9223372036854775807)
    (min_bit 64)
    (max_bit 1)
    (bounded_len 3)
    val ffsll_u64 : int -> int
    val strnlen : string -> int -> int
    val neg_u64 : int
    -- evaluated at compile time
    -- evaluated
    (ffsll_u64 <fun>)
    (strnlen <fun>)
    ("Uncaught exception Failure \"The external ffsll: argument 1 is out of range of C.uint64\""
     @ t.stag:4:14-28)
    val ffsll_u64 : int -> int
    val strnlen : string -> int -> int
    val min_u64 : int
    -- evaluated at compile time
    -- evaluated
    (ffsll_u64 <fun>)
    (strnlen <fun>)
    ("Uncaught exception Failure \"The external ffsll: argument 1 is out of range of C.uint64\""
     @ t.stag:4:14-58)
    val ffsll_u64 : int -> int
    val strnlen : string -> int -> int
    val neg_size : int
    -- evaluated at compile time
    -- evaluated
    (ffsll_u64 <fun>)
    (strnlen <fun>)
    ("Uncaught exception Failure \"The external strnlen: argument 2 is out of range of C.size_t\""
     @ t.stag:4:15-33)
    val ffsll_u64 : int -> int
    val strnlen : string -> int -> int
    val min_size : int
    -- evaluated at compile time
    -- evaluated
    (ffsll_u64 <fun>)
    (strnlen <fun>)
    ("Uncaught exception Failure \"The external strnlen: argument 2 is out of range of C.size_t\""
     @ t.stag:4:15-63)
    |}]
;;

let%expect_test "strings are passed to C as NUL-terminated copies" =
  run
    {|
external strlen : string -> C.size_t = "strlen"
external atoi : string -> C.int = "atoi"
external strcmp : string -> string -> C.int = "strcmp"
let len = strlen "hello"
let empty = strlen ""
let parsed = atoi "-42"
let compared = (strcmp "a" "b", strcmp "b" "b")
|};
  [%expect
    {|
    val strlen : string -> int
    val atoi : string -> int
    val strcmp : string -> string -> int
    val len : int
    val empty : int
    val parsed : int
    val compared : int * int
    -- evaluated at compile time
    -- evaluated
    (strlen <fun>)
    (atoi <fun>)
    (strcmp <fun>)
    (len 5)
    (empty 0)
    (parsed -42)
    (compared (Tuple -1 0))
    |}];
  run
    {|
external strlen : string -> C.size_t = "strlen"
let nul = strlen "a\000b"
|};
  [%expect
    {|
    val strlen : string -> int
    val nul : int
    -- evaluated at compile time
    -- evaluated
    (strlen <fun>)
    ("Uncaught exception Failure \"The external strlen: argument 1 contains a NUL byte\""
     @ t.stag:3:10-25)
    |}];
  run
    {|
external strcmp : string -> string -> C.int = "strcmp"
let long = strcmp "fine" "a string longer than is shown in an error, \000 with a NUL"
|};
  [%expect
    {|
    val strcmp : string -> string -> int
    val long : int
    -- evaluated at compile time
    -- evaluated
    (strcmp <fun>)
    ("Uncaught exception Failure \"The external strcmp: argument 2 contains a NUL byte\""
     @ t.stag:3:11-85)
    |}];
  run
    {|
external abs3 : C.int -> C.uint8 -> C.int8 -> C.int = "abs"
let second = abs3 1 256 0
|};
  [%expect
    {|
    val abs3 : int -> int -> int -> int
    val second : int
    -- evaluated at compile time
    -- evaluated
    (abs3 <fun>)
    ("Uncaught exception Failure \"The external abs: argument 2 is out of range of C.uint8\""
     @ t.stag:3:13-25)
    |}];
  run
    {|
external abs3 : C.int -> C.uint8 -> C.int8 -> C.int = "abs"
let third = abs3 1 2 128
|};
  [%expect
    {|
    val abs3 : int -> int -> int -> int
    val third : int
    -- evaluated at compile time
    -- evaluated
    (abs3 <fun>)
    ("Uncaught exception Failure \"The external abs: argument 3 is out of range of C.int8\""
     @ t.stag:3:12-24)
    |}]
;;

let%expect_test "an external's C integer types and strings, with modes" =
  modes
    {|
external strlen : string @ local -> C.size_t @ portable = "strlen"
let f (s @ local) = strlen s
external r : int -> C.int8 = "r"
|};
  [%expect
    {|
    val strlen : string @ local -> int @ portable
    val f : string @ 'm0 -> int @ _ with local <= 'm0 and 'm0 <= gc
    val r : int -> int
    |}];
  modes {|external c : C.int -> string = "c"|};
  [%expect
    {| The external c has no C signature: string would be returned by C as a pointer, which is not supported yet |}]
;;

let%expect_test "C marshalling errors raise catchable Failure, while missing \
                 symbols remain fatal"
  =
  run
    {|
external strlen : string -> C.size_t = "strlen"
external strnlen : string -> C.size_t -> C.size_t = "strnlen"
external narrow_i8 : C.int8 -> C.int = "abs"
external ffsll_u64 : C.uint64 -> C.int = "ffsll"
external strtoull : string -> C.ptr -> C.int -> C.uint64 = "strtoull"

let nul_caught =
  match strlen "a\000b" with
  | n -> Int.to_string n
  | exception Failure msg -> String.append "CAUGHT: " msg

let i8_caught =
  match narrow_i8 128 with
  | n -> Int.to_string n
  | exception Failure msg -> String.append "CAUGHT: " msg

let u64_arg_caught =
  match ffsll_u64 (-1) with
  | n -> Int.to_string n
  | exception Failure msg -> String.append "CAUGHT: " msg

let u64_ret_caught =
  match strtoull "9223372036854775808" (Unsafe.Raw_ptr.of_int 0) 10 with
  | n -> Int.to_string n
  | exception Failure msg -> String.append "CAUGHT: " msg

let curried_caught =
  let f = strnlen "abc" in
  match f (-1) with
  | n -> Int.to_string n
  | exception Failure msg -> String.append "CAUGHT: " msg
|};
  [%expect
    {|
    val strlen : string -> int
    val strnlen : string -> int -> int
    val narrow_i8 : int -> int
    val ffsll_u64 : int -> int
    val strtoull : string -> C.ptr -> int -> int
    val nul_caught : string
    val i8_caught : string
    val u64_arg_caught : string
    val u64_ret_caught : string
    val curried_caught : string
    -- evaluated at compile time
    -- evaluated
    (strlen <fun>)
    (strnlen <fun>)
    (narrow_i8 <fun>)
    (ffsll_u64 <fun>)
    (strtoull <fun>)
    (nul_caught
     (String "CAUGHT: The external strlen: argument 1 contains a NUL byte"))
    (i8_caught
     (String "CAUGHT: The external abs: argument 1 is out of range of C.int8"))
    (u64_arg_caught
     (String
      "CAUGHT: The external ffsll: argument 1 is out of range of C.uint64"))
    (u64_ret_caught
     (String
      "CAUGHT: The external strtoull: returned value out of signed 64-bit int range"))
    (curried_caught
     (String
      "CAUGHT: The external strnlen: argument 2 is out of range of C.size_t"))
    |}];
  run
    {|
external missing : int -> int = "stag_no_such_symbol"
let uncaught_missing =
  match missing 1 with
  | n -> Int.to_string n
  | exception _ -> "should not be caught"
|};
  [%expect
    {|
    val missing : int -> int
    val uncaught_missing : string
    -- evaluated at compile time
    -- evaluated
    (missing <fun>)
    ("The external stag_no_such_symbol could not be called: there is no such C symbol"
     @ t.stag:4:8-17)
    |}]
;;

let%expect_test "js externals typecheck with arbitrary stag types and no C \
                 collision"
  =
  let source =
    {|
type color = Red | Green | Blue
type u = unit

module M : sig
  type handle
  val make : string -> handle
end = struct
  type handle = int
  external make : string -> handle = "makeHandle" [@@js]
end

external doc : string = "document" [@@js]
external now : unit -> int = "Date.now" [@@js]
external alias_unit : u -> int = "aliasUnit" [@@js]
external js_add : int -> int -> int = "add" [@@js]
external unit_first : unit -> int -> color = "unitFirst" [@@js]
external map_arr : (int -> int) -> array[int] -> array[int] = "mapArr" [@@js]
external poly_id : 'a -> 'a = "id" [@@js]
external poly_opt : 'a -> option['a] = "opt" [@@js]
external poly_val : option['a] = "noneVal" [@@js]
let use_poly (_ : unit) = (poly_id 1, poly_id "a", poly_opt true)

(* No collision with C [@@export] of the same symbol name, in either order. *)
let exported_first (x : int) = x [@@export "shared_sym"]
external js_after_export : int -> int = "shared_sym" [@@js]
external js_before_export : string -> string = "shared_sym2" [@@js]
let exported_second (x : int) = x [@@export "shared_sym2"]
|}
  in
  (match typecheck source with
   | None -> ()
   | Some t ->
     print_signature t;
     List.iter (members t) ~f:(fun (top : Typed.Toplevel.t) ->
       match top.body.desc with
       | External { symbol; kind } ->
         let name =
           Canonical_name.to_string (Typed.Toplevel_ident.name top.ident)
         in
         print_s
           [%message name (symbol : string) (kind : Stag_ir.External_kind.t)]
       | _ -> ()));
  [%expect
    {|
    type color = Red | Green | Blue
    type u = unit
    module M : sig
      type handle
      val make : string -> handle
    end
    val doc : string
    val now : unit -> int
    val alias_unit : u -> int
    val js_add : int -> int -> int
    val unit_first : unit -> int -> color
    val map_arr : (int -> int) -> array[int] -> array[int]
    val poly_id : 'a -> 'a
    val poly_opt : 'a -> option['a]
    val poly_val : option['a]
    val use_poly : unit -> int * string * option[bool]
    val exported_first : int -> int
    val js_after_export : int -> int
    val js_before_export : string -> string
    val exported_second : int -> int
    (M.make (symbol makeHandle)
     (kind (Js ((arity 1) (unit_arg false) (arg_shapes (Value))))))
    (doc (symbol document)
     (kind (Js ((arity 0) (unit_arg false) (arg_shapes ())))))
    (now (symbol Date.now)
     (kind (Js ((arity 1) (unit_arg true) (arg_shapes (Value))))))
    (alias_unit (symbol aliasUnit)
     (kind (Js ((arity 1) (unit_arg true) (arg_shapes (Value))))))
    (js_add (symbol add)
     (kind (Js ((arity 2) (unit_arg false) (arg_shapes (Value Value))))))
    (unit_first (symbol unitFirst)
     (kind (Js ((arity 2) (unit_arg false) (arg_shapes (Value Value))))))
    (map_arr (symbol mapArr)
     (kind
      (Js
       ((arity 2) (unit_arg false)
        (arg_shapes ((Fn (args (Value)) (unit_arg false) (ret Value)) Value))))))
    (poly_id (symbol id)
     (kind (Js ((arity 1) (unit_arg false) (arg_shapes (Value))))))
    (poly_opt (symbol opt)
     (kind (Js ((arity 1) (unit_arg false) (arg_shapes (Value))))))
    (poly_val (symbol noneVal)
     (kind (Js ((arity 0) (unit_arg false) (arg_shapes ())))))
    (js_after_export (symbol shared_sym)
     (kind (Js ((arity 1) (unit_arg false) (arg_shapes (Value))))))
    (js_before_export (symbol shared_sym2)
     (kind (Js ((arity 1) (unit_arg false) (arg_shapes (Value))))))
    |}]
;;

let%expect_test "invalid js attributes and symbols at typecheck time" =
  check {|let x = 1 [@@js]|};
  check {|let f (x : int) = x [@@js]|};
  check {|let mut x = 1 [@@js]|};
  check {|type t = int [@@js]|};
  check {|module M = struct let x = 1 end [@@js]|};
  check {|exception E [@@js]|};
  check {|external bad_empty : int = "" [@@js]|};
  check {|external bad_nul : int -> int = "a\000b" [@@js]|};
  [%expect
    {|
    (Invalid_js_attribute @ t.stag:1:13-15)
    (Invalid_js_attribute @ t.stag:1:23-25)
    (Invalid_js_attribute @ t.stag:1:17-19)
    (Invalid_js_attribute @ t.stag:1:16-18)
    (Invalid_js_attribute @ t.stag:1:35-37)
    (Invalid_js_attribute @ t.stag:1:15-17)
    ((Invalid_external_symbol "") @ t.stag:1:27-29)
    ((Invalid_external_symbol "a\000b") @ t.stag:1:32-40)
    |}]
;;

let%expect_test "js externals runtime behavior in treewalk" =
  (* Defining function JS externals and partially applying them succeeds. *)
  run
    {|
external log : string -> unit = "console.log" [@@js]
external js_add : int -> int -> int = "jsAdd" [@@js]
let partial = js_add 1
let ok = Int.add 20 22
|};
  [%expect
    {|
    val log : string -> unit
    val js_add : int -> int -> int
    val partial : int -> int
    val ok : int
    -- evaluated at compile time
    -- evaluated
    (log <fun>)
    (js_add <fun>)
    (partial <fun>)
    (ok 42)
    |}];
  (* Evaluating a 0-arg JS external gives a clean runtime error. *)
  run {|
external doc : string = "document" [@@js]
|};
  [%expect
    {|
    val doc : string
    -- evaluated at compile time
    -- evaluated
    ("JS external \"document\" cannot be evaluated outside the JS backend" @
     t.stag:2:15-34)
    |}];
  (* Calling a JS external directly gives a clean runtime error. *)
  run {|
external now : unit -> int = "Date.now" [@@js]
let t = now ()
|};
  [%expect
    {|
    val now : unit -> int
    val t : int
    -- evaluated at compile time
    -- evaluated
    (now <fun>)
    ("JS external \"Date.now\" cannot be called outside the JS backend" @
     t.stag:3:8-14)
    |}];
  (* Saturating a partially-applied JS external gives a clean runtime error. *)
  run
    {|
external js_add : int -> int -> int = "jsAdd" [@@js]
let f = js_add 1
let res = f 2
|};
  [%expect
    {|
    val js_add : int -> int -> int
    val f : int -> int
    val res : int
    -- evaluated at compile time
    -- evaluated
    (js_add <fun>)
    (f <fun>)
    ("JS external \"jsAdd\" cannot be called outside the JS backend" @
     t.stag:4:10-13)
    |}];
  (* Calling a JS external at compile time gives a clean compile-time error. *)
  check
    {|
external now : unit -> int = "Date.now" [@@js]
let x = .~(let _ = now () in .<1>.)
|};
  [%expect
    {|
    ((Splice_evaluation_failed
      (code
       (Let (ident _/14) (args ()) (generalized false)
        (body
         (App (Var (Bound (Toplevel now/4)) : "unit -> int") (Lit Unit : unit) :
          int))
        (in_ (Quote (Lit (Int 1) : int) : "<int @ const static>{}")) :
        "<int @ const static>{}"))
      (error
       ("JS external \"Date.now\" cannot be called outside the JS backend" @
        t.stag:3:19-25)))
     @ t.stag:3:8-35)
    |}]
;;
