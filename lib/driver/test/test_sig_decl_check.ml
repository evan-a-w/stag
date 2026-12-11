open! Import

let show source =
  match Mode_helpers.signature source with
  | Ok signature -> print_string signature
  | Error errors -> List.iter errors ~f:print_endline
;;

let%expect_test "a signature's invalid type shadows an outer one of its name" =
  show
    {|
type w = int
module type S = sig
  type w = { c : ptr[int] @@ writable }
  val x : w
end
module M : S = struct let x = 42 end
|};
  [%expect
    {| A modality can't be [writable]: access is deep, so what is read from a [read_only] block is [read_only] whatever its field's modality |}];
  (* Through an include too. *)
  show
    {|
type w = int
module type T = sig type w = { c : ptr[int] @@ local } end
module type S = sig
  include T
  val x : w
end
module M : S = struct let x = 42 end
|};
  [%expect
    {| A modality's locality can only be [global]: [regional] and [local] are relative to a region, and a part read from a block returned to the caller's region (with [exclave_]) would outlive the region it was allocated in |}]
;;

let%expect_test "a signature's modalities are checked as a module's" =
  let both decl =
    show (sprintf "module type S = sig %s end" decl);
    show decl
  in
  both "type w = { c : ptr[int] @@ const gc }";
  [%expect
    {|
    This mode is invalid: const and gc can't be combined: what is const is computed without running code, so is static
    This mode is invalid: const and gc can't be combined: what is const is computed without running code, so is static
    |}];
  both "type v['a] = { d : int @@ local 'm }";
  [%expect
    {|
    This mode is invalid: a modality is a mode parameter or modes, not a locality with a mode parameter
    This mode is invalid: a modality is a mode parameter or modes, not a locality with a mode parameter
    |}];
  both "type u['m : mode] = { e : int @@ 'n }";
  [%expect
    {|
    The mode variable 'n is not allowed in a declaration unless it is a parameter declared ['n : mode]: its arrows have fixed modes
    The mode variable 'n is not allowed in a declaration unless it is a parameter declared ['n : mode]: its arrows have fixed modes
    |}];
  both "type u['a] = { e : int @@ 'a }";
  [%expect
    {|
    The variable a is used as more than one of a type, a row and a mode
    The variable a is used as more than one of a type, a row and a mode
    |}];
  both "type u['m : mode, 'm : mode] = { e : int }";
  [%expect
    {|
    The parameter m occurs more than once in type S.u
    The parameter m occurs more than once in type u
    |}]
;;

let%expect_test "a signature's valid type with a mode parameter modality" =
  show
    {|
module type S = sig type u['m : mode] = { e : box[int] @@ 'm } end
module M : S = struct type u['m : mode] = { e : box[int] @@ 'm } end
|};
  [%expect
    {|
    module type S = sig
      type u['m0 : mode] = { e : box[int] @@ 'm0 }
    end
    module M : sig
      type u['m0 : mode] = { e : box[int] @@ 'm0 }
    end
    |}]
;;

let%expect_test "the hint of a val's modality leaves out an axis the type \
                 crosses"
  =
  (* [box[int]] has pointers but reaches no cell: it crosses access. *)
  show
    {|
module M : sig
  val b : box[int] @@ const
end = struct
  let view (s : box[int]) : box[int] @ read_only = s
  let b = view (Box.make 1)
end
|};
  [%expect
    {|
    This is portable, because it applies a function (at t.stag:6:10-27), then M.b is used (at t.stag:3:2-27), but must be at most const, because the signature gives b mode const (the value's mode needs `@@ portable`) (at t.stag:3:22-27)
    This is gc, because Box.make allocates it at run time, then the function returns it (at t.stag:6:15-27), then it is passed to a function (at t.stag:6:10-27), then s is passed to the function (at t.stag:5:51-52), then s is used (at t.stag:5:51-52), then the function returns it (at t.stag:5:51-52), then the function returns it (at t.stag:6:10-27), then M.b is used (at t.stag:3:2-27), but must be at most static, because the signature gives b mode static (the value's mode needs `@@ portable`) (at t.stag:3:22-27)
    |}]
;;
