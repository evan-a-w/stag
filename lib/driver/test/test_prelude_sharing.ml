open! Import
open Prelude_sharing
module Prelude_units = Stag_typecheck.Prelude_units

(* Checking with the prelude's units shared between checks gives what checking
   each with its own gives, in any order. *)

let%expect_test "shared prelude units give what unshared ones do" =
  let programs = corpus @ inline in
  let unshared =
    List.map programs ~f:(results ~prelude_checking:unshared_units)
  in
  Prelude_units.clear_shared ();
  let forward = List.map programs ~f:results in
  (* What runs depends only on what was checked, so is compared once. *)
  let checked_only = List.map ~f:(results ~run:false) in
  let unshared_checks = checked_only programs in
  let backward = List.rev (checked_only (List.rev programs)) in
  Prelude_units.clear_shared ();
  let odd_first =
    let evens, odds =
      List.partition_tf (List.mapi programs ~f:Tuple2.create) ~f:(fun (i, _) ->
        i % 2 = 0)
    in
    List.map (odds @ evens) ~f:(fun (i, program) ->
      i, results ~run:false program)
    |> List.sort ~compare:(Comparable.lift Int.compare ~f:fst)
    |> List.map ~f:snd
  in
  List.iteri programs ~f:(fun i (path, _) ->
    let expected = List.nth_exn unshared i in
    let same results =
      [%equal: string * string] expected (List.nth_exn results i)
    in
    let same_checks results =
      [%equal: string * string]
        (List.nth_exn unshared_checks i)
        (List.nth_exn results i)
    in
    print_s
      [%message
        path
          ~forward:(same forward : bool)
          ~backward:(same_checks backward : bool)
          ~odd_first:(same_checks odd_first : bool)]);
  (* Units number the mode variables of their toplevels' snapshots apart, which
     changes how errors are wrapped too. *)
  let without_mode_vars s =
    String.split s ~on:'('
    |> List.map ~f:(fun part ->
      match String.chop_prefix part ~prefix:"var m" with
      | Some rest -> "var m" ^ String.lstrip rest ~drop:Char.is_digit
      | None -> part)
    |> String.concat ~sep:"("
    |> String.split_on_chars ~on:[ ' '; '\n' ]
    |> List.filter ~f:(Fn.non String.is_empty)
    |> String.concat ~sep:" "
  in
  let single =
    List.map
      programs
      ~f:(Fn.compose snd (results ~prelude_checking:With_program))
  in
  List.iteri programs ~f:(fun i (path, _) ->
    let untyped = snd (List.nth_exn forward i)
    and single = List.nth_exn single i in
    if not (String.equal (without_mode_vars untyped) (without_mode_vars single))
    then print_s [%message "differs from one environment" path untyped single]);
  List.iteri programs ~f:(fun i program ->
    if List.mem inline program ~equal:[%equal: string * string]
    then print_endline (snd (List.nth_exn forward i)));
  [%expect
    {|
    (arrays.stag (forward true) (backward true) (odd_first true))
    (basics.stag (forward true) (backward true) (odd_first true))
    (code_run.stag (forward true) (backward true) (odd_first true))
    (core_basics.stag (forward true) (backward true) (odd_first true))
    (core_lru.stag (forward true) (backward true) (odd_first true))
    (core_sexp_conv.stag (forward true) (backward true) (odd_first true))
    (mode_error.stag (forward true) (backward true) (odd_first true))
    (type_error.stag (forward true) (backward true) (odd_first true))
    (sexp_use.stag (forward true) (backward true) (odd_first true))
    (code.stag (forward true) (backward true) (odd_first true))
    (unbound.stag (forward true) (backward true) (odd_first true))
    ((Typecheck
      ((Mode_error
        ("Mode mismatch" (var m6) (axis locality) (lower Local) (upper Regional)
         (lower_because
          (("it is allocated by [stack_]" mode_error.stag:2:18-42)
           ("it is part of the value" mode_error.stag:2:18-42)
           ("p is used" mode_error.stag:2:46-47)))
         (upper_because
          (("the function returns it, ending its region (return it with [exclave_] instead)"
            mode_error.stag:2:10-47)))))
       @ mode_error.stag:2:10-47))
     (Typecheck
      ((Mode_error
        ("Mode mismatch" (var m490) (axis locality) (lower Local)
         (upper Regional)
         (lower_because
          (("it is allocated by [stack_]" mode_error.stag:2:18-42)
           ("it is part of the value" mode_error.stag:2:18-42)
           ("p is used" mode_error.stag:2:46-47)
           ("the function returns it" mode_error.stag:2:10-47)
           "a function is used at a type with other modes"
           ("the function returns it" mode_error.stag:3:29-32)
           ("it is held" mode_error.stag:3:29-32)
           ("it is passed to a function" mode_error.stag:3:27-34)
           "a function is used at a type with other modes" "Box.make holds it"
           "a function is used at a type with other modes"
           ("the function returns it" mode_error.stag:3:27-34)
           ("it is held" mode_error.stag:3:27-34)))
         (upper_because
          (("it is passed in a tail call, after the current region has ended (mark the call [@nontail])"
            mode_error.stag:3:27-34)))))
       @ mode_error.stag:3:10-34)))
    This is local, because it is allocated by [stack_] (at mode_error.stag:2:18-42), then it is part of the value (at mode_error.stag:2:18-42), then p is used (at mode_error.stag:2:46-47), but must be at most regional, because the function returns it, ending its region (return it with [exclave_] instead) (at mode_error.stag:2:10-47)
    This is local, because it is allocated by [stack_] (at mode_error.stag:2:18-42), then it is part of the value (at mode_error.stag:2:18-42), then p is used (at mode_error.stag:2:46-47), then the function returns it (at mode_error.stag:2:10-47), then the function returns it (at mode_error.stag:3:29-32), then it is held (at mode_error.stag:3:29-32), then it is passed to a function (at mode_error.stag:3:27-34), then Box.make holds it, then the function returns it (at mode_error.stag:3:27-34), then it is held (at mode_error.stag:3:27-34), but must be at most regional, because it is passed in a tail call, after the current region has ended (mark the call [@nontail]) (at mode_error.stag:3:27-34)

    ((Typecheck
      ((Unification_error
        (Type_mismatch (TCon int ()) (TCon string ())
         (Base_types_not_equal int string)))
       @ type_error.stag:2:45-52))
     (Typecheck
      ((Unification_error
        (Type_mismatch (TCon string ()) (TCon int ())
         (Base_types_not_equal string int)))
       @ type_error.stag:3:44-45)))
    This expression has type string but an expression was expected of type int
    This expression has type int but an expression was expected of type string

    module Sexp_use : sig
      val s : Core.Sexp.t
      val printed : string
    end
    (Ok ())
    (((name (sexp @ sexp_use.stag:5:16-22)) (mismatches ()) (error ())))

    module Code : sig
      val n : int
      val m : int
    end
    (Ok ())
    (((name (code @ code.stag:4:16-22)) (mismatches ()) (error ())))

    ((Typecheck ((Unbound_module Core.Nope) @ unbound.stag:2:8-17))
     (Typecheck ((Not_in_scope prelude_nope) @ unbound.stag:3:8-20)))
    Unbound module Core.Nope
    Unbound value prelude_nope
    |}]
;;
