open! Import
module Prelude_units = Stag_typecheck.Prelude_units

(* Checking with the prelude's units shared between checks gives what checking
   each with its own gives, in any order. *)

let corpus =
  List.map
    [ "arrays"
    ; "basics"
    ; "code_run"
    ; "core_basics"
    ; "core_list"
    ; "core_map"
    ; "core_sexp"
    ; "core_shadowing"
    ; "evaluation"
    ]
    ~f:(fun name ->
      let path = name ^ ".stag" in
      path, In_channel.read_all ("../../../tests/" ^ path))
;;

let inline =
  [ ( "mode_error.stag"
    , {|
let f u = let p = stack_ (Ptr.make (1, 2)) in p
let g x = Core.List.length [ f x ]
|}
    )
  ; ( "type_error.stag"
    , {|
let x = Core.List.map (fun x -> Int.add x 1) [ "a" ]
let y = Core.Sexp.to_string (Core.Sexp.Atom 1)
|}
    )
  ; ( "sexp_use.stag"
    , {stag|
let s = Core.Sexp.List [ Core.Sexp.Atom "a"; Core.Sexp.List [] ]
let printed = Core.Sexp.to_string s

let%expect_test "sexp" =
  print_endline (Core.Sexp.to_string_hum s);
  [%expect {| (a ()) |}]
|stag}
    )
  ; ( "code.stag"
    , {stag|
let n = .~(let k = Core.List.length [ 1; 2; 3 ] in .< Int.add k 1 >.)
let m = Stag.Code.run .< Core.List.length [ n; n ] >.
let%expect_test "code" =
  print_int (Int.add n m);
  [%expect {| 6 |}]
|stag}
    )
  ; "unbound.stag", {|
let x = Core.Nope.f 1
let y = prelude_nope
|}
  ]
;;

let limits =
  { Limits.fuel = Some 100_000_000
  ; max_depth = Some 100_000
  ; time_limit = Some (Time_ns.Span.of_int_sec 120)
  }
;;

(* Everything a check of [contents] shows: its signature with modes, its typed
   program, its errors, and what running it and its tests prints. *)
let everything ?(typed = true) (path, contents) =
  let output = Buffer.create 1024 in
  let add sexp = Buffer.add_string output (Sexp.to_string_hum sexp ^ "\n") in
  (match
     Driver.check_files
       ~limits
       ~output:(Buffer.add_string output)
       [ { Source_file.path; contents } ]
   with
   | Error errors ->
     add [%sexp (errors : Driver.Error.t list)];
     List.iter errors ~f:(fun error ->
       match error with
       | Typecheck error ->
         Buffer.add_string output (Typecheck_error.message error ^ "\n")
       | _ -> ())
   | Ok driver ->
     let checked = Driver.checked driver in
     Buffer.add_string output (Mode_helpers.signature_string checked);
     if typed then add [%sexp (checked.program : Typed.Program.t)];
     add [%sexp (Driver.eval ~limits driver : unit Or_error.t)];
     add
       [%sexp
         (Expect_test_runner.run ~limits driver
          : Expect_test_runner.Test_result.t list)]);
  Buffer.contents output
;;

let%expect_test "shared prelude units give what unshared ones do" =
  let programs = corpus @ inline in
  Prelude_units.set_sharing false;
  let unshared = List.map programs ~f:everything in
  Prelude_units.set_sharing true;
  Prelude_units.clear_shared ();
  let forward = List.map programs ~f:everything in
  let backward = List.rev (List.map (List.rev programs) ~f:everything) in
  Prelude_units.clear_shared ();
  let interleaved =
    List.mapi programs ~f:(fun i program ->
      if i % 2 = 0 then Some (everything program) else None)
  in
  let interleaved =
    List.map2_exn interleaved programs ~f:(fun first program ->
      ignore (first : string option);
      everything program)
  in
  List.iteri programs ~f:(fun i (path, _) ->
    let expected = List.nth_exn unshared i in
    let same results = String.equal expected (List.nth_exn results i) in
    print_s
      [%message
        path
          ~forward:(same forward : bool)
          ~backward:(same backward : bool)
          ~interleaved:(same interleaved : bool)]);
  let untyped = List.map programs ~f:(everything ~typed:false) in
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
  Typecheck.Private.set_single_env true;
  let single = List.map programs ~f:(everything ~typed:false) in
  Typecheck.Private.set_single_env false;
  List.iteri programs ~f:(fun i (path, _) ->
    let untyped = List.nth_exn untyped i
    and single = List.nth_exn single i in
    if not (String.equal (without_mode_vars untyped) (without_mode_vars single))
    then print_s [%message "differs from one environment" path untyped single]);
  List.iter inline ~f:(fun program ->
    print_endline (everything ~typed:false program));
  [%expect
    {|
    (arrays.stag (forward true) (backward true) (interleaved true))
    (basics.stag (forward true) (backward true) (interleaved true))
    (code_run.stag (forward true) (backward true) (interleaved true))
    (core_basics.stag (forward true) (backward true) (interleaved true))
    (core_list.stag (forward true) (backward true) (interleaved true))
    (core_map.stag (forward true) (backward true) (interleaved true))
    (core_sexp.stag (forward true) (backward true) (interleaved true))
    (core_shadowing.stag (forward true) (backward true) (interleaved true))
    (evaluation.stag (forward true) (backward true) (interleaved true))
    (mode_error.stag (forward true) (backward true) (interleaved true))
    (type_error.stag (forward true) (backward true) (interleaved true))
    (sexp_use.stag (forward true) (backward true) (interleaved true))
    (code.stag (forward true) (backward true) (interleaved true))
    (unbound.stag (forward true) (backward true) (interleaved true))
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
        ("Mode mismatch" (var m38) (axis locality) (lower Local) (upper Regional)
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

let%expect_test "each unit is checked once across checks" =
  Prelude_units.set_sharing true;
  Prelude_units.clear_shared ();
  let program =
    ( "sexp_use.stag"
    , List.Assoc.find_exn inline "sexp_use.stag" ~equal:String.equal )
  in
  let checks n =
    let (_ : string list), counts =
      Stag_common.Work.Private.measure (fun () ->
        List.init n ~f:(fun _ -> everything program))
    in
    Map.find counts "typecheck.prelude_units" |> Option.value ~default:0
  in
  let first = checks 1 in
  let next = checks 5 in
  Prelude_units.set_sharing false;
  let unshared = checks 5 in
  Prelude_units.set_sharing true;
  print_s
    [%message
      (first : int) ~next_five:(next : int) ~five_unshared:(unshared : int)];
  [%expect {| ((first 18) (next_five 0) (five_unshared 90)) |}]
;;
