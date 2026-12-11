open! Import

(* [print-interface] starts a signature with [default @@ m] where that saves
   writing modalities, and a [[%%generated]] block's lines follow the
   [default @@ m] before it. *)

let check files =
  let files =
    List.map files ~f:(fun (path, contents) -> { Source_file.path; contents })
  in
  Driver.check_files ~interpreter:Treewalk.interpreter files
  |> Result.map_error ~f:(fun errors ->
    List.map errors ~f:(fun error ->
      Diagnostic.to_string_hum
        ~contents:(fun path ->
          List.find_map files ~f:(fun (file : Source_file.t) ->
            Option.some_if (String.equal file.path path) file.contents))
        (Diagnostic.of_driver_error error)))
;;

let print_errors = List.iter ~f:print_string

(* Prints the interface of [source], then whether it seals it, and, with the
   interface, whether each of [uses] (a program using [A]) checks: a modality
   read back exactly lets just the uses the value's mode allows. *)
let round_trip ?(uses = []) source =
  match check [ "a.stag", source ] with
  | Error errors -> print_errors errors
  | Ok driver ->
    let interface =
      Option.value_exn
        (Stag_driver.Interface_file.print (Driver.checked driver) ~path:[ "A" ])
    in
    print_string interface;
    let files = [ "a.stag", source; "a.stagi", interface ] in
    (match check files with
     | Ok (_ : Driver.t) -> print_endline "sealed"
     | Error errors -> print_errors errors);
    List.iter uses ~f:(fun use ->
      match check (files @ [ "b.stag", use ]) with
      | Ok (_ : Driver.t) -> printf "%s: ok\n" use
      | Error errors ->
        printf "%s: error\n" use;
        print_errors errors)
;;

let%expect_test "a default saving modalities, with a val reset to the language \
                 default"
  =
  round_trip
    {|
let f x = Int.add x 1
let g x = x
let h (x : int) = x
let s = Int.to_string 3
|}
    ~uses:[ "let c @ const = A.f"; "let c @ const = A.s" ];
  [%expect
    {|
    default @@ const
    val f : int @ _ -> int @ _
    val g : 'a @ 'm0 -> 'a @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
    val h : int @ _ -> int @ _
    val s : string @@ nonportable
    sealed
    let c @ const = A.f: ok
    let c @ const = A.s: error
    File "b.stag", line 1, characters 16-19:
    1 | let c @ const = A.s
                        ^^^
    Error: This is nonportable, because the signature gives A.s mode nonportable (at a.stagi:5:18-29), then A.s is used (at b.stag:1:16-19), but must be at most const, because it is annotated const (at b.stag:1:8-13), then it is bound by an annotated let (at b.stag:1:8-13)
    |}]
;;

let%expect_test "no default where it saves nothing; nested signatures choose \
                 their own"
  =
  round_trip
    {|
let f x = Int.add x 1
let g x = x
let s = Int.to_string 3
let p = Ptr.make 0
module N = struct
  let a = 1
  let b = 2
  let c = Int.to_string 3
  module O = struct
    let d = Int.to_string 4
    let e = Int.to_string 5
  end
end
|}
    ~uses:[ "let c @ const = A.N.a"; "let c @ const = A.N.c" ];
  [%expect
    {|
    val f : int @ _ -> int @ _ @@ const
    val g : 'a @ 'm0 -> 'a @ 'm1 @@ const with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
    val s : string
    val p : ptr[int]
    module N : sig
      val a : int @@ const
      val b : int @@ const
      val c : string
      module O : sig
        val d : string
        val e : string
      end
    end
    sealed
    let c @ const = A.N.a: ok
    let c @ const = A.N.c: error
    File "b.stag", line 1, characters 16-21:
    1 | let c @ const = A.N.c
                        ^^^^^
    Error: This is nonportable, because the signature gives A.N.c mode nonportable (at a.stagi:8:10-16), then A.N.c is used (at b.stag:1:16-21), but must be at most const, because it is annotated const (at b.stag:1:8-13), then it is bound by an annotated let (at b.stag:1:8-13)
    |}]
;;

let%expect_test "a nested signature's default" =
  round_trip
    {|
let s = Int.to_string 3
module N = struct
  let a = 1
  let b = 2
  let c = Int.to_string 3
  let d = 4
end
|}
    ~uses:[ "let c @ const = A.N.b"; "let c @ const = A.N.c" ];
  [%expect
    {|
    val s : string
    module N : sig
      default @@ const
      val a : int
      val b : int
      val c : string @@ nonportable
      val d : int
    end
    sealed
    let c @ const = A.N.b: ok
    let c @ const = A.N.c: error
    File "b.stag", line 1, characters 16-21:
    1 | let c @ const = A.N.c
                        ^^^^^
    Error: This is nonportable, because the signature gives A.N.c mode nonportable (at a.stagi:6:20-31), then A.N.c is used (at b.stag:1:16-21), but must be at most const, because it is annotated const (at b.stag:1:8-13), then it is bound by an annotated let (at b.stag:1:8-13)
    |}]
;;

let%expect_test "[%%generated] follows the default before it" =
  let source =
    {|
let k = 1
let f x = Int.add x 1
let g x = x
let s = Int.to_string 3
module N = struct
  let a = 1
  let b = 2
  let c = 3
end
|}
  in
  let corrections interface =
    match check [ "a.stag", source ] with
    | Error errors ->
      print_errors errors;
      []
    | Ok driver ->
      let corrections, errors =
        Stag_driver.Interface_file.corrections
          ~files:
            [ { Source_file.path = "a.stagi"; contents = interface }, [ "A" ] ]
          (Driver.checked driver)
      in
      List.iter errors ~f:(fun d -> print_endline d.message);
      corrections
  in
  let interface = "default @@ const\nval k : int\n[%%generated]\n" in
  let corrected =
    match corrections interface with
    | [ correction ] -> correction.corrected
    | corrections ->
      printf "%d corrections\n" (List.length corrections);
      interface
  in
  print_string corrected;
  printf "stale after correcting: %d\n" (List.length (corrections corrected));
  (match check [ "a.stag", source; "a.stagi", corrected ] with
   | Ok (_ : Driver.t) -> print_endline "sealed"
   | Error errors -> print_errors errors);
  [%expect
    {|
    default @@ const
    val k : int
    [%%generated
      val f : int @ _ -> int @ _
      val g : 'a @ 'm0 -> 'a @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
      val s : string @@ nonportable
      module N : sig
        default @@ const
        val a : int
        val b : int
        val c : int
      end
    ]
    stale after correcting: 0
    sealed
    |}]
;;
