open! Import

let corpus =
  List.map
    [ "arrays"
    ; "basics"
    ; "code_run"
    ; "core_basics"
    ; "core_lru"
    ; "core_sexp_conv"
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
  ; time_limit = None
  }
;;

let unshared_units : Typecheck.Prelude_checking.t =
  Units { shared = false; id_block = None }
;;

let results ?(run = true) ?prelude_checking (path, contents) =
  let typed = ref "" in
  let output = Buffer.create 1024 in
  let add sexp = Buffer.add_string output (Sexp.to_string_hum sexp ^ "\n") in
  (match
     Driver.check_files
       ~limits
       ~output:(Buffer.add_string output)
       ?prelude_checking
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
     typed := Sexp.to_string_hum [%sexp (checked.program : Typed.Program.t)];
     if run
     then (
       add [%sexp (Driver.eval ~limits driver : unit Or_error.t)];
       add
         [%sexp
           (Expect_test_runner.run ~limits driver
            : Expect_test_runner.Test_result.t list)]));
  !typed, Buffer.contents output
;;
