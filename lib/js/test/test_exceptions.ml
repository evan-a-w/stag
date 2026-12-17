open! Import
open Test_helpers

let%expect_test "static & generative exceptions, match exception, arm not \
                 caught"
  =
  check_same
    {|
exception Boom of int * string

let make_gen_exn label =
  let module M = struct
    exception E of int
    let throw_it n = raise (E n)
    let catch_it f =
      match f () with
      | x -> String.append label (String.append ":ok:" (Int.to_string x))
      | exception E n -> String.append label (String.append ":caught:" (Int.to_string n))
  end in
  (M.throw_it, M.catch_it)

let _ =
  (* Static exception matching *)
  let r1 =
    match raise (Boom (42, "hi")) with
    | _ -> "ok"
    | exception Boom (n, s) -> String.append s (Int.to_string n)
  in
  print_endline r1;
  (* Builtin Division_by_zero *)
  let r2 =
    match Int.div 1 0 with
    | n -> Int.to_string n
    | exception Division_by_zero -> "div0"
  in
  print_endline r2;
  (* Exception raised in match arm is NOT caught by that match's exception_cases *)
  let r3 =
    match
      (match 1 with
       | 1 -> raise (Failure "from_arm")
       | _ -> "other"
       | exception Failure _ -> "WRONG")
    with
    | s -> s
    | exception Failure msg -> String.append "outer:" msg
  in
  print_endline r3;
  (* Generative local exceptions: two instances do not match each other *)
  match make_gen_exn "one" with
  | (throw1, catch1) ->
    (match make_gen_exn "two" with
     | (throw2, catch2) ->
       print_endline (catch1 (fun _ -> throw1 10));
       print_endline (catch2 (fun _ -> throw2 20));
       let cross =
         match catch1 (fun _ -> throw2 30) with
         | s -> String.append "WRONG:" s
         | exception _ -> "escaped_as_expected"
       in
       print_endline cross)
|};
  [%expect
    {|
    hi42
    div0
    outer:from_arm
    one:caught:10
    two:caught:20
    escaped_as_expected
    |}]
;;

let%expect_test "tail calls in match arms with exception_cases" =
  check_same
    {|
let safe_dec n =
  match Int.equal n 0 with
  | true -> raise (Failure "done")
  | false -> Int.sub n 1

let loop n acc =
  match safe_dec n with
  | next -> loop next (Int.add acc 1)
  | exception Failure _ -> acc

let _ = print_endline (Int.to_string (loop 20000 0))
|};
  [%expect {| 20000 |}]
;;

let%expect_test "uncaught exception exit code 2 and stderr format" =
  let res = run_js {|let _ = raise (Failure "kaboom\n\"x\"")|} in
  print_s [%sexp (res : Run_result.t)];
  [%expect
    {|
    ((exit_code 2) (stdout "")
     (stderr "Uncaught exception Failure \"kaboom\\n\\\"x\\\"\"\n"))
    |}]
;;

let%expect_test "lazy toplevel initializer raising an exception does not \
                 report a false cycle error"
  =
  (* Direct top-level failure *)
  let res1 =
    run_js
      {|
let bad : int = raise (Failure "boom")
let _ = print_endline (Int.to_string bad)
|}
  in
  print_s [%message "direct" (res1 : Run_result.t)];
  (* User code forcing a failing toplevel inside an exception handler *)
  let res2 =
    run_js
      {|
let first =
  match bad with
  | n -> n
  | exception Failure _ -> 999
let bad : int = raise (Failure "boom")
let _ = print_endline (Int.to_string first)
|}
  in
  print_s [%message "user_forced" (res2 : Run_result.t)];
  (* Direct JS re-entry after a failed lazy toplevel force never reports a
     self-dependency cycle error *)
  let js =
    compile_source {|
let bad : int = raise (Failure "boom")
let _ = ()
|}
    |> Or_error.ok_exn
  in
  (* Replace $runMain call with two consecutive catches of $force_bad(true) *)
  let prefix =
    match String.substr_index js ~pattern:"\n$runMain(() => {" with
    | Some idx -> String.prefix js idx
    | None -> failwith "expected $runMain"
  in
  let script =
    prefix
    ^ {|
const errs = [];
for (let i = 0; i < 2; i++) {
  try { $force_bad(true); }
  catch (e) { errs.push(e.$exnName + ":" + e.$args[0]); }
}
console.log(JSON.stringify(errs));
|}
  in
  let res3 = run_node script in
  print_s [%message "reaccess" (res3 : Run_result.t)];
  [%expect
    {|
    (direct
     (res1
      ((exit_code 2) (stdout "")
       (stderr "Uncaught exception Failure \"boom\"\n"))))
    (user_forced
     (res2
      ((exit_code 2) (stdout "")
       (stderr "Fatal error: Initialization of bad raised Failure \"boom\"\n"))))
    (reaccess
     (res3
      ((exit_code 0) (stdout "[\"Failure:boom\",\"Failure:boom\"]\n")
       (stderr ""))))
    |}]
;;
