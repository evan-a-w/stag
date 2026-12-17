open! Import
open Test_helpers

let%expect_test "[@@js] externals: 0-arg, unit->r, multi-arg, partial app, \
                 polymorphic, ADTs/arrays/strings via extern_imports"
  =
  let ext_mod =
    {|export const greeting = "hello-from-js";
export function getAnswer() {
  return 42n;
}
export function addMul(a, b, c) {
  return (a + b) * c;
}
export function polyId(x) {
  return x;
}
export function makeOpt(flag, x) {
  return flag ? { $tag: "Some", _0: x } : { $tag: "None" };
}
export function sumArr(a) {
  let s = 0n;
  for (let i = 0; i < a.$len; i++) s += a.$buf[i];
  return s;
}
|}
  in
  let source =
    {|
external greeting : string = "greeting" [@@js]
external get_answer : unit -> int = "getAnswer" [@@js]
external add_mul : int -> int -> int -> int = "addMul" [@@js]
external poly_id : 'a -> 'a = "polyId" [@@js]
external make_opt : bool -> 'a -> option['a] = "makeOpt" [@@js]
external sum_arr : array[int] -> int = "sumArr" [@@js]

let _ =
  print_endline greeting;
  print_endline (Int.to_string (get_answer ()));
  let unit_fn = get_answer in
  print_endline (Int.to_string (unit_fn ()));
  print_endline (Int.to_string (add_mul 2 3 4));
  let f1 = add_mul 10 in
  let f2 = f1 5 in
  print_endline (Int.to_string (f2 3));
  print_endline (poly_id "poly-ok");
  print_endline (Int.to_string (poly_id 999));
  (match make_opt true "yes" with
   | Some s -> print_endline s
   | None -> print_endline "none");
  (match make_opt false "no" with
   | Some s -> print_endline s
   | None -> print_endline "none");
  print_endline (Int.to_string (sum_arr [| 10; 20; 30; 40 |]))
|}
  in
  let res =
    run_js
      ~extern_imports:[ "./my_ext.mjs" ]
      ~extra_files:[ "my_ext.mjs", ext_mod ]
      source
  in
  print_s [%sexp (res : Run_result.t)];
  [%expect
    {|
    ((exit_code 0)
     (stdout
       "hello-from-js\
      \n42\
      \n42\
      \n20\
      \n45\
      \npoly-ok\
      \n999\
      \nyes\
      \nnone\
      \n100\
      \n")
     (stderr ""))
    |}]
;;

let%expect_test "C external produces clean compile error on JS backend" =
  let res =
    compile_source
      {|
external c_abs : int -> int = "labs"
let _ = print_endline (Int.to_string (c_abs (-5)))
|}
  in
  print_s [%sexp (res : string Or_error.t)];
  [%expect
    {| (Error "C external \"labs\" is not supported by the JS backend") |}]
;;

let%expect_test "compile_to_file and non-Treewalk interpreter error" =
  let driver = check_source {|let _ = print_endline "file-ok"|} in
  let tmp = Filename_unix.temp_file "stag_js_out_" ".mjs" in
  Exn.protect
    ~finally:(fun () ->
      try Core_unix.unlink tmp with
      | _ -> ())
    ~f:(fun () ->
      Or_error.ok_exn (Compile.compile_to_file driver ~output:tmp);
      let js = In_channel.read_all tmp in
      let res = run_node js in
      print_s [%sexp (res : Run_result.t)]);
  (* Driver checked with default Runtime_eval returns clean Or_error *)
  let prog =
    Parser.program ~file:"t.stag" {|let x = 1|} |> Result.ok |> Option.value_exn
  in
  let rt_driver = Driver.check prog |> Result.ok |> Option.value_exn in
  print_s [%sexp (Compile.emit_program rt_driver : string Or_error.t)];
  [%expect
    {|
    ((exit_code 0) (stdout "file-ok\n") (stderr ""))
    (Error
     "Stag_js.Compile: driver must be checked with Stag_treewalk interpreter")
    |}]
;;

let%expect_test "[@@js] callbacks (partial app, tail-calling, multi-arg, \
                 unit->r), over-applied tail call, unit-arg side effects"
  =
  let ext_mod =
    {|export function callOnce(f, x) {
  const r = f(x);
  if (typeof r !== "bigint") throw new Error("expected bigint, got " + typeof r);
  return r;
}
export function callTwo(f, a, b) {
  const r = f(a, b);
  if (typeof r !== "bigint") throw new Error("expected bigint, got " + typeof r);
  return r;
}
export function callThunk(f) {
  const r = f();
  if (typeof r !== "bigint") throw new Error("expected bigint, got " + typeof r);
  return r;
}
export function polyId(x) {
  return x;
}
export function getPoly() {
  return (x) => x + 1n;
}
export let liveCount = 10n;
export function bumpLive(delta) {
  liveCount += delta;
}
|}
  in
  let source =
    {|
external call_once : (int -> int) -> int -> int = "callOnce" [@@js]
external call_two : (int -> int -> int) -> int -> int -> int = "callTwo" [@@js]
external call_thunk : (unit -> int) -> int = "callThunk" [@@js]
external poly_id : 'a -> 'a = "polyId" [@@js]
external get_poly : unit -> 'a = "getPoly" [@@js]
external live_count : int = "liveCount" [@@js]
external bump_live : int -> unit = "bumpLive" [@@js]

let add a b = Int.add a b

let countdown n acc =
  match Int.equal n 0 with
  | true -> acc
  | false -> poly_id countdown (Int.sub n 1) (Int.add acc 1)

let bounce_even n =
  match Int.equal n 0 with
  | true -> 42
  | false -> bounce_odd (Int.sub n 1)

let bounce_odd n =
  match Int.equal n 0 with
  | true -> 99
  | false -> bounce_even (Int.sub n 1)

let side_unit _ =
  print_endline "unit_side_effect";
  ()

let _ =
  (* Partial-applied Stag function passed as callback *)
  print_endline (Int.to_string (call_once (add 10) 32));
  (* Tail-calling Stag function passed as callback (returns $Bounce internally) *)
  print_endline (Int.to_string (call_once bounce_even 200));
  (* Multi-arg Stag function passed as callback *)
  print_endline (Int.to_string (call_two add 19 23));
  (* Curried call to [@@js] external with callback *)
  let partial_cb = call_once (add 5) in
  print_endline (Int.to_string (partial_cb 7));
  (* unit -> int callback *)
  print_endline (Int.to_string (call_thunk (fun _ -> bounce_even 100)));
  (* Over-applied [@@js] external in tail position (deep recursion proves TCO) *)
  print_endline (Int.to_string (countdown 30000 0));
  (* Over-applied unit -> 'a [@@js] external preserves unit-arg side effect *)
  print_endline (Int.to_string (get_poly (side_unit ()) 41));
  (* Live ESM binding read via $getExt *)
  print_endline (Int.to_string live_count);
  bump_live 5;
  print_endline (Int.to_string live_count)
|}
  in
  let res =
    run_js
      ~extern_imports:[ "./cb_ext.mjs" ]
      ~extra_files:[ "cb_ext.mjs", ext_mod ]
      source
  in
  print_s [%sexp (res : Run_result.t)];
  [%expect
    {|
    ((exit_code 0)
     (stdout
       "42\
      \n42\
      \n42\
      \n12\
      \n42\
      \n30000\
      \nunit_side_effect\
      \n42\
      \n10\
      \n15\
      \n")
     (stderr ""))
    |}]
;;

let%expect_test "[@@js] duplicate export collision across --js-extern modules \
                 fails cleanly"
  =
  let res =
    run_js
      ~extern_imports:[ "./a.mjs"; "./b.mjs" ]
      ~extra_files:
        [ "a.mjs", "export function dup() { return 1n; }\n"
        ; "b.mjs", "export function dup() { return 2n; }\n"
        ]
      {|
external dup : unit -> int = "dup" [@@js]
let _ = print_endline (Int.to_string (dup ()))
|}
  in
  print_s [%sexp (res : Run_result.t)];
  [%expect
    {|
    ((exit_code 2) (stdout "")
     (stderr "Fatal error: duplicate JS external export: dup\n"))
    |}]
;;

let%expect_test "[@@js] multiple ESM modules with default exports and distinct \
                 named exports succeed; looking up colliding export fails \
                 lazily"
  =
  let files =
    [ ( "a.mjs"
      , "export default 1n;\n\
         export function fromA() { return 10n; }\n\
         export function sharedUnused() { return 1n; }\n" )
    ; ( "b.mjs"
      , "export default 2n;\n\
         export function fromB() { return 32n; }\n\
         export function sharedUnused() { return 2n; }\n" )
    ]
  in
  let ok_res =
    run_js
      ~extern_imports:[ "./a.mjs"; "./b.mjs" ]
      ~extra_files:files
      {|
external from_a : unit -> int = "fromA" [@@js]
external from_b : unit -> int = "fromB" [@@js]
let _ = print_endline (Int.to_string (Int.add (from_a ()) (from_b ())))
|}
  in
  print_s [%sexp (ok_res : Run_result.t)];
  let default_dup_res =
    run_js
      ~extern_imports:[ "./a.mjs"; "./b.mjs" ]
      ~extra_files:files
      {|
external d : int = "default" [@@js]
let _ = print_endline (Int.to_string d)
|}
  in
  print_s [%sexp (default_dup_res : Run_result.t)];
  [%expect
    {|
    ((exit_code 0) (stdout "42\n") (stderr ""))
    ((exit_code 2) (stdout "")
     (stderr "Fatal error: duplicate JS external export: default\n"))
    |}]
;;
