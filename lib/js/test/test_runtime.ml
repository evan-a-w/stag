open! Import
open Js_ast

module Run_result = struct
  type t =
    { exit_code : int
    ; stdout : string
    ; stderr : string
    }
  [@@deriving sexp_of]
end

let with_temp_dir ~f =
  let dir = Filename_unix.temp_dir "stag_js_test_" "" in
  Exn.protect
    ~f:(fun () -> f dir)
    ~finally:(fun () ->
      let rec rm_rf path =
        match Sys_unix.is_directory ~follow_symlinks:false path with
        | `Yes ->
          Array.iter (Sys_unix.readdir path) ~f:(fun entry ->
            rm_rf (Filename.concat path entry));
          Core_unix.rmdir path
        | `No | `Unknown ->
          (try Core_unix.unlink path with
           | _ -> ())
      in
      try rm_rf dir with
      | _ -> ())
;;

let find_node () =
  let path_env = Sys.getenv "PATH" |> Option.value ~default:"" in
  let dirs = String.split path_env ~on:':' in
  List.find_map dirs ~f:(fun dir ->
    let candidate = Filename.concat dir "node" in
    match Sys_unix.file_exists candidate with
    | `Yes -> Some candidate
    | `No | `Unknown -> None)
  |> Option.value_exn ~message:"node executable not found on PATH"
;;

let run_node ?(stdin = "") ?(args = []) ?(extra_files = []) script_contents =
  let node = find_node () in
  with_temp_dir ~f:(fun dir ->
    List.iter extra_files ~f:(fun (name, content) ->
      Out_channel.write_all (Filename.concat dir name) ~data:content);
    let script_path = Filename.concat dir "test.mjs" in
    let stdin_path = Filename.concat dir "stdin.bin" in
    let stdout_path = Filename.concat dir "stdout.bin" in
    let stderr_path = Filename.concat dir "stderr.bin" in
    Out_channel.write_all script_path ~data:script_contents;
    Out_channel.write_all stdin_path ~data:stdin;
    let stdin_fd = Core_unix.openfile stdin_path ~mode:[ O_RDONLY ] in
    let stdout_fd =
      Core_unix.openfile
        stdout_path
        ~mode:[ O_WRONLY; O_CREAT; O_TRUNC ]
        ~perm:0o600
    in
    let stderr_fd =
      Core_unix.openfile
        stderr_path
        ~mode:[ O_WRONLY; O_CREAT; O_TRUNC ]
        ~perm:0o600
    in
    let pid =
      Exn.protect
        ~finally:(fun () ->
          Core_unix.close stdin_fd;
          Core_unix.close stdout_fd;
          Core_unix.close stderr_fd)
        ~f:(fun () ->
          match Core_unix.fork () with
          | `In_the_child ->
            (try
               Core_unix.dup2 ~src:stdin_fd ~dst:Core_unix.stdin ();
               Core_unix.dup2 ~src:stdout_fd ~dst:Core_unix.stdout ();
               Core_unix.dup2 ~src:stderr_fd ~dst:Core_unix.stderr ();
               Core_unix.close stdin_fd;
               Core_unix.close stdout_fd;
               Core_unix.close stderr_fd;
               never_returns
                 (Core_unix.exec
                    ~prog:node
                    ~argv:(node :: script_path :: args)
                    ())
             with
             | exn ->
               eprintf "Failed to execute %s: %s\n%!" node (Exn.to_string exn);
               Core_unix.exit_immediately 127)
          | `In_the_parent pid -> pid)
    in
    let exit_code =
      match Core_unix.waitpid pid with
      | Ok () -> 0
      | Error (`Exit_non_zero code) -> code
      | Error (`Signal sig_) ->
        raise_s [%message "node killed by signal" (sig_ : Signal.t)]
    in
    { Run_result.exit_code
    ; stdout = In_channel.read_all stdout_path
    ; stderr = In_channel.read_all stderr_path
    })
;;

let run_with_runtime ?stdin ?args ?(extern_imports = []) ?extra_files body_stmts
  =
  let program = Runtime.prelude_stmts ~extern_imports @ body_stmts in
  let js = Js_print.program_to_string program in
  run_node ?stdin ?args ?extra_files js
;;

let%expect_test "js_print precedence, arrows, statements, and safe properties" =
  let id s = Expr.Ident (Ident.of_string s) in
  let exprs =
    [ "mul_over_add", Expr.Binop (Mul, Expr.Binop (Add, id "a", id "b"), id "c")
    ; "add_over_mul", Expr.Binop (Add, id "a", Expr.Binop (Mul, id "b", id "c"))
    ; ( "sub_right_assoc"
      , Expr.Binop (Sub, id "a", Expr.Binop (Sub, id "b", id "c")) )
    ; "sub_neg_bigint", Expr.Binop (Sub, id "a", Expr.Bigint (-1L))
    ; "neg_neg_int", Expr.Unop (Neg, Expr.Int (-1))
    ; "neg_neg_bigint", Expr.Unop (Neg, Expr.Bigint Int64.min_value)
    ; "neg_neg_ident", Expr.Unop (Neg, Expr.Unop (Neg, id "x"))
    ; "int_field", Expr.Field (Expr.Int 5, "toString")
    ; "neg_bigint_field", Expr.Field (Expr.Bigint (-1L), "toString")
    ; ( "arrow_obj"
      , Expr.Arrow
          { params = []
          ; body = Arrow_body.Expr (Expr.Object [ "a", Expr.Int 1 ])
          } )
    ; ( "arrow_obj_field"
      , Expr.Arrow
          { params = [ "x" ]
          ; body =
              Arrow_body.Expr (Expr.Field (Expr.Object [ "a", id "x" ], "a"))
          } )
    ; ( "arrow_seq"
      , Expr.Arrow
          { params = [ "x"; "y" ]
          ; body = Arrow_body.Expr (Expr.Seq [ id "x"; id "y" ])
          } )
    ; ( "ternary_nested"
      , Expr.Ternary
          ( Expr.Ternary (id "a", id "b", id "c")
          , Expr.Int 1
          , Expr.Ternary (id "d", Expr.Int 2, Expr.Int 3) ) )
    ; ( "new_call_member"
      , Expr.New (Expr.Field (Expr.Call (id "f", []), "C"), [ Expr.Int 1 ]) )
    ; ( "safe_object_keys"
      , Expr.Object
          [ "x", Expr.Int 1; "__proto__", Expr.Int 2; "foo-bar", Expr.Int 3 ] )
    ; ( "object_spread"
      , Expr.Object_spread (id "base", [ "__proto__", Expr.Int 9; "k", id "v" ])
      )
    ; ( "field_proto_and_dash"
      , Expr.Field (Expr.Field (id "obj", "__proto__"), "a-b") )
    ]
  in
  List.iter exprs ~f:(fun (label, expr) ->
    printf "%-22s => %s\n" label (Js_print.expr_to_string expr));
  print_endline "--- statements ---";
  let stmts =
    [ Stmt.Expr (Expr.Object [ "a", Expr.Int 1 ])
    ; Stmt.Expr
        (Expr.Call (Expr.Fn { name = None; params = []; body = [] }, []))
    ; Stmt.If
        { cond = id "a"
        ; then_ = [ Stmt.Return (Some (Expr.Int 1)) ]
        ; else_ =
            [ Stmt.If
                { cond = id "b"
                ; then_ = [ Stmt.Return (Some (Expr.Int 2)) ]
                ; else_ = [ Stmt.Return (Some (Expr.Int 3)) ]
                }
            ]
        }
    ; Stmt.Comment "line 1\nline 2"
    ; Stmt.Function
        { name = "demo"
        ; params = [ "n" ]
        ; body =
            [ Stmt.Let ("acc", Some (Expr.Int 0))
            ; Stmt.Let ("tmp", None)
            ; Stmt.While
                { cond = Expr.Binop (Gt, id "n", Expr.Int 0)
                ; body =
                    [ Stmt.Switch
                        { expr = id "n"
                        ; cases =
                            [ ( Expr.Int 1
                              , [ Stmt.Assign (id "tmp", Expr.Int 10)
                                ; Stmt.Break
                                ] )
                            ]
                        ; default = Some [ Stmt.Assign (id "tmp", id "n") ]
                        }
                    ; Stmt.Assign
                        (id "acc", Expr.Binop (Add, id "acc", id "tmp"))
                    ; Stmt.Assign (id "n", Expr.Binop (Sub, id "n", Expr.Int 1))
                    ]
                }
            ; Stmt.Try
                { body = [ Stmt.Return (Some (id "acc")) ]
                ; catch = Some ("e", [ Stmt.Throw (id "e") ])
                ; finally = Some [ Stmt.Expr (Expr.Call (id "done", [])) ]
                }
            ]
        }
    ; Stmt.Import_namespace { alias = "$m"; from = "./mod.mjs" }
    ; Stmt.Export_const ("result", Expr.Call (id "demo", [ Expr.Int 3 ]))
    ]
  in
  print_string (Js_print.program_to_string stmts);
  [%expect
    {|
    mul_over_add           => (a + b) * c
    add_over_mul           => a + b * c
    sub_right_assoc        => a - (b - c)
    sub_neg_bigint         => a - (-1n)
    neg_neg_int            => -(-1)
    neg_neg_bigint         => -(-9223372036854775808n)
    neg_neg_ident          => -(-x)
    int_field              => (5).toString
    neg_bigint_field       => (-1n).toString
    arrow_obj              => () => ({ a: 1 })
    arrow_obj_field        => x => ({ a: x }.a)
    arrow_seq              => (x, y) => (x, y)
    ternary_nested         => (a ? b : c) ? 1 : d ? 2 : 3
    new_call_member        => new (f().C)(1)
    safe_object_keys       => { x: 1, ["__proto__"]: 2, "foo-bar": 3 }
    object_spread          => { ...base, ["__proto__"]: 9, k: v }
    field_proto_and_dash   => obj["__proto__"]["a-b"]
    --- statements ---
    ({ a: 1 });
    (function() {})();
    if (a) {
      return 1;
    } else if (b) {
      return 2;
    } else {
      return 3;
    }
    // line 1
    // line 2
    function demo(n) {
      let acc = 0;
      let tmp;
      while (n > 0) {
        switch (n) {
          case 1:
            tmp = 10;
            break;
          default:
            tmp = n;
        }
        acc = acc + tmp;
        n = n - 1;
      }
      try {
        return acc;
      } catch (e) {
        throw e;
      } finally {
        done();
      }
    }
    import * as $m from "./mod.mjs";
    export const result = demo(3);
    |}]
;;

let%expect_test "js_print Latin-1 all 256 bytes and __proto__ safety in node" =
  let all_bytes = String.init 256 ~f:Char.of_int_exn in
  let script =
    Js_print.program_to_string
      [ Stmt.Const ("s", Expr.String all_bytes)
      ; Stmt.Const
          ( "o"
          , Expr.Object
              [ "x", Expr.Int 1; "__proto__", Expr.Int 42; "a-b", Expr.Int 3 ]
          )
      ; Stmt.Raw
          {|let mismatches = 0;
for (let i = 0; i < 256; i++) {
  if (s.charCodeAt(i) !== i) mismatches++;
}
console.log(JSON.stringify({
  len: s.length,
  mismatches,
  protoUnchanged: Object.getPrototypeOf(o) === Object.prototype,
  ownProto: Object.prototype.hasOwnProperty.call(o, "__proto__"),
  protoVal: o["__proto__"],
  x: o.x,
  dash: o["a-b"],
}));|}
      ]
  in
  let res = run_node script in
  print_s [%sexp (res : Run_result.t)];
  [%expect
    {|
    ((exit_code 0)
     (stdout
      "{\"len\":256,\"mismatches\":0,\"protoUnchanged\":true,\"ownProto\":true,\"protoVal\":42,\"x\":1,\"dash\":3}\n")
     (stderr ""))
    |}]
;;

let%expect_test "mangle sanitization, reserved words, and uniqueness" =
  let samples =
    [ "map"
    ; "x'"
    ; "Foo.bar"
    ; "0abc"
    ; "$run"
    ; "a+b"
    ; "class"
    ; "return"
    ; "eval"
    ; "arguments"
    ; "Array"
    ; "BigInt"
    ; "globalThis"
    ; "undefined"
    ; "__proto__"
    ; ""
    ]
  in
  List.iter samples ~f:(fun s ->
    let m = Mangle.sanitize s in
    printf
      "%-12S -> %-14s (reserved=%b runtime=%b)\n"
      s
      m
      (Mangle.is_reserved m)
      (Mangle.is_runtime_ident m));
  print_endline "--- scope ---";
  let scope = Mangle.Scope.create () in
  let allocated =
    let xs =
      List.map
        [ "loop"; "loop"; "loop"; "class"; "_class"; "loop$2" ]
        ~f:(Mangle.Scope.fresh_ident scope)
    in
    let t1 = Mangle.Scope.fresh_ident_with_stamp scope ~base:"tmp" ~stamp:7 in
    let t2 = Mangle.Scope.fresh_ident_with_stamp scope ~base:"tmp" ~stamp:7 in
    xs @ [ t1; t2 ]
  in
  print_s [%sexp (allocated : Ident.t list)];
  [%expect
    {|
    "map"        -> map            (reserved=false runtime=false)
    "x'"         -> x_p            (reserved=false runtime=false)
    "Foo.bar"    -> Foo_bar        (reserved=false runtime=false)
    "0abc"       -> _0abc          (reserved=false runtime=false)
    "$run"       -> _run           (reserved=false runtime=false)
    "a+b"        -> a_b            (reserved=false runtime=false)
    "class"      -> _class         (reserved=false runtime=false)
    "return"     -> _return        (reserved=false runtime=false)
    "eval"       -> _eval          (reserved=false runtime=false)
    "arguments"  -> _arguments     (reserved=false runtime=false)
    "Array"      -> _Array         (reserved=false runtime=false)
    "BigInt"     -> _BigInt        (reserved=false runtime=false)
    "globalThis" -> _globalThis    (reserved=false runtime=false)
    "undefined"  -> _undefined     (reserved=false runtime=false)
    "__proto__"  -> ___proto__     (reserved=false runtime=false)
    ""           -> _              (reserved=false runtime=false)
    --- scope ---
    (loop loop$2 loop$3 _class _class$2 loop_2 tmp$7 tmp)
    |}]
;;

let%expect_test "runtime int64 arithmetic, division, bitwise, of_string_exn, \
                 unsafe ops"
  =
  let res =
    run_with_runtime
      [ Stmt.Raw
          {|const results = {
  maxPlus1: $intAdd($I64_MAX, 1n).toString(),
  minMinus1: $intSub($I64_MIN, 1n).toString(),
  negMin: $intNeg($I64_MIN).toString(),
  mulWrap: $intMul($I64_MIN, -1n).toString(),
  divMinNeg1: $intDiv($I64_MIN, -1n).toString(),
  remMinNeg1: $intRem($I64_MIN, -1n).toString(),
  divNeg: $intDiv(-7n, 2n).toString(),
  remNeg: $intRem(-7n, 2n).toString(),
  cmpLt: $intCompare(-5n, 3n).toString(),
  cmpEq: $intCompare(3n, 3n).toString(),
  cmpGt: $intCompare(5n, 3n).toString(),
  band: $intBand(0xf0n, 0x3cn).toString(),
  bor: $intBor(0xf0n, 0x0fn).toString(),
  bxor: $intBxor(0xf0n, 0x3cn).toString(),
  bnot0: $intBnot(0n).toString(),
  ultNeg1Vs1: $intUlt(-1n, 1n),
  ugtNeg1Vs1: $intUgt(-1n, 1n),
  uleMaxMin: $intUle($I64_MAX, $I64_MIN),
  ugeMinMax: $intUge($I64_MIN, $I64_MAX),
  lsl: $intLsl(1n, 63n).toString(),
  lsr: $intLsr(-1n, 1n).toString(),
  asr: $intAsr(-8n, 1n).toString(),
  udiv: $intUdiv(-1n, 2n).toString(),
  urem: $intUrem(-1n, 2n).toString(),
  sdiv: $intSdiv(-9n, 2n).toString(),
  srem: $intSrem(-9n, 2n).toString(),
  toStr: $intToString($I64_MIN),
  ofStrOk: [
    $intOfStringExn("0").toString(),
    $intOfStringExn("-0").toString(),
    $intOfStringExn("-9223372036854775808").toString(),
    $intOfStringExn("9223372036854775807").toString(),
  ],
};
const catchTag = (fn) => {
  try { fn(); return "ok"; }
  catch (e) {
    if (e instanceof $Exn) return e.$exnName + (e.$args.length ? ":" + e.$args[0] : "");
    return "other:" + e;
  }
};
results.div0 = catchTag(() => $intDiv(1n, 0n));
results.rem0 = catchTag(() => $intRem(1n, 0n));
results.badInts = ["", "-", "+1", "0x10", "1_000", "9223372036854775808", "-9223372036854775809", "a\x00b"].map(
  (s) => catchTag(() => $intOfStringExn(s))
);
console.log(JSON.stringify(results, null, 2));|}
      ]
  in
  print_endline res.stdout;
  if res.exit_code <> 0 || not (String.is_empty res.stderr)
  then print_s [%sexp (res : Run_result.t)];
  [%expect
    {|
    {
      "maxPlus1": "-9223372036854775808",
      "minMinus1": "9223372036854775807",
      "negMin": "-9223372036854775808",
      "mulWrap": "-9223372036854775808",
      "divMinNeg1": "-9223372036854775808",
      "remMinNeg1": "0",
      "divNeg": "-3",
      "remNeg": "-1",
      "cmpLt": "-1",
      "cmpEq": "0",
      "cmpGt": "1",
      "band": "48",
      "bor": "255",
      "bxor": "204",
      "bnot0": "-1",
      "ultNeg1Vs1": false,
      "ugtNeg1Vs1": true,
      "uleMaxMin": true,
      "ugeMinMax": true,
      "lsl": "-9223372036854775808",
      "lsr": "9223372036854775807",
      "asr": "-4",
      "udiv": "9223372036854775807",
      "urem": "1",
      "sdiv": "-4",
      "srem": "-1",
      "toStr": "-9223372036854775808",
      "ofStrOk": [
        "0",
        "0",
        "-9223372036854775808",
        "9223372036854775807"
      ],
      "div0": "Division_by_zero",
      "rem0": "Division_by_zero",
      "badInts": [
        "Failure:Int.of_string_exn: invalid integer \"\"",
        "Failure:Int.of_string_exn: invalid integer \"-\"",
        "Failure:Int.of_string_exn: invalid integer \"+1\"",
        "Failure:Int.of_string_exn: invalid integer \"0x10\"",
        "Failure:Int.of_string_exn: invalid integer \"1_000\"",
        "Failure:Int.of_string_exn: invalid integer \"9223372036854775808\"",
        "Failure:Int.of_string_exn: invalid integer \"-9223372036854775809\"",
        "Failure:Int.of_string_exn: invalid integer \"a\\000b\""
      ]
    }
    |}]
;;

let%expect_test "runtime Latin-1 strings, String.concat on Stag list, and chars"
  =
  let res =
    run_with_runtime
      [ Stmt.Raw
          {|const bin = "a\x00\x7f\x80\xffz";
const mkList = (arr) => {
  let l = { $tag: "Nil" };
  for (let i = arr.length - 1; i >= 0; i--) {
    l = { $tag: "Cons", _0: $box([arr[i], l]) };
  }
  return l;
};
const joined = $strConcat(":\x00:", mkList(["\x00hi", "\x80\xff", "end"]));
const bytesOf = (s) => Array.from({ length: s.length }, (_, i) => s.charCodeAt(i));
const catchExn = (fn) => {
  try { fn(); return "ok"; }
  catch (e) { return e.$exnName + ":" + e.$args[0]; }
};
console.log(JSON.stringify({
  len: $strLength(bin).toString(),
  get0: $strGet(bin, 0n),
  get1: $strGet(bin, 1n),
  get4: $strGet(bin, 4n),
  subBytes: bytesOf($strSub(bin, 1n, 4n)),
  appBytes: bytesOf($strAppend("\x00", "\xff")),
  concatEmpty: $strConcat(",", mkList([])),
  concatBytes: bytesOf(joined),
  eq: [$strEqual(bin, bin), $strEqual("\x7f", "\x80")],
  cmpUnsigned: [
    $strCompare("\x7f", "\x80").toString(),
    $strCompare("\xff", "\x80").toString(),
    $strCompare("a\x00", "a").toString(),
  ],
  charOps: [
    $charCode(255).toString(),
    $charOfCode(0n),
    $charOfCode(255n),
    bytesOf($charToString(0xff)),
  ],
  getOob: catchExn(() => $strGet("abc", 3n)),
  subOob: catchExn(() => $strSub("abc", 2n, 5n)),
  charOob: catchExn(() => $charOfCode(256n)),
}, null, 2));|}
      ]
  in
  print_endline res.stdout;
  if res.exit_code <> 0 || not (String.is_empty res.stderr)
  then print_s [%sexp (res : Run_result.t)];
  [%expect
    {|
    {
      "len": "6",
      "get0": 97,
      "get1": 0,
      "get4": 255,
      "subBytes": [
        0,
        127,
        128,
        255
      ],
      "appBytes": [
        0,
        255
      ],
      "concatEmpty": "",
      "concatBytes": [
        0,
        104,
        105,
        58,
        0,
        58,
        128,
        255,
        58,
        0,
        58,
        101,
        110,
        100
      ],
      "eq": [
        true,
        false
      ],
      "cmpUnsigned": [
        "-1",
        "1",
        "1"
      ],
      "charOps": [
        "255",
        0,
        255,
        [
          255
        ]
      ],
      "getOob": "Invalid_argument:String.get: index 3 out of bounds of a string of length 3",
      "subOob": "Invalid_argument:String.sub: invalid substring (position 2, length 5) of a string of length 3",
      "charOob": "Invalid_argument:Char.of_code: invalid character code 256"
    }
    |}]
;;

let%expect_test "runtime arrays Go-slice aliasing and copy-on-write pointers" =
  let res =
    run_with_runtime
      [ Stmt.Raw
          {|// 1. Reallocation leaves existing elemPtr on stale buffer
const a = $arrLit([1n]);
const e0 = $arrElemPtr(a, 0n);
$arrPush(a, 2n);
$arrPush(a, 3n);
$store(e0, 10n);
const staleTest = { arr0: $arrGet(a, 0n).toString(), ptr0: $deref(e0).toString(), len: $arrLen(a).toString(), cap: $arrCap(a).toString() };

// 2. Pop + push reuses buffer, clear leaves buffer intact, pop empty -> None
const b = $arrLit([1n, 2n]);
const e1 = $arrElemPtr(b, 1n);
const p1 = $arrPop(b);
const afterPop = $deref(e1).toString();
$arrPush(b, 7n);
const afterPush = $deref(e1).toString();
$arrClear(b);
const afterClear = $deref(e1).toString();
const pEmpty = $arrPop(b);

// 3. Copy & make
const m = $arrMake(3n, 5n);
const mc = $arrCopy(m);
$arrSet(mc, 1n, 99n);

// 4. Copy-on-write nested record & null-proto poly record + __proto__ safety
const inner = { x: 1n, y: 2n };
const snap = { a: inner, ["__proto__"]: 10n };
const c = $cell(snap);
const p = $ptr(c);
const offAY = $offsetCompose(["a"], ["y"]);
$store($atOffset(p, offAY), 42n);
$store($atOffset(p, ["__proto__"]), 20n);
const afterStore = $deref(p);

const poly = Object.assign(Object.create(null), { k: 1n, ["__proto__"]: 2n });
const pc = $cell(poly);
$store($atOffset($ptr(pc), ["__proto__"]), 3n);
const polyAfter = $deref($ptr(pc));

// 5. Box projection via $atOffset
const bx = $box({ nested: { v: 77n } });
const bxProj = $atOffset(bx, ["nested", "v"]);

const catchExn = (fn) => {
  try { fn(); return "ok"; }
  catch (e) { return e.$exnName + ":" + e.$args[0]; }
};

console.log(JSON.stringify({
  staleTest,
  popFlow: {
    p1Tag: p1.$tag,
    p1Val: p1._0.toString(),
    afterPop,
    afterPush,
    afterClear,
    pEmptyTag: pEmpty.$tag,
  },
  copyIndependent: [$arrGet(m, 1n).toString(), $arrGet(mc, 1n).toString()],
  cowRecord: {
    origY: snap.a.y.toString(),
    newY: afterStore.a.y.toString(),
    origProto: snap["__proto__"].toString(),
    newProto: afterStore["__proto__"].toString(),
    protoSafe: Object.getPrototypeOf(afterStore) === Object.prototype,
  },
  cowPoly: {
    orig: poly["__proto__"].toString(),
    updated: polyAfter["__proto__"].toString(),
    stillNullProto: Object.getPrototypeOf(polyAfter) === null,
  },
  boxDeref: $deref(bxProj).toString(),
  oobGet: catchExn(() => $arrGet(a, 99n)),
  oobPtr: catchExn(() => $arrElemPtr(a, -1n)),
  badMake: catchExn(() => $arrMake(-1n, 0n)),
}, null, 2));|}
      ]
  in
  print_endline res.stdout;
  if res.exit_code <> 0 || not (String.is_empty res.stderr)
  then print_s [%sexp (res : Run_result.t)];
  [%expect
    {|
    {
      "staleTest": {
        "arr0": "1",
        "ptr0": "10",
        "len": "3",
        "cap": "4"
      },
      "popFlow": {
        "p1Tag": "Some",
        "p1Val": "2",
        "afterPop": "2",
        "afterPush": "7",
        "afterClear": "7",
        "pEmptyTag": "None"
      },
      "copyIndependent": [
        "5",
        "99"
      ],
      "cowRecord": {
        "origY": "2",
        "newY": "42",
        "origProto": "10",
        "newProto": "20",
        "protoSafe": true
      },
      "cowPoly": {
        "orig": "2",
        "updated": "3",
        "stillNullProto": true
      },
      "boxDeref": "77",
      "oobGet": "Invalid_argument:index out of bounds",
      "oobPtr": "Invalid_argument:index out of bounds",
      "badMake": "Invalid_argument:Array.make"
    }
    |}]
;;

let%expect_test "runtime exceptions, trampoline 100k bounces, and coroutines" =
  let res =
    run_with_runtime
      [ Stmt.Raw
          {|// 1. Static vs generative exceptions
const s1 = $staticExnTag("M.E", "M.E");
const s2 = $staticExnTag("M.E", "M.E");
const g1 = $freshExn("Gen");
const g2 = $freshExn("Gen");
const eStatic = $makeExn(s1, ["hi"]);
const eGen = $makeExn(g1, [1n]);

// 2. Mutual trampoline with 100,000 bounces
function isEven(n) {
  if (n === 0n) return true;
  return new $Bounce(isOdd, [n - 1n]);
}
function isOdd(n) {
  if (n === 0n) return false;
  return new $Bounce(isEven, [n - 1n]);
}
const even100k = $run(isEven(100000n));
const odd100k = $run(isOdd(100000n));

// 3. Coroutine resume, copy, free, running/done errors
const freed = [];
function step(co, arg) {
  const st = co.$state;
  co.$state = 1;
  if (st === 0) {
    const acc = co.$cap[0] + arg;
    co.$live = [acc];
    co.$state = 3;
    return { $tag: "Yield", _0: acc };
  }
  if (st === 3) {
    const acc = co.$live[0] + arg;
    co.$live = null;
    co.$state = 2;
    return { $tag: "Return", _0: acc };
  }
  throw $makeExn($exnCoroutineDone);
}
const co1 = { $step: step, $state: 0, $cap: [10n], $live: null };
const y1 = $coResume(co1, 5n);
const co2 = $coCopy(co1, [(x) => x + 100n], [[(x) => x + 1000n]]);
const r1 = $coResume(co1, 2n);
const r2 = $coResume(co2, 2n);

const catchTag = (fn) => {
  try { fn(); return "ok"; }
  catch (e) { return e.$exnName; }
};
const doneErr = catchTag(() => $coResume(co1, 0n));

const co3 = { $step: step, $state: 0, $cap: [1n], $live: null };
$coResume(co3, 2n);
$coFree(co3, [(x) => freed.push("cap:" + x)], [[(x) => freed.push("live:" + x)]]);
const afterFreeErr = catchTag(() => $coResume(co3, 0n));

const runningCo = { $step: step, $state: 1, $cap: [], $live: null };
const runningErrs = [
  catchTag(() => $coResume(runningCo, 0n)),
  catchTag(() => $coCopy(runningCo, [], [])),
  catchTag(() => $coFree(runningCo, [], [])),
];

console.log(JSON.stringify({
  staticMatch: eStatic.$exnTag === s2.$exnTag,
  genSelfMatch: eGen.$exnTag === g1.$exnTag,
  genDistinct: eGen.$exnTag === g2.$exnTag,
  trampoline: [even100k, odd100k],
  coSteps: {
    y1: [y1.$tag, y1._0.toString()],
    r1: [r1.$tag, r1._0.toString()],
    r2: [r2.$tag, r2._0.toString()],
    doneErr,
    freed,
    afterFreeErr,
    runningErrs,
  },
}, null, 2));|}
      ]
  in
  print_endline res.stdout;
  if res.exit_code <> 0 || not (String.is_empty res.stderr)
  then print_s [%sexp (res : Run_result.t)];
  [%expect
    {|
    {
      "staticMatch": true,
      "genSelfMatch": true,
      "genDistinct": false,
      "trampoline": [
        true,
        false
      ],
      "coSteps": {
        "y1": [
          "Yield",
          "15"
        ],
        "r1": [
          "Return",
          "17"
        ],
        "r2": [
          "Return",
          "1017"
        ],
        "doneErr": "Coroutine_done",
        "freed": [
          "live:3",
          "cap:1"
        ],
        "afterFreeErr": "Coroutine_done",
        "runningErrs": [
          "Coroutine_running",
          "Coroutine_running",
          "Coroutine_running"
        ]
      }
    }
    |}]
;;

let%expect_test "runtime host I/O, argv, externals, and uncaught exception exit"
  =
  let res_io =
    run_with_runtime
      ~stdin:"hello\r\nworld\nlast\r"
      ~args:[ "arg1"; "arg2" ]
      ~extern_imports:[ "./ext_mod.mjs" ]
      ~extra_files:
        [ "ext_mod.mjs", "export function addTen(x) { return x + 10n; }\n" ]
      [ Stmt.Raw
          {|globalThis.__stag_externals = { fallbackFn: (x) => x * 2n };
const l1 = $readLine();
const l2 = $readLine();
const l3 = $readLine();
const l4 = $readLine();
const argvStr = $strConcat("|", $argv());
const tmpPath = $process.argv[1] + ".data";
const raw = "\x00hello\x80\xff";
$writeFile(tmpPath, raw);
const readBack = $readFile(tmpPath);
$printString("out:");
$printInt($getExt("addTen")(5n));
$printChar(44);
$printInt($getExt("fallbackFn")(7n));
$printEndline("");
$printEndline(argvStr);
$printEndline(JSON.stringify([l1, l2, l3, l4]));
$printEndline(String(readBack === raw && readBack.length === 8));
$prerrEndline("err-line");|}
      ]
  in
  print_s [%sexp (res_io : Run_result.t)];
  let res_all_stdin =
    run_with_runtime
      ~stdin:"\x00ab\xff\n"
      [ Stmt.Raw
          {|const all = $readAllStdin();
$printEndline(JSON.stringify(Array.from({ length: all.length }, (_, i) => all.charCodeAt(i))));|}
      ]
  in
  print_s [%sexp (res_all_stdin : Run_result.t)];
  let res_uncaught =
    run_with_runtime
      [ Stmt.Raw
          {|$runMain(() => {
  $raise($makeExn($exnFailure, ["boom\n\"q\"\x00"]));
});|}
      ]
  in
  print_s [%sexp (res_uncaught : Run_result.t)];
  let res_exit = run_with_runtime [ Stmt.Raw {|$exit(42n);|} ] in
  print_s [%sexp (res_exit : Run_result.t)];
  let res_bad_exit = run_with_runtime [ Stmt.Raw {|$exit(300n);|} ] in
  print_s [%sexp (res_bad_exit : Run_result.t)];
  let res_unsafe_err =
    run_with_runtime [ Stmt.Raw {|$intSdiv($I64_MIN, -1n);|} ]
  in
  print_s [%sexp (res_unsafe_err : Run_result.t)];
  let res_missing_ext =
    run_with_runtime [ Stmt.Raw {|$getExt("noSuchFn");|} ]
  in
  print_s [%sexp (res_missing_ext : Run_result.t)];
  let res_match_fail =
    run_with_runtime [ Stmt.Raw {|$matchFailure("foo.stag:1:2");|} ]
  in
  print_s [%sexp (res_match_fail : Run_result.t)];
  let res_shift_err = run_with_runtime [ Stmt.Raw {|$intLsl(1n, 64n);|} ] in
  print_s [%sexp (res_shift_err : Run_result.t)];
  let res_nul_path =
    run_with_runtime
      [ Stmt.Raw {|$runMain(() => {
  $readFile("bad\x00path");
});|} ]
  in
  print_s [%sexp (res_nul_path : Run_result.t)];
  let res_builtin_lookup =
    List.map
      [ Prelude_name.division_by_zero
      ; Canonical_name.prelude [] "Invalid_argument"
      ; Canonical_name.prelude [] "Failure"
      ; Canonical_name.prelude [] "Sys_error"
      ; Prelude_name.coroutine_done
      ; Prelude_name.coroutine_running
      ; Canonical_name.toplevel "Custom"
      ]
      ~f:(fun name -> name, Runtime.builtin_exn_tag_ident name)
  in
  print_s
    [%sexp (res_builtin_lookup : (Canonical_name.t * Ident.t option) list)];
  [%expect
    {|
    ((exit_code 0)
     (stdout
       "out:15,14\
      \narg1|arg2\
      \n[{\"$tag\":\"Some\",\"_0\":\"hello\"},{\"$tag\":\"Some\",\"_0\":\"world\"},{\"$tag\":\"Some\",\"_0\":\"last\\r\"},{\"$tag\":\"None\"}]\
      \ntrue\
      \n")
     (stderr "err-line\n"))
    ((exit_code 0) (stdout "[0,97,98,255,10]\n") (stderr ""))
    ((exit_code 2) (stdout "")
     (stderr "Uncaught exception Failure \"boom\\n\\\"q\\\"\\000\"\n"))
    ((exit_code 42) (stdout "") (stderr ""))
    ((exit_code 1) (stdout "")
     (stderr "Error: exit 300: the exit code must be in 0..255\n"))
    ((exit_code 2) (stdout "")
     (stderr "Fatal error: Unsafe.Int.sdiv: signed division overflow\n"))
    ((exit_code 2) (stdout "")
     (stderr "Fatal error: missing JS external: noSuchFn\n"))
    ((exit_code 2) (stdout "")
     (stderr "Fatal error: match failure at foo.stag:1:2\n"))
    ((exit_code 2) (stdout "")
     (stderr "Fatal error: Unsafe.Int.lsl: shift amount out of range 0..63\n"))
    ((exit_code 2) (stdout "")
     (stderr "Uncaught exception Sys_error \"path contains NUL byte\"\n"))
    ((prelude.Division_by_zero ($exnDivisionByZero))
     (prelude.Invalid_argument ($exnInvalidArgument))
     (prelude.Failure ($exnFailure)) (prelude.Sys_error ($exnSysError))
     (prelude.Coroutine_done ($exnCoroutineDone))
     (prelude.Coroutine_running ($exnCoroutineRunning)) (Custom ()))
    |}]
;;
