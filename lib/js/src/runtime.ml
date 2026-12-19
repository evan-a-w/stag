open! Import
open Js_ast

let exn_invalid_argument = Canonical_name.prelude [] "Invalid_argument"
let exn_failure = Canonical_name.prelude [] "Failure"
let exn_sys_error = Canonical_name.prelude [] "Sys_error"

let builtin_exns =
  [ Prelude_name.division_by_zero, "$exnDivisionByZero", "Division_by_zero"
  ; exn_invalid_argument, "$exnInvalidArgument", "Invalid_argument"
  ; exn_failure, "$exnFailure", "Failure"
  ; exn_sys_error, "$exnSysError", "Sys_error"
  ; Prelude_name.coroutine_done, "$exnCoroutineDone", "Coroutine_done"
  ; Prelude_name.coroutine_running, "$exnCoroutineRunning", "Coroutine_running"
  ]
;;

let builtin_exn_by_name =
  Canonical_name.Map.of_alist_exn
    (List.map builtin_exns ~f:(fun (canon, ident, _) ->
       canon, Ident.of_string ident))
;;

let builtin_exn_tag_ident name = Map.find builtin_exn_by_name name

let exn_and_fatal_js =
  {|class $Exn extends Error {
  constructor(tag, name, args = []) {
    super(name);
    this.$exnTag = tag;
    this.$exnName = name;
    this.$args = args;
  }
}

function $freshExn(name) {
  return { $exnTag: Symbol(name), $exnName: name };
}

function $staticExnTag(tag, name) {
  return { $exnTag: tag, $exnName: name };
}

function $makeExn(desc, args = []) {
  return new $Exn(desc.$exnTag, desc.$exnName, args);
}

function $raise(e) {
  throw e;
}

function $escapeBytes(s) {
  let out = '"';
  for (let i = 0; i < s.length; i++) {
    const c = s.charCodeAt(i);
    if (c === 0x5c) out += "\\\\";
    else if (c === 0x22) out += '\\"';
    else if (c === 0x08) out += "\\b";
    else if (c === 0x0a) out += "\\n";
    else if (c === 0x0d) out += "\\r";
    else if (c === 0x09) out += "\\t";
    else if (c >= 0x20 && c < 0x7f) out += s[i];
    else out += "\\" + String(c).padStart(3, "0");
  }
  return out + '"';
}

function $formatExnBrief(e) {
  let out = e.$exnName || "<unknown>";
  if (e.$args && e.$args.length === 1 && typeof e.$args[0] === "string") {
    out += " " + $escapeBytes(e.$args[0]);
  }
  return out;
}

function $formatUncaughtExn(e) {
  return "Uncaught exception " + $formatExnBrief(e) + "\n";
}

function $matchFailure(loc) {
  const msg = loc
    ? "Fatal error: match failure at " + loc + "\n"
    : "Fatal error: match failure\n";
  $writeFd(2, msg);
  $process.exit(2);
}

function $reachedError(loc) {
  const msg = loc
    ? "Fatal error: reached unreachable code at " + loc + "\n"
    : "Fatal error: reached unreachable code\n";
  $writeFd(2, msg);
  $process.exit(2);
}

function $runtimeError(msg, loc) {
  const text = msg || "runtime error";
  const line = loc
    ? "Fatal error: " + loc + ": " + text + "\n"
    : "Fatal error: " + text + "\n";
  $writeFd(2, line);
  $process.exit(2);
}|}
;;

let core_runtime_js =
  {|const $I64_MIN = -9223372036854775808n;
const $I64_MAX = 9223372036854775807n;

function $i64(x) {
  return BigInt.asIntN(64, x);
}

function $u64(x) {
  return BigInt.asUintN(64, x);
}

function $intAdd(a, b) {
  return $i64(a + b);
}

function $intSub(a, b) {
  return $i64(a - b);
}

function $intMul(a, b) {
  return $i64(a * b);
}

function $intNeg(a) {
  return $i64(-a);
}

function $intDiv(a, b) {
  if (b === 0n) throw $makeExn($exnDivisionByZero);
  if (a === $I64_MIN && b === -1n) return $I64_MIN;
  return $i64(a / b);
}

function $intRem(a, b) {
  if (b === 0n) throw $makeExn($exnDivisionByZero);
  if (a === $I64_MIN && b === -1n) return 0n;
  return $i64(a % b);
}

function $intCompare(a, b) {
  return a < b ? -1n : a > b ? 1n : 0n;
}

function $intBand(a, b) {
  return $i64(a & b);
}

function $intBor(a, b) {
  return $i64(a | b);
}

function $intBxor(a, b) {
  return $i64(a ^ b);
}

function $intBnot(a) {
  return $i64(~a);
}

function $intUlt(a, b) {
  return $u64(a) < $u64(b);
}

function $intUle(a, b) {
  return $u64(a) <= $u64(b);
}

function $intUgt(a, b) {
  return $u64(a) > $u64(b);
}

function $intUge(a, b) {
  return $u64(a) >= $u64(b);
}

function $intToString(a) {
  return a.toString();
}

function $intOfStringExn(s) {
  if (/^-?[0-9]+$/.test(s)) {
    const n = BigInt(s);
    if (n >= $I64_MIN && n <= $I64_MAX) return n;
  }
  throw $makeExn($exnFailure, [
    "Int.of_string_exn: invalid integer " + $escapeBytes(s),
  ]);
}

function $intLsl(a, b) {
  if (b < 0n || b >= 64n) {
    $runtimeError("Unsafe.Int.lsl: shift amount out of range 0..63");
  }
  return $i64(a << b);
}

function $intLsr(a, b) {
  if (b < 0n || b >= 64n) {
    $runtimeError("Unsafe.Int.lsr: shift amount out of range 0..63");
  }
  return $i64($u64(a) >> b);
}

function $intAsr(a, b) {
  if (b < 0n || b >= 64n) {
    $runtimeError("Unsafe.Int.asr: shift amount out of range 0..63");
  }
  return $i64(a >> b);
}

function $intUdiv(a, b) {
  if (b === 0n) $runtimeError("Unsafe.Int.udiv: division by zero");
  return $i64($u64(a) / $u64(b));
}

function $intUrem(a, b) {
  if (b === 0n) $runtimeError("Unsafe.Int.urem: division by zero");
  return $i64($u64(a) % $u64(b));
}

function $intSdiv(a, b) {
  if (b === 0n) $runtimeError("Unsafe.Int.sdiv: division by zero");
  if (a === $I64_MIN && b === -1n) {
    $runtimeError("Unsafe.Int.sdiv: signed division overflow");
  }
  return $i64(a / b);
}

function $intSrem(a, b) {
  if (b === 0n) $runtimeError("Unsafe.Int.srem: division by zero");
  if (a === $I64_MIN && b === -1n) {
    $runtimeError("Unsafe.Int.srem: signed remainder overflow");
  }
  return $i64(a % b);
}

function $strLength(s) {
  return BigInt(s.length);
}

function $strGet(s, i) {
  if (i < 0n || i >= BigInt(s.length)) {
    throw $makeExn($exnInvalidArgument, [
      "String.get: index " +
        i.toString() +
        " out of bounds of a string of length " +
        s.length,
    ]);
  }
  return s.charCodeAt(Number(i));
}

function $strSub(s, pos, len) {
  const slen = BigInt(s.length);
  if (pos < 0n || len < 0n || pos > slen || len > slen - pos) {
    throw $makeExn($exnInvalidArgument, [
      "String.sub: invalid substring (position " +
        pos.toString() +
        ", length " +
        len.toString() +
        ") of a string of length " +
        s.length,
    ]);
  }
  const p = Number(pos);
  return s.slice(p, p + Number(len));
}

function $strAppend(a, b) {
  return a + b;
}

function $strConcat(sep, xs) {
  const parts = [];
  let cur = xs;
  while (cur.$tag === "Cons") {
    const pair = cur._0.$box;
    parts.push(pair[0]);
    cur = pair[1];
  }
  return parts.join(sep);
}

function $strEqual(a, b) {
  return a === b;
}

function $strCompare(a, b) {
  return a < b ? -1n : a > b ? 1n : 0n;
}

function $charCode(c) {
  return BigInt(c);
}

function $charOfCode(n) {
  if (n < 0n || n > 255n) {
    throw $makeExn($exnInvalidArgument, [
      "Char.of_code: invalid character code " + n.toString(),
    ]);
  }
  return Number(n);
}

function $charToString(c) {
  return String.fromCharCode(c);
}

function $box(v) {
  return { $box: v };
}

class $Cell {
  constructor(v) {
    this.$v = v;
  }
}

function $cell(v) {
  return new $Cell(v);
}

function $derefPlace(p) {
  if ("$box" in p) return $ptr($cell(p.$box));
  return p;
}

function $polyObj(props) {
  return Object.assign(Object.create(null), props);
}

function $polyExtend(added, base) {
  return Object.assign(Object.create(null), base, added);
}

function $polyUpdate(base, updates) {
  return Object.assign(Object.create(null), base, updates);
}

function $polyRestrict(base, key) {
  const out = Object.assign(Object.create(null), base);
  delete out[key];
  return out;
}

function $polyRest(base, excluded) {
  const out = Object.assign(Object.create(null), base);
  for (let i = 0; i < excluded.length; i++) delete out[excluded[i]];
  return out;
}

function $ptr(cell, path = []) {
  return { $cell: cell, $path: path };
}

function $elemPtr(buf, idx, path = []) {
  return { $buf: buf, $idx: idx, $path: path };
}

function $pathGet(v, path) {
  let cur = v;
  for (let i = 0; i < path.length; i++) {
    cur = cur[path[i]];
  }
  return cur;
}

function $shallowSet(obj, key, val) {
  if (Array.isArray(obj)) {
    const copy = obj.slice();
    copy[key] = val;
    return copy;
  }
  const isNullProto = Object.getPrototypeOf(obj) === null;
  const copy = isNullProto ? Object.assign(Object.create(null), obj) : { ...obj };
  if (key === "__proto__" && !isNullProto) {
    Object.defineProperty(copy, key, {
      value: val,
      writable: true,
      enumerable: true,
      configurable: true,
    });
  } else {
    copy[key] = val;
  }
  return copy;
}

function $pathSet(v, path, nv) {
  if (path.length === 0) return nv;
  const step = (cur, i) => {
    const k = path[i];
    const updated = i + 1 === path.length ? nv : step(cur[k], i + 1);
    return $shallowSet(cur, k, updated);
  };
  return step(v, 0);
}

function $deref(p) {
  if ("$box" in p) return p.$box;
  if ("$cell" in p) return $pathGet(p.$cell.$v, p.$path);
  return $pathGet(p.$buf[p.$idx], p.$path);
}

function $store(p, v) {
  if ("$cell" in p) {
    p.$cell.$v = $pathSet(p.$cell.$v, p.$path, v);
  } else {
    p.$buf[p.$idx] = $pathSet(p.$buf[p.$idx], p.$path, v);
  }
}

function $atOffset(p, off) {
  if ("$box" in p) return $box($pathGet(p.$box, off));
  if ("$cell" in p) return $ptr(p.$cell, p.$path.concat(off));
  return $elemPtr(p.$buf, p.$idx, p.$path.concat(off));
}

function $offsetCompose(o1, o2) {
  return o1.concat(o2);
}

function $arrLit(items) {
  return { $len: items.length, $buf: items };
}

function $arrMake(n, init) {
  if (n < 0n || n > 4294967295n) {
    throw $makeExn($exnInvalidArgument, ["Array.make"]);
  }
  const len = Number(n);
  const buf = new Array(len);
  for (let i = 0; i < len; i++) buf[i] = init;
  return { $len: len, $buf: buf };
}

function $arrLen(a) {
  return BigInt(a.$len);
}

function $arrCap(a) {
  return BigInt(a.$buf.length);
}

function $arrGet(a, i) {
  if (i < 0n || i >= BigInt(a.$len)) {
    throw $makeExn($exnInvalidArgument, ["index out of bounds"]);
  }
  return a.$buf[Number(i)];
}

function $arrSet(a, i, v) {
  if (i < 0n || i >= BigInt(a.$len)) {
    throw $makeExn($exnInvalidArgument, ["index out of bounds"]);
  }
  a.$buf[Number(i)] = v;
}

function $arrPush(a, v) {
  if (a.$len < a.$buf.length) {
    a.$buf[a.$len] = v;
    a.$len++;
    return;
  }
  const newCap = a.$buf.length === 0 ? 4 : a.$buf.length * 2;
  const newBuf = new Array(newCap);
  for (let i = 0; i < a.$len; i++) newBuf[i] = a.$buf[i];
  newBuf[a.$len] = v;
  a.$buf = newBuf;
  a.$len++;
}

function $arrPop(a) {
  if (a.$len === 0) return { $tag: "None" };
  a.$len--;
  return { $tag: "Some", _0: a.$buf[a.$len] };
}

function $arrClear(a) {
  a.$len = 0;
}

function $arrCopy(a) {
  return { $len: a.$len, $buf: a.$buf.slice(0, a.$len) };
}

function $arrElemPtr(a, i) {
  if (i < 0n || i >= BigInt(a.$len)) {
    throw $makeExn($exnInvalidArgument, ["index out of bounds"]);
  }
  return $elemPtr(a.$buf, Number(i));
}

class $Bounce {
  constructor(fn, args) {
    this.fn = fn;
    this.args = args;
  }
}

function $run(v) {
  while (v instanceof $Bounce) {
    v = v.fn.apply(null, v.args);
  }
  return v;
}

// The largest of sizes (BigInts), as polymorphic code computes them from its
// dictionary.
function $sizeMax(...sizes) {
  let largest = 0n;
  for (const size of sizes) if (size > largest) largest = size;
  return largest;
}

// A value of polymorphic code taking the sizes of its instance: evaluated once
// per instance.
function $instances(make) {
  const byInstance = new Map();
  return (...sizes) => {
    const key = sizes.join(",");
    if (byInstance.has(key)) return byInstance.get(key);
    const v = $run(make(...sizes));
    byInstance.set(key, v);
    return v;
  };
}

function $jsCallback(fn, arity, unitArg) {
  if (unitArg) {
    return () => $run(fn(undefined));
  }
  if (arity === 1) {
    return (a) => $run(fn(a));
  }
  return (...args) => {
    let cur = fn;
    for (let i = 0; i < arity; i++) {
      cur = $run(cur(args[i]));
    }
    return cur;
  };
}

function $coResumePtr(p, arg) {
  const co = $deref(p);
  if (co.$state === 1) throw $makeExn($exnCoroutineRunning);
  if (co.$state === 2) throw $makeExn($exnCoroutineDone);
  const next = {
    $step: co.$step,
    $state: co.$state,
    $cap: co.$cap,
    $live: co.$live,
  };
  $store(p, next);
  return $run(next.$step(next, arg));
}

function $coCopyVal(v, fn) {
  if (v instanceof $Cell) {
    return $cell(fn ? $run(fn(v.$v)) : v.$v);
  }
  return fn ? $run(fn(v)) : v;
}

function $coFreeVal(v, fn) {
  if (!fn) return;
  $run(fn(v instanceof $Cell ? v.$v : v));
}

// [fns] are of a frame's stored values, in order: [mask], if any, says which
// of [vals] are stored ([Static] ones are not, and are left as they are).
function $coStoredFns(vals, fns, mask) {
  if (!mask || !fns) return fns;
  const out = new Array(vals.length);
  let j = 0;
  for (let i = 0; i < vals.length; i++) {
    out[i] = mask[i] ? fns[j++] : null;
  }
  return out;
}

function $coCopy(co, capFns, liveFns) {
  if (co.$state === 1) throw $makeExn($exnCoroutineRunning);
  const stored = co.$step.$stored;
  let cap = null;
  if (co.$cap != null) {
    const fns = $coStoredFns(co.$cap, capFns, stored && stored.cap);
    cap = co.$cap.map((v, i) => $coCopyVal(v, fns && fns[i]));
  }
  let live = null;
  if (co.$live != null && co.$state >= 3) {
    const index = co.$state - 3;
    const fns = $coStoredFns(
      co.$live,
      liveFns && liveFns[index],
      stored && stored.live[index],
    );
    live = co.$live.map((v, i) => $coCopyVal(v, fns && fns[i]));
  }
  return {
    $step: co.$step,
    $state: co.$state,
    $cap: cap,
    $live: live,
  };
}

function $coFree(co, capFns, liveFns) {
  if (co.$state === 1) throw $makeExn($exnCoroutineRunning);
  const stored = co.$step.$stored;
  if (co.$cap != null) {
    const fns = $coStoredFns(co.$cap, capFns, stored && stored.cap);
    for (let i = 0; i < co.$cap.length; i++) {
      $coFreeVal(co.$cap[i], fns && fns[i]);
    }
  }
  if (co.$live != null && co.$state >= 3) {
    const index = co.$state - 3;
    const fns = $coStoredFns(
      co.$live,
      liveFns && liveFns[index],
      stored && stored.live[index],
    );
    for (let i = 0; i < co.$live.length; i++) {
      $coFreeVal(co.$live[i], fns && fns[i]);
    }
  }
}

function $sysErrMsg(prefix, err) {
  const detail =
    err && typeof err.message === "string" ? err.message : String(err);
  return prefix != null && prefix.length > 0 ? prefix + ": " + detail : detail;
}

function $writeFd(fd, s) {
  if (s.length === 0) return;
  const buf = Buffer.from(s, "latin1");
  let offset = 0;
  while (offset < buf.length) {
    try {
      const n = $fs.writeSync(fd, buf, offset, buf.length - offset);
      if (n <= 0) throw $makeExn($exnSysError, ["short write"]);
      offset += n;
    } catch (err) {
      if (err instanceof $Exn) throw err;
      if (err && (err.code === "EAGAIN" || err.code === "EINTR")) continue;
      throw $makeExn($exnSysError, [$sysErrMsg(null, err)]);
    }
  }
}

function $printString(s) {
  $writeFd(1, s);
}

function $printEndline(s) {
  $writeFd(1, s + "\n");
}

function $printInt(n) {
  $writeFd(1, n.toString());
}

function $printChar(c) {
  $writeFd(1, String.fromCharCode(c));
}

function $prerrString(s) {
  $writeFd(2, s);
}

function $prerrEndline(s) {
  $writeFd(2, s + "\n");
}

function $flush() {}

function $readLine() {
  const one = Buffer.allocUnsafe(1);
  const bytes = [];
  for (;;) {
    let n;
    try {
      n = $fs.readSync(0, one, 0, 1, null);
    } catch (err) {
      if (err && (err.code === "EAGAIN" || err.code === "EINTR")) continue;
      if (err && err.code === "EOF") {
        n = 0;
      } else {
        throw $makeExn($exnSysError, [$sysErrMsg("stdin", err)]);
      }
    }
    if (n === 0) {
      if (bytes.length === 0) return { $tag: "None" };
      return { $tag: "Some", _0: Buffer.from(bytes).toString("latin1") };
    }
    const b = one[0];
    if (b === 0x0a) {
      if (bytes.length > 0 && bytes[bytes.length - 1] === 0x0d) {
        bytes.pop();
      }
      return { $tag: "Some", _0: Buffer.from(bytes).toString("latin1") };
    }
    bytes.push(b);
  }
}

function $readAllStdin() {
  const chunks = [];
  for (;;) {
    const chunk = Buffer.allocUnsafe(4096);
    let n;
    try {
      n = $fs.readSync(0, chunk, 0, chunk.length, null);
    } catch (err) {
      if (err && (err.code === "EAGAIN" || err.code === "EINTR")) continue;
      if (err && err.code === "EOF") {
        n = 0;
      } else {
        throw $makeExn($exnSysError, [$sysErrMsg("stdin", err)]);
      }
    }
    if (n === 0) break;
    chunks.push(n === chunk.length ? chunk : chunk.subarray(0, n));
  }
  return Buffer.concat(chunks).toString("latin1");
}

function $requirePathNoNul(path) {
  if (path.includes("\x00")) {
    throw $makeExn($exnSysError, ["path contains NUL byte"]);
  }
}

function $readFile(path) {
  $requirePathNoNul(path);
  try {
    return $fs.readFileSync(Buffer.from(path, "latin1")).toString("latin1");
  } catch (err) {
    throw $makeExn($exnSysError, [$sysErrMsg(path, err)]);
  }
}

function $writeFile(path, data) {
  $requirePathNoNul(path);
  try {
    $fs.writeFileSync(Buffer.from(path, "latin1"), Buffer.from(data, "latin1"));
  } catch (err) {
    throw $makeExn($exnSysError, [$sysErrMsg(path, err)]);
  }
}

function $argv() {
  const args = $process.argv.slice(2);
  let list = { $tag: "Nil" };
  for (let i = args.length - 1; i >= 0; i--) {
    const raw = Buffer.from(args[i], "utf8").toString("latin1");
    list = { $tag: "Cons", _0: $box([raw, list]) };
  }
  return list;
}

function $exit(code) {
  if (code < 0n || code > 255n) {
    $writeFd(
      2,
      "Error: exit " + code.toString() + ": the exit code must be in 0..255\n"
    );
    $process.exit(1);
  }
  if ($runningTests) $testMarker("exit");
  $process.exit(Number(code));
}

const $extIndex = Object.create(null);
const $EXT_DUP = Symbol("dup");

function $registerExterns(mods) {
  for (let i = 0; i < mods.length; i++) {
    const mod = mods[i];
    const keys = Object.keys(mod);
    for (let j = 0; j < keys.length; j++) {
      const k = keys[j];
      if (Object.prototype.hasOwnProperty.call($extIndex, k)) {
        $extIndex[k] = $EXT_DUP;
      } else {
        $extIndex[k] = mod;
      }
    }
  }
}

function $getExt(sym) {
  if (Object.prototype.hasOwnProperty.call($extIndex, sym)) {
    const mod = $extIndex[sym];
    if (mod === $EXT_DUP) {
      $runtimeError("duplicate JS external export: " + sym);
    }
    return mod[sym];
  }
  const g = globalThis.__stag_externals;
  if (g != null && Object.prototype.hasOwnProperty.call(g, sym)) {
    return g[sym];
  }
  $runtimeError("missing JS external: " + sym);
}

function $runMain(fn) {
  try {
    return $run(fn());
  } catch (e) {
    if (e instanceof $Exn) {
      $writeFd(2, $formatUncaughtExn(e));
      $process.exit(2);
    }
    throw e;
  }
}

/* The protocol of c_runtime/stag_harness.c: markers, each after the offsets of
   stdout and stderr when it is written, to STAG_HOST_FD (stderr if unset). */
function $fdOffset(fd) {
  try {
    const st = $fs.fstatSync(fd);
    return st.isFile() ? st.size : -1;
  } catch (e) {
    return -1;
  }
}

/* Whether this is a test runner, whose host is told of the program's own
   exit. */
let $runningTests = false;

function $testMarker(text) {
  const host = Number($process.env.STAG_HOST_FD || "2");
  $writeFd(host, $fdOffset(1) + " " + $fdOffset(2) + " " + text + "\n");
}

function $engineFailure(e) {
  if (e instanceof RangeError && /call stack/.test(e.message)) {
    return "Stack overflow";
  }
  return e instanceof Error ? e.name + ": " + e.message : String(e);
}

/* The next [test I] command's index, read from STAG_COMMAND_FD (stdin if
   unset), or -1 at the end of the commands. */
function $nextTestIndex() {
  const fd = Number($process.env.STAG_COMMAND_FD || "0");
  const one = Buffer.allocUnsafe(1);
  for (;;) {
    const bytes = [];
    for (;;) {
      let n;
      try {
        n = $fs.readSync(fd, one, 0, 1, null);
      } catch (err) {
        if (err && (err.code === "EAGAIN" || err.code === "EINTR")) continue;
        if (err && err.code === "EOF") {
          n = 0;
        } else {
          throw err;
        }
      }
      if (n === 0) {
        if (bytes.length === 0) return -1;
        break;
      }
      if (one[0] === 0x0a) break;
      bytes.push(one[0]);
    }
    const match = /^test (\d+)$/.exec(Buffer.from(bytes).toString("latin1"));
    if (match !== null) return Number(match[1]);
    $writeFd(Number($process.env.STAG_HOST_FD || "2"), "error malformed command\n");
  }
}

function $runTests(main, tests) {
  $runningTests = true;
  $runMain(main);
  $testMarker("ready");
  for (;;) {
    const i = $nextTestIndex();
    if (i < 0) break;
    if (i >= tests.length) {
      $testMarker("unknown");
      continue;
    }
    $testMarker("start " + i);
    try {
      $run(tests[i]());
    } catch (e) {
      if (e instanceof $Exn) {
        $testMarker("exn " + i + " - - " + $formatExnBrief(e));
        continue;
      }
      /* The engine failed (as a native runner crashes): said without its
         stack, which names temporary files. */
      $writeFd(2, $engineFailure(e) + "\n");
      $process.exit(70);
    }
    $testMarker("end " + i);
  }
  $testMarker("done");
}|}
;;

let prelude_stmts ~extern_imports =
  let builtin_imports =
    [ Stmt.Import_namespace { alias = Ident.of_string "$fs"; from = "node:fs" }
    ; Stmt.Import_namespace
        { alias = Ident.of_string "$process"; from = "node:process" }
    ]
  in
  let ext_aliases =
    List.mapi extern_imports ~f:(fun i from ->
      let alias = Ident.of_string (sprintf "$ext%d" i) in
      alias, Stmt.Import_namespace { alias; from })
  in
  let ext_imports = List.map ext_aliases ~f:snd in
  let ext_register =
    match ext_aliases with
    | [] -> []
    | _ ->
      [ Stmt.Expr
          (Expr.Call
             ( Expr.Ident (Ident.of_string "$registerExterns")
             , [ Expr.Array
                   (List.map ext_aliases ~f:(fun (alias, _) -> Expr.Ident alias))
               ] ))
      ]
  in
  let builtin_exn_defs =
    List.map builtin_exns ~f:(fun (canon, ident, display_name) ->
      Stmt.Const
        ( Ident.of_string ident
        , Expr.Call
            ( Expr.Ident "$staticExnTag"
            , [ Expr.String (Canonical_name.to_string canon)
              ; Expr.String display_name
              ] ) ))
  in
  builtin_imports
  @ ext_imports
  @ [ Stmt.Raw exn_and_fatal_js ]
  @ builtin_exn_defs
  @ [ Stmt.Raw core_runtime_js ]
  @ ext_register
;;

let prelude ~extern_imports =
  Js_print.program_to_string (prelude_stmts ~extern_imports)
;;
