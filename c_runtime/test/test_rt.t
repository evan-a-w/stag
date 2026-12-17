Core unit and stress tests for libstag_rt.a:

  $ ./test_rt.exe
  headers: ok
  heap & interior ptrs: ok
  gc & invariants: ok
  data stack: ok
  shadow stack: ok
  compiled shadow frames: ok
  exceptions: ok
  primitives: ok
  multi-instance: ok
  handles: ok
  static data: ok
  extra roots: ok
  shadow indexed access: ok
  quote build & erase: ok
  quote gc stress & finalizers: ok
  quote viewpoint erase: ok
  capture root pool & exn abi: ok
  mixed layout gc: ok
  all c_runtime tests passed

argv () returns program arguments excluding argv[0]:

  $ ./test_rt.exe --mode argv a "b c" -flag
  a,b c,-flag
  $ ./test_rt.exe --mode argv
  

read_line strips \n and \r\n, keeping a lone \r at EOF:

  $ printf 'one\ntwo\nno newline' | ./test_rt.exe --mode readline
  | one
  | two
  | no newline
  $ ./test_rt.exe --mode readline < /dev/null
  $ printf 'crlf\r\nmid\rdle\r\nend\r' | ./test_rt.exe --mode readline-escaped
  | crlf
  | mid\rdle
  | end\r

read_all_stdin reads the rest of stdin after read_line:

  $ printf 'a\nb\nc\n' | ./test_rt.exe --mode readall
  a
  rest: b
  c

prerr_endline flushes stdout before writing stderr:

  $ ./test_rt.exe --mode prerr 2>&1
  out err
  out again

stag_exit flushes stdout and checks exit code range 0..255:

  $ ./test_rt.exe --mode exit 3
  unterminated
  [3]
  $ ./test_rt.exe --mode exit 256 2>&1
  unterminatedError: exit 256: the exit code must be in 0..255
  [1]
  $ ./test_rt.exe --mode exit -1 2>&1
  unterminatedError: exit -1: the exit code must be in 0..255
  [1]
  $ ./test_rt.exe --mode exit 0 >&-
  Error: Writing to stdout failed: Bad file descriptor
  [1]
  $ ./test_rt.exe --mode exit 3 >&-
  Error: Writing to stdout failed: Bad file descriptor
  [3]

Stream write/flush errors raise Sys_error with bare strerror(errno):

  $ ./test_rt.exe --mode catch-prerr 2>&-
  Bad file descriptor
  [5]

Uncaught exceptions flush stdout, format to stderr, and exit with code 2:

  $ ./test_rt.exe --mode uncaught-unit 2>&1
  before:Uncaught exception Division_by_zero
  [2]
  $ ./test_rt.exe --mode uncaught-str 2>&1
  before:Uncaught exception Failure "oops\n\"quoted\""
  [2]
  $ ./test_rt.exe --mode uncaught-custom 2>&1
  Uncaught exception My_custom_exn "custom payload"
  [2]
  $ ./test_rt.exe --mode uncaught-out-of-order
  Uncaught exception Mod_a_exn_0
  Uncaught exception Mod_a_exn_1
  Uncaught exception Mod_b_exn_0
  Uncaught exception Mod_b_exn_1
  $ ./test_rt.exe --mode uncaught-nonstring 2>&1
  Uncaught exception Failure
  [2]
  $ ./test_rt.exe --mode uncaught-interior-heap 2>&1
  Uncaught exception Failure
  [2]
  $ ./test_rt.exe --mode uncaught-interior-static 2>&1
  Uncaught exception Failure
  [2]
  $ ./test_rt.exe --mode uncaught-foreign 2>&1
  Uncaught exception Failure
  [2]
  $ ./test_rt.exe --mode uncaught-static-str 2>&1
  Uncaught exception Failure "static msg"
  [2]
  $ ./test_rt.exe --mode uncaught-empty-str 2>&1
  Uncaught exception Failure ""
  [2]

Fatal runtime errors:

  $ ./test_rt.exe --mode match-failure 2>&1
  Fatal error: match failure at foo.stag:10
  [2]
  $ ./test_rt.exe --mode reached-error 2>&1
  Fatal error: reached unreachable code at bar.stag:20
  [2]
  $ ./test_rt.exe --mode runtime-error-loc 2>&1
  Fatal error: foo.stag:42: custom failure
  [2]
  $ ./test_rt.exe --mode runtime-error-noloc 2>&1
  Fatal error: bare failure
  [2]
  $ ./test_rt.exe --mode erase-reached-expr 2>&1
  Fatal error: reached unreachable code at err.stag:1
  [2]
  $ ./test_rt.exe --mode erase-reached-pat 2>&1
  Fatal error: reached unreachable code at err.stag:2
  [2]
  $ ./test_rt.exe --mode erase-unbound-local 2>&1
  Fatal error: err.stag:3: Stag.Code.erase: the code embeds k, a local from outside it, which nothing names where the code is spliced
  [2]
  $ ./test_rt.exe --mode erase-inexpressible-intrinsic 2>&1
  Fatal error: err.stag:4: Stag.Code.erase: ("intrinsics are named only in the prelude, which quotes none" (intrinsic Raise))
  [2]
  $ ./test_rt.exe --mode erase-external 2>&1
  Fatal error: err.stag:5: Stag.Code.erase: ("An external is not code" (symbol strlen))
  [2]

The runtime built with -DSTAG_RT_DEBUG passes the same tests:

  $ ./test_rt_debug.exe | tail -1
  all c_runtime tests passed

A frame compiled code pushed with a corrupt descriptor is caught when the GC
scans it, in both builds:

  $ ./test_rt.exe --mode bad-compiled-frame 2>&1 | grep -o 'shadow stack frame.*: .*' | sed 's/0x[0-9a-f]*/ADDR/'
  shadow stack frame ADDR: invalid block kind
  $ ./test_rt_debug.exe --mode bad-compiled-frame 2>&1 | grep -o 'shadow stack frame.*: .*' | sed 's/0x[0-9a-f]*/ADDR/'
  shadow stack frame ADDR: invalid block kind

The debug build also checks the headers compiled code allocates with:

  $ ./test_rt_debug.exe --mode bad-compiled-alloc 2>&1 | grep -o 'stag_rt_gc_alloc: .*'
  stag_rt_gc_alloc: invalid block kind
