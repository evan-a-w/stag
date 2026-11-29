Core unit and stress tests for libstag_rt.a:

  $ ./test_rt.exe
  headers: ok
  heap & interior ptrs: ok
  gc & invariants: ok
  data stack: ok
  shadow stack: ok
  exceptions: ok
  primitives: ok
  multi-instance: ok
  handles: ok
  static data: ok
  extra roots: ok
  shadow indexed access: ok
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
