Compile and run a single-file Stag program to JS (default output a.mjs) and
with CLI arguments via -o:

  $ cat > hello.stag <<'EOF'
  > let print_args xs =
  >   match xs with
  >   | Nil -> ()
  >   | Cons b ->
  >     match b.* with
  >     | (x, rest) ->
  >       print_endline x;
  >       print_args rest
  > 
  > let _ =
  >   print_endline "hello js";
  >   print_args (argv ())
  > EOF
  $ stag compile --target=js hello.stag
  $ node a.mjs
  hello js
  $ stag compile --target=js hello.stag -o out.mjs
  $ node out.mjs arg1 "arg two"
  hello js
  arg1
  arg two

Multi-file compilation to JS:

  $ cat > math.stag <<'EOF'
  > let square x = Int.mul x x
  > EOF
  $ cat > app.stag <<'EOF'
  > let _ =
  >   print_endline (Int.to_string (Math.square 12))
  > EOF
  $ stag compile --target=js math.stag app.stag -o app.mjs
  $ node app.mjs
  144

[@@js] externals via --js-extern (same directory and nested output directory,
plus repeatable --js-extern):

  $ cat > ext1.mjs <<'EOF'
  > export function shout(s) {
  >   return s.toUpperCase() + "!";
  > }
  > EOF
  $ cat > ext2.mjs <<'EOF'
  > export function scale(n) {
  >   return n * 10n;
  > }
  > EOF
  $ cat > use_ext.stag <<'EOF'
  > external shout : string -> string = "shout" [@@js]
  > external scale : int -> int = "scale" [@@js]
  > let _ =
  >   print_endline (shout "stag");
  >   print_endline (Int.to_string (scale 7))
  > EOF
  $ stag compile --target=js --js-extern ext1.mjs --js-extern=ext2.mjs use_ext.stag -o use_ext.mjs
  $ node use_ext.mjs
  STAG!
  70
  $ mkdir -p dist/nested
  $ stag compile --target=js --js-extern ext1.mjs --js-extern ext2.mjs use_ext.stag -o dist/nested/use_ext.mjs
  $ node dist/nested/use_ext.mjs
  STAG!
  70

Invalid flag combinations are rejected with exit code 2:

  $ stag compile --target=js -c hello.stag
  Error: -c can't be used with --target=js
  [2]
  $ stag compile --target=js --freestanding hello.stag
  Error: --freestanding can't be used with --target=js
  [2]
  $ stag compile --target=js --emit-llvm hello.ll hello.stag
  Error: --emit-llvm can't be used with --target=js
  [2]
  $ stag compile --target=js --emit-llvm=hello.ll hello.stag
  Error: --emit-llvm can't be used with --target=js
  [2]
  $ stag compile --target=js --runtime=c hello.stag
  Error: --runtime can't be used with --target=js
  [2]
  $ stag compile --target=js --runtime-codegen hello.stag
  Error: --runtime-codegen can't be used with --target=js
  [2]
  $ stag compile --target=js -O 2 hello.stag
  Error: -O can't be used with --target=js
  [2]
  $ stag compile --target=native --js-extern ext1.mjs hello.stag
  Error: --js-extern can't be used with --target=native
  [2]
  $ stag compile --js-extern ext1.mjs hello.stag
  Error: --js-extern can't be used with --target=native
  [2]

C externals are rejected cleanly when compiling to JS:

  $ cat > c_ext.stag <<'EOF'
  > external c_abs : int -> int = "labs"
  > let _ = print_endline (Int.to_string (c_abs (-5)))
  > EOF
  $ stag compile --target=js c_ext.stag -o c_ext.mjs
  Error: C external "labs" is not supported by the JS backend
  [1]

Multi-library stag-build project compiled with stag-build compile --target=js
(transitive (js_externals ...) + CLI --js-extern + Core.Sexp macro derive +
coroutines + CLI argv):

  $ mkdir -p proj/lib/host proj/lib/worker proj/bin proj/out
  $ touch proj/stag-project

  $ cat > proj/lib/host/stag <<'EOF'
  > (library
  >  (name hostlib)
  >  (js_externals host.mjs))
  > EOF
  $ cat > proj/lib/host/host.mjs <<'EOF'
  > export function decorate(prefix, s) {
  >   return "[" + prefix + ":" + s + "]";
  > }
  > EOF
  $ cat > proj/lib/host/api.stag <<'EOF'
  > external decorate : string -> string -> string = "decorate" [@@js]
  > 
  > type%apply.Core.Sexp.derive_decl level = Low | High
  > type%apply.Core.Sexp.derive_decl entry =
  >   { label : string
  >   ; value : int
  >   ; level : level
  >   }
  > 
  > let format_entry e =
  >   decorate "js" (Core.Sexp_printer.to_string (sexp_of_entry e))
  > EOF

  $ cat > proj/lib/worker/stag <<'EOF'
  > (library
  >  (name worker)
  >  (libraries hostlib))
  > EOF
  $ cat > proj/lib/worker/gen.stag <<'EOF'
  > let make_stream n = fun (prefix : string) =>
  >   let loop i =
  >     match Int.lt i n with
  >     | true ->
  >       let lvl =
  >         match Int.equal (Int.rem i 2) 0 with
  >         | true -> Hostlib.Api.Low
  >         | false -> Hostlib.Api.High
  >       in
  >       let e =
  >         { Hostlib.Api.label = String.append prefix (Int.to_string i)
  >         ; value = Int.mul i 10
  >         ; level = lvl
  >         }
  >       in
  >       let _ = yield (Hostlib.Api.format_entry e) in
  >       loop (Int.add i 1)
  >     | false -> i
  >   in
  >   loop 0
  > EOF

  $ cat > proj/bin/stag <<'EOF'
  > (executable
  >  (name demo)
  >  (libraries worker hostlib))
  > EOF
  $ cat > proj/extra.mjs <<'EOF'
  > export function banner(s) {
  >   return "=== " + s + " ===";
  > }
  > EOF
  $ cat > proj/bin/main.stag <<'EOF'
  > external banner : string -> string = "banner" [@@js]
  > 
  > let _ =
  >   let args = argv () in
  >   let tag =
  >     match args with
  >     | Nil -> "default"
  >     | Cons b ->
  >       match b.* with
  >       | (first, _) -> first
  >   in
  >   print_endline (banner tag);
  >   let mut c = Worker.Gen.make_stream 3 in
  >   let drain (_ : unit) =
  >     match resume (&c) tag with
  >     | Yield line ->
  >       print_endline line;
  >       drain ()
  >     | Return count ->
  >       print_endline (String.append "done:" (Int.to_string count))
  >   in
  >   drain ();
  >   let sample =
  >     { Hostlib.Api.label = tag; value = 42; level = Hostlib.Api.High }
  >   in
  >   let txt = Core.Sexp_printer.to_string (Hostlib.Api.sexp_of_entry sample) in
  >   match Core.Sexp_parser.one txt with
  >   | Error _ -> print_endline "parse_error"
  >   | Ok parsed ->
  >     match Hostlib.Api.entry_of_sexp parsed with
  >     | Error _ -> print_endline "decode_error"
  >     | Ok decoded ->
  >       print_endline
  >         (String.append
  >            "roundtrip:"
  >            (String.append decoded.label (Int.to_string decoded.value)))
  > EOF

  $ (cd proj && stag-build compile demo --target=js --js-extern extra.mjs)
  $ node proj/demo.mjs item
  === item ===
  [js:((label item0)(value 0)(level Low))]
  [js:((label item1)(value 10)(level High))]
  [js:((label item2)(value 20)(level Low))]
  done:3
  roundtrip:item42

Compile from a nested output directory (verifying relative ESM import paths
from both stanza js_externals and CLI --js-extern):

  $ (cd proj && stag-build compile demo --target=js -o out/demo_nested.mjs --js-extern=extra.mjs)
  $ node proj/out/demo_nested.mjs run2
  === run2 ===
  [js:((label run20)(value 0)(level Low))]
  [js:((label run21)(value 10)(level High))]
  [js:((label run22)(value 20)(level Low))]
  done:3
  roundtrip:run242

stag-build compile error handling and native compilation:

  $ (cd proj && stag-build compile hostlib --target=js)
  Error: hostlib is a library, not an executable
  [1]
  $ (cd proj && stag-build compile missing --target=js)
  Error: Unknown executable missing
  [1]
  $ (cd proj && stag-build compile demo --target=native --js-extern extra.mjs)
  Error: --js-extern can't be used with --target=native
  [2]

  $ mkdir -p proj/native_bin
  $ cat > proj/native_bin/stag <<'EOF'
  > (executable (name native_app))
  > EOF
  $ cat > proj/native_bin/main.stag <<'EOF'
  > let _ = print_endline "hello from stag-build native"
  > EOF
  $ (cd proj && stag-build compile native_app)
  $ proj/native_app
  hello from stag-build native
