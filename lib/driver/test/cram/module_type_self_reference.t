A module type isn't recursive: its own name in it is the enclosing module's,
as in OCaml. This used to loop forever, so each command has a timeout.

  $ cat > a.stag <<'X'
  > module type S = sig val x : int end
  > module B = struct module type S = S end
  > module C : B.S = struct let y = 1 end
  > X
  $ timeout 20 stag check a.stag 2>&1 | grep Error
  Error: The value x of the signature is not defined by the module

Through a .stagi, nested in a signature: it terminates. (A .stagi's module
types can't yet name the interface's other module types, so these are
unbound.)

  $ touch stag-project
  $ mkdir lib bin
  $ echo '(library (name lib))' > lib/stag
  $ echo '(executable (name main) (libraries lib))' > bin/stag
  $ cat > lib/m.stag <<'X'
  > module type S = sig val x : int end
  > module B = struct
  >   module type S = S
  >   module type T = sig module type S = S include S end
  > end
  > X
  $ cat > lib/m.stagi <<'X'
  > module type S = sig val x : int end
  > module B : sig
  >   module type S = S
  >   module type T = sig module type S = S include S end
  > end
  > X
  $ cat > bin/main.stag <<'X'
  > module D : Lib.M.B.S = struct let x = 2 end
  > let main = print_int D.x
  > X
  $ timeout 60 stag-build build 2>&1 | grep Error
  Error: The module type S does not match its declaration in the signature
  Error: Unbound module type S
  Error: The module type T does not match its declaration in the signature
  Error: Unbound module type S
  Error: Unbound module type S
