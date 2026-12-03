A [let mut] is assigned, by generated code or a substitution, only where every
path to it is mutable: through an alias of a hidden module, or a view, the
signature's [val] makes it immutable.

  $ cat > erased.stag <<'X'
  > module A : sig
  >   module N : sig val c : int  val q : <unit>{}  val get : unit -> int end
  > end = struct
  >   module M = struct let mut c = 10  let q = .< c <- 1 >.  let get _ = c end
  >   module N = M
  > end
  > let rc _ = match Stag.Code.erase A.N.q with Stag.Expr.Assign *(r, _) -> r | _ -> raise (Failure "x")
  > let set _ = .~(Stag.Expr.Assign (Ptr.make (rc (), Stag.Expr.int 999)))
  > let main = set (); print_int (A.N.get ()); print_endline ""
  > X
  $ stag run erased.stag 2>&1 | grep -E '^(Error|[0-9]+$)'
  Error: In the expression this splice gave: The variable <Erased.A.M.c via Erased.A.N> is not mutable outside its module: its signature has [val], not [val mut]

  $ cat > erased_code.stag <<'X'
  > module A : sig
  >   module N : sig val c : int  val q : <unit>{}  val get : unit -> int end
  > end = struct
  >   module M = struct let mut c = 10  let q = .< c <- 1 >.  let get _ = c end
  >   module N = M
  > end
  > let set _ = .~(Stag.Code.erase A.N.q)
  > let main = set (); print_int (A.N.get ()); print_endline ""
  > X
  $ stag run erased_code.stag 2>&1 | grep -E '^(Error|[0-9]+$)'
  Error: In the expression this splice gave: The variable <Erased_code.A.M.c via Erased_code.A.N> is not mutable outside its module: its signature has [val], not [val mut]

  $ cat > substituted.stag <<'X'
  > module A : sig
  >   module N : sig val c : int  val get : unit -> int end
  > end = struct
  >   module M = struct let mut c = 10  let get _ = c end
  >   module N = M
  > end
  > let q = .< x <- 999 >.
  > let set _ = .~q.{x = A.N.c}
  > let main = set (); print_int (A.N.get ()); print_endline ""
  > X
  $ stag run substituted.stag 2>&1 | grep -E '^(Error|[0-9]+$)'
  Error: The spliced code assigns x (its context has x : mut ...), so it must be provided by a variable bound by [let mut] or a mutable toplevel

  $ cat > view.stag <<'X'
  > module A : sig
  >   module N : sig val c : int  val get : unit -> int end
  >   module V : sig val c : int end
  > end = struct
  >   module M = struct let mut c = 10  let get _ = c end
  >   module N = M
  >   module V : sig val c : int end = M
  > end
  > let q = .< x <- 999 >.
  > let set _ = .~q.{x = A.V.c}
  > X
  $ stag check view.stag 2>&1 | grep -E '^(Error|[0-9]+$)'
  Error: The spliced code assigns x (its context has x : mut ...), so it must be provided by a variable bound by [let mut] or a mutable toplevel

At check time, for code run by [Stag.Code.run] too.

  $ cat > run.stag <<'X'
  > module M : sig val c : int  val get : unit -> int end = struct let mut c = 10  let get _ = c end
  > let q = .< x <- 999 >.
  > let set _ = Stag.Code.run .< .~q.{x = M.c} >.
  > let main = set (); print_int (M.get ()); print_endline ""
  > X
  $ stag check run.stag 2>&1 | grep -E '^(Error|[0-9]+$)'
  Error: The spliced code assigns x (its context has x : mut ...), so it must be provided by a variable bound by [let mut] or a mutable toplevel

A [val mut] can be assigned.

  $ cat > mutable.stag <<'X'
  > module M : sig val mut c : int  val get : unit -> int  val q : <unit>{} end = struct
  >   let mut c = 10  let get _ = c  let q = .< c <- 5 >.
  > end
  > let x = .< y <- 999 >.
  > let set _ = .~x.{y = M.c}
  > let set2 _ = .~(Stag.Code.erase M.q)
  > let main = set (); print_int (M.get ()); set2 (); print_int (M.get ()); print_endline ""
  > X
  $ stag run mutable.stag 2>&1 | grep -E '^(Error|[0-9]+$)'
  9995

