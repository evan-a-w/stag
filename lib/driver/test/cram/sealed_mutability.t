A [let mut] is assigned, by raw erased syntax or a substitution, only where
every path to it is mutable: through an alias of a hidden module, or a view,
the signature's [val] makes it immutable. Erasing a sealed module's quote from
outside produces an opaque [Stag.Expr.Sealed] expression, so its private
mutable ref cannot be extracted to assign arbitrary values, while splicing the
sealed expression runs only the encapsulated code the module exported.

  $ cat > erased.stag <<'X'
  > module A : sig
  >   module N : sig val c : int  val q : <unit>{}  val erased_q : unit -> Stag.Expr.t  val get : unit -> int end
  > end = struct
  >   module M = struct let mut c = 10  let q = .< c <- 1 >.  let erased_q _ = Stag.Code.erase q  let get _ = c end
  >   module N = M
  > end
  > let rc _ = match A.N.erased_q () with Stag.Expr.Assign *(r, _) -> r | _ -> raise (Failure "x")
  > let set _ = .~(Stag.Expr.Assign (Ptr.make (rc (), Stag.Expr.int 999)))
  > let main = set (); print_int (A.N.get ()); print_endline ""
  > X
  $ stag run erased.stag 2>&1 | grep -E '^(Error|[0-9]+$)'
  Error: In the expression this splice gave: The variable <Erased.A.M.c> is not mutable outside its module: its signature has [val], not [val mut]

  $ cat > erased_code.stag <<'X'
  > module A : sig
  >   module N : sig val c : int  val q : <unit>{}  val erased_q : unit -> Stag.Expr.t  val get : unit -> int end
  > end = struct
  >   module M = struct let mut c = 10  let q = .< c <- 1 >.  let erased_q _ = Stag.Code.erase q  let get _ = c end
  >   module N = M
  > end
  > let set _ = .~(A.N.erased_q ())
  > let main = set (); print_int (A.N.get ()); print_endline ""
  > X
  $ stag run erased_code.stag 2>&1 | grep -E '^(Error|[0-9]+$)'
  Error: In the expression this splice gave: The variable <Erased_code.A.M.c> is not mutable outside its module: its signature has [val], not [val mut]

  $ cat > erased_outside_sealed.stag <<'X'
  > module A : sig
  >   module N : sig val c : int  val q : <unit>{}  val get : unit -> int end
  > end = struct
  >   module M = struct let mut c = 10  let q = .< c <- 1 >.  let get _ = c end
  >   module N = M
  > end
  > let is_sealed = match Stag.Code.erase A.N.q with Stag.Expr.Sealed _ -> true | _ -> false
  > let set _ = .~(Stag.Code.erase A.N.q)
  > let main = print_string (match is_sealed with | true -> "true" | false -> "false"); print_string " "; set (); print_int (A.N.get ()); print_endline ""
  > X
  $ stag run erased_outside_sealed.stag
  true 1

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

