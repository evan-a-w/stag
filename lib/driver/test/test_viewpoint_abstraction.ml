open! Import

let show source =
  match Mode_helpers.signature source with
  | Ok signature -> print_string signature
  | Error errors -> List.iter errors ~f:print_endline
;;

let check_files files =
  let files =
    List.map files ~f:(fun (path, contents) -> { Source_file.path; contents })
  in
  Driver.check_files ~interpreter:Treewalk.interpreter files
  |> Result.map_error ~f:(fun errors ->
    List.map errors ~f:(fun error ->
      Diagnostic.to_string_hum
        ~contents:(fun path ->
          List.find_map files ~f:(fun (file : Source_file.t) ->
            Option.some_if (String.equal file.path path) file.contents))
        (Diagnostic.of_driver_error error)))
;;

let%expect_test "sealed abstract type does not cross locality outside its seal" =
  show
    {|
module M : sig
  type t
  val mk : int @ local -> t @ local
end = struct
  type t = int
  let mk x = x
end
let escape (u : unit) : M.t @ global = let x @ local = M.mk 42 in x
|};
  [%expect
    {|
    This is local, because it is annotated local (at t.stag:9:47-52), then x is used (at t.stag:9:66-67), but must be at most regional, because the function returns it, ending its region (return it with [exclave_] instead) (at t.stag:9:39-67)
    This is local, because it is annotated local (at t.stag:9:47-52), then x is used (at t.stag:9:66-67), then the function returns it (at t.stag:9:39-67), but must be at most global, because it is annotated global (at t.stag:9:30-36)
    |}]
;;

let%expect_test "sealed abstract nominal type crosses locality inside its \
                 module, not outside"
  =
  show
    {|
module M : sig
  type t
  val mk : int @ local -> t @ local
  val inside_ok : t @ local -> t @ global
end = struct
  type t = { a : int }
  let mk a = { a = a }
  let inside_ok (x : t @ local) : t @ global = x
end
let ok = M.inside_ok (M.mk 1)
|};
  [%expect
    {|
    module M : sig
      type t
      val mk : int @ local -> t @ local
      val inside_ok : t @ local -> t
    end
    val ok : M.t
    |}];
  show
    {|
module M : sig
  type t
  val mk : int @ local -> t @ local
  val inside_ok : t @ local -> t @ global
end = struct
  type t = { a : int }
  let mk a = { a = a }
  let inside_ok (x : t @ local) : t @ global = x
end
let escape (x : M.t @ local) : M.t @ global = x
|};
  [%expect
    {| This is local, because it is annotated local (at t.stag:11:22-27), then x is passed to the function (at t.stag:11:46-47), then x is used (at t.stag:11:46-47), then the function returns it (at t.stag:11:46-47), but must be at most global, because it is annotated global (at t.stag:11:37-43) |}]
;;

let%expect_test "transparent wrapper and signature manifest around sealed \
                 abstract type do not cross locality"
  =
  show
    {|
module M : sig
  type t
  val mk : int @ local -> t @ local
end = struct
  type t = int
  let mk x = x
end
type u = { x : M.t }
let escape (u : unit) : u @ global =
  let v @ local = { x = M.mk 42 } in
  v
|};
  [%expect
    {|
    This is local, because it is annotated local (at t.stag:11:10-15), then v is used (at t.stag:12:2-3), but must be at most regional, because the function returns it, ending its region (return it with [exclave_] instead) (at t.stag:11:2-12:3)
    This is local, because it is annotated local (at t.stag:11:10-15), then v is used (at t.stag:12:2-3), then the function returns it (at t.stag:11:2-12:3), but must be at most global, because it is annotated global (at t.stag:10:28-34)
    |}];
  show
    {|
module M : sig
  type a
  type b = a
  val mk : int @ local -> b @ local
end = struct
  type a = int
  type b = a
  let mk x = x
end
let escape (u : unit) : M.b @ global = let x @ local = M.mk 42 in x
|};
  [%expect
    {|
    This is local, because it is annotated local (at t.stag:11:47-52), then x is used (at t.stag:11:66-67), but must be at most regional, because the function returns it, ending its region (return it with [exclave_] instead) (at t.stag:11:39-67)
    This is local, because it is annotated local (at t.stag:11:47-52), then x is used (at t.stag:11:66-67), then the function returns it (at t.stag:11:39-67), but must be at most global, because it is annotated global (at t.stag:11:30-36)
    |}];
  show
    {|
module M : sig
  type t
  val mk : int -> t
end = struct
  type t = int
  let mk x = x
end
let need_pf (x : 'a with 'a : pointer_free) = x
let bad (u : unit) = need_pf (M.mk 42)
|};
  [%expect
    {| This type has pointers, because its type turned out to be M.t, which has pointers (at t.stag:10:29-38), but must be pointer-free, because it is annotated 'a : pointer_free (at t.stag:9:17-42) |}]
;;

let%expect_test "sealed abstract type does not leak variance outside its seal" =
  show
    {|
module M : sig
  type t['a]
  val mk : 'a -> t['a]
end = struct
  type t['a] = 'a
  let mk x = x
end
module N : sig
  val f : M.t[ptr[int] @ local -> unit] -> M.t[ptr[int] @ global -> unit]
end = struct
  let f (x : M.t[ptr[int] @ local -> unit]) = x
end
|};
  [%expect
    {| The value f has type M.t[ptr[int] @ local -> unit] -> M.t[ptr[int] @ local -> unit], which is not as general as the type M.t[ptr[int] @ local -> unit] -> M.t[ptr[int] -> unit] of the signature |}];
  (* Inside M, a covariant nominal type keeps its covariance, while outside M it
     and transparent wrappers / manifest aliases around it are invariant. *)
  show
    {|
module M : sig
  type t['a]
  val up : t[ptr[int] @ local -> unit] -> t[ptr[int] @ global -> unit]
end = struct
  type t['a] = Wrap of 'a
  let up (x : t[ptr[int] @ local -> unit]) : t[ptr[int] @ global -> unit] = x
end
|};
  [%expect
    {|
    module M : sig
      type t['a]
      val up : t[ptr[int] @ local -> unit] -> t[ptr[int] -> unit]
    end
    |}];
  show
    {|
module M : sig
  type t['a]
  val up : t[ptr[int] @ local -> unit] -> t[ptr[int] @ global -> unit]
end = struct
  type t['a] = Wrap of 'a
  let up (x : t[ptr[int] @ local -> unit]) : t[ptr[int] @ global -> unit] = x
end
type u['a] = { x : M.t['a] }
module N : sig
  val f : u[ptr[int] @ local -> unit] -> u[ptr[int] @ global -> unit]
end = struct
  let f (x : u[ptr[int] @ local -> unit]) = x
end
|};
  [%expect
    {| The value f has type u[ptr[int] @ local -> unit] -> u[ptr[int] @ local -> unit], which is not as general as the type u[ptr[int] @ local -> unit] -> u[ptr[int] -> unit] of the signature |}];
  show
    {|
module M : sig
  type a['a]
  type b['a] = a['a]
end = struct
  type a['a] = Wrap of 'a
  type b['a] = a['a]
end
module N : sig
  val f : M.b[ptr[int] @ local -> unit] -> M.b[ptr[int] @ global -> unit]
end = struct
  let f (x : M.b[ptr[int] @ local -> unit]) = x
end
|};
  [%expect
    {| The value f has type M.a[ptr[int] @ local -> unit] -> M.a[ptr[int] @ local -> unit], which is not as general as the type M.a[ptr[int] @ local -> unit] -> M.a[ptr[int] -> unit] of the signature |}]
;;

let%expect_test "sealed abstract type does not cross read_only outside its seal"
  =
  (* Inside M, a type reaching no cell crosses read_only; outside M it does not. *)
  show
    {|
module M : sig
  type t
  val inside_ok : t @ read_only -> t @ writable
end = struct
  type t = { s : string }
  let inside_ok (x : t @ read_only) : t @ writable = x
end
|};
  [%expect
    {|
    module M : sig
      type t
      val inside_ok : t @ read_only -> t
    end
    |}];
  show
    {|
module M : sig
  type t
end = struct
  type t = int
end
let escape (x : M.t @ read_only) : M.t @ writable = x
|};
  [%expect
    {| This is read_only, because it is annotated read_only (at t.stag:7:22-31), then x is passed to the function (at t.stag:7:52-53), then x is used (at t.stag:7:52-53), then the function returns it (at t.stag:7:52-53), but must be at most writable, because it is annotated writable (at t.stag:7:41-49) |}];
  show
    {|
module M : sig
  type t
end = struct
  type t = { a : int }
end
type u = { x : M.t }
let escape (r : u @ read_only) : u @ writable = r
|};
  [%expect
    {| This is read_only, because it is annotated read_only (at t.stag:8:20-29), then r is passed to the function (at t.stag:8:48-49), then r is used (at t.stag:8:48-49), then the function returns it (at t.stag:8:48-49), but must be at most writable, because it is annotated writable (at t.stag:8:37-45) |}];
  show
    {|
module M : sig
  type a
  type b = a
end = struct
  type a = { a : int }
  type b = a
end
let escape (x : M.b @ read_only) : M.b @ writable = x
|};
  [%expect
    {| This is read_only, because it is annotated read_only (at t.stag:9:22-31), then x is passed to the function (at t.stag:9:52-53), then x is used (at t.stag:9:52-53), then the function returns it (at t.stag:9:52-53), but must be at most writable, because it is annotated writable (at t.stag:9:41-49) |}]
;;

let%expect_test "print-interface preserves read_only on sealed functor and \
                 instance abstract types"
  =
  let m_stag =
    {|
module type S = sig type t end
module F (X : S) : sig
  type u
  val use : u @ read_only -> int
  val x : u @@ read_only
end = struct
  type u = int
  let use (a : u @ read_only) : int = a
  let x : u = 42
end
module A = F(struct type t = int end)
|}
  in
  let interface =
    match check_files [ "m.stag", m_stag ] with
    | Error errors -> failwith (String.concat errors)
    | Ok driver ->
      Option.value_exn
        (Stag_driver.Interface_file.print (Driver.checked driver) ~path:[ "M" ])
  in
  print_string interface;
  (match
     check_files
       [ "m.stag", m_stag
       ; "m.stagi", interface
       ; "use.stag", "let f (r : M.A.u @ read_only) = M.A.use r\n"
       ]
   with
   | Ok (_ : Driver.t) -> print_endline "sealed and usable"
   | Error errors -> List.iter errors ~f:print_string);
  [%expect
    {|
    module type S = sig
      type t
    end
    module F (X : sig
      type t
    end) : sig
      type u
      val use : u @ read_only -> int
      val x : u @@ read_only
    end
    module A : sig
      type u
      val use : u @ read_only -> int
      val x : u @@ read_only
    end
    sealed and usable
    |}]
;;

let%expect_test "In_viewpoint preserves mode bounds, pointer_free bounds, and \
                 row/presence bounds on sealed_ty"
  =
  (* Mode bound on generalized sealed quote: local argument must be rejected. *)
  show
    {|
module M : sig
  val q : <string @ global -> string @ global>{}
end = struct
  let q = .< fun x -> x >.
end
let outer (u : unit) = .< .~(M.q) >.
let bad (s @ local) = (.~(outer ())) s
|};
  [%expect
    {| This is regional, because it is annotated local (at t.stag:8:13-18), then s is passed to the function (at t.stag:8:22-38), then s is used (at t.stag:8:37-38), then its type turned out to be string, which has pointers, then it is passed to a function (at t.stag:8:22-38), but must be at most global, because it is annotated global (at t.stag:3:20-26) |}];
  (* Constrained mode variable on generalized sealed quote: global ok, local
     rejected. *)
  show
    {|
module M : sig
  val q : <string @ 'm -> string @ 'm>{} with 'm <= global
end = struct
  let q = .< fun x -> x >.
end
let outer (u : unit) = .< .~(M.q) >.
let ok (s @ global) = (.~(outer ())) s
|};
  [%expect
    {|
    module M : sig
      val q : <string @ 'm0 -> string @ 'm0>{} with 'm0 <= global
    end
    val outer : unit @ _ -> <(string @ 'm2 -> string @ 'm2) @ 'm1>{..'a} @ 'm0 with nonportable gc <= 'm1 and 'm2 <= global and nonportable gc <= 'm0
    val ok : string @ 'm0 -> string @ 'm1 with 'm0 <= 'm1 and 'm0 <= global
    |}];
  show
    {|
module M : sig
  val q : <string @ 'm -> string @ 'm>{} with 'm <= global
end = struct
  let q = .< fun x -> x >.
end
let outer (u : unit) = .< .~(M.q) >.
let bad (s @ local) = (.~(outer ())) s
|};
  [%expect
    {| This is regional, because it is annotated local (at t.stag:8:13-18), then s is passed to the function (at t.stag:8:22-38), then s is used (at t.stag:8:37-38), then its type turned out to be string, which has pointers, then it is passed to a function (at t.stag:8:22-38), but must be at most global, because it is annotated 'm <= global (at t.stag:3:46-58) |}];
  (* pointer_free layout bound on generalized sealed quote: polymorphic at
     multiple pointer-free types (int and bool), rejected at string. *)
  show
    {|
module M : sig
  val q : <'a -> 'a>{} with 'a : pointer_free
end = struct
  let q = .< fun x -> x >.
end
let outer (u : unit) = .< .~(M.q) >.
let ok_int (u : unit) = (.~(outer ())) 42
let ok_bool (u : unit) = (.~(outer ())) true
|};
  [%expect
    {|
    module M : sig
      val q : <'a -> 'a>{} with 'a : pointer_free
    end
    val outer : unit @ _ -> <('a -> 'a) @ 'm1>{..'b} @ 'm0 with 'a : pointer_free and nonportable gc <= 'm1 and nonportable gc <= 'm0
    val ok_int : unit @ _ -> int @ _
    val ok_bool : unit @ _ -> bool @ _
    |}];
  show
    {|
module M : sig
  val q : <'a -> 'a>{} with 'a : pointer_free
end = struct
  let q = .< fun x -> x >.
end
let outer (u : unit) = .< .~(M.q) >.
let bad (u : unit) = (.~(outer ())) "hello"
|};
  [%expect
    {| This type has pointers, because its type turned out to be string, which has pointers (at t.stag:8:36-43), but must be pointer-free, because it is annotated 'a : pointer_free (at t.stag:3:10-45) |}];
  (* Row bound on generalized sealed quote: context bound must be preserved. *)
  show
    {|
module M : sig
  val q : <<int>{x?'p : immut int; ..'a} -> <int>{..'b}>{} where ..'a <= {..'b} except [x]
end = struct
  let q = .< fun c -> .< let x = 1 in .~c >. >.
end
let outer (u : unit) = .< .~(M.q) >.
let bad (c : <int>{y : int}) : <int>{} = (.~(outer ())) c
|};
  [%expect
    {|
    The row {} is incompatible with the row {`y : int}
    The label y is missing.
    |}];
  (* Presence bound on generalized sealed quote: 'a <= 'b must be preserved. *)
  show
    {|
module M : sig
  val q :
    <(<int>{m : mut?'a int} @ 'm0
      -> <int @ 'm2>{m : mut?'b int @ _ <- 'm3; ..'c} @ 'm1) @ _>{}
    where 'a <= 'b, 'a => assign(m : int @ global <= 'm3)
    with 'm0 <= 'm1 and 'm0 <= global and nonportable <= 'm2 and gc <= 'm1
end = struct
  let q = .< fun (c : <int>{m : mut?'a int}) -> .< let mut m = 0 in m <- 1; .~c >. >.
end
let outer (u : unit) = .< .~(M.q) >.
let ok (c : <int>{m : immut int}) : <int>{m : immut int} = (.~(outer ())) c
|};
  [%expect
    {|
    module M : sig
      val q : <(<int>{m : mut?'a int} @ 'm0 -> <int @ 'm2>{m : mut?'b int @ _ <- 'm3; ..'c} @ 'm1) @ _>{} where 'a <= 'b, 'a => assign(m : int @ global <= 'm3) with 'm0 <= 'm1 and 'm0 <= global and nonportable <= 'm2 and gc <= 'm1
    end
    val outer : unit @ _ -> <(<int>{m : mut?'a int} @ 'm1 -> <int @ 'm3>{m : mut?'b int @ _ <- 'm4; ..'c} @ 'm2) @ _>{..'d} @ 'm0 where 'a <= 'b, 'a => assign(m : int @ global <= 'm4) with 'm1 <= 'm2 and 'm1 <= global and nonportable <= 'm3 and gc <= 'm2 and nonportable gc <= 'm0
    val ok : <int>{m : immut int} @ 'm0 -> <int>{m : immut int} @ 'm1 with 'm0 <= 'm1 and 'm0 <= global and gc <= 'm1
    |}];
  show
    {|
module M : sig
  val q :
    <(<int>{m : mut?'a int} @ 'm0
      -> <int @ 'm2>{m : mut?'b int @ _ <- 'm3; ..'c} @ 'm1) @ _>{}
    where 'a <= 'b, 'a => assign(m : int @ global <= 'm3)
    with 'm0 <= 'm1 and 'm0 <= global and nonportable <= 'm2 and gc <= 'm1
end = struct
  let q = .< fun (c : <int>{m : mut?'a int}) -> .< let mut m = 0 in m <- 1; .~c >. >.
end
let outer (u : unit) = .< .~(M.q) >.
let bad (c : <int>{m : mut int}) : <int>{m : immut int} = (.~(outer ())) c
|};
  [%expect
    {|
    The row {m : mut int} is incompatible with the row {m : immut int}
    The code of one assigns m, which the other requires it not to.
    |}];
  (* Sealed abstract type in In_viewpoint stays abstract outside M. *)
  show
    {|
module M : sig
  type t
  val q : <t>{}
end = struct
  type t = int
  let q = .< 42 >.
end
let outer (u : unit) = .< .~(M.q) >.
let ok : M.t = .~(outer ())
|};
  [%expect
    {|
    module M : sig
      type t
      val q : <t>{}
    end
    val outer : unit @ _ -> <M.t @ 'm1>{..'a} @ 'm0 with nonportable gc <= 'm1 and nonportable gc <= 'm0
    val ok : M.t
    |}]
;;

let%expect_test "with type runs full Type_decl_check.error" =
  show
    {|
module type S = sig type t end
module type T1 = S with type t = 'a
module type T2 = S with type t = int -> int @ 'm
|};
  [%expect
    {|
    Unbound type variable 'a
    The mode variable 'm is not allowed in a declaration unless it is a parameter declared ['m : mode]: its arrows have fixed modes
    |}];
  show
    {|
module type S = sig type t['a] end
module type T1 = S with type t['a] = 'b
module type T2 = S with type t['a] = int -> int @ 'a
|};
  [%expect
    {|
    Unbound type variable 'b
    The variable a is used as more than one of a type, a row and a mode
    |}]
;;

let%expect_test "init_check catches cycles through Array.get and Array.pop" =
  (* Direct Array.get in initializer. *)
  show
    {|
let runners : array[<ptr[int]>{} -> ptr[int]] = [| |]
let setup = Array.push runners Stag.Code.run
let x : ptr[int] = (Array.get runners 0) .< x >.
|};
  [%expect {| The value of x may be needed to compute itself: x -> x |}];
  (* Through helper using Array.get. *)
  show
    {|
let runners : array[<ptr[int]>{} -> ptr[int]] = [| |]
let setup = Array.push runners Stag.Code.run
let run_it c = (Array.get runners 0) c
let x : ptr[int] = run_it .< x >.
|};
  [%expect {| The value of x may be needed to compute itself: x -> x |}];
  (* Direct Array.pop in initializer. *)
  show
    {|
let runners : array[<ptr[int]>{} -> ptr[int]] = [| |]
let setup = Array.push runners Stag.Code.run
let x : ptr[int] =
  match Array.pop runners with
  | Some f -> f .< x >.
  | None -> Ptr.make 0
|};
  [%expect {| The value of x may be needed to compute itself: x -> x |}];
  (* Through helper using Array.pop. *)
  show
    {|
let runners : array[<ptr[int]>{} -> ptr[int]] = [| |]
let setup = Array.push runners Stag.Code.run
let run_it c =
  match Array.pop runners with
  | Some f -> f c
  | None -> Ptr.make 0
let x : ptr[int] = run_it .< x >.
|};
  [%expect {| The value of x may be needed to compute itself: x -> x |}]
;;

let%expect_test "Var_layout watchers capture demand viewpoint, not unification \
                 viewpoint"
  =
  (* Repro A1: locality demand outside M, unified inside M -> REJECTED. *)
  show
    {|
let mut slot = None
let need_global (x @ global) = x
let same a b = match true with | true -> a | false -> b
let escape (x @ local) =
  (match slot with None -> () | Some y -> let _ = same x y in ());
  need_global x
module M : sig
  type t
  val mk : int @ local -> t @ local
end = struct
  type t = { a : int }
  let mk a = { a = a }
  let _ = slot <- Some ({ a = 0 } : t)
end
let leaked (u : unit) : M.t @ global = let x @ local = M.mk 1 in escape x
|};
  [%expect
    {|
    This is regional, because it is annotated local (at t.stag:5:16-21), then x is passed to the function (at t.stag:6:2-7:15), then x is used (at t.stag:7:14-15), then its type turned out to be M.t, which has pointers, then it is passed to a function (at t.stag:7:2-15), but must be at most global, because it is annotated global (at t.stag:3:21-27)
    This is local, because it is annotated local (at t.stag:16:47-52), then x is used (at t.stag:16:72-73), but must be at most regional, because it is passed in a tail call, after the current region has ended (mark the call [@nontail]) (at t.stag:16:72-73)
    |}];
  (* Repro A2: read_only -> writable demand outside M, unified inside M ->
     REJECTED. *)
  show
    {|
let mut slot = None
let need_writable (x @ writable) = x
let same a b = match true with | true -> a | false -> b
let escape_ro (x @ read_only) =
  (match slot with None -> () | Some y -> let _ = same x y in ());
  need_writable x
module M : sig
  type t
  val mk : int -> t
end = struct
  type t = { a : int }
  let mk a = { a = a }
  let _ = slot <- Some ({ a = 0 } : t)
end
|};
  [%expect
    {| This is read_only, because it is annotated read_only (at t.stag:5:19-28), then x is passed to the function (at t.stag:6:2-7:17), then x is used (at t.stag:7:16-17), then its type turned out to be M.t, which has pointers, then it is passed to a function (at t.stag:7:2-17), but must be at most writable, because it is annotated writable (at t.stag:3:23-31) |}];
  (* Repro A3: pointer_free demand outside M, unified inside M -> REJECTED. *)
  show
    {|
let mut slot = None
let same a b = match true with | true -> a | false -> b
let need_pf (x : 'a with 'a : pointer_free) = x
let escape_pf x =
  (match slot with None -> () | Some y -> let _ = same x y in ());
  need_pf x
module M : sig
  type t
  val mk : int -> t
end = struct
  type t = { a : int }
  let mk a = { a = a }
  let _ = slot <- Some ({ a = 0 } : t)
end
|};
  [%expect
    {| This type has pointers, because its type turned out to be M.t, which has pointers (at t.stag:14:23-38), but must be pointer-free, because it is annotated 'a : pointer_free (at t.stag:4:17-42) |}];
  (* Repro B: locality, read_only, and pointer_free demands inside M, unified
     outside M -> ACCEPTED. *)
  show
    {|
let mut slot = None
let same a b = match true with | true -> a | false -> b
let need_global (x @ global) = x
let need_writable (x @ writable) = x
let need_pf (x : 'a with 'a : pointer_free) = x
module M : sig
  type t
  val mk : int -> t
  val inside_local : t @ local -> t @ global
  val inside_ro : t @ read_only -> t @ writable
  val inside_pf : t -> t
end = struct
  type t = { a : int }
  let mk a = { a = a }
  let inside_local (x @ local) =
    (match slot with None -> () | Some y -> let _ = same x y in ());
    need_global x
  let inside_ro (x @ read_only) =
    (match slot with None -> () | Some y -> let _ = same x y in ());
    need_writable x
  let inside_pf x =
    (match slot with None -> () | Some y -> let _ = same x y in ());
    need_pf x
end
let _ = slot <- Some (M.mk 1)
|};
  [%expect
    {|
    val mut slot : option[M.t]
    val same : 'a @ 'm0 -> ('a @ 'm2 -> 'a @ 'm3) @ 'm1 with 'm0 <= 'm3 and release(locality('m0)) <= locality('m3) and 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and 'm2 <= 'm3 and release(locality('m2)) <= locality('m3) and gc <= 'm1
    val need_global : 'a @ 'm0 -> 'a @ 'm1 with 'm0 <= 'm1 and 'm0 <= global
    val need_writable : 'a @ 'm0 -> 'a @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and 'm0 <= writable
    val need_pf : 'a @ 'm0 -> 'a @ 'm1 with 'a : pointer_free and access('m0) <= access('m1)
    module M : sig
      type t
      val mk : int -> t
      val inside_local : t @ local -> t
      val inside_ro : t @ read_only -> t
      val inside_pf : t -> t
    end
    val _ : unit
    |}];
  (* Simultaneous demands from inside M and outside M on the same variable: only
     the outside demand fails. *)
  show
    {|
let mut slot = None
let same a b = match true with | true -> a | false -> b
let need_global (x @ global) = x
module M : sig
  type t
  val mk : int -> t
  val inside_ok : t @ local -> t @ global
end = struct
  type t = { a : int }
  let mk a = { a = a }
  let inside_ok (x @ local) =
    (match slot with None -> () | Some y -> let _ = same x y in ());
    need_global x
end
let outside_bad (x @ local) =
  (match slot with None -> () | Some y -> let _ = same x y in ());
  need_global x
let _ = slot <- Some (M.mk 1)
|};
  [%expect
    {| This is regional, because it is annotated local (at t.stag:16:21-26), then x is passed to the function (at t.stag:17:2-18:15), then x is used (at t.stag:18:14-15), then its type turned out to be M.t, which has pointers, then it is passed to a function (at t.stag:18:2-15), but must be at most global, because it is annotated global (at t.stag:4:21-27) |}];
  (* Polymorphic pointer_free function defined inside M cannot cross M.t when
     instantiated outside M. *)
  show
    {|
module M : sig
  type t
  val mk : int -> t
  val pf : 'a -> 'a with 'a : pointer_free
end = struct
  type t = { a : int }
  let mk a = { a = a }
  let pf (x : 'a with 'a : pointer_free) = x
end
let bad (u : unit) = M.pf (M.mk 1)
|};
  [%expect
    {| This type has pointers, because its type turned out to be M.t, which has pointers (at t.stag:11:26-34), but must be pointer-free, because it is annotated 'a : pointer_free (at t.stag:5:11-42) |}]
;;

let%expect_test "deferred Assign constraint captures demand viewpoint" =
  (* Outside M, an assignment of M.t @ local into global mut?'a m is deferred;
     even when 'a is resolved to Present inside M, outside M cannot cross M.t. *)
  show
    {|
let mut slot = None
let same a b = match true with | true -> a | false -> b
let outside_assign (c : <int>{m : mut?'a 't}) (u : unit) =
  (match slot with None -> () | Some y -> let _ = same c y in ());
  .< fun (x @ local) -> (let _ = .~c in m <- x; 0) >.
module M : sig
  type t
  val mk : int -> t
end = struct
  type t = { a : int }
  let mk a = { a = a }
  let _ =
    let c : <int>{m : mut t} = .< m <- { a = 1 }; 0 >. in
    slot <- Some c
end
|};
  [%expect
    {| This is regional, because it is annotated local (at t.stag:6:14-19), then x is passed to the function (at t.stag:6:5-50), then x is used (at t.stag:6:45-46), then its type turned out to be M.t, which has pointers, but must be at most global, because it is assigned to m from a closure, which may be called from a shorter region (at t.stag:6:40-46) |}];
  (* Inside M, an assignment of t @ local into global mut?'a m is deferred; even
     when 'a is resolved to Present outside M, inside M crosses t. *)
  show
    {|
let mut slot = None
let same a b = match true with | true -> a | false -> b
module M : sig
  type t
  val mk : int -> t
  val q : <int>{m : mut t}
  val inside_ok : <int>{m : mut t} -> <t @ local -> int>{m : mut t}
end = struct
  type t = { a : int }
  let mk a = { a = a }
  let q : <int>{m : mut t} = .< m <- { a = 1 }; 0 >.
  let inside_ok c =
    (match slot with None -> () | Some y -> let _ = same c y in ());
    .< fun (x @ local) -> (let _ = .~c in m <- x; 0) >.
end
let _ = slot <- Some M.q
|};
  [%expect
    {|
    val mut slot : option[<int @ '_m0>{m : mut M.t}] with portable <= '_m0
    val same : 'a @ 'm0 -> ('a @ 'm2 -> 'a @ 'm3) @ 'm1 with 'm0 <= 'm3 and release(locality('m0)) <= locality('m3) and 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and 'm2 <= 'm3 and release(locality('m2)) <= locality('m3) and gc <= 'm1
    module M : sig
      type t
      val mk : int -> t
      val q : <int>{m : mut t}
      val inside_ok : <int>{m : mut t} -> <t @ local -> int>{m : mut t}
    end
    val _ : unit
    |}]
;;

let%expect_test "[%%generated] is idempotent on functors and functor \
                 applications"
  =
  let run_corrections m_stag m_stagi =
    let stagi_file = { Source_file.path = "m.stagi"; contents = m_stagi } in
    let source_files =
      [ { Source_file.path = "m.stag"; contents = m_stag }; stagi_file ]
    in
    match Driver.check_files ~interpreter:Treewalk.interpreter source_files with
    | Error errors ->
      failwith
        (String.concat
           ~sep:"\n"
           (List.map errors ~f:(fun e ->
              Diagnostic.to_string_hum
                ~contents:(fun _ -> None)
                (Diagnostic.of_driver_error e))))
    | Ok driver ->
      let corrections, diags =
        Stag_driver.Interface_file.corrections
          ~files:[ stagi_file, [ "M" ] ]
          (Driver.checked driver)
      in
      assert (List.is_empty diags);
      driver, corrections
  in
  (* Case 1: unsealed functor + application with [%%generated]. *)
  let m_stag =
    {|
module type S = sig type t end
module F (X : S) = struct
  type u = { a : int }
  let use (x : u @ read_only) : int = x.a
end
module A = F(struct type t = int end)
|}
  in
  let printed =
    match check_files [ "m.stag", m_stag ] with
    | Error errors -> failwith (String.concat errors)
    | Ok driver ->
      Option.value_exn
        (Stag_driver.Interface_file.print (Driver.checked driver) ~path:[ "M" ])
  in
  let _driver1, corrs1 = run_corrections m_stag "[%%generated]\n" in
  let corr1 = List.hd_exn corrs1 in
  print_endline "--- printed ---";
  print_string printed;
  print_endline "--- pass 1 ---";
  print_string corr1.corrected;
  let _driver2, corrs2 = run_corrections m_stag corr1.corrected in
  printf "pass 2 stale count: %d\n" (List.length corrs2);
  (* Case 2: explicitly written concrete functor F + [%%generated A]. *)
  let m_stagi_split =
    {|
module type S = sig
  type t
end
module F (X : sig
  type t
end) : sig
  type u = { a : int }
  val use : u -> int
end
[%%generated A]
|}
  in
  let _driver3, corrs3 = run_corrections m_stag m_stagi_split in
  let corr3 = List.hd_exn corrs3 in
  print_endline "--- split pass 1 ---";
  print_string corr3.corrected;
  let _driver4, corrs4 = run_corrections m_stag corr3.corrected in
  printf "split pass 2 stale count: %d\n" (List.length corrs4);
  (* Case 3: sealed abstract functor + application with [%%generated]. *)
  let m_sealed =
    {|
module type S = sig type t end
module F (X : S) : sig
  type u
  val use : u @ read_only -> int
end = struct
  type u = { a : int }
  let use (x : u @ read_only) : int = x.a
end
module A = F(struct type t = int end)
|}
  in
  let _driver5, corrs5 = run_corrections m_sealed "[%%generated]\n" in
  let corr5 = List.hd_exn corrs5 in
  print_endline "--- sealed pass 1 ---";
  print_string corr5.corrected;
  let _driver6, corrs6 = run_corrections m_sealed corr5.corrected in
  printf "sealed pass 2 stale count: %d\n" (List.length corrs6);
  [%expect
    {|
    --- printed ---
    module type S = sig
      type t
    end
    module F (X : sig
      type t
    end) : sig
      type u = { a : int }
      val use : u @ _ -> int @ _ @@ const
    end
    module A : sig
      type u = { a : int }
      val use : u @ _ -> int @ _ @@ const
    end
    --- pass 1 ---
    [%%generated
      module type S = sig
        type t
      end
      module F (X : sig
        type t
      end) : sig
        type u = { a : int }
        val use : u @ _ -> int @ _ @@ const
      end
      module A : sig
        type u = { a : int }
        val use : u @ _ -> int @ _ @@ const
      end
    ]
    pass 2 stale count: 0
    --- split pass 1 ---

    module type S = sig
      type t
    end
    module F (X : sig
      type t
    end) : sig
      type u = { a : int }
      val use : u -> int
    end
    [%%generated A
      module A : sig
        type u = { a : int }
        val use : u @ _ -> int @ _ @@ const
      end
    ]
    split pass 2 stale count: 0
    --- sealed pass 1 ---
    [%%generated
      module type S = sig
        type t
      end
      module F (X : sig
        type t
      end) : sig
        type u
        val use : u @ read_only -> int
      end
      module A : sig
        type u
        val use : u @ read_only -> int
      end
    ]
    sealed pass 2 stale count: 0
    |}]
;;

let%expect_test "Scc_finish.instance_for_use stamps instantiated watchers with \
                 the use's viewpoint"
  =
  (* Inside M, M.q finishes first and awaits polymorphic [need_pf] defined
     outside M: [M.t] is pointer-free inside M -> ACCEPTED. *)
  show
    {|
let need_pf (x : 'a with 'a : pointer_free) =
  let _ = M.q in
  x
module M : sig
  type t
  val q : <t -> t>{}
end = struct
  type t = { a : int }
  let q = .< fun (x : t) -> need_pf x >.
end
|};
  [%expect
    {|
    val need_pf : 'a @ 'm0 -> 'a @ 'm1 with 'a : pointer_free and access('m0) <= access('m1)
    module M : sig
      type t
      val q : <t -> t>{}
    end
    |}];
  (* Same when M is declared before need_pf, with a trigger calling need_pf
     first so M.q finishes first and awaits need_pf -> ACCEPTED. *)
  show
    {|
let trigger (u : unit) =
  let _ = need_pf 1 in
  ()
module M : sig
  type t
  val q : <t -> t>{}
end = struct
  type t = { a : int }
  let q = .< fun (x : t) -> need_pf x >.
end
let need_pf (x : 'a with 'a : pointer_free) =
  let _ = M.q in
  x
|};
  [%expect
    {|
    val trigger : unit @ _ -> unit @ _
    module M : sig
      type t
      val q : <t -> t>{}
    end
    val need_pf : 'a @ 'm0 -> 'a @ 'm1 with 'a : pointer_free and access('m0) <= access('m1)
    |}];
  (* Symmetric reverse: M.need_pf declared first, outer_q finishes first and
     awaits M.need_pf, applying it to M.t outside M -> REJECTED. *)
  show
    {|
module M : sig
  type t
  val need_pf : 'a -> 'a with 'a : pointer_free
end = struct
  type t = { a : int }
  let need_pf (x : 'a with 'a : pointer_free) =
    let _ = outer_q in
    x
end
let outer_q = .< fun (x : M.t) -> M.need_pf x >.
|};
  [%expect
    {| This type has pointers, because its type turned out to be M.t, which has pointers (at t.stag:11:44-45), but must be pointer-free, because it is annotated 'a : pointer_free (at t.stag:4:16-47) |}];
  (* Sealed polymorphic M.q awaiting need_pf: if the signature omits
     pointer_free, seal checking rejects M.q after refine; if the signature
     declares pointer_free, instantiating at int outside M succeeds while
     instantiating at M.t outside M is rejected. *)
  show
    {|
let need_pf (x : 'a with 'a : pointer_free) =
  let _ = (M.q : <M.t -> M.t>{}) in
  x
module M : sig
  type t
  val q : <'b -> 'b>{}
end = struct
  type t = { a : int }
  let q = .< fun x -> need_pf x >.
end
|};
  [%expect
    {| This type has pointers, but must be pointer-free, because it is annotated 'a : pointer_free (at t.stag:2:17-42) |}];
  show
    {|
let need_pf (x : 'a with 'a : pointer_free) =
  let _ = (M.q : <int -> int>{}) in
  x
module M : sig
  type t
  val q : <'b -> 'b>{} with 'b : pointer_free
end = struct
  type t = { a : int }
  let q = .< fun (x : 'b with 'b : pointer_free) -> need_pf x >.
end
|};
  [%expect
    {|
    val need_pf : 'a @ 'm0 -> 'a @ 'm1 with 'a : pointer_free and access('m0) <= access('m1)
    module M : sig
      type t
      val q : <'a -> 'a>{} with 'a : pointer_free
    end
    |}];
  show
    {|
let need_pf (x : 'a with 'a : pointer_free) =
  let _ = (M.q : <M.t -> M.t>{}) in
  x
module M : sig
  type t
  val q : <'b -> 'b>{} with 'b : pointer_free
end = struct
  type t = { a : int }
  let q = .< fun (x : 'b with 'b : pointer_free) -> need_pf x >.
end
|};
  [%expect
    {| This type has pointers, because its type turned out to be M.t, which has pointers, but must be pointer-free, because it is annotated 'b : pointer_free (at t.stag:7:10-45) |}]
;;
