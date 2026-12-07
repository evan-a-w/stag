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
