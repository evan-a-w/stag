open! Import

let show source =
  match Mode_helpers.signature source with
  | Ok signature -> print_string signature
  | Error errors -> List.iter errors ~f:print_endline
;;

let%expect_test "a [val mut] holding a function relates its curries exactly" =
  show
    {|
module N : sig
  val mut f : (unit -> int) @ local -> (int -> int) @ local
  val go : (unit -> int) @ local -> int
end = struct
  let add (k @ local) (y : int) = Int.add (k ()) y
  let mut f = add
  let go (k @ local) = f k 1
end
let g (k @ local) = exclave_ stack_ (fun (y : int) -> Int.add (k ()) y)
let set (u : unit) = N.f <- g
|};
  [%expect
    {| The value f has type (unit -> int) @ regional -> (int -> int) @ local, which is not as general as the type (unit -> int) @ local -> (int -> int) @ local of the signature |}]
;;

let%expect_test "an exception view of a transparent target can't forge \
                 abstract types"
  =
  show
    {|
module T = struct exception E of int end
module S : sig
  type a
  val get : a -> int
  module I : sig exception E of a end
end = struct
  type a = int
  let get (x : a) = x
  module I = T
end
let forge (n : int) : S.a = match T.E n with S.I.E v -> v | _ -> raise (T.E 0)
|};
  [%expect
    {| The exception S.I.E takes other arguments than T.E, the same exception, as seen from the root: one would make values of the other's types. To share the types, declare `module S.I = T` in the signature |}]
;;

let%expect_test "a view's own abstract types stand for the target's" =
  show
    {|
module T = struct type t = int exception E of t end
module S : sig
  module I : sig type t exception E of t end
end = struct
  module I = T
end
let make (n : int) : S.I.t = match T.E n with S.I.E v -> v | _ -> raise (T.E 0)
|};
  [%expect
    {|
    module T : sig
      type t = int
      exception E of t
    end
    module S : sig
      module I : sig
        type t
        exception E of t
      end
    end
    val make : int @ _ -> S.I.t @ 'm0 with nonportable gc <= 'm0
    |}]
;;

let%expect_test "a meet in a value's modality is rejected" =
  show
    {|
module M : sig val x : int @@ meet('a, 'b) end = struct let x = 1 end
|};
  [%expect
    {| This mode is invalid: a signature item's modality can't be a variable |}]
;;

let%expect_test "submoding: an implementation may take more and give less" =
  show
    {|
module A : sig
  val f : int -> int
  val g : ptr[int] -> int
  val h : int -> int @ local
  val k : ptr[int] -> ptr[int] @ read_only
  val c : int @ read_only -> int
  val d : int @ local -> int
end = struct
  let f (x : int @ local) = x
  let g (p : ptr[int] @ read_only) = p.*
  let h (x : int) = x
  let k (p : ptr[int]) = p
  let c (x : int) = x
  let d (x : int) = x
end
|};
  [%expect
    {|
    module A : sig
      val f : int -> int
      val g : ptr[int] -> int
      val h : int -> int @ local
      val k : ptr[int] -> ptr[int] @ read_only
      val c : int -> int
      val d : int @ local -> int
    end
    |}];
  (* Each of these would let a caller use a value at a mode it doesn't have. *)
  show
    {|
module B : sig
  val id : ptr[int] @ 'm -> ptr[int] @ 'n
  val w : ptr[int] @ read_only -> ptr[int]
  val p : 'a @ read_only -> 'a
  val l : string @ local -> string
  val r : ptr[int] -> ptr[int] @ global
end = struct
  let id p = p
  let w (p : ptr[int]) = p
  let p x = x
  let l (s : string) = s
  let r (p : ptr[int] @ local) = exclave_ p
end
|};
  [%expect
    {|
    The value id has type 'a @ 'm0 -> 'a @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1), which is not as general as the type ptr[int] @ 'm0 -> ptr[int] @ 'm1 of the signature
    The value w has type ptr[int] -> ptr[int], which is not as general as the type ptr[int] @ read_only -> ptr[int] of the signature
    The value p has type 'a -> 'a, which is not as general as the type 'a @ read_only -> 'a of the signature
    The value l has type string -> string, which is not as general as the type string @ local -> string of the signature
    The value r has type ptr[int] @ local -> ptr[int] @ local, which is not as general as the type ptr[int] -> ptr[int] of the signature
    |}]
;;

let%expect_test "read_only values through a seal" =
  show
    {|
let view (p : ptr[int]) : ptr[int] @ read_only = p
module R : sig
  val ro : ptr[int] @@ read_only
  val mut held : ptr[int] @@ read_only
end = struct
  let ro = view (Ptr.make 1)
  let mut held = view (Ptr.make 2)
end
let read (u : unit) = R.ro.*
let set (u : unit) = R.held <- view (Ptr.make 3)
|};
  [%expect
    {|
    val view : ptr[int] @ 'm0 -> ptr[int] @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and read_only <= 'm1
    module R : sig
      val ro : ptr[int]
      val mut held : ptr[int]
    end
    val read : unit @ _ -> int @ _
    val set : unit @ _ -> unit @ _
    |}];
  show
    {|
let view (p : ptr[int]) : ptr[int] @ read_only = p
module R : sig val ro : ptr[int] end = struct let ro = view (Ptr.make 1) end
|};
  [%expect
    {| This is read_only, because it is annotated read_only (at t.stag:2:37-46), then the function returns it (at t.stag:3:55-72), then R.ro is used (at t.stag:3:15-32), but must be at most writable, because the signature gives ro mode writable (the value's mode needs `@@ read_only`) (at t.stag:3:24-32) |}];
  show
    {|
let view (p : ptr[int]) : ptr[int] @ read_only = p
module R : sig val ro : ptr[int] @@ read_only end = struct
  let ro = view (Ptr.make 1)
end
let write (u : unit) = R.ro.* <- 2
|};
  [%expect
    {| This is read_only, because the signature gives R.ro mode read_only (at t.stag:3:36-45), then R.ro is used (at t.stag:6:23-27), then it is read from a pointer's cell, which may hold it (at t.stag:6:23-29), then it is dereferenced (at t.stag:6:23-29), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at t.stag:6:23-29) |}]
;;

let%expect_test "modalities are compared by what they mean" =
  (* A field's [@@ read_only] is its default; [@@ portable] isn't, as reading
     the field of a [nonportable] record gives a [portable] value. *)
  show
    {|
module A : sig
  type r = { a : ptr[int] @@ read_only; b : int @@ gc global }
  val x : int @@ writable
end = struct
  type r = { a : ptr[int]; b : int @@ global gc }
  let x = 1
end
module type S0 = sig val x : int @@ writable nonportable end
module type T = sig val x : int end
module B : sig module type S = T end = struct module type S = S0 end
|};
  [%expect
    {|
    module A : sig
      type r = { a : ptr[int]; b : int @@ gc global }
      val x : int
    end
    module type S0 = sig
      val x : int @@ writable nonportable
    end
    module type T = sig
      val x : int
    end
    module B : sig
      module type S = sig
        val x : int
      end
    end
    |}];
  show
    {|
module A : sig type s = { c : ptr[int] @@ portable } end = struct
  type s = { c : ptr[int] }
end
|};
  [%expect {| The type s does not match its declaration in the signature |}]
;;

let%expect_test "an implementation's kinds reach the signature's variables" =
  show
    {|
module M : sig val f : 'a @ local -> 'a end = struct
  let f (x : 'a with 'a : pointer_free) = x
end
module N : sig val f : 'a -> 'a end = struct
  let f (x : 'a with 'a : pointer_free) = x
end
let mut saved = Ptr.make 0
let leak (u : unit) = saved <- M.f (stack_ (Ptr.make 5))
|};
  [%expect
    {|
    The value f has type 'a @ 'm0 -> 'a @ 'm1 with 'a : pointer_free and access('m0) <= access('m1), which is not as general as the type 'a @ local -> 'a of the signature
    The value f has type 'a @ 'm0 -> 'a @ 'm1 with 'a : pointer_free and access('m0) <= access('m1), which is not as general as the type 'a -> 'a of the signature
    |}]
;;

let%expect_test "a mismatch only in stage shows the modes" =
  show
    {|
module A : sig val f : (unit -> int) -> int end = struct
  let f (g : (unit -> int) @ portable) = g ()
end
|};
  [%expect
    {| The value f has type (unit -> int) @ portable -> int, which is not as general as the type (unit -> int) -> int of the signature |}]
;;

let%expect_test "matching relates argument and component types by variance" =
  show
    {|
module A : sig
  val app : (ptr[int] @ local -> int) -> int
  val t : (ptr[int] -> int) * int
  val r : unit -> (ptr[int] -> int) * int
end = struct
  let app (k : ptr[int] -> int) = k (Ptr.make 1)
  let t = ((fun (p : ptr[int] @ local) -> p.*), 1)
  let r (u : unit) = ((fun (p : ptr[int] @ local) -> p.*), 1)
end
|};
  [%expect
    {|
    module A : sig
      val app : (ptr[int] @ local -> int) -> int
      val t : (ptr[int] -> int) * int
      val r : unit -> (ptr[int] -> int) * int
    end
    |}];
  (* The other way, each would call a function with a value at a mode it doesn't
     take. *)
  show
    {|
module B : sig
  val app : (ptr[int] -> int) -> int
  val t : (ptr[int] @ local -> int) * int
end = struct
  let app (k : (ptr[int] @ local -> int)) = k (stack_ (Ptr.make 1)) [@nontail]
  let t = ((fun (p : ptr[int] @ global) -> p.*), 1)
end
|};
  [%expect
    {|
    The value app has type (ptr[int] @ local -> int) -> int, which is not as general as the type (ptr[int] -> int) -> int of the signature
    The value t has type (ptr[int] -> int) * int, which is not as general as the type (ptr[int] @ local -> int) * int of the signature
    |}];
  show
    {|
module L : sig val f : list['a] @ local -> list['a] end = struct
  let f (x : list['a] with 'a : pointer_free) = x
end
|};
  [%expect
    {| The value f has type list['a] -> list['a] with 'a : pointer_free, which is not as general as the type list['a] @ local -> list['a] of the signature |}]
;;
