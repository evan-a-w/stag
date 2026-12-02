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
    {|
    module T : sig
      exception E of int
    end
    module S : sig
      type a
      val get : a -> int
      module I : sig
        exception E of a
      end
    end
    val forge : int @ _ -> S.a @ _
    |}]
;;

let%expect_test "a meet in a value's modality is rejected" =
  show
    {|
module M : sig val x : int @@ meet('a, 'b) end = struct let x = 1 end
|};
  [%expect {|
    module M : sig
      val x : int
    end
    |}]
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
