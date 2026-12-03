open! Import

let show source =
  match Mode_helpers.signature source with
  | Ok signature -> print_string signature
  | Error errors -> List.iter errors ~f:print_endline
;;

let%expect_test "a sig's vals take mode variables and constraints" =
  show
    {|
module M : sig
  val id : string @ 'm -> string @ 'n
    with 'm <= 'n and release(locality('m)) <= locality('n)
  val poly : string @ local -> string @ local
  val k : int @@ const
  val local_arg : string @ local -> int
end = struct
  let id (x : string @ 'm) : string @ 'n with 'm <= 'n = x
  let poly (x : string @ 'm) : string @ 'm = x
  let k @ const = 1
  let local_arg (_ @ local) = 1
end
let keep (s @ local) = exclave_ M.id s
let c @ const = M.k
|};
  [%expect
    {|
    module M : sig
      val id : string @ 'm0 -> string @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
      val poly : string @ local -> string @ local
      val k : int
      val local_arg : string @ local -> int
    end
    val keep : string @ 'm0 -> string @ 'm1 with local <= 'm0 and 'm0 <= 'm1
    val c : int
    |}]
;;

let%expect_test "an implementation less general than its sig's modes" =
  show
    {|
module M : sig
  val fixed : string @ 'm -> string @ 'm
  val related : string @ 'm -> string @ 'n
end = struct
  let fixed (x : string @ global) : string @ global = x
  let related (x : string @ 'm) : string @ 'm = x
end
|};
  [%expect
    {|
    The value fixed has type string @ 'm0 -> string @ 'm1 with stage('m0) <= stage('m1) and provenance('m0) <= provenance('m1) and 'm0 <= global and 'm1 <= global, which is not as general as the type string @ 'm0 -> string @ 'm0 of the signature
    The value related has type string @ 'm0 -> string @ 'm0 with release(locality('m0)) <= locality('m0), which is not as general as the type string @ 'm0 -> string @ 'm1 of the signature
    |}]
;;

let%expect_test "mode-polymorphic vals in nested modules and module types" =
  show
    {|
module type S = sig
  type r = {s : string @@ gc}
  val field : r @ 'm -> string @ 'n
    with stage('m) <= stage('n) and meet(provenance('m), gc) <= provenance('n)
      and release(locality('m)) <= locality('n)
end
module M : sig
  module N : S
end = struct
  module N = struct
    type r = {s : string @@ gc}
    let field (r : r) = r.s
  end
end
let f (r : M.N.r) = M.N.field r
|};
  [%expect
    {|
    module type S = sig
      type r = {s : string @@ gc}
      val field :
        r @ 'm -> string @ 'n
          with stage('m) <= stage('n)
          and meet(provenance('m), gc) <= provenance('n)
          and release(locality('m)) <= locality('n)
    end
    module M : sig
      module N : sig
        type r = { s : string @@ gc }
        val field : r @ 'm0 -> string @ 'm1 with stage('m0) <= stage('m1) and meet(provenance('m0), gc) <= provenance('m1) and release(locality('m0)) <= locality('m1)
      end
    end
    val f : M.N.r @ 'm0 -> string @ 'm1 with stage('m0) <= stage('m1) and meet(provenance('m0), gc) <= provenance('m1) and release(locality('m0)) <= locality('m1)
    |}]
;;
