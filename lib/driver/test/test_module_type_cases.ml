open! Import

(* Module types, as checked where they are defined and where they are used: the
   review cases of docs/plans.md, "Compiled signatures". Each prints its source,
   then its signature or located errors. *)

let%expect_test "module type cases" =
  let dir = "module_type_cases" in
  List.iter
    (List.sort (Sys_unix.ls_dir dir) ~compare:String.compare)
    ~f:(fun file ->
      let source = In_channel.read_all (dir ^/ file) in
      printf "=== %s\n%s" file source;
      match
        Or_error.try_with (fun () -> Mode_helpers.located_errors source)
      with
      | Ok (Ok ()) ->
        printf
          "--- ok\n%s\n"
          (Result.ok_or_failwith
             (Result.map_error
                (Mode_helpers.signature source)
                ~f:(String.concat ~sep:"\n")))
      | Ok (Error errors) ->
        printf "--- errors\n";
        List.iter errors ~f:(fun (loc, message) ->
          printf "%s: %s\n" (Loc.to_string loc) message)
      | Error error -> printf "--- not parsed\n%s\n" (Error.to_string_hum error));
  [%expect
    {|
    === abstract_mty.stag
    module type S = sig module type A val x : int end
    module M : S = struct module type A = sig end let x = 1 end
    --- not parsed
    "t.stag:1:34-37: expected `=`, found `val`"
    === alias_mty.stag
    module type S = sig type t end
    module type T = S
    module type U = T
    module M : U = struct type t = int end
    --- ok
    module type S = sig
      type t
    end
    module type T = sig
      type t
    end
    module type U = sig
      type t
    end
    module M : sig
      type t
    end

    === c1.stag
    module L : sig module G (X : sig end) : sig module S : sig type u = int end module type S = sig type t val x : S.u val y : t end end end = struct module G (X : sig end) = struct module S = struct type u = int end module type S = sig type t val x : S.u val y : t end end end
    module H = L.G(struct end)
    module K : H.S = struct type t = bool let x = 1 let y = true end
    --- ok
    module L : sig
      module G (X : sig end) : sig
        module S : sig
          type u = int
        end
        module type S = sig
          type t
          val x : u
          val y : t
        end
      end
    end
    module H : sig
      module S : sig
        type u = int
      end
      module type S = sig
        type t
        val x : u
        val y : t
      end
    end
    module K : sig
      type t
      val x : int
      val y : t
    end

    === c2.stag
    module type O = sig module S : sig type u = int end module type S = sig type t val x : S.u val y : t end end
    module type P = functor (X : O) -> sig module type Q = X.S end
    --- ok
    module type O = sig
      module S : sig
        type u = int
      end
      module type S = sig
        type t
        val x : u
        val y : t
      end
    end
    module type P = functor (X : sig
      module S : sig
        type u = int
      end
      module type S = sig
        type t
        val x : u
        val y : t
      end
    end) -> sig
      module type Q = sig
        type t
        val x : X.S.u
        val y : t
      end
    end

    === d1.stag
    module type T = sig type t = int val x : t end
    module type U = T with type t = bool
    module A : U = struct type t = int let x = 1 end
    module F (X : U) = struct end
    module B = F(A)
    --- errors
    t.stag:2:16-36: The type t can't be constrained: the signature already defines it
    === d2.stag
    module type T = sig type t end
    module type U = T with type q = bool
    module A : U = struct type t = int end
    module F (X : U) = struct end
    --- errors
    t.stag:2:16-36: The signature has no type q
    === d3.stag
    module type S = sig type t val x : t end
    module F (O : S) = struct type u = O.t end
    module type T = sig module X : sig type t end val z : F(X).u end
    module type T2 = sig include T end
    module G (P : T) = struct end
    module A : T = struct module X = struct type t = int end let z = 1 end
    module B : T = struct module X = struct type t = int end let z = 1 end
    --- errors
    t.stag:5:10-11: The argument for the parameter O of F does not match its signature: The value x of the signature is not defined by the module
    t.stag:6:7-8: The argument for the parameter O of F does not match its signature: The value x of the signature is not defined by the module
    t.stag:7:7-8: The argument for the parameter O of F does not match its signature: The value x of the signature is not defined by the module
    === d4.stag
    module type S = sig val f : int -> int with 'm <= _ end
    module type T = functor (X : S) -> S
    module F (X : S) : S = struct let f x = x end
    --- errors
    t.stag:1:44-51: The anonymous mode _ can't be constrained: name a mode variable like 'm instead
    === d5.stag
    module type T = sig type t = int end
    module type U = functor (X : sig end) -> T with type t = bool
    module L : sig module G : U end = struct module G (X : sig end) = struct type t = int end end
    --- errors
    t.stag:2:41-61: The type t can't be constrained: the signature already defines it
    === dep_params.stag
    module type S = sig type t val v : t end
    module type F = functor (X : S) -> functor (Y : S with type t = X.t) -> sig val both : X.t * Y.t end
    module Mk (X : S) (Y : S with type t = X.t) = struct let both = (X.v, Y.v) end
    module L : sig module M : F end = struct module M = Mk end
    --- errors
    t.stag:4:52-54: Mk is a functor: apply it, as in Mk(M)
    === dep_params_valid.stag
    module type S = sig type t val v : t end
    module type F = functor (X : S) -> functor (Y : S with type t = X.t) -> sig val both : X.t * Y.t end
    module L : sig module M : F end = struct module M (X : S) (Y : S with type t = X.t) = struct let both = (X.v, Y.v) end end
    --- ok
    module type S = sig
      type t
      val v : t
    end
    module type F = functor (X : sig
      type t
      val v : t
    end) (Y : sig
      type t = X.t
      val v : t
    end) -> sig
      val both : X.t * Y.t
    end
    module L : sig
      module M (X : sig
        type t
        val v : t
      end) (Y : sig
        type t = X.t
        val v : X.t
      end) : sig
        val both : X.t * X.t
      end
    end

    === dup_include.stag
    module type S = sig val f : int with 'm <= _ end
    module type T = sig include S end
    module type U = S
    module F (X : S) = struct end
    module type V = functor (X : S) -> S
    --- errors
    t.stag:1:37-44: The anonymous mode _ can't be constrained: name a mode variable like 'm instead
    === dup_use.stag
    module type S = sig type t  val x : t end
    module F (O : S) = struct type u = O.t end
    module type T = sig
      module X : sig type t end
      val z : F(X).u
    end
    module M : T = struct
      module X = struct type t = int end
      let z = 1
    end
    --- errors
    t.stag:7:7-8: The argument for the parameter O of F does not match its signature: The value x of the signature is not defined by the module
    === dup_use2.stag
    module type S = sig type t  val x : t end
    module F (O : S) = struct type u = O.t end
    module X = struct type t = int end
    module type T = sig val z : F(X).u end
    --- errors
    t.stag:4:28-34: The argument for the parameter O of F does not match its signature: The value x of the signature is not defined by the module
    === equirec.stag
    module type S = sig val f : ('a -> 'a as 'a) -> int end
    --- ok
    module type S = sig
      val f : ('a -> 'a as 'a) -> int
    end

    === exc.stag
    module type S = sig type t exception E of t * int end
    module M : S = struct type t = bool exception E of t * int end
    --- ok
    module type S = sig
      type t
      exception E of t * int
    end
    module M : sig
      type t
      exception E of t * int
    end

    === fbody.stag
    module F (X : sig type t end) = struct module type S = sig val x : X.t[int] end end
    module A = F(struct type t = int end)
    --- ok
    module F (X : sig
      type t
    end) : sig
      module type S = sig
        val x : X.t[int]
      end
    end
    module A : sig
      module type S = sig
        val x : A#1.t[int]
      end
    end

    === functor_result_named_shadow.stag
    module type T = sig type t end
    module type S = functor (X : T) -> sig type t = X.t module type T = sig val y : t end end
    --- ok
    module type T = sig
      type t
    end
    module type S = functor (X : sig
      type t
    end) -> sig
      type t = X.t
      module type T = sig
        val y : t
      end
    end

    === hover_like.stag
    module type S = sig type t end
    module M = struct end
    let x = 1
    --- ok
    module type S = sig
      type t
    end
    module M : sig end
    val x : int

    === modes.stag
    module type S = sig val f : 'a @ local -> unit with 'a : pointer_free end
    --- ok
    module type S = sig
      val f : 'a @ local -> unit with 'a : pointer_free
    end

    === mut_val.stag
    module type S = sig val mut c : int end
    module M : S = struct let mut c = 1 end
    --- ok
    module type S = sig
      val mut c : int
    end
    module M : sig
      val mut c : int
    end

    === param_named_like_mty.stag
    module type S = functor (S : sig type t end) -> sig val x : S.t end
    --- ok
    module type S = functor (S : sig
      type t
    end) -> sig
      val x : S.t
    end

    === r1.stag
    module type S = sig val x : int end
    module type S = sig val x : int with 'm <= _ end
    module type S = sig val y : bool end
    --- errors
    t.stag:2:12-13: The module S is defined more than once
    t.stag:3:12-13: The module S is defined more than once
    === r2.stag
    module S = struct end
    module type S = sig val x : int with 'm <= _ end
    --- ok
    module S : sig end
    module type S = sig
      val x : int with 'm <= _
    end

    === recursive_named.stag
    module type S = sig type t = A | B of t val f : t -> t end
    module M : S = struct type t = A | B of t let f x = x end
    --- errors
    t.stag:2:27-28: The type M.t contains itself by value; break the cycle with ptr
    === same_name_twice_nested.stag
    module A = struct module type S = sig val x : int with 'm <= _ end end
    module B = struct module type S = sig val x : int with 'm <= _ end end
    --- ok
    module A : sig
      module type S = sig
        val x : int with 'm <= _
      end
    end
    module B : sig
      module type S = sig
        val x : int with 'm <= _
      end
    end

    === self_named_param.stag
    module type S = functor (self : sig type t end) -> sig val x : self.t end
    --- not parsed
    "t.stag:1:25-29: expected a functor parameter's name, found `self`"
    === selfname.stag
    module type S = sig module F : functor (X : sig type t end) -> sig val x : X.t[int] end end
    --- ok
    module type S = sig
      module F (X : sig
        type t
      end) : sig
        val x : X.t[int]
      end
    end

    === sf2.stag
    module L : sig module G (X : sig type u end) : sig type a = X.u module type U = sig type t val x : t -> a val y : X.u end module type V = functor (Y : U) -> sig val z : Y.t -> a end end end = struct module G (X : sig type u end) = struct type a = X.u module type U = sig type t val x : t -> a val y : X.u end module type V = functor (Y : U) -> sig val z : Y.t -> a end end end
    module H = L.G(struct type u = int end)
    module K : H.U = struct type t = bool let x (b : t) = 3 let y = 3 end
    module P = struct module type U = sig type q end end
    module Q : sig module R (Z : P.U) : sig module type W = sig type w = Z.q val k : w end end end = struct module R (Z : P.U) = struct module type W = sig type w = Z.q val k : w end end end
    --- ok
    module L : sig
      module G (X : sig
        type u
      end) : sig
        type a = X.u
        module type U = sig
          type t
          val x : t -> a
          val y : X.u
        end
        module type V = functor (Y : sig
          type t
          val x : t -> a
          val y : X.u
        end) -> sig
          val z : Y.t -> a
        end
      end
    end
    module H : sig
      type a = int
      module type U = sig
        type t
        val x : t -> a
        val y : H#1.u
      end
      module type V = functor (Y : sig
        type t
        val x : t -> a
        val y : H#1.u
      end) -> sig
        val z : Y.t -> a
      end
    end
    module K : sig
      type t
      val x : t -> int
      val y : int
    end
    module P : sig
      module type U = sig
        type q
      end
    end
    module Q : sig
      module R (Z : sig
        type q
      end) : sig
        module type W = sig
          type w = Z.q
          val k : w
        end
      end
    end

    === sf3.stag
    module type Outer = sig module G (X : sig type u end) : sig module type U = sig type t val x : t end end end
    module L : Outer = struct module G (X : sig type u end) = struct module type U = sig type t val x : t end end end
    module type O2 = sig module N : Outer end
    module L2 : O2 = struct module N = L end
    --- ok
    module type Outer = sig
      module G (X : sig
        type u
      end) : sig
        module type U = sig
          type t
          val x : t
        end
      end
    end
    module L : sig
      module G (X : sig
        type u
      end) : sig
        module type U = sig
          type t
          val x : t
        end
      end
    end
    module type O2 = sig
      module N : sig
        module G (X : sig
          type u
        end) : sig
          module type U = sig
            type t
            val x : t
          end
        end
      end
    end
    module L2 : sig
      module N : sig
        module G (X : sig
          type u
        end) : sig
          module type U = sig
            type t
            val x : t
          end
        end
      end
    end

    === sf3_alias_view.stag
    module L = struct module G (X : sig type u end) = struct let v = 1 end end
    module L3 : sig module N : sig module G (X : sig type u end) : sig val v : int end end end = struct module N = L end
    module Z = L3.N.G(struct type u = int end)
    let w = Z.v
    module A = struct module N = L end
    --- ok
    module L : sig
      module G (X : sig
        type u
      end) : sig
        val v : int
      end
    end
    module L3 : sig
      module N : sig
        module G (X : sig
          type u
        end) : sig
          val v : int
        end
      end
    end
    module Z : sig
      val v : int
    end
    val w : int
    module A : sig
      module N = L
    end

    === sigfunc_mty.stag
    module L : sig module G (X : sig type u end) : sig module type U = sig type t val x : t val y : X.u end end end = struct module G (X : sig type u end) = struct module type U = sig type t val x : t val y : X.u end end end
    module H = L.G(struct type u = int end)
    module K : H.U = struct type t = bool let x = true let y = 3 end
    --- ok
    module L : sig
      module G (X : sig
        type u
      end) : sig
        module type U = sig
          type t
          val x : t
          val y : X.u
        end
      end
    end
    module H : sig
      module type U = sig
        type t
        val x : t
        val y : H#1.u
      end
    end
    module K : sig
      type t
      val x : t
      val y : int
    end

    === sigfunc_mty_err.stag
    module L : sig module G (X : sig type u end) : sig module type U = sig val y : X.u[int] end end end = struct module G (X : sig type u end) = struct module type U = sig val y : X.u end end end
    --- errors
    t.stag:1:15-95: The functor G does not match its declaration in the signature: its result does not match the signature's: The module type U does not match its declaration in the signature
    === v1.stag
    module M : sig type t val mk : int -> t module type S = sig val x : t val f : t -> t with 'a : pointer_free end end = struct
      type t = int let mk x = x
      module type S = sig val x : t val f : t -> t end
    end
    module N : M.S = struct let x = M.mk 1 let f y = y end
    --- errors
    t.stag:1:40-111: The module type S does not match its declaration in the signature
    === v10.stag
    module type S = sig type t val x : t end
    module type T = sig module N : S end
    module type U = T with module N = Nope
    --- errors
    t.stag:3:34-38: Unbound module Nope
    === v11.stag
    module type S = sig type t val x : t end
    module type U = S with type t = Nope.t
    --- errors
    t.stag:2:32-36: Unbound module Nope
    === v12.stag
    module type S = sig type t val x : t end
    module type U = sig include S val y : Nope.t end
    --- errors
    t.stag:2:38-42: Unbound module Nope
    === v13.stag
    module type S = sig type t val x : t end
    module F (X : S) = struct end
    module type U = sig module N : S with type t = Nope.t end
    --- errors
    t.stag:3:47-51: Unbound module Nope
    === v14.stag
    module type S = sig type t val x : t end
    module type T = sig module N : S end
    module type U = T with module N = Nope
    module X : U = struct module N = struct type t = int let x = 1 end end
    --- errors
    t.stag:3:34-38: Unbound module Nope
    === v15.stag
    module type S = sig type t val x : t end
    module type T = sig module N : S end
    module type U = T with module N = Nope
    module F (Y : U) = struct end
    --- errors
    t.stag:3:34-38: Unbound module Nope
    === v2.stag
    module type S = sig type t val p : ptr[int] @@ read_only val mut c : int end
    module type T = sig module type A = sig type a end module X : A module Y : A with type a = X.a include A with type a := X.a end
    --- not parsed
    "t.stag:2:115-116: expected `type t = ty` after `with`"
    === v3.stag
    module F (X : sig type t end) = struct type u = X.t list end
    module A = struct type t = int end
    module type S = sig val x : F(A).u val y : F(A).u -> int end
    module type T = functor (Z : sig type t end) -> sig val x : F(Z).u end
    --- not parsed
    "t.stag:1:52-56: type arguments are written after the name, in brackets: `list[int]`"
    === v4.stag
    module A = struct type t = int end
    module type S = sig module A : sig type t = bool end val x : A.t end
    module M : S = struct module A = struct type t = bool end let x = true end
    --- ok
    module A : sig
      type t = int
    end
    module type S = sig
      module A : sig
        type t = bool
      end
      val x : A.t
    end
    module M : sig
      module A : sig
        type t = bool
      end
      val x : A.t
    end

    === v5.stag
    module type S = sig type t exception E of t val raise_it : t -> 'a end
    module type T = sig module M : S val v : M.t end
    --- ok
    module type S = sig
      type t
      exception E of t
      val raise_it : t -> 'a
    end
    module type T = sig
      module M : sig
        type t
        exception E of t
        val raise_it : t -> 'a
      end
      val v : M.t
    end

    === v6.stag
    module type S = functor (X : sig type t end) -> functor (X2 : sig type t = X.t end) -> sig type r = X2.t val f : r -> X.t end
    --- ok
    module type S = functor (X : sig
      type t
    end) (X2 : sig
      type t = X.t
    end) -> sig
      type r = X2.t
      val f : r -> X.t
    end

    === v7.stag
    module M = struct type t = int end
    module type S = sig type t = M.t val x : t end
    module type T = S with type t := M.t
    --- not parsed
    "t.stag:3:28-29: expected `type t = ty` after `with`"
    === v8.stag
    module type S = sig type t val x : t end
    module type T = sig module N : S end
    module type U = T with module N = M
    module M = struct type t = int let x = 1 end
    --- errors
    t.stag:3:34-35: Unbound module M
    === v9.stag
    module type S = sig type t val x : t end
    module type T = sig module N : S end
    module M = struct type t = int let x = 1 end
    module type U = T with module N = M
    --- ok
    module type S = sig
      type t
      val x : t
    end
    module type T = sig
      module N : sig
        type t
        val x : t
      end
    end
    module M : sig
      type t = int
      val x : int
    end
    module type U = sig
      module N : sig
        type t = M.t
        val x : t
      end
    end

    === with_type_param.stag
    module type S = sig type t val v : t end
    module type T = S with type t = int
    module type U = sig module A : S module B : S with type t = A.t end
    module M : U = struct module A = struct type t = int let v = 1 end module B = A end
    --- ok
    module type S = sig
      type t
      val v : t
    end
    module type T = sig
      type t = int
      val v : t
    end
    module type U = sig
      module A : sig
        type t
        val v : t
      end
      module B : sig
        type t = A.t
        val v : t
      end
    end
    module M : sig
      module A : sig
        type t
        val v : t
      end
      module B : sig
        type t = A.t
        val v : t
      end
    end
    |}]
;;
