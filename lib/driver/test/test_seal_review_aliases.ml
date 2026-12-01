open! Import
open Source_helpers

let%expect_test "a signature's module implemented by an alias of a hidden \
                 module's submodule"
  =
  let m =
    {|
module M : sig
  module J : sig
    type t
    val x : t
  end
end = struct
  module I = struct
    module Sub = struct
      type t = int
      let x = 1
    end
  end
  module J = I.Sub
end
|}
  in
  check m;
  [%expect
    {|
    module M : sig
      module J : sig
        type t
        val x : t
      end
    end
    |}];
  check (m ^ "let forge (n : int) : M.J.t = n\nlet y : int = M.J.x\n");
  [%expect
    {|
    ((Unification_error
      (Type_mismatch (TCon M.I.Sub.t ()) (TCon int ())
       (Base_types_not_equal M.I.Sub.t int)))
     @ t.stag:16:30-31)
    ((Unification_error
      (Type_mismatch (TCon int ()) (TCon M.I.Sub.t ())
       (Base_types_not_equal int M.I.Sub.t)))
     @ t.stag:17:14-19)
    |}]
;;

let%expect_test "a nested signature's module implemented by an alias of a \
                 hidden module"
  =
  let m =
    {|
module M : sig
  module K : sig
    module J : sig
      type t
      val x : t
    end
  end
end = struct
  module I = struct
    type t = int
    let x = 1
  end
  module K = struct
    module J = I
  end
end
|}
  in
  check m;
  [%expect
    {|
    module M : sig
      module K : sig
        module J : sig
          type t
          val x : t
        end
      end
    end
    |}];
  check (m ^ "let forge (n : int) : M.K.J.t = n\n");
  [%expect
    {|
    ((Unification_error
      (Type_mismatch (TCon M.I.t ()) (TCon int ())
       (Base_types_not_equal M.I.t int)))
     @ t.stag:18:32-33)
    |}]
;;

let%expect_test "an alias of a signature's module implemented by an alias of a \
                 hidden sibling"
  =
  let m =
    {|
module M : sig
  module J : sig
    type t
    val x : t
  end
end = struct
  module I = struct
    type t = int
    let x = 1
  end
  module J = I
end
|}
  in
  check (m ^ "module Y = M.J\nlet a : Y.t = Y.x\nlet b : int = Y.x\n");
  [%expect
    {|
    ((Unification_error
      (Type_mismatch (TCon int ()) (TCon M.I.t ())
       (Base_types_not_equal int M.I.t)))
     @ t.stag:16:14-17)
    |}];
  check (m ^ "module N : sig type t val x : t end = M.J\nlet c : N.t = N.x\n");
  [%expect
    {|
    module M : sig
      module J : sig
        type t
        val x : t
      end
    end
    module N : sig
      type t
      val x : t
    end
    val c : N.t
    |}]
;;

let%expect_test "a manifest type of a signature's module implemented by an \
                 alias"
  =
  check
    {|
module M : sig
  module J : sig
    type t = int
    val x : t
  end
end = struct
  module I = struct
    type t = int
    let x = 1
  end
  module J = I
end
let y : int = M.J.x
let z : M.J.t = 3
|};
  [%expect
    {|
    module M : sig
      module J : sig
        type t = int
        val x : int
      end
    end
    val y : int
    val z : int
    |}]
;;

let%expect_test "mismatches of included items are located at the include" =
  check
    {|
module type S = sig type t end
module M : sig include S with type t = int end = struct type t = bool end
|};
  [%expect
    {|
    ((Signature_type_mismatch (name t) (defined_at t.stag:3:56-69)) @
     t.stag:3:23-42)
    |}];
  check
    {|
module type S = sig type t val x : t end
module M : sig include S with type t = int end = struct type t = int let x = true end
|};
  [%expect
    {|
    ((Signature_value_mismatch (name x) (got bool) (expected int)
      (defined_at t.stag:3:69-81))
     @ t.stag:3:15-42)
    |}];
  check
    {|
module type S = sig type t = int val y : int end
module M : sig include S end = struct type t = bool end
|};
  [%expect
    {|
    ((Signature_type_mismatch (name t) (defined_at t.stag:3:38-51)) @
     t.stag:3:15-24)
    ((Signature_missing (kind value) (name y)) @ t.stag:3:15-24)
    |}]
;;

let%expect_test "a manifest type of a signature's module implemented by an \
                 alias of an exposed module"
  =
  check
    {|
module M : sig
  module I : sig
    type t = int
    val x : t
  end
  module J : sig
    type t = int
    val x : t
  end
end = struct
  module I = struct
    type t = int
    let x = 1
  end
  module J = I
end
let y : int = M.J.x
let z : M.J.t = 3
|};
  [%expect
    {|
    module M : sig
      module I : sig
        type t = int
        val x : t
      end
      module J : sig
        type t = int
        val x : t
      end
    end
    val y : int
    val z : M.I.t
    |}];
  check
    {|
module M : sig
  module I : sig
    type t
    val x : t
  end
  module J : sig
    type t = int
    val x : t
  end
end = struct
  module I = struct
    type t = int
    let x = 1
  end
  module J = I
end
let y : int = M.J.x
let z : int = M.I.x
|};
  [%expect
    {|
    module M : sig
      module I : sig
        type t
        val x : t
      end
      module J : sig
        type t = int
        val x : t
      end
    end
    val y : int
    val z : int
    |}]
;;

let%expect_test "aliases of aliases, and paths through an alias's prefix" =
  let m =
    {|
module M : sig
  module K : sig
    module J : sig
      type t
      val x : t
      val get : t -> int
    end
  end
end = struct
  module I = struct
    module Sub = struct
      type t = int
      let x = 1
      let get t = t
      let hidden = 2
    end
  end
  module L = I.Sub
  module K = struct
    module J = L
  end
end
|}
  in
  check
    (m
     ^ {|
module Y = M.K
module Z = Y.J
let a : int = Z.get Y.J.x
let forge (n : int) : Z.t = n
let h = Z.hidden
let l = M.L.x
let i = M.I.Sub.x
|}
    );
  [%expect
    {|
    ((Unification_error
      (Type_mismatch (TCon M.I.Sub.t ()) (TCon int ())
       (Base_types_not_equal M.I.Sub.t int)))
     @ t.stag:28:28-29)
    ((Hidden_by_signature (error (Not_in_scope Z.hidden)) (module_ M.K.J)) @
     t.stag:29:8-16)
    ((Unbound_module M.L) @ t.stag:30:8-13)
    ((Unbound_module M.I) @ t.stag:31:8-17)
    |}]
;;

let%expect_test "an alias in generated code of a signature's module \
                 implemented by an alias of a hidden sibling"
  =
  check
    {|
module M : sig
  module J : sig
    type t
    val x : t
    val get : t -> int
  end
end = struct
  module I = struct
    type t = int
    let x = 1
    let get t = t
  end
  module J = I
end
include .~(.< struct
  module Y = M.J
  let a = Y.get Y.x
end >.)
let b : int = Y.x
|};
  [%expect
    {|
    ((Unification_error
      (Type_mismatch (TCon int ()) (TCon M.I.t ())
       (Base_types_not_equal int M.I.t)))
     @ t.stag:20:14-17)
    |}]
;;

let%expect_test "a signature's module implemented by an alias of a module \
                 outside the seal"
  =
  check
    {|
module O = struct
  type t = int
  let x = 1
  let y = 2
end
module M : sig
  module J : sig
    type t = int
    val x : t
  end
end = struct
  module J = O
end
let a : int = M.J.x
let b = M.J.y
module Y = M.J
let c = Y.y
|};
  [%expect
    {|
    ((Hidden_by_signature (error (Not_in_scope M.J.y)) (module_ M.J)) @
     t.stag:16:8-13)
    ((Hidden_by_signature (error (Not_in_scope Y.y)) (module_ M.J)) @
     t.stag:18:8-11)
    |}]
;;

let%expect_test "a manifest type is seen as its signature writes it" =
  let m =
    {|
module O2 : sig
  module P : sig type q end
  type pq = P.q
  type r = A of P.q
  type s = { f : P.q }
end = struct
  module P = struct type q = int end
  type pq = int
  type r = A of int
  type s = { f : int }
end
|}
  in
  check m;
  [%expect
    {|
    module O2 : sig
      module P : sig
        type q
      end
      type pq = P.q
      type r = A of P.q
      type s = { f : P.q }
    end
    |}];
  check
    (m
     ^ {|
let forge (n : int) : O2.pq = n
let forge_r (n : int) = O2.A n
let forge_s (n : int) : O2.s = { f = n }
|}
    );
  [%expect
    {|
    ((Unification_error
      (Type_mismatch (TCon O2.P.q ()) (TCon int ())
       (Base_types_not_equal O2.P.q int)))
     @ t.stag:14:30-31)
    ((Unification_error
      (Type_mismatch (TCon O2.P.q ()) (TCon int ())
       (Base_types_not_equal O2.P.q int)))
     @ t.stag:15:29-30)
    ((Unification_error
      (Type_mismatch (TCon O2.P.q ()) (TCon int ())
       (Base_types_not_equal O2.P.q int)))
     @ t.stag:16:37-38)
    |}];
  check
    (m
     ^ {|
let same (x : O2.pq) : O2.P.q = x
let unwrap (r : O2.r) : O2.P.q = match r with O2.A x -> x
let field (s : O2.s) : O2.pq = s.f
|}
    );
  [%expect
    {|
    module O2 : sig
      module P : sig
        type q
      end
      type pq = P.q
      type r = A of P.q
      type s = { f : P.q }
    end
    val same : O2.pq -> O2.P.q
    val unwrap : O2.r -> O2.P.q
    val field : O2.s -> O2.pq
    |}]
;;

let%expect_test "a sealed alias implementing a signature's module" =
  let m =
    {|
module A : sig
  module N : sig
    type t
    val x : t
    exception E of t
  end
end = struct
  module M = struct
    type t = int
    let x = 1
    exception E of t
  end
  module N : sig
    type t
    val x : t
    exception E of t
  end = M
end
|}
  in
  check
    (m
     ^ {|
let y = A.N.x
let z : A.N.t = A.N.x
let f (_ : unit) = raise (A.N.E A.N.x)
|}
    );
  [%expect
    {|
    module A : sig
      module N : sig
        type t
        val x : t
        exception E of t
      end
    end
    val y : A.N.t
    val z : A.N.t
    val f : unit -> 'a
    |}];
  check
    (m
     ^ {|
let forge (n : int) : A.N.t = n
let raise_int (_ : unit) = raise (A.N.E 1)
|}
    );
  [%expect
    {|
    ((Unification_error
      (Type_mismatch (TCon A.N.t ()) (TCon int ())
       (Base_types_not_equal A.N.t int)))
     @ t.stag:21:30-31)
    ((Unification_error
      (Type_mismatch (TCon A.N.t ()) (TCon int ())
       (Base_types_not_equal A.N.t int)))
     @ t.stag:22:40-41)
    |}];
  check
    {|
module A : sig
  module N : sig
    type t = int
    val x : t
  end
end = struct
  module M = struct
    type t = int
    let x = 1
  end
  module N : sig
    type t
    val x : t
  end = M
end
|};
  [%expect
    {|
    ((Signature_type_mismatch (name t) (defined_at t.stag:13:4-10)) @
     t.stag:4:4-16)
    |}]
;;
