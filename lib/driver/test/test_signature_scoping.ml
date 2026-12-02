open! Import

(* How paths in signatures are found: their own modules and aliases first, a
   module type seeing only the modules declared before it, and module types
   compared up to abbreviations. *)

let%expect_test "a path through an alias of a signature's module" =
  File_check.check
    {|module type S = sig
  module A : sig type t = int end
  module M = A
  type z = M.t
end
module X : sig
  module A : sig type t = int end
  module M = A
  type z = M.t
  val z : z
end = struct
  module A = struct type t = int end
  module M = A
  type z = M.t
  let z : z = 1
end
let n : int = X.z|};
  [%expect
    {|
    module A : sig
      module type S = sig
        module A : sig
          type t = int
        end
        module M = S.A
        type z = M.t
      end
      module X : sig
        module A : sig
          type t = int
        end
        module M = A
        type z = A.t
        val z : z
      end
      val n : int
    end
    |}]
;;

let%expect_test "a path through an alias, in an interface file" =
  let unit = {|module A : sig type t = int end
module M = A
type z = M.t|} in
  File_check.check_files
    [ "u.stag", {|module A = struct type t = int end
module M = A
type z = M.t|}
    ; "u.stagi", unit
    ];
  [%expect
    {|
    module U : sig
      module A : sig
        type t = int
      end
      module M = A
      type z = A.t
    end
    |}]
;;

let%expect_test "an interface is checked in its own order" =
  File_check.check_files
    [ ( "u.stag"
      , {|module A = struct type t = int end
module type S = sig type w = A.t end
module B = struct type u = A.t end|}
      )
    ; ( "u.stagi"
      , {|module type S = sig type w = A.t end
module B : sig type u = A.t end
module A : sig type t = int end|}
      )
    ];
  [%expect
    {|
    File "u.stagi", line 1, characters 29-30:
    1 | module type S = sig type w = A.t end
                                     ^
    Error: Unbound module A
    |}];
  File_check.check_files
    [ ( "u.stag"
      , {|module type S = sig type w = A.t end
module A = struct type t = int end
module B = struct type u = A.t end|}
      )
    ; ( "u.stagi"
      , {|module A : sig type t = int end
module type S = sig type w = A.t end
module B : sig type u = A.t end|}
      )
    ];
  [%expect
    {|
    File "u.stag", line 1, characters 29-30:
    1 | module type S = sig type w = A.t end
                                     ^
    Error: Unbound module A
    |}]
;;

let%expect_test "module types are compared up to abbreviations" =
  File_check.check_files
    [ ( "u.stag"
      , {|module A = struct type t = int end
module type S = sig type w = A.t end
module type N = sig module type I = sig type w = A.t end end|}
      )
    ; ( "u.stagi"
      , {|module A : sig type t = int end
module type S = sig type w = int end
module type N = sig module type I = sig type w = int end end|}
      )
    ];
  [%expect
    {|
    module U : sig
      module A : sig
        type t = int
      end
      module type S = sig
        type w = int
      end
      module type N = sig
        module type I = sig
          type w = int
        end
      end
    end
    |}]
;;
