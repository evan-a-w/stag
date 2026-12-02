open! Import

let show source =
  match Mode_helpers.signature source with
  | Ok signature -> print_string signature
  | Error errors -> List.iter errors ~f:print_endline
;;

let%expect_test "two views of a hidden module take the same exception's \
                 arguments"
  =
  (* Implied views. *)
  show
    {|
module M : sig
  module I : sig type a val x : a exception E of a end
  module J : sig type a = int exception E of a end
end = struct
  module T = struct type a = int let x = 42 exception E of a end
  module I = T
  module J = T
end
let reveal (v : M.I.a) : int = match M.I.E v with M.J.E n -> n | _ -> 0
|};
  [%expect
    {| The exception M.J.E takes other arguments than M.I.E, the same exception, as seen from the root: one would make values of the other's types. To share the types, declare `module J = I` in the signature |}];
  (* Sealed aliases. *)
  show
    {|
module M : sig
  module I : sig type a val x : a exception E of a end
  module J : sig type a = int exception E of a end
end = struct
  module T = struct type a = int let x = 42 exception E of a end
  module I : sig type a val x : a exception E of a end = T
  module J : sig type a = int exception E of a end = T
end
|};
  [%expect
    {| The exception M.J.E takes other arguments than M.I.E, the same exception, as seen from the root: one would make values of the other's types. To share the types, declare `module J = I` in the signature |}];
  (* One sealed, one implied. *)
  show
    {|
module M : sig
  module I : sig type a val x : a exception E of a end
  module J : sig type a = int exception E of a end
end = struct
  module T = struct type a = int let x = 42 exception E of a end
  module I : sig type a val x : a exception E of a end = T
  module J = T
end
|};
  [%expect
    {| The exception M.J.E takes other arguments than M.I.E, the same exception, as seen from the root: one would make values of the other's types. To share the types, declare `module J = I` in the signature |}];
  (* Inside an outer seal: checked from outside it. *)
  show
    {|
module Outer : sig
  module M : sig
    module I : sig type a val x : a exception E of a end
    module J : sig type a = int exception E of a end
  end
end = struct
  module M = struct
    module T = struct type a = int let x = 42 exception E of a end
    module I = T
    module J = T
  end
end
|};
  [%expect
    {| The exception Outer.M.J.E takes other arguments than Outer.M.I.E, the same exception, as seen from the root: one would make values of the other's types. To share the types, declare `module J = I` in the signature |}];
  (* A view of a hidden view, and the module itself. *)
  show
    {|
module M : sig
  module T : sig type a = int exception E of a end
  module J : sig type a val x : a exception E of a end
end = struct
  module T = struct type a = int let x = 42 exception E of a end
  module I : sig type a val x : a exception E of a end = T
  module J = I
end
|};
  [%expect
    {| The exception M.J.E takes other arguments than M.T.E, the same exception, as seen from the root: one would make values of the other's types. To share the types, declare `module J = T` in the signature |}];
  (* The module declaring both views may convert: it wrote both signatures. *)
  show
    {|
module T = struct type a = int let x = 42 exception E of a end
module I : sig type a val x : a exception E of a end = T
module J : sig type a = int exception E of a end = T
|};
  [%expect
    {|
    module T : sig
      type a = int
      val x : int
      exception E of a
    end
    module I : sig
      type a
      val x : a
      exception E of a
    end
    module J : sig
      type a = int
      exception E of a
    end
    |}]
;;

let%expect_test "views whose exception's arguments are concrete and the same \
                 may differ nominally"
  =
  show
    {|
module M : sig
  module I : sig type b = Box of int | Empty exception E of b end
  module J : sig type b = Box of int | Empty exception E of b end
end = struct
  module I = struct type b = Box of int | Empty exception E of b end
  module J = I
end
let convert (b : M.I.b) : M.J.b =
  match M.I.E b with M.J.E b -> b | _ -> M.J.Empty
|};
  [%expect
    {|
    module M : sig
      module I : sig
        type b = Box of int | Empty
        exception E of b
      end
      module J : sig
        type b = Box of int | Empty
        exception E of b
      end
    end
    val convert : M.I.b @ _ -> M.J.b @ _
    |}];
  (* Records, and parameters, recursively. *)
  show
    {|
module M : sig
  module I : sig
    type r['a] = { x : 'a; next : list[r['a]] }
    exception E of r[int] * (int -> int)
  end
  module J : sig
    type r['a] = { x : 'a; next : list[r['a]] }
    exception E of r[int] * (int -> int)
  end
end = struct
  module I = struct
    type r['a] = { x : 'a; next : list[r['a]] }
    exception E of r[int] * (int -> int)
  end
  module J = I
end
|};
  [%expect
    {|
    module M : sig
      module I : sig
        type r['a] = { x : 'a; next : list[r['a]] }
        exception E of r[int] * (int -> int)
      end
      module J : sig
        type r['a] = { x : 'a; next : list[r['a]] }
        exception E of r[int] * (int -> int)
      end
    end
    |}];
  (* An abstract type inside a nominal one: converting would reveal it. *)
  show
    {|
module M : sig
  module I : sig type a type b = Box of a exception E of b end
  module J : sig type a = int type b = Box of a exception E of b end
end = struct
  module I = struct type a = int type b = Box of a exception E of b end
  module J = I
end
|};
  [%expect
    {| The exception M.J.E takes other arguments than M.I.E, the same exception, as seen from the root: one would make values of the other's types. To share the types, declare `module J = I` in the signature |}];
  show
    {|
module M : sig
  module I : sig type a type b['x] = Box of 'x exception E of b[a] end
  module J : sig type a = int type b['x] = Box of 'x exception E of b[a] end
end = struct
  module I = struct type a = int type b['x] = Box of 'x exception E of b[a] end
  module J = I
end
|};
  [%expect
    {| The exception M.J.E takes other arguments than M.I.E, the same exception, as seen from the root: one would make values of the other's types. To share the types, declare `module J = I` in the signature |}];
  (* The workaround the error names. *)
  show
    {|
module M : sig
  module I : sig type a type b = Box of a exception E of b end
  module J = I
end = struct
  module I = struct type a = int type b = Box of a exception E of b end
  module J = I
end
|};
  [%expect
    {|
    module M : sig
      module I : sig
        type a
        type b = Box of a
        exception E of b
      end
      module J = I
    end
    |}]
;;
