open! Import

let%expect_test "Js_signature.of_type and External_kind.arity" =
  let show label ty =
    let js_sig = Js_signature.of_type ty in
    let arity = External_kind.arity (Js js_sig) in
    print_s [%message label (js_sig : Js_signature.t) (arity : int)]
  in
  let tvar = Type.TVar (Type.Var.create 1 Generic) in
  let linked_unit = Type.TVar (Type.Var.create 2 (Link Type.unit)) in
  let linked_arrow =
    Type.TVar (Type.Var.create 3 (Link (Type.arrow Type.int Type.string)))
  in
  show "int" Type.int;
  show "string" Type.string;
  show "unit" Type.unit;
  show "tvar" tvar;
  show "unit -> int" (Type.arrow Type.unit Type.int);
  show "unit -> unit" (Type.arrow Type.unit Type.unit);
  show "linked_unit -> int" (Type.arrow linked_unit Type.int);
  show "int -> int" (Type.arrow Type.int Type.int);
  show
    "unit -> int -> int"
    (Type.arrow Type.unit (Type.arrow Type.int Type.int));
  show
    "int -> unit -> int"
    (Type.arrow Type.int (Type.arrow Type.unit Type.int));
  show
    "(int -> int) -> int"
    (Type.arrow (Type.arrow Type.int Type.int) Type.int);
  show
    "(unit -> int) -> int"
    (Type.arrow (Type.arrow Type.unit Type.int) Type.int);
  show
    "(int -> int -> int) -> int"
    (Type.arrow (Type.arrow Type.int (Type.arrow Type.int Type.int)) Type.int);
  show
    "((int -> int) -> int) -> int"
    (Type.arrow (Type.arrow (Type.arrow Type.int Type.int) Type.int) Type.int);
  show
    "int -> int -> int -> int"
    (Type.arrow Type.int (Type.arrow Type.int (Type.arrow Type.int Type.int)));
  show "linked_arrow" linked_arrow;
  show "int -> linked_arrow" (Type.arrow Type.int linked_arrow);
  [%expect
    {|
    (int (js_sig ((arity 0) (unit_arg false) (arg_shapes ()))) (arity 0))
    (string (js_sig ((arity 0) (unit_arg false) (arg_shapes ()))) (arity 0))
    (unit (js_sig ((arity 0) (unit_arg false) (arg_shapes ()))) (arity 0))
    (tvar (js_sig ((arity 0) (unit_arg false) (arg_shapes ()))) (arity 0))
    ("unit -> int" (js_sig ((arity 1) (unit_arg true) (arg_shapes (Value))))
     (arity 1))
    ("unit -> unit" (js_sig ((arity 1) (unit_arg true) (arg_shapes (Value))))
     (arity 1))
    ("linked_unit -> int"
     (js_sig ((arity 1) (unit_arg true) (arg_shapes (Value)))) (arity 1))
    ("int -> int" (js_sig ((arity 1) (unit_arg false) (arg_shapes (Value))))
     (arity 1))
    ("unit -> int -> int"
     (js_sig ((arity 2) (unit_arg false) (arg_shapes (Value Value)))) (arity 2))
    ("int -> unit -> int"
     (js_sig ((arity 2) (unit_arg false) (arg_shapes (Value Value)))) (arity 2))
    ("(int -> int) -> int"
     (js_sig
      ((arity 1) (unit_arg false)
       (arg_shapes ((Fn (args (Value)) (unit_arg false) (ret Value))))))
     (arity 1))
    ("(unit -> int) -> int"
     (js_sig
      ((arity 1) (unit_arg false)
       (arg_shapes ((Fn (args (Value)) (unit_arg true) (ret Value))))))
     (arity 1))
    ("(int -> int -> int) -> int"
     (js_sig
      ((arity 1) (unit_arg false)
       (arg_shapes ((Fn (args (Value Value)) (unit_arg false) (ret Value))))))
     (arity 1))
    ("((int -> int) -> int) -> int"
     (js_sig
      ((arity 1) (unit_arg false)
       (arg_shapes
        ((Fn (args ((Fn (args (Value)) (unit_arg false) (ret Value))))
          (unit_arg false) (ret Value))))))
     (arity 1))
    ("int -> int -> int -> int"
     (js_sig ((arity 3) (unit_arg false) (arg_shapes (Value Value Value))))
     (arity 3))
    (linked_arrow (js_sig ((arity 1) (unit_arg false) (arg_shapes (Value))))
     (arity 1))
    ("int -> linked_arrow"
     (js_sig ((arity 2) (unit_arg false) (arg_shapes (Value Value)))) (arity 2))
    |}]
;;
