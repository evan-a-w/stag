open! Import

let run_both ?(run = true) source =
  List.iter
    [ "treewalk", Stag_treewalk.interpreter
    ; "runtime_eval", Stag_runtime_eval.interpreter
    ]
    ~f:(fun (name, interpreter) ->
      print_endline ("== " ^ name);
      File_check.check ~interpreter ~run source;
      print_endline "")
;;

let%expect_test "Stag.Code.erase preserves seal abstraction across splice" =
  (* Valid use: erased code keeps Secret.t abstract and works at Secret.t. *)
  run_both
    {|
module Secret : sig
  type t
  val c : <t>{} @@ const
  val to_int : t -> int
end = struct
  type t = int
  let c = .< 42 >.
  let to_int x = x
end
include .~([ Stag.Toplevel.let_ "leaked" [] (Stag.Code.erase Secret.c) ])
let ok : Secret.t = leaked
let is_sealed =
  match Stag.Code.erase Secret.c with
  | Stag.Expr.Sealed _ -> "sealed"
  | Stag.Expr.Lit _ -> "LEAKED_LIT"
  | _ -> "other"
let main =
  print_int (Secret.to_int ok);
  print_string " ";
  print_endline is_sealed
|};
  [%expect
    {|
    == treewalk
    module A : sig
      module Secret : sig
        type t
        val c : <t>{}
        val to_int : t -> int
      end
      val leaked : Secret.t
      val ok : Secret.t
      val is_sealed : string
      val main : unit
    end
    --- output ---
    42 sealed

    == runtime_eval
    module A : sig
      module Secret : sig
        type t
        val c : <t>{}
        val to_int : t -> int
      end
      val leaked : Secret.t
      val ok : Secret.t
      val is_sealed : string
      val main : unit
    end
    --- output ---
    42 sealed
    |}];
  (* Rejected: attempting to use erased Secret.c as int fails. *)
  run_both
    ~run:false
    {|
module Secret : sig
  type t
  val c : <t>{} @@ const
end = struct
  type t = int
  let c = .< 42 >.
end
include .~([ Stag.Toplevel.let_ "leaked" [] (Stag.Code.erase Secret.c) ])
let proof : int = leaked
|};
  [%expect
    {|
    == treewalk
    File "a.stag", line 10, characters 18-24:
    10 | let proof : int = leaked
                           ^^^^^^
    Error: This expression has type A.Secret.t but an expression was expected of type int

    == runtime_eval
    File "a.stag", line 10, characters 18-24:
    10 | let proof : int = leaked
                           ^^^^^^
    Error: This expression has type A.Secret.t but an expression was expected of type int
    |}]
;;

let%expect_test "Stag.Code.erase preserves abstraction through sealed views \
                 and polymorphic wrappers"
  =
  (* Unsealed M viewed through sealed alias Secret: Secret.t stays abstract. *)
  run_both
    {|
module M = struct
  type t = int
  let c = .< 42 >.
  let to_int x = x
end
module Secret : sig
  type t
  val c : <t>{} @@ const
  val to_int : t -> int
end = M
let my_erase (c : <'a>{}) = Stag.Code.erase c
include .~([ Stag.Toplevel.let_ "v1" [] (Stag.Code.erase Secret.c)
           ; Stag.Toplevel.let_ "v2" [] (my_erase Secret.c)
           ])
let ok1 : Secret.t = v1
let ok2 : Secret.t = v2
let main =
  print_int (Secret.to_int ok1);
  print_string " ";
  print_int (Secret.to_int ok2);
  print_endline ""
|};
  [%expect
    {|
    == treewalk
    module A : sig
      module M : sig
        type t = int
        val c : <int>{..'a}
        val to_int : 'a -> 'a
      end
      module Secret : sig
        type t
        val c : <t>{}
        val to_int : t -> int
      end
      val my_erase : <'a>{} -> Stag.Expr.t
      val v1 : Secret.t
      val v2 : Secret.t
      val ok1 : Secret.t
      val ok2 : Secret.t
      val main : unit
    end
    --- output ---
    42 42

    == runtime_eval
    module A : sig
      module M : sig
        type t = int
        val c : <int>{..'a}
        val to_int : 'a -> 'a
      end
      module Secret : sig
        type t
        val c : <t>{}
        val to_int : t -> int
      end
      val my_erase : <'a>{} -> Stag.Expr.t
      val v1 : Secret.t
      val v2 : Secret.t
      val ok1 : Secret.t
      val ok2 : Secret.t
      val main : unit
    end
    --- output ---
    42 42
    |}];
  run_both
    ~run:false
    {|
module M = struct
  type t = int
  let c = .< 42 >.
end
module Secret : sig
  type t
  val c : <t>{} @@ const
end = M
let my_erase (c : <'a>{}) = Stag.Code.erase c
include .~([ Stag.Toplevel.let_ "v1" [] (Stag.Code.erase Secret.c)
           ; Stag.Toplevel.let_ "v2" [] (my_erase Secret.c)
           ])
let bad1 : int = v1
let bad2 : int = v2
|};
  [%expect
    {|
    == treewalk
    File "a.stag", line 14, characters 17-19:
    14 | let bad1 : int = v1
                          ^^
    Error: This expression has type A.Secret.t but an expression was expected of type int
    File "a.stag", line 15, characters 17-19:
    15 | let bad2 : int = v2
                          ^^
    Error: This expression has type A.Secret.t but an expression was expected of type int

    == runtime_eval
    File "a.stag", line 14, characters 17-19:
    14 | let bad1 : int = v1
                          ^^
    Error: This expression has type A.Secret.t but an expression was expected of type int
    File "a.stag", line 15, characters 17-19:
    15 | let bad2 : int = v2
                          ^^
    Error: This expression has type A.Secret.t but an expression was expected of type int
    |}]
;;

let%expect_test "Stag.Code.erase preserves sealed functor private values, \
                 record fields, and variant constructors"
  =
  run_both
    {|
module type S = sig type t end
module F (X : S) : sig
  val c : <int>{} @@ const
  val c_rec : <int>{} @@ const
  val c_var : <int>{} @@ const
end = struct
  type priv_rec = { secret_f : int }
  type priv_var = Secret_ctor of int
  let secret = 123
  let c = .< secret >.
  let c_rec = .< ({ secret_f = 456 }).secret_f >.
  let c_var = .< match Secret_ctor 789 with Secret_ctor n -> n >.
end
module A = F (struct type t = int end)
include .~([ Stag.Toplevel.let_ "v" [] (Stag.Code.erase A.c)
           ; Stag.Toplevel.let_ "v_rec" [] (Stag.Code.erase A.c_rec)
           ; Stag.Toplevel.let_ "v_var" [] (Stag.Code.erase A.c_var)
           ])
let main =
  print_int v;
  print_string " ";
  print_int v_rec;
  print_string " ";
  print_int v_var;
  print_endline ""
|};
  [%expect
    {|
    == treewalk
    module A : sig
      module type S = sig
        type t
      end
      module F (X : sig
        type t
      end) : sig
        val c : <int>{}
        val c_rec : <int>{}
        val c_var : <int>{}
      end
      module A : sig
        val c : <int>{}
        val c_rec : <int>{}
        val c_var : <int>{}
      end
      val v : int
      val v_rec : int
      val v_var : int
      val main : unit
    end
    --- output ---
    123 456 789

    == runtime_eval
    module A : sig
      module type S = sig
        type t
      end
      module F (X : sig
        type t
      end) : sig
        val c : <int>{}
        val c_rec : <int>{}
        val c_var : <int>{}
      end
      module A : sig
        val c : <int>{}
        val c_rec : <int>{}
        val c_var : <int>{}
      end
      val v : int
      val v_rec : int
      val v_var : int
      val main : unit
    end
    --- output ---
    123 456 789
    |}]
;;

let%expect_test "nested In_viewpoint stays opaque inside inspectable outer \
                 syntax"
  =
  run_both
    {|
module type S = sig type t end
module F (X : S) : sig
  val c : <int>{} @@ const
end = struct
  let secret = 123
  let c = .< secret >.
end
module A = F (struct type t = int end)
module Secret : sig
  type t
  val c : <t>{} @@ const
  val to_int : t -> int
end = struct
  type t = int
  let c = .< 42 >.
  let to_int x = x
end
let c2 = .< Int.add 1 .~(A.c) >.
let c3 = .< (10, .~(Secret.c)) >.
let inspect_c2 =
  match Stag.Code.erase c2 with
  | Stag.Expr.App *(Stag.Expr.App *(Stag.Expr.Var (Stag.Path.Ref r, _), Stag.Expr.Lit (Stag.Lit.Int 1)), Stag.Expr.Sealed _) ->
    String.append (Stag.Value_ref.name r) ":app_with_sealed"
  | _ -> "unexpected"
let inspect_c3 =
  match Stag.Code.erase c3 with
  | Stag.Expr.Tuple [ Stag.Expr.Lit (Stag.Lit.Int 10); Stag.Expr.Sealed _ ] ->
    "tuple_with_sealed"
  | _ -> "unexpected"
include .~([ Stag.Toplevel.let_ "v2" [] (Stag.Code.erase c2)
           ; Stag.Toplevel.let_ "v3" [] (Stag.Code.erase c3)
           ])
let ok3 : int * Secret.t = v3
let main =
  print_endline inspect_c2;
  print_endline inspect_c3;
  print_int v2;
  print_string " ";
  (match ok3 with
   | n, s ->
     print_int n;
     print_string " ";
     print_int (Secret.to_int s);
     print_endline "")
|};
  [%expect
    {|
    == treewalk
    module A : sig
      module type S = sig
        type t
      end
      module F (X : sig
        type t
      end) : sig
        val c : <int>{}
      end
      module A : sig
        val c : <int>{}
      end
      module Secret : sig
        type t
        val c : <t>{}
        val to_int : t -> int
      end
      val c2 : <int>{..'a}
      val c3 : <int * Secret.t>{..'a}
      val inspect_c2 : string
      val inspect_c3 : string
      val v2 : int
      val v3 : int * Secret.t
      val ok3 : int * Secret.t
      val main : unit
    end
    --- output ---
    add:app_with_sealed
    tuple_with_sealed
    124 10 42

    == runtime_eval
    module A : sig
      module type S = sig
        type t
      end
      module F (X : sig
        type t
      end) : sig
        val c : <int>{}
      end
      module A : sig
        val c : <int>{}
      end
      module Secret : sig
        type t
        val c : <t>{}
        val to_int : t -> int
      end
      val c2 : <int>{..'a}
      val c3 : <int * Secret.t>{..'a}
      val inspect_c2 : string
      val inspect_c3 : string
      val v2 : int
      val v3 : int * Secret.t
      val ok3 : int * Secret.t
      val main : unit
    end
    --- output ---
    add:app_with_sealed
    tuple_with_sealed
    124 10 42
    |}];
  (* Extracting the second element of c3 and splicing it keeps Secret.t
     abstract. *)
  run_both
    ~run:false
    {|
module Secret : sig
  type t
  val c : <t>{} @@ const
end = struct
  type t = int
  let c = .< 42 >.
end
let c3 = .< (10, .~(Secret.c)) >.
let second_elem _ =
  match Stag.Code.erase c3 with
  | Stag.Expr.Tuple [ _; s ] -> s
  | _ -> raise (Failure "unexpected")
include .~([ Stag.Toplevel.let_ "s" [] (second_elem ()) ])
let bad : int = s
|};
  [%expect
    {|
    == treewalk
    File "a.stag", line 15, characters 16-17:
    15 | let bad : int = s
                         ^
    Error: This expression has type A.Secret.t but an expression was expected of type int

    == runtime_eval
    File "a.stag", line 15, characters 16-17:
    15 | let bad : int = s
                         ^
    Error: This expression has type A.Secret.t but an expression was expected of type int
    |}]
;;

let%expect_test "non-sealed quotes are unchanged (no Sealed wrapper)" =
  run_both
    {|
module Unsealed = struct
  let c = .< 41 >.
end
let shape1 =
  match Stag.Code.erase .< Int.add 1 2 >. with
  | Stag.Expr.App *(Stag.Expr.App *(Stag.Expr.Var (Stag.Path.Ref r, _), Stag.Expr.Lit (Stag.Lit.Int 1)), Stag.Expr.Lit (Stag.Lit.Int 2)) ->
    String.append (Stag.Value_ref.name r) "(1,2)"
  | _ -> "unexpected"
let shape2 =
  match Stag.Code.erase .< Int.add 1 .~(Unsealed.c) >. with
  | Stag.Expr.App *(Stag.Expr.App *(Stag.Expr.Var (Stag.Path.Ref r, _), Stag.Expr.Lit (Stag.Lit.Int 1)), Stag.Expr.Lit (Stag.Lit.Int 41)) ->
    String.append (Stag.Value_ref.name r) "(1,41)"
  | _ -> "unexpected"
let main =
  print_endline shape1;
  print_endline shape2
|};
  [%expect
    {|
    == treewalk
    module A : sig
      module Unsealed : sig
        val c : <int>{..'a}
      end
      val shape1 : string
      val shape2 : string
      val main : unit
    end
    --- output ---
    add(1,2)
    add(1,41)

    == runtime_eval
    module A : sig
      module Unsealed : sig
        val c : <int>{..'a}
      end
      val shape1 : string
      val shape2 : string
      val main : unit
    end
    --- output ---
    add(1,2)
    add(1,41)
    |}]
;;

let%expect_test "Stag.Code.erase preserves abstraction through local \
                 transparent type aliases"
  =
  run_both
    ~run:false
    {|
module M = struct
  type t = int
  let c = .< 42 >.
end
module Secret_view : sig
  type t
  val c : <t>{} @@ const
end = M
module Secret : sig
  type t
  val c : <t>{} @@ const
end = struct
  type t = int
  let c = .< 42 >.
end
type alias_view = Secret_view.t
type alias_secret = Secret.t
let cv : <alias_view>{} = Secret_view.c
let cs : <alias_secret>{} = Secret.c
include .~([ Stag.Toplevel.let_ "lv" [] (Stag.Code.erase cv)
           ; Stag.Toplevel.let_ "ls" [] (Stag.Code.erase cs)
           ])
let ok_v : alias_view = lv
let ok_s : alias_secret = ls
let bad_v : int = lv
let bad_s : int = ls
|};
  [%expect
    {|
    == treewalk
    File "a.stag", line 26, characters 18-20:
    26 | let bad_v : int = lv
                           ^^
    Error: This expression has type A.Secret_view.t but an expression was expected of type int
    File "a.stag", line 27, characters 18-20:
    27 | let bad_s : int = ls
                           ^^
    Error: This expression has type A.Secret.t but an expression was expected of type int

    == runtime_eval
    File "a.stag", line 26, characters 18-20:
    26 | let bad_v : int = lv
                           ^^
    Error: This expression has type A.Secret_view.t but an expression was expected of type int
    File "a.stag", line 27, characters 18-20:
    27 | let bad_s : int = ls
                           ^^
    Error: This expression has type A.Secret.t but an expression was expected of type int
    |}]
;;
