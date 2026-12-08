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

let%expect_test "polymorphic splice into a quote preserves sealed_ty" =
  (* Critical 1 repro: wrap : <'a>{} -> <int * 'a>{} applied to Secret.c *)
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
let wrap (x : <'a>{}) : <int * 'a>{} = .< (1, .~(x)) >.
let w = wrap Secret.c
include .~([ Stag.Toplevel.let_ "v" [] (Stag.Code.erase w) ])
let ok : int * Secret.t = v
let main =
  match ok with
  | a, b ->
    print_int a;
    print_string " ";
    print_int (Secret.to_int b);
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
      val wrap : <'a>{} -> <int * 'a>{}
      val w : <int * Secret.t>{}
      val v : int * Secret.t
      val ok : int * Secret.t
      val main : unit
    end
    --- output ---
    1 42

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
      val wrap : <'a>{} -> <int * 'a>{}
      val w : <int * Secret.t>{}
      val v : int * Secret.t
      val ok : int * Secret.t
      val main : unit
    end
    --- output ---
    1 42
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
let wrap (x : <'a>{}) : <int * 'a>{} = .< (1, .~(x)) >.
let w = wrap Secret.c
include .~([ Stag.Toplevel.let_ "v" [] (Stag.Code.erase w) ])
let proof : int = match v with _, x -> x
|};
  [%expect
    {|
    == treewalk
    File "a.stag", line 13, characters 18-40:
    13 | let proof : int = match v with _, x -> x
                           ^^^^^^^^^^^^^^^^^^^^^^
    Error: This expression has type A.Secret.t but an expression was expected of type int

    == runtime_eval
    File "a.stag", line 13, characters 18-40:
    13 | let proof : int = match v with _, x -> x
                           ^^^^^^^^^^^^^^^^^^^^^^
    Error: This expression has type A.Secret.t but an expression was expected of type int
    |}]
;;

let%expect_test "expression splice inside sealed module preserves viewpoint" =
  (* Should-fix 4 repro: Interpreter.splice preserves viewpoint *)
  run_both
    {|
module Secret : sig
  type t
  val is_transparent : bool
end = struct
  type t = int
  let c = .< 42 >.
  let is_transparent =
    .~(match Stag.Code.erase c with
       | Stag.Expr.Lit (Stag.Lit.Int 42) -> .< true >.
       | _ -> .< false >.)
end
let main =
  print_endline (match Secret.is_transparent with | true -> "true" | false -> "false")
|};
  [%expect
    {|
    == treewalk
    module A : sig
      module Secret : sig
        type t
        val is_transparent : bool
      end
      val main : unit
    end
    --- output ---
    true

    == runtime_eval
    module A : sig
      module Secret : sig
        type t
        val is_transparent : bool
      end
      val main : unit
    end
    --- output ---
    true
    |}]
;;

let%expect_test "first-class Stag.Code.erase captures definition viewpoint" =
  (* Should-fix 5 repro: Secret.eraser, Secret.eraser_eta, Secret.get_eraser *)
  run_both
    {|
let show_expr (e : Stag.Expr.t) =
  match e with
  | Stag.Expr.Lit (Stag.Lit.Int n) -> Int.to_string n
  | Stag.Expr.Sealed _ -> "Sealed"
  | _ -> "other"

module Secret : sig
  type t
  val c : <t>{} @@ const
  val eraser : <t>{} -> Stag.Expr.t
  val eraser_eta : <t>{} -> Stag.Expr.t
  val get_eraser : unit -> (<t>{} -> Stag.Expr.t)
end = struct
  type t = int
  let c = .< 42 >.
  let eraser = Stag.Code.erase
  let eraser_eta x = Stag.Code.erase x
  let get_eraser _ = Stag.Code.erase
end

let ext_eraser = Stag.Code.erase

let main =
  print_endline (show_expr (Secret.eraser Secret.c));
  print_endline (show_expr (Secret.eraser_eta Secret.c));
  print_endline (show_expr ((Secret.get_eraser ()) Secret.c));
  print_endline (show_expr (ext_eraser Secret.c))
|};
  [%expect
    {|
    == treewalk
    module A : sig
      val show_expr : Stag.Expr.t -> string
      module Secret : sig
        type t
        val c : <t>{}
        val eraser : <t>{} -> Stag.Expr.t
        val eraser_eta : <t>{} -> Stag.Expr.t
        val get_eraser : unit -> <t>{} -> Stag.Expr.t
      end
      val ext_eraser : <'a>{..'b} -> Stag.Expr.t
      val main : unit
    end
    --- output ---
    42
    42
    42
    Sealed

    == runtime_eval
    module A : sig
      val show_expr : Stag.Expr.t -> string
      module Secret : sig
        type t
        val c : <t>{}
        val eraser : <t>{} -> Stag.Expr.t
        val eraser_eta : <t>{} -> Stag.Expr.t
        val get_eraser : unit -> <t>{} -> Stag.Expr.t
      end
      val ext_eraser : <'a>{..'b} -> Stag.Expr.t
      val main : unit
    end
    --- output ---
    42
    42
    42
    Sealed
    |}]
;;

let%expect_test "no over-sealing inside M/Secret or outside in unsealed Sub" =
  (* Should-fix 3 repro: inside-seal erase and unsealed submodule erasing pair *)
  run_both
    {|
let show_expr (e : Stag.Expr.t) =
  match e with
  | Stag.Expr.Lit (Stag.Lit.Int n) -> Int.to_string n
  | Stag.Expr.Tuple (Cons b) ->
    (match b.* with
     | a, Cons b2 ->
       (match b2.* with
        | c, Nil -> String.concat "" ["("; show_expr a; ","; show_expr c; ")"]
        | _ -> "tuple")
     | _ -> "tuple")
  | Stag.Expr.Sealed _ -> "Sealed"
  | _ -> "other"

module Secret : sig
  type t
  val c : <t>{} @@ const
  val erase_inside : unit -> Stag.Expr.t
end = struct
  type t = int
  let c = .< 42 >.
  let pair : <int * t>{} = .< (1, .~c) >.
  let erase_inside _ = Stag.Code.erase pair
end

let pair_code = .< (10, .~(Secret.c)) >.

module Sub = struct
  let erased_pair _ = Stag.Code.erase pair_code
end

let main =
  print_endline (show_expr (Secret.erase_inside ()));
  print_endline (show_expr (Sub.erased_pair ()))
|};
  [%expect
    {|
    == treewalk
    module A : sig
      val show_expr : Stag.Expr.t -> string
      module Secret : sig
        type t
        val c : <t>{}
        val erase_inside : unit -> Stag.Expr.t
      end
      val pair_code : <int * Secret.t>{..'a}
      module Sub : sig
        val erased_pair : 'a -> Stag.Expr.t
      end
      val main : unit
    end
    --- output ---
    (1,42)
    (10,Sealed)

    == runtime_eval
    module A : sig
      val show_expr : Stag.Expr.t -> string
      module Secret : sig
        type t
        val c : <t>{}
        val erase_inside : unit -> Stag.Expr.t
      end
      val pair_code : <int * Secret.t>{..'a}
      module Sub : sig
        val erased_pair : 'a -> Stag.Expr.t
      end
      val main : unit
    end
    --- output ---
    (1,42)
    (10,Sealed)
    |}]
;;

let%expect_test "Resolved_names.same_sealed_expr and Splice_agreement compare \
                 sealed_ty"
  =
  (* Should-fix 6: direct test of Resolved_names.same_sealed_expr *)
  let vp = Stag_types.Module_path.program [ Name "M" ] in
  let lit42 =
    Stag_common.Located.create
      ~loc:Stag_common.Loc.none
      (Stag_syntax.Syntax.Expr.Lit (Int 42L))
  in
  let s1 =
    Canonical_name.create (Module_path.of_names Program [ "A"; "S1" ]) "t"
  in
  let s2 =
    Canonical_name.create (Module_path.of_names Program [ "A"; "S2" ]) "t"
  in
  let ty_s1 = Stag_types.Type.TCon (s1, []) in
  let ty_s2 = Stag_types.Type.TCon (s2, []) in
  let mk sealed_ty : Stag_syntax.Syntax.Sealed_expr.t =
    { viewpoint = vp; sealed_ty; expr = lit42 }
  in
  let same a b ~same_name =
    Stag_eval.Resolved_names.same_sealed_expr a b ~same_name
  in
  let same_ty =
    same (mk (Some ty_s1)) (mk (Some ty_s1)) ~same_name:Module_path.equal
  in
  let diff_ty =
    same (mk (Some ty_s1)) (mk (Some ty_s2)) ~same_name:Module_path.equal
  in
  let some_vs_none =
    same (mk (Some ty_s1)) (mk None) ~same_name:Module_path.equal
  in
  let diff_tuple =
    same
      (mk (Some (Stag_types.Type.TTuple [ Stag_types.Type.int; ty_s1 ])))
      (mk (Some (Stag_types.Type.TTuple [ Stag_types.Type.string; ty_s1 ])))
      ~same_name:Module_path.equal
  in
  let renamed ~from ~to_ a b =
    Module_path.equal a b
    || [%equal: Module_path.t * Module_path.t] (a, b) (from, to_)
  in
  let mapped_functor_param =
    same
      (mk (Some ty_s1))
      (mk (Some ty_s2))
      ~same_name:
        (renamed ~from:(Canonical_name.path s1) ~to_:(Canonical_name.path s2))
  in
  (* Viewpoints that are instances, not names: [F(X)] in the body, [F(A)] in the
     instance. *)
  let instance arg =
    Module_path.program
      [ Apply (Name "F", [ Module_path.of_names Program [ arg ] ]) ]
  in
  let at viewpoint : Stag_syntax.Syntax.Sealed_expr.t =
    { viewpoint; sealed_ty = None; expr = lit42 }
  in
  let instance_viewpoints =
    same
      (at (instance "X"))
      (at (instance "A"))
      ~same_name:(renamed ~from:(instance "X") ~to_:(instance "A"))
  in
  let other_instance_viewpoints =
    same
      (at (instance "X"))
      (at (instance "B"))
      ~same_name:(renamed ~from:(instance "X") ~to_:(instance "A"))
  in
  print_s
    [%message
      (same_ty : bool)
        (diff_ty : bool)
        (some_vs_none : bool)
        (diff_tuple : bool)
        (mapped_functor_param : bool)
        (instance_viewpoints : bool)
        (other_instance_viewpoints : bool)];
  [%expect
    {|
    ((same_ty true) (diff_ty false) (some_vs_none false) (diff_tuple false)
     (mapped_functor_param true) (instance_viewpoints true)
     (other_instance_viewpoints false))
    |}];
  (* Should-fix 6: Splice_agreement rejects functor splice whose sealed_ty
     differs between functor body and instance (same viewpoint M and expr 42,
     only sealed_ty S1.t vs S2.t differs!) *)
  run_both
    ~run:false
    {|
module M = struct
  type t = int
  let c = .< 42 >.
end
module S1 : sig
  type t
  val c : <t>{} @@ const
end = M
module S2 : sig
  type t
  val c : <t>{} @@ const
end = M
module type S = sig
  type t
end
module Arg = struct
  type t = int
end
module G (X : S) = struct
  type g = X.t
end
let is_arg_g ty =
  match Stag.Type.expr ty with
  | Stag.Type_expr.Con (Stag.Path.Ref r, _) ->
    (match Stag.Type_ref.path r with
     | Stag.Type_ref.Path.Program names ->
       String.equal (String.concat "." names) "A.G(.A.Arg).g"
     | Stag.Type_ref.Path.Prelude _ -> false)
  | _ -> false
module F (O : S) = struct
  module GA = G (Arg)
  let v =
    .~(match is_arg_g (type GA.g) with
       | true -> Stag.Code.erase S1.c
       | false -> Stag.Code.erase S2.c)
end
module I = F (Arg)
|};
  [%expect
    {|
    == treewalk
    File "a.stag", lines 34-36, characters 4-39:
    34 |     .~(match is_arg_g (type GA.g) with
    35 |        | true -> Stag.Code.erase S1.c
    36 |        | false -> Stag.Code.erase S2.c)
    Error: This splice expands differently in the instance A.F(A.Arg) than in A.F's body: a functor's splices must give the same code for every argument

    == runtime_eval
    File "a.stag", lines 34-36, characters 4-39:
    34 |     .~(match is_arg_g (type GA.g) with
    35 |        | true -> Stag.Code.erase S1.c
    36 |        | false -> Stag.Code.erase S2.c)
    Error: This splice expands differently in the instance A.F(A.Arg) than in A.F's body: a functor's splices must give the same code for every argument
    |}]
;;
