open! Import
module Implicit_entry = Stag_typecheck.Implicit_entry
module Interpreter = Stag_eval.Interpreter
module Interpreter_intf = Stag_eval.Interpreter_intf
module Parser = Stag_syntax.Parser
module Signature = Stag_types.Signature
module Stamp_counter = Stag_common.Stamp_counter
module Typecheck = Stag_typecheck.Typecheck
module Typecheck_error = Stag_typecheck.Typecheck_error

module Noop_interpreter : Interpreter_intf.S = struct
  module Value = struct
    type t = unit [@@deriving sexp_of]

    let to_string_hum ?max_length:_ () = "()"
    let type_id = Type_equal.Id.create ~name:"noop_value" sexp_of_t
    let same () () ~same_name:_ = true

    let to_syntax _ () ~loc:_ =
      Or_error.error_string "noop interpreter does not evaluate"
    ;;
  end

  type t = unit

  let type_id = Type_equal.Id.create ~name:"noop_interp" sexp_of_unit
  let create ~stamps:_ () = ()
  let set_output () _ = ()
  let set_argv () _ = ()
  let with_input () _ ~f = f ()
  let with_output () _ ~f = f ()
  let set_limits () _ = ()
  let set_check_code () _ = ()
  let set_viewpoint_seal () _ = ()
  let set_fresh_type_id () _ = ()
  let set_frames () _ = ()
  let add_type_decl () ~name:_ ~decl:_ = ()
  let add_scc () _ ~allocations:_ = ()

  let splice () ~code:_ ~owner:_ ~level:_ ~viewpoint:_ ~entry:_ ~reflect:_ =
    Or_error.error_string "noop interpreter does not splice"
  ;;

  let run () ?viewpoint:_ _ ~level:_ ~reflect:_ =
    Or_error.error_string "noop interpreter does not run"
  ;;

  let apply_syntax
    ()
    ?viewpoint:_
    ()
    ~input_kind:_
    ~input:_
    ~output_kind:_
    ~loc:_
    ~reflect:_
    =
    Or_error.error_string "noop interpreter does not apply_syntax"
  ;;

  let run_expect_test () _ ~on_expect:_ = Ok ()
  let eval_expr ?bindings:_ () _ = Ok ()
  let eval_toplevel () ~ident:_ = Ok ()
  let find () ~ident:_ = Ok ()
end

let check_raw ?prelude src =
  match Parser.program ~file:"test.stag" src with
  | Error err ->
    printf "PARSE ERROR: %s\n" (Parser.Error.message err);
    None
  | Ok toplevels ->
    let stamps = Stamp_counter.create () in
    let interpreter = Interpreter.create (module Noop_interpreter) ~stamps in
    let prelude =
      Option.map prelude ~f:(fun psrc ->
        match Parser.program ~file:"prelude.stag" psrc with
        | Ok items -> items
        | Error err -> failwith (Parser.Error.message err))
    in
    let checker = Typecheck.create ~stamps ~interpreter ?prelude () in
    (match Typecheck.typecheck checker ~program:toplevels with
     | Ok checked -> Some checked
     | Error failed ->
       List.iter failed.errors ~f:(fun err ->
         printf "ERROR: %s\n" (Typecheck_error.message err));
       None)
;;

let check ?(interface = false) src =
  Option.iter (check_raw src) ~f:(fun checked ->
    let out =
      if interface
      then
        Signature.interface_to_string_hum
          ~crosses:checked.crosses
          ~crosses_access:checked.crosses_access
          checked.signature
          ~path:[]
        |> Option.value ~default:"<none>"
      else
        Signature.to_string_hum
          ~crosses_access:checked.crosses_access
          checked.signature
    in
    print_endline out)
;;

let show_entries (entries : Implicit_entry.t list) =
  List.map entries ~f:(fun e ->
    let sigs =
      Set.to_list e.named_sigs
      |> List.map ~f:Canonical_name.to_string
      |> String.concat ~sep:", "
    in
    sprintf "%s [%s]" (Module_path.to_string e.path) sigs)
;;

let%expect_test "ground, alias, functor-apply, and parameterised implicit \
                 modules"
  =
  check
    {|
module type Free = sig
  type t
  val free : t -> unit
end

module type Copy = sig
  include Free
  val copy : t -> t
end

implicit module Int_copy : Copy with type t = int = struct
  type t = int
  let free (_ : int) = ()
  let copy (x : int) = x
end

let copied = Int_copy.copy 42

(* Ground alias with and without explicit signature annotation *)
module Bool_impl : Copy with type t = bool = struct
  type t = bool
  let free (_ : bool) = ()
  let copy (x : bool) = x
end

implicit module Bool_copy_inferred = Bool_impl
implicit module Bool_copy_explicit : Free with type t = bool = Bool_impl

(* Functor application as implicit module *)
module Make_copy (E : Copy) : Copy with type t = list[E.t] = struct
  type t = list[E.t]
  let free (_ : list[E.t]) = ()
  let copy (xs : list[E.t]) = xs
end

implicit module Int_list_copy = Make_copy (Int_copy)

(* Type-parameterised implicit module *)
type wrapper['a] = Wrap of 'a

implicit module Wrapper_copy ['a] : Copy with type t = wrapper['a] = struct
  type t = wrapper['a]
  let free (_ : wrapper['a]) = ()
  let copy (w : wrapper['a]) = w
end

(* Implicit-parameterised implicit module *)
implicit module List_copy {E : Copy} : Copy with type t = list[E.t] = struct
  type t = list[E.t]
  let free (_ : list[E.t]) = ()
  let copy (xs : list[E.t]) = xs
end

implicit module Pair_copy {A : Copy} {B : Copy} : Copy with type t = A.t * B.t = struct
  type t = A.t * B.t
  let free (p : A.t * B.t) =
    match p with
    | (a, b) ->
      let _ = A.free a in
      B.free b
  let copy (p : A.t * B.t) =
    match p with
    | (a, b) -> (A.copy a, B.copy b)
end
|};
  [%expect
    {|
    module type Free = sig
      type t
      val free : t -> unit
    end
    module type Copy = sig
      type t
      val free : t -> unit
      val copy : t -> t
    end
    implicit module Int_copy : Copy with type t = int
    val copied : int
    module Bool_impl : sig
      type t = bool
      val free : t -> unit
      val copy : t -> t
    end
    implicit module Bool_copy_inferred : Copy with type t = bool
    implicit module Bool_copy_explicit : Free with type t = bool
    module Make_copy (E : sig
      type t
      val free : t -> unit
      val copy : t -> t
    end) : sig
      type t = list[E.t]
      val free : list[E.t] -> unit
      val copy : list[E.t] -> list[E.t]
    end
    implicit module Int_list_copy : Copy with type t = list[int]
    type wrapper['a] = Wrap of 'a
    implicit module Wrapper_copy ['a] : Copy with type t = wrapper['a]
    implicit module List_copy {E : Copy} : Copy with type t = list[E.t]
    implicit module Pair_copy {A : Copy} {B : Copy} : Copy with type t = A.t * B.t
    |}]
;;

let%expect_test "implicit module errors: missing sig, unsealed alias, \
                 non-parametric ['a]"
  =
  check
    {|
module type Copy = sig
  type t
  val copy : t -> t
end

implicit module Missing_sig = struct
  type t = int
  let copy (x : int) = x
end
|};
  check
    {|
module type Copy = sig
  type t
  val copy : t -> t
end

module Plain = struct
  type t = int
  let copy (x : int) = x
end

implicit module Unsealed_alias = Plain

implicit module Anonymous_sig : sig
  type t = int
  val copy : t -> t
end = struct
  type t = int
  let copy (x : int) = x
end

type box_wrap['a] = Box_wrap of 'a

implicit module Bad_parametric ['a] : Copy with type t = box_wrap['a] = struct
  type t = box_wrap['a]
  let copy (w : box_wrap['a]) =
    match w with
    | Box_wrap x ->
      let _ = (x : int) in
      Box_wrap x
end
|};
  [%expect
    {|
    PARSE ERROR: an `implicit module` with a `struct ... end` body requires a signature annotation `: S`
    ERROR: Implicit module `Unsealed_alias` has no named signature; annotate it with a named module type or `include` a named module type
    ERROR: Implicit module `Anonymous_sig` has no named signature; annotate it with a named module type or `include` a named module type
    ERROR: This expression has type Bad_parametric.'a but an expression was expected of type int
    |}]
;;

let%expect_test "transitive include registration and lexical/companion queries" =
  let src =
    {|
module type Free = sig
  type t
  val free : t -> unit
end

module type Copy = sig
  include Free
  val copy : t -> t
end

module type Eq = sig
  type t
  val eq : t -> t -> bool
end

module type Show = sig
  type t
  val show : t -> string
end

implicit module Int_copy : Copy with type t = int = struct
  type t = int
  let free (_ : int) = ()
  let copy (x : int) = x
end

implicit module Int_bundle : sig
  include Eq with type t = int
  include Show with type t = int
end = struct
  type t = int
  let eq (a : int) (b : int) = Int.equal a b
  let show (_ : int) = "int"
end

module Inner = struct
  type t = Mk of int
  implicit module Copy : Copy with type t = t = struct
    type nonrec t = t
    let free (_ : t) = ()
    let copy (x : t) = x
  end
end
|}
  in
  Option.iter (check_raw src) ~f:(fun checked ->
    print_endline
      (Signature.to_string_hum
         ~crosses_access:checked.crosses_access
         checked.signature);
    let free_cn = Canonical_name.toplevel "Free" in
    let copy_cn = Canonical_name.toplevel "Copy" in
    let eq_cn = Canonical_name.toplevel "Eq" in
    let show_cn = Canonical_name.toplevel "Show" in
    print_s
      [%message
        "lexical_at_Inner_for_Free"
          ~scopes:
            (List.map
               (Typecheck.Checked.lexical_implicits
                  ~sig_name:free_cn
                  ~path:[ "Inner" ]
                  checked)
               ~f:show_entries
             : string list list)];
    print_s
      [%message
        "lexical_at_root_for_Eq"
          ~scopes:
            (List.map
               (Typecheck.Checked.lexical_implicits
                  ~sig_name:eq_cn
                  ~path:[]
                  checked)
               ~f:show_entries
             : string list list)];
    print_s
      [%message
        "lexical_at_root_for_Show"
          ~scopes:
            (List.map
               (Typecheck.Checked.lexical_implicits
                  ~sig_name:show_cn
                  ~path:[]
                  checked)
               ~f:show_entries
             : string list list)];
    print_s
      [%message
        "companion_of_Inner_for_Copy"
          ~entries:
            (show_entries
               (Typecheck.Checked.companion_implicits
                  ~sig_name:copy_cn
                  ~viewpoint:[]
                  checked
                  (Module_path.program [ Name "Inner" ]))
             : string list)]);
  [%expect
    {|
    module type Free = sig
      type t
      val free : t -> unit
    end
    module type Copy = sig
      type t
      val free : t -> unit
      val copy : t -> t
    end
    module type Eq = sig
      type t
      val eq : t -> t -> bool
    end
    module type Show = sig
      type t
      val show : t -> string
    end
    implicit module Int_copy : Copy with type t = int
    implicit module Int_bundle : sig
      include Eq with type t = int
      include Show with type t = int
    end
    module Inner : sig
      type t = Mk of int
      implicit module Copy : Copy with type t = t
    end

    (lexical_at_Inner_for_Free
     (scopes (("Inner.Copy [Copy, Free]") ("Int_copy [Copy, Free]"))))
    (lexical_at_root_for_Eq (scopes (("Int_bundle [Eq, Show]"))))
    (lexical_at_root_for_Show (scopes (("Int_bundle [Eq, Show]"))))
    (companion_of_Inner_for_Copy (entries ("Inner.Copy [Copy, Free]")))
    |}]
;;

let%expect_test "sealing hides non-exported implicits and enforces implicit \
                 keyword in sigs"
  =
  let sealed_src =
    {|
module type Copy = sig
  type t
  val copy : t -> t
end

module type Eq = sig
  type t
  val eq : t -> t -> bool
end

module M : sig
  type t
  implicit module Copy : Copy with type t = t
end = struct
  type t = int
  implicit module Copy : Copy with type t = int = struct
    type t = int
    let copy (x : int) = x
  end
  implicit module Hidden_eq : Eq with type t = int = struct
    type t = int
    let eq (a : int) (b : int) = Int.equal a b
  end
end

let use_exported (x : M.t) = M.Copy.copy x
|}
  in
  Option.iter (check_raw sealed_src) ~f:(fun checked ->
    print_endline
      (Signature.interface_to_string_hum
         ~crosses:checked.crosses
         ~crosses_access:checked.crosses_access
         checked.signature
         ~path:[ "M" ]
       |> Option.value ~default:"<none>");
    let m_path = Module_path.program [ Name "M" ] in
    print_s
      [%message
        "companion_from_outside_M"
          ~entries:
            (show_entries
               (Typecheck.Checked.companion_implicits
                  ~viewpoint:[]
                  checked
                  m_path)
             : string list)];
    print_s
      [%message
        "companion_from_inside_M"
          ~entries:
            (show_entries
               (Typecheck.Checked.companion_implicits
                  ~viewpoint:[ "M" ]
                  checked
                  m_path)
             : string list)]);
  (* Accessing a hidden implicit module outside the seal is rejected. *)
  check
    {|
module type Copy = sig
  type t
  val copy : t -> t
end

module type Eq = sig
  type t
  val eq : t -> t -> bool
end

module M : sig
  type t
  implicit module Copy : Copy with type t = t
end = struct
  type t = int
  implicit module Copy : Copy with type t = int = struct
    type t = int
    let copy (x : int) = x
  end
  implicit module Hidden_eq : Eq with type t = int = struct
    type t = int
    let eq (a : int) (b : int) = Int.equal a b
  end
end

let bad = M.Hidden_eq.eq
|};
  (* Plain module cannot satisfy an `implicit module` item in a signature. *)
  check
    {|
module type Copy = sig
  type t
  val copy : t -> t
end

module Bad : sig
  implicit module Int_copy : Copy with type t = int
end = struct
  module Int_copy : Copy with type t = int = struct
    type t = int
    let copy (x : int) = x
  end
end
|};
  (* Mismatched implicit parameters rejected in signature matching. *)
  check
    {|
module type Copy = sig
  type t
  val copy : t -> t
end

module Bad_params : sig
  implicit module List_copy {E : Copy} : Copy with type t = list[E.t]
end = struct
  implicit module List_copy : Copy with type t = list[int] = struct
    type t = list[int]
    let copy (xs : list[int]) = xs
  end
end
|};
  [%expect
    {|
    type t
    implicit module Copy : Copy with type t = t

    (companion_from_outside_M (entries ("M.Copy [Copy]")))
    (companion_from_inside_M (entries ("M.Copy [Copy]" "M.Hidden_eq [Eq]")))
    ERROR: Unbound module M.Hidden_eq
    ERROR: The signature requires [implicit module Int_copy], but the module's Int_copy is not declared implicit
    ERROR: The implicit module List_copy does not match its declaration in the signature: expected 1 implicit parameters, got 0
    |}]
;;

let%expect_test "structural-decreasing termination check" =
  (* Rejects identity, identity through transparent alias, unused param,
     expanding param, and abstract result type. *)
  check
    {|
module type Copy = sig
  type t
  val copy : t -> t
end

type id['a] = 'a

implicit module Bad_identity {E : Copy} : Copy with type t = E.t = struct
  type t = E.t
  let copy x = E.copy x
end

implicit module Bad_alias_identity {E : Copy} : Copy with type t = id[E.t] = struct
  type t = id[E.t]
  let copy x = E.copy x
end

implicit module Bad_unused {E : Copy} : Copy with type t = int = struct
  type t = int
  let copy (x : int) = x
end

implicit module Bad_expanding ['a] {E : Copy with type t = list['a]} : Copy with type t = 'a = struct
  type t = 'a
  let copy x = x
end

implicit module Bad_abstract_result {E : Copy} : Copy = struct
  type t = list[E.t]
  let copy xs = xs
end

(* Valid: strict subterm even after expanding transparent alias. *)
implicit module Ok_through_alias {E : Copy} : Copy with type t = list[id[E.t]] = struct
  type t = list[id[E.t]]
  let copy xs = xs
end
|};
  [%expect
    {|
    ERROR: Implicit module `Bad_identity` fails the termination check on parameter `E`: its target type is not a strict structural subterm of the result signature's target type
    ERROR: Implicit module `Bad_alias_identity` fails the termination check on parameter `E`: its target type is not a strict structural subterm of the result signature's target type
    ERROR: Implicit module `Bad_unused` fails the termination check on parameter `E`: its target type is not a strict structural subterm of the result signature's target type
    ERROR: Implicit module `Bad_expanding` fails the termination check on parameter `E`: its target type is not a strict structural subterm of the result signature's target type
    ERROR: Implicit module `Bad_abstract_result` fails the termination check on parameter `E`: the result signature has no manifest type member (e.g. `with type t = ...`)
    |}]
;;

let%expect_test "structural-decreasing termination check: multi-type and \
                 cross-signature"
  =
  check
    {|
module type Co = sig
  type t
  type arg
  type yield
  type ret
  val step : t -> arg -> yield
end

module type Call = sig
  type t
  type arg
  type ret
  val call : t -> arg -> ret
end

type fuse['a, 'b] = { a : 'a; b : 'b }

(* Valid: primary type decreases strictly; associated types are preserved or
   existential. *)
implicit module Ok_fuse
  {A : Co}
  {B : Co with type arg = A.arg with type yield = A.yield}
  : Co with type t = fuse[A.t, B.t] with type arg = A.arg with type yield = A.yield with type ret = B.ret = struct
  type t = fuse[A.t, B.t]
  type arg = A.arg
  type yield = A.yield
  type ret = B.ret
  let step x a = A.step x.a a
end

(* Valid: disjoint cross-signature adapter threading parameter types. *)
implicit module Ok_co_call {C : Co with type ret = never}
  : Call with type t = C.t with type arg = C.arg with type ret = C.yield = struct
  type t = C.t
  type arg = C.arg
  type ret = C.yield
  let call x a = C.step x a
end

(* Invalid: multi-type functor that expands another shared type member. *)
implicit module Bad_multi_expand ['a, 'b]
  {E : Co with type t = 'a with type arg = list['b]}
  : Co with type t = list['a] with type arg = 'b with type yield = E.yield with type ret = E.ret = struct
  type t = list['a]
  type arg = 'b
  type yield = E.yield
  type ret = E.ret
  let step _ _ = raise (Failure "unused")
end

(* Invalid: disjoint cross-signature adapter that ignores parameter types
   (only shares a ground constant [never]). *)
implicit module Bad_disjoint_const {C : Co with type ret = never}
  : Call with type t = int with type arg = int with type ret = never = struct
  type t = int
  type arg = int
  type ret = never
  let call _ _ = raise (Failure "unused")
end

(* Invalid: disjoint cross-signature adapter that expands parameter type. *)
implicit module Bad_disjoint_expand ['a] {C : Co with type t = list['a]}
  : Call with type t = 'a with type arg = C.arg with type ret = C.yield = struct
  type t = 'a
  type arg = C.arg
  type ret = C.yield
  let call _ _ = raise (Failure "unused")
end

(* Valid: multi-parameter cross-signature adapter where B's type threads A.t. *)
module type S1 = sig
  type t
  val f : t -> int
end

module type S2 = sig
  type t
  val g : t -> int
end

module type S3 = sig
  type t
  val h : t -> int
end

implicit module Ok_multi_cross {A : S1} {B : S2 with type t = A.t}
  : S3 with type t = A.t = struct
  type t = A.t
  let h x = Int.add (A.f x) (B.g x)
end

(* Invalid: same-signature multi-type cycle counterexample where one member
   shrinks while another constrained member replaces/grows. *)
module type Pair_sig = sig
  type a
  type b
  val f : a -> b -> int
end

implicit module Bad_cycle_1 ['x, 'y]
  {E : Pair_sig with type a = 'x with type b = list['x]}
  : Pair_sig with type a = list['x] with type b = 'y = struct
  type a = list['x]
  type b = 'y
  let f _ _ = 0
end

implicit module Bad_cycle_2 ['x, 'y]
  {E : Pair_sig with type a = list['y] with type b = 'y}
  : Pair_sig with type a = 'x with type b = list['y] = struct
  type a = 'x
  type b = list['y]
  let f _ _ = 0
end
|};
  [%expect
    {|
    ERROR: Implicit module `Bad_multi_expand` fails the termination check on parameter `E`: a constrained type member is not a structural subterm of the result signature's corresponding type member
    ERROR: Implicit module `Bad_disjoint_const` fails the termination check on parameter `C`: the cross-signature adapter does not thread any parameter or variable type from the result signature
    ERROR: Implicit module `Bad_disjoint_expand` fails the termination check on parameter `C`: its target type strictly expands the result signature's target type
    ERROR: Implicit module `Bad_cycle_1` fails the termination check on parameter `E`: a constrained type member is not a structural subterm of the result signature's corresponding type member
    ERROR: Implicit module `Bad_cycle_2` fails the termination check on parameter `E`: a constrained type member is not a structural subterm of the result signature's corresponding type member
    |}]
;;

let%expect_test "active-obligation cycle detection for mutual cross-signature \
                 adapters"
  =
  (* Mutual S1 <-> S2 adapters WITH a base S1_int instance: resolves uniquely
     without ambiguity or depth limit. *)
  check
    {|
module type S1 = sig
  type t
  val f : t -> int
end

module type S2 = sig
  type t
  val g : t -> int
end

implicit module S1_to_S2 {X : S1} : S2 with type t = X.t = struct
  type t = X.t
  let g x = X.f x
end

implicit module S2_to_S1 {X : S2} : S1 with type t = X.t = struct
  type t = X.t
  let f x = X.g x
end

implicit module S1_int : S1 with type t = int = struct
  type t = int
  let f x = x
end

let call1 {X : S1} (x : X.t) : int = X.f x
let call2 {X : S2} (x : X.t) : int = X.g x
let a = call1 1
let b = call2 2
|};
  (* Mutual S1 <-> S2 adapters WITHOUT a base instance: clean No_implicit_found,
     not a depth-64 cliff. *)
  check
    {|
module type S1 = sig
  type t
  val f : t -> int
end

module type S2 = sig
  type t
  val g : t -> int
end

implicit module S1_to_S2 {X : S1} : S2 with type t = X.t = struct
  type t = X.t
  let g x = X.f x
end

implicit module S2_to_S1 {X : S2} : S1 with type t = X.t = struct
  type t = X.t
  let f x = X.g x
end

let call1 {X : S1} (x : X.t) : int = X.f x
let a = call1 1
|};
  [%expect
    {|
    module type S1 = sig
      type t
      val f : t -> int
    end
    module type S2 = sig
      type t
      val g : t -> int
    end
    implicit module S1_to_S2 {X : S1} : S2 with type t = X.t
    implicit module S2_to_S1 {X : S2} : S1 with type t = X.t
    implicit module S1_int : S1 with type t = int
    val call1 : {X : S1} -> X.t -> int
    val call2 : {X : S2} -> X.t -> int
    val a : int
    val b : int

    ERROR: No implicit `S1` for int: via S2_to_S1, missing S2 for int
    |}]
;;

let%expect_test "Package_sig rejects TImplicit values and implicit module items"
  =
  check
    {|
module type Show = sig
  type t
  val show : t -> string
end

module type Bad_val_sig = sig
  val print_any : {S : Show} -> S.t -> string
end

let f (x : (module Bad_val_sig)) = x

module type Bad_item_sig = sig
  implicit module Int_show : Show with type t = int
end

let g (x : (module Bad_item_sig)) = x
|};
  [%expect
    {|
    ERROR: The value `print_any` in a first-class module package cannot take implicit module parameters
    ERROR: First-class module package signatures cannot contain `implicit module Int_show`; implicits are resolved statically
    |}]
;;

let%expect_test "TImplicit and row implicit constraints: elaboration, \
                 printing, restrictions, and Sig_match"
  =
  check
    {|
module type Eq = sig
  type t
  val eq : t -> t -> bool
end

module type Show = sig
  type t
  val show : t -> string
end

module type Copy = sig
  type t
  val copy : t -> t
end

module type Show_alias = Show

module type S = sig
  val show_one : {S : Show} -> S.t -> string
  val eq_and_show : {E : Eq} -> {S : Show with type t = E.t} -> E.t -> string
  val show_poly : {S : Show with type t = 'a} -> 'a -> string
  val copy_row : {..'r} -> {..'r} with ..'r : Copy
end
|};
  (* Misplaced TImplicit rejected in non-leading positions. *)
  check
    {|
module type Show = sig
  type t
  val show : t -> string
end

module type Bad_higher_rank = sig
  val f : ({S : Show} -> S.t -> string) -> int
end

type bad_record = { f : {S : Show} -> S.t -> string }
|};
  (* Row implicit constraint generality in Sig_match: unconstrained row
     satisfies constrained sig, but constrained row does NOT satisfy
     unconstrained sig. *)
  check
    {|
module type Copy = sig
  type t
  val copy : t -> t
end

module Good_row : sig
  val id : {..'r} -> {..'r} with ..'r : Copy
end = struct
  let id (r : {..'r}) = r
end
|};
  (* Constrained row impl does NOT satisfy unconstrained sig. *)
  check
    {|
module type Copy = sig
  type t
  val copy : t -> t
end

module type Constrained = sig
  val id : {..'r} -> {..'r} with ..'r : Copy
end

module Check_sub (M : Constrained) : sig
  val id : {..'r} -> {..'r}
end = struct
  let id = M.id
end
|};
  (* Sig_match on TImplicit: alpha-renamed param names and named sig aliases
     match; mismatched signature names fail. *)
  check
    {|
module type Show = sig
  type t
  val show : t -> string
end

module type Eq = sig
  type t
  val eq : t -> t -> bool
end

module type Show_alias = Show

module type Source = sig
  val f : {S1 : Show} -> S1.t -> string
end

module Good_implicit_match (M : Source) : sig
  val f : {S2 : Show_alias} -> S2.t -> string
end = struct
  let f {S1 : Show} (x : S1.t) = M.f x
end

module Bad_implicit_match (M : Source) : sig
  val f : {E : Eq} -> E.t -> string
end = struct
  let f {S1 : Show} (x : S1.t) = M.f x
end
|};
  [%expect
    {|
    module type Eq = sig
      type t
      val eq : t -> t -> bool
    end
    module type Show = sig
      type t
      val show : t -> string
    end
    module type Copy = sig
      type t
      val copy : t -> t
    end
    module type Show_alias = sig
      type t
      val show : t -> string
    end
    module type S = sig
      val show_one : {S : Show} -> S.t -> string
      val eq_and_show : {E : Eq} -> {S : Show with type t = E.t} -> E.t -> string
      val show_poly : {S : Show with type t = 'a} -> 'a -> string
      val copy_row : {..'a} -> {..'a} with ..'a : Copy
    end

    ERROR: Implicit module parameters `{M : S} -> ...` may only appear at the top level of a value or function type
    ERROR: Implicit module parameters `{M : S} -> ...` may only appear at the top level of a value or function type
    module type Copy = sig
      type t
      val copy : t -> t
    end
    module Good_row : sig
      val id : {..'a} -> {..'a} with ..'a : Copy
    end

    ERROR: The value id has type {..'_a} -> {..'_a} with ..'_a : Copy, which is not as general as the type {..'a} -> {..'a} of the signature
    ERROR: The value f has type {S1 : Show} -> S1.t -> string, which is not as general as the type {E : Eq} -> E.t -> string of the signature
    |}]
;;

let%expect_test "companion_implicits loads prelude modules lazily" =
  let prelude =
    {|
module type Copy = sig
  type t
  val copy : t -> t
end

module My_int = struct
  type t = Mk of int
  implicit module Copy : Copy with type t = t = struct
    type nonrec t = t
    let copy (x : t) = x
  end
end
|}
  in
  Option.iter (check_raw ~prelude "let x = 1") ~f:(fun checked ->
    let copy_cn = Canonical_name.create (Module_path.prelude []) "Copy" in
    let my_int_path = Module_path.prelude [ Name "My_int" ] in
    print_s
      [%message
        "prelude_companion"
          ~entries:
            (show_entries
               (Typecheck.Checked.companion_implicits
                  ~sig_name:copy_cn
                  ~viewpoint:[]
                  checked
                  my_int_path)
             : string list)]);
  [%expect
    {| (prelude_companion (entries ("prelude.My_int.Copy [prelude.Copy]"))) |}]
;;

(* === Phase 3: End-to-end typing, resolution, specialisation, and errors === *)

let%expect_test "Phase 3: implicit functions (let, nonrec, fun, 0-arg, \
                 multi-param, transitive include)"
  =
  check
    {|
module type Eq = sig
  type t
  val eq : t -> t -> bool
end

module type Show = sig
  type t
  val show : t -> string
end

module type Default = sig
  type t
  val default : t
end

module type Free = sig
  type t
  val free : t -> unit
end

module type Copy = sig
  include Free
  val copy : t -> t
end

implicit module Int_eq : Eq with type t = int = struct
  type t = int
  let eq (x : int) (y : int) = Int.equal x y
end

implicit module Int_show : Show with type t = int = struct
  type t = int
  let show (x : int) = Int.to_string x
end

implicit module Bool_show : Show with type t = bool = struct
  type t = bool
  let show (b : bool) = match b with | true -> "true" | false -> "false"
end

implicit module Int_default : Default with type t = int = struct
  type t = int
  let default = 0
end

implicit module Int_copy : Copy with type t = int = struct
  type t = int
  let free (_ : int) = ()
  let copy (x : int) = x
end

(* Basic implicit function, 0-arg implicit value, let nonrec, let = fun *)
let show {S : Show} (x : S.t) = S.show x
let nonrec show_nr {S : Show} (x : S.t) = S.show x
let show_fun = fun {S : Show} (x : S.t) -> S.show x
let default {D : Default} = D.default

(* Dependent and shared-tvar multi-param implicit functions *)
let eq_and_show {E : Eq} {S : Show with type t = E.t} (x : E.t) (y : E.t) =
  match E.eq x y with
  | true -> S.show x
  | false -> "diff"

let eq_and_show_tvar {E : Eq with type t = 'a} {S : Show with type t = 'a} (x : 'a) (y : 'a) =
  match E.eq x y with
  | true -> S.show x
  | false -> "diff"

(* Two independent tvars: neither parameter should interfere with the other *)
let show_pair {A : Show with type t = 'a} {B : Show with type t = 'b} (x : 'a) (y : 'b) =
  (show x, show y)

(* Transitive include: Copy parameter satisfies Free obligation *)
let free {F : Free} (x : F.t) = F.free x
let copy_and_free {C : Copy} (x : C.t) =
  let y = C.copy x in
  let _ = free x in
  y

let r1 = show 42
let r2 = show_nr true
let r3 = show_fun 7
let r4 : int = default
let r5 = eq_and_show 1 1
let r6 = eq_and_show_tvar 1 2
let r7 = show_pair 42 true
let r8 = copy_and_free 99

(* Local implicit functions and anonymous implicit fun *)
let r9 =
  let local_show {S : Show} (x : S.t) = S.show x in
  let nonrec local_nr {S : Show} (x : S.t) = local_show x in
  let f = fun {S : Show} (x : S.t) -> local_nr x in
  (local_show 1, local_nr true, f 2)
|};
  [%expect
    {|
    module type Eq = sig
      type t
      val eq : t -> t -> bool
    end
    module type Show = sig
      type t
      val show : t -> string
    end
    module type Default = sig
      type t
      val default : t
    end
    module type Free = sig
      type t
      val free : t -> unit
    end
    module type Copy = sig
      type t
      val free : t -> unit
      val copy : t -> t
    end
    implicit module Int_eq : Eq with type t = int
    implicit module Int_show : Show with type t = int
    implicit module Bool_show : Show with type t = bool
    implicit module Int_default : Default with type t = int
    implicit module Int_copy : Copy with type t = int
    val show : {S : Show} -> S.t -> string
    val show_nr : {S : Show} -> S.t -> string
    val show_fun : {S : Show} -> S.t -> string
    val default : {D : Default} -> D.t
    val eq_and_show : {E : Eq} -> {S : Show with type t = E.t} -> E.t -> E.t -> string
    val eq_and_show_tvar : {E : Eq with type t = 'a} -> {S : Show with type t = 'a} -> 'a -> 'a -> string
    val show_pair : {A : Show with type t = 'a} -> {B : Show with type t = 'b} -> 'a -> 'b -> string * string
    val free : {F : Free} -> F.t -> unit
    val copy_and_free : {C : Copy} -> C.t -> C.t
    val r1 : string
    val r2 : string
    val r3 : string
    val r4 : int
    val r5 : string
    val r6 : string
    val r7 : string * string
    val r8 : int
    val r9 : string * string * string
    |}]
;;

let%expect_test "Phase 3: parameterised implicit modules ['a] and {E : S}, \
                 polymorphism, nominal escape"
  =
  check
    {|
module type Copy = sig
  type t
  val copy : t -> t
end

type shared['a] = Shared of 'a

implicit module Shared_copy ['a] : Copy with type t = shared['a] = struct
  type t = shared['a]
  let copy (x : shared['a]) = x
end

let copy {C : Copy} (x : C.t) = C.copy x

(* Polymorphic caller stays polymorphic in 'a *)
let dup_shared (x : shared['a]) = copy x
let s_int = dup_shared (Shared 1)
let s_str = dup_shared (Shared "hi")

(* Nested implicit functors *)
module type Show = sig
  type t
  val show : t -> string
end

implicit module Int_show : Show with type t = int = struct
  type t = int
  let show (x : int) = Int.to_string x
end

implicit module Pair_show {A : Show} {B : Show} : Show with type t = A.t * B.t = struct
  type t = A.t * B.t
  let show (p : A.t * B.t) =
    match p with
    | (a, b) -> String.append (A.show a) (B.show b)
end

implicit module List_show {E : Show} : Show with type t = list[E.t] = struct
  type t = list[E.t]
  let show (xs : list[E.t]) =
    match xs with
    | Nil -> "[]"
    | Cons *(hd, tl) -> String.append (E.show hd) (show tl)
end

let show {S : Show} (x : S.t) = S.show x
let nested = show [ (1, 2); (3, 4) ]
|};
  (* Reject 'a escaping into nominal record/variant definitions inside M ['a] *)
  check
    {|
module type Copy = sig
  type t
  val copy : t -> t
end

implicit module Bad_record ['a] : Copy with type t = int = struct
  type t = int
  type r = { v : 'a }
  let copy (x : int) = x
end

implicit module Bad_variant ['a] : Copy with type t = int = struct
  type t = int
  type v = C of 'a
  let copy (x : int) = x
end
|};
  [%expect
    {|
    module type Copy = sig
      type t
      val copy : t -> t
    end
    type shared['a] = Shared of 'a
    implicit module Shared_copy ['a] : Copy with type t = shared['a]
    val copy : {C : Copy} -> C.t -> C.t
    val dup_shared : shared['a] -> shared['a]
    val s_int : shared[int]
    val s_str : shared[string]
    module type Show = sig
      type t
      val show : t -> string
    end
    implicit module Int_show : Show with type t = int
    implicit module Pair_show {A : Show} {B : Show} : Show with type t = A.t * B.t
    implicit module List_show {E : Show} : Show with type t = list[E.t]
    val show : {S : Show} -> S.t -> string
    val nested : string

    ERROR: Type parameter `'a` of enclosing implicit module cannot escape into nominal type definition `r`
    ERROR: Type parameter `'a` of enclosing implicit module cannot escape into nominal type definition `v`
    |}]
;;

let%expect_test "Phase 3: local let implicit module, overrides, first-class \
                 uses, bubbling, recursion"
  =
  check
    {|
module type Show = sig
  type t
  val show : t -> string
end

implicit module Int_show : Show with type t = int = struct
  type t = int
  let show (x : int) = Int.to_string x
end

implicit module List_show {E : Show} : Show with type t = list[E.t] = struct
  type t = list[E.t]
  let show (xs : list[E.t]) =
    match xs with
    | Nil -> "[]"
    | Cons *(hd, tl) -> String.append (E.show hd) (show tl)
end

module Plain_int : Show with type t = int = struct
  type t = int
  let show (_ : int) = "plain"
end

module Alt = struct
  implicit module Custom_list {E : Show} : Show with type t = list[E.t] = struct
    type t = list[E.t]
    let show (_ : list[E.t]) = "custom-list"
  end
end

let show {S : Show} (x : S.t) = S.show x

(* Explicit overrides: plain module, implicit functor (auto-resolving E),
   and explicit functor application *)
let o1 = show {Plain_int} 42
let o2 = show {Alt.Custom_list} [ 1; 2 ]
let o3 = show {Alt.Custom_list(Plain_int)} [ 1; 2 ]

(* Local let implicit module: capture-free, capturing, and static alias *)
let l1 =
  let implicit module Local : Show with type t = int = struct
    type t = int
    let show (_ : int) = "local"
  end in
  (show 42, show [ 1; 2 ])

let l2 (prefix : string) =
  let implicit module Local : Show with type t = int = struct
    type t = int
    let show (x : int) = String.append prefix (Int.to_string x)
  end in
  (show 42, show [ 1; 2 ])

let l3 =
  let implicit module M = Plain_int in
  show 42

(* First-class use and deferred bubbling *)
let map f xs =
  match xs with
  | Nil -> Nil
  | Cons *(hd, tl) -> Cons (Box.make (f hd, map f tl))

let mapped = map show [ 1; 2; 3 ]

let bubbled x =
  let s = show x in
  let _ = Int.add x 1 in
  s

(* Direct recursion on implicit function *)
let show_n {S : Show} (n : int) (x : S.t) : string =
  match Int.equal n 0 with
  | true -> ""
  | false -> String.append (S.show x) (show_n (Int.sub n 1) x)

let rec_res = show_n 3 42

(* Forward-declared implicit module (order independence) *)
let fwd = show true

implicit module Bool_show : Show with type t = bool = struct
  type t = bool
  let show (b : bool) = match b with | true -> "true" | false -> "false"
end
|};
  [%expect
    {|
    module type Show = sig
      type t
      val show : t -> string
    end
    implicit module Int_show : Show with type t = int
    implicit module List_show {E : Show} : Show with type t = list[E.t]
    module Plain_int : sig
      type t = int
      val show : t -> string
    end
    module Alt : sig
      implicit module Custom_list {E : Show} : Show with type t = list[E.t]
    end
    val show : {S : Show} -> S.t -> string
    val o1 : string
    val o2 : string
    val o3 : string
    val l1 : string * string
    val l2 : string -> string * string
    val l3 : string
    val map : ('a -> 'b) -> list['a] -> list['b]
    val mapped : list[string]
    val bubbled : int -> string
    val show_n : {S : Show} -> int -> S.t -> string
    val rec_res : string
    val fwd : string
    implicit module Bool_show : Show with type t = bool
    |}]
;;

let%expect_test "Phase 3: error diagnostics (unconstrained, ambiguity, chained \
                 trace, generic body, higher-rank, unpacked, depth)"
  =
  (* Generic body is checked even if never called *)
  check
    {|
module type Show = sig
  type t
  val show : t -> string
end

let uncalled_bad {S : Show} (x : S.t) = Int.add (S.show x) 1
|};
  (* Unconstrained type variable: no silent implicit inference *)
  check
    {|
module type Show = sig
  type t
  val show : t -> string
end

implicit module Int_show : Show with type t = int = struct
  type t = int
  let show (x : int) = Int.to_string x
end

let show {S : Show} (x : S.t) = S.show x
let bad x = show x
|};
  (* Ambiguity at same precedence level *)
  check
    {|
module type Show = sig
  type t
  val show : t -> string
end

implicit module Int_show_a : Show with type t = int = struct
  type t = int
  let show (x : int) = Int.to_string x
end

implicit module Int_show_b : Show with type t = int = struct
  type t = int
  let show (_ : int) = "b"
end

let show {S : Show} (x : S.t) = S.show x
let ambig = show 42
|};
  (* Chained failure trace via implicit functor *)
  check
    {|
module type Show = sig
  type t
  val show : t -> string
end

type secret = Secret of int

implicit module List_show {E : Show} : Show with type t = list[E.t] = struct
  type t = list[E.t]
  let show (_ : list[E.t]) = "[]"
end

let show {S : Show} (x : S.t) = S.show x
let missing = show [ Secret 1 ]
|};
  (* Higher-rank / escaping TImplicit rejected *)
  check
    {|
module type Show = sig
  type t
  val show : t -> string
end

let bad_hr (f : {S : Show} -> S.t -> string) = f
|};
  (* Unpacked package in let implicit module rejected *)
  check
    {|
module type Show = sig
  type t
  val show : t -> string
end

let bad_unpack (p : (module Show with type t = int)) =
  let implicit module M : Show with type t = int = (val p) in
  M.show 1
|};
  (* Too many implicit args, non-implicit callee, arg mismatch *)
  check
    {|
module type Show = sig
  type t
  val show : t -> string
end

implicit module Int_show : Show with type t = int = struct
  type t = int
  let show (x : int) = Int.to_string x
end

implicit module Bool_show : Show with type t = bool = struct
  type t = bool
  let show (_ : bool) = "b"
end

let show {S : Show} (x : S.t) = S.show x
let id (x : int) = x

let e1 = show {Int_show} {Int_show} 1
let e2 = id {Int_show} 1
let e3 = show {Bool_show} 1
|};
  (* Companion seal respected *)
  check
    {|
module type Show = sig
  type t
  val show : t -> string
end

module Sealed : sig
  type t
  val mk : int -> t
end = struct
  type t = Mk of int
  let mk x = Mk x
  implicit module Hidden_show : Show with type t = t = struct
    type nonrec t = t
    let show (_ : t) = "hidden"
  end
end

let show {S : Show} (x : S.t) = S.show x
let cannot_see = show (Sealed.mk 1)
|};
  [%expect
    {|
    ERROR: This expression has type string but an expression was expected of type int
    ERROR: No implicit `Show` found for '_a: type variable is unconstrained (add an implicit parameter `{M : Show ...}`, a type annotation, or an explicit argument `{M}`)
    ERROR: Ambiguous implicit `Show` for int: matching candidates Int_show_a, Int_show_b (pass an explicit argument `{M}` to disambiguate)
    ERROR: No implicit `Show` for list[secret]: via List_show, missing Show for secret
    ERROR: Implicit module parameters `{M : S} -> ...` may only appear at the top level of a value or function type
    ERROR: Local implicit module `M` cannot unpack a first-class module `(val ...)`; implicit modules must be static
    ERROR: Unbound module M
    ERROR: Too many explicit implicit module arguments: expected at most 1, got 2
    ERROR: This value does not take an implicit module parameter
    ERROR: This expression has type int but an expression was expected of type bool
    ERROR: No implicit `Show` found for Sealed.t
    |}]
;;

let%expect_test "Phase 3: companion lookup, mutual recursion, multi-type \
                 Convert, export rejection, specialization depth limit"
  =
  check
    {|
module type Show = sig
  type t
  val show : t -> string
end

module Point = struct
  type t = { x : int; y : int }
  implicit module Show : Show with type t = t = struct
    type nonrec t = t
    let show (p : t) = String.append (Int.to_string p.x) (Int.to_string p.y)
  end
end

let show {S : Show} (x : S.t) = S.show x

(* Companion lookup finds Point.Show without opening Point *)
let p_str = show { Point.x = 1; y = 2 }

(* Mutual recursion between implicit functions *)
let even_show {S : Show} (n : int) (x : S.t) : string =
  match Int.equal n 0 with
  | true -> S.show x
  | false -> odd_show (Int.sub n 1) x

let odd_show {S : Show} (n : int) (x : S.t) : string =
  match Int.equal n 0 with
  | true -> "odd"
  | false -> even_show (Int.sub n 1) x

let mut_res = even_show 4 { Point.x = 3; y = 4 }

(* Multi-type-member signature (functional dependency src -> dst) *)
module type Convert = sig
  type src
  type dst
  val convert : src -> dst
end

implicit module Int_to_string : Convert with type src = int with type dst = string = struct
  type src = int
  type dst = string
  let convert (x : int) = Int.to_string x
end

let convert {C : Convert} (x : C.src) : C.dst = C.convert x
let conv_res = convert 42
|};
  (* Reject [@export] on implicit function *)
  check
    {|
module type Show = sig
  type t
  val show : t -> string
end

let bad_show {S : Show} (x : S.t) = S.show x [@@export "bad_show"]
|};
  (* Specialization depth limit catches polymorphic recursion blowup *)
  check
    {|
module type Show = sig
  type t
  val show : t -> string
end

implicit module Int_show : Show with type t = int = struct
  type t = int
  let show (x : int) = Int.to_string x
end

implicit module List_show {E : Show} : Show with type t = list[E.t] = struct
  type t = list[E.t]
  let show (_ : list[E.t]) = "[]"
end

let blowup {S : Show} (x : S.t) : string = blowup [ x ]
let boom = blowup 1
|};
  [%expect
    {|
    module type Show = sig
      type t
      val show : t -> string
    end
    module Point : sig
      type t = { x : int; y : int }
      implicit module Show : Show with type t = t
    end
    val show : {S : Show} -> S.t -> string
    val p_str : string
    val even_show : {S : Show} -> int -> S.t -> string
    val odd_show : {S : Show} -> int -> S.t -> string
    val mut_res : string
    module type Convert = sig
      type src
      type dst
      val convert : src -> dst
    end
    implicit module Int_to_string : Convert with type src = int with type dst = string
    val convert : {C : Convert} -> C.src -> C.dst
    val conv_res : string

    ERROR: Invalid [@@export "bad_show"]: functions with implicit module parameters cannot be exported
    ERROR: Implicit specialisation depth limit (64) exceeded for `blowup` (possible polymorphic implicit recursion)
    |}]
;;

let%expect_test "a recursive local instance with a growing manifest type" =
  check
    {|
module type Show = sig
  type t
  val show : t -> string
end

implicit module Int_show : Show with type t = int = struct
  type t = int
  let show (x : int) = Int.to_string x
end

let grow {S : Show} (x : S.t) : string =
  let implicit module Local : Show with type t = list[S.t] = struct
    type t = list[S.t]
    let show (_ : t) = "[]"
  end in
  grow [ x ]
let boom = grow 1
|};
  [%expect
    {|
    ERROR: Implicit specialisation depth limit (64) exceeded for `grow` (possible polymorphic implicit recursion)
    |}]
;;

let%expect_test "Phase 3: Apply_local explicit override validation, same-name \
                 sibling locals, and local struct implicit-fun rejection"
  =
  check
    {|
module type Show = sig
  type t
  val show : t -> string
end

module Alt = struct
  implicit module Custom_list {E : Show} : Show with type t = list[E.t] = struct
    type t = list[E.t]
    let show (xs : list[E.t]) =
      match xs with
      | Nil -> "<>"
      | Cons *(hd, _) -> String.append "<" (E.show hd)
  end
end

let show {S : Show} (x : S.t) = S.show x

let ok_apply_local (prefix : string) =
  let implicit module Local_int : Show with type t = int = struct
    type t = int
    let show (x : int) = String.append prefix (Int.to_string x)
  end in
  show {Alt.Custom_list(Local_int)} [ 1; 2 ]

let bad_apply_local_ty =
  let implicit module Local_bool : Show with type t = bool = struct
    type t = bool
    let show (_ : bool) = "b"
  end in
  show {Alt.Custom_list(Local_bool)} [ 1; 2 ]

let bad_apply_local_sig =
  let module Not_show = struct
    type t = int
  end in
  show {Alt.Custom_list(Not_show)} [ 1; 2 ]

let bad_local_struct_implicit_fun =
  let module M = struct
    let show {S : Show} (x : S.t) = S.show x
  end in
  ()
|};
  [%expect
    {|
    ERROR: This expression has type int but an expression was expected of type bool
    ERROR: This expression has type int but an expression was expected of type bool
    ERROR: The value show of the signature is not defined by the module (of the argument to the implicit parameter E)
    ERROR: Implicit function declarations is not supported inside a local module
    |}]
;;

let%expect_test "Phase 4a: direct > transitive disambiguation and \
                 signature-module companion lookup"
  =
  check
    {|
module My_proto = struct
  module type Proto = sig
    type t
    val run : t -> int
  end

  implicit module Int_proto : Proto with type t = int = struct
    type t = int
    let run (x : int) = Int.add x 1
  end

  type tag = Tag of int

  implicit module Tag_proto : Proto with type t = tag = struct
    type t = tag
    let run (v : tag) = match v with | Tag n -> n
  end

  let run {P : Proto} (x : P.t) = P.run x
end

let r1 = My_proto.run 41
let r2 = My_proto.run (My_proto.Tag 7)

(* Direct > transitive: Array exports both Free and Copy (which includes Free),
   and both Eq and Ord (which includes Eq) — no ambiguity! *)
let u_free = free [| 1; 2 |]
let b_eq = equal [| 1; 2 |] [| 1; 2 |]
let i_cmp = compare [| 1; 2 |] [| 1; 3 |]

(* {C : Copy} still satisfies Free when no direct Free competes at the same level *)
let drop_copyable {C : Copy} (x : C.t) = free x
let d1 = drop_copyable [| 1; 2 |]
let d2 = drop_copyable (Owned.make 5)
|};
  [%expect
    {|
    module My_proto : sig
      module type Proto = sig
        type t
        val run : t -> int
      end
      implicit module Int_proto : Proto with type t = int
      type tag = Tag of int
      implicit module Tag_proto : Proto with type t = tag
      val run : {P : Proto} -> P.t -> int
    end
    val r1 : int
    val r2 : int
    val u_free : unit
    val b_eq : bool
    val i_cmp : int
    val drop_copyable : {C : Copy} -> C.t -> unit
    val d1 : unit
    val d2 : unit
    |}]
;;

let%expect_test "Phase 4a: ambiguity still reported for two direct or two \
                 transitive implicits at same level"
  =
  check
    {|
module type Base = sig
  type t
  val f : t -> int
end

module type Sub = sig
  include Base
  val g : t -> int
end

let call_base {B : Base} (x : B.t) = B.f x

module Two_direct = struct
  implicit module B1 : Base with type t = int = struct
    type t = int
    let f x = x
  end
  implicit module B2 : Base with type t = int = struct
    type t = int
    let f x = Int.add x 1
  end
  let bad = call_base 1
end

module Two_transitive = struct
  implicit module S1 : Sub with type t = int = struct
    type t = int
    let f x = x
    let g x = x
  end
  implicit module S2 : Sub with type t = int = struct
    type t = int
    let f x = Int.add x 1
    let g x = x
  end
  let bad = call_base 1
end
|};
  [%expect
    {|
    ERROR: Ambiguous implicit `Base` for int: matching candidates Two_direct.B1, Two_direct.B2 (pass an explicit argument `{M}` to disambiguate)
    ERROR: Ambiguous implicit `Base` for int: matching candidates Two_transitive.S1, Two_transitive.S2 (pass an explicit argument `{M}` to disambiguate)
    |}]
;;

let%expect_test "Phase 4a: Free/Copy synthesis diagnostics for closures, code, \
                 raw ptr, and box[ptr]"
  =
  check
    {|
type imm = { a : int; b : string; c : list[int] }

let ok_imm_free (x : imm) = free x
let ok_imm_copy (x : imm) = copy x
let ok_box_int_copy (b : box[int]) = copy b
let ok_box_arr_copy (b : box[array[int]]) = copy b
let ok_closure_free (f : int -> int) = free f
let ok_code_free (c : <int>{}) = free c
let ok_ptr_shallow (p : ptr[int]) = copy {Ptr.Shallow.Copy} p
let ok_ptr_deep (p : ptr[int]) = copy {Ptr.Deep.Copy} p
let ok_ptr_deep_free (p : ptr[int]) = free {Ptr.Deep.Free} p

let bad_closure_copy (f : int -> int) = copy f
let bad_code_copy (c : <int>{}) = copy c
let bad_ptr_copy (p : ptr[int]) = copy p
let bad_ptr_free (p : ptr[int]) = free p
let bad_box_ptr_copy (b : box[ptr[int]]) = copy b
let bad_box_ptr_free (b : box[ptr[int]]) = free b
|};
  [%expect
    {|
    ERROR: No implicit `Copy` for int -> int: closures and code values have automatic `Free` but not automatic `Copy`
    ERROR: No implicit `Copy` for <int>{}: closures and code values have automatic `Free` but not automatic `Copy`
    ERROR: No implicit `Copy` for ptr[int]: raw `ptr[...]` has no automatic `Copy` (use `Shared.t`, `Owned.t`, `{Ptr.Shallow.Copy}`, or `{Ptr.Deep.Copy}`)
    ERROR: No implicit `Free` for ptr[int]: raw `ptr[...]` has no automatic `Free` (use `Shared.t`, `Owned.t`, or `{Ptr.Deep.Free}`)
    ERROR: No implicit `Copy` for box[ptr[int]]: in `box` contents: raw `ptr[...]` has no automatic `Copy` (use `Shared.t`, `Owned.t`, `{Ptr.Shallow.Copy}`, or `{Ptr.Deep.Copy}`)
    ERROR: No implicit `Free` for box[ptr[int]]: in `box` contents: raw `ptr[...]` has no automatic `Free` (use `Shared.t`, `Owned.t`, or `{Ptr.Deep.Free}`)
    |}]
;;

let%expect_test "Phase 4a: open row witnesses (..'r : Copy, ..'r : Free), \
                 propagation, and rejection on ptr"
  =
  check
    {|
let dup_rec (r : {`a : array[int]; ..'r}) = copy r
let dup_explicit (r : {`a : int; ..'r} with ..'r : Copy) = copy r
let drop_from_copy (r : {`a : int; ..'r} with ..'r : Copy) = free r
let drop_rec (r : {`a : Owned.t[int]; ..'r}) = free r
let dup_wrap (r : {`a : array[int]; `b : string; ..'r}) = dup_rec r
let dup_var (v : [`A of array[int]; ..'r]) = copy v

let ok1 = dup_rec {`a = [| 1 |]; `b = [| 2 |]}
let ok2 = dup_rec {`a = [| 1 |]}
let ok3 = dup_wrap {`a = [| 1 |]; `b = "hi"; `c = Owned.make 3}
let ok4 = dup_var (`A [| 1 |] : [`A of array[int] | `B of int])
|};
  [%expect
    {|
    val dup_rec : {`a : array[int]; ..'a} -> {`a : array[int]; ..'a} with ..'a : Copy
    val dup_explicit : {`a : int; ..'a} -> {`a : int; ..'a} with ..'a : Copy
    val drop_from_copy : {`a : int; ..'a} -> unit with ..'a : Copy
    val drop_rec : {`a : Owned.t[int]; ..'a} -> unit with ..'a : Free
    val dup_wrap : {`a : array[int]; `b : string; ..'a} -> {`a : array[int]; `b : string; ..'a} with ..'a : Copy
    val dup_var : [`A of array[int]; ..'a] -> [`A of array[int]; ..'a] with ..'a : Copy
    val ok1 : {`a : array[int]; `b : array[int]}
    val ok2 : {`a : array[int]}
    val ok3 : {`a : array[int]; `b : string; `c : Owned.t[int]}
    val ok4 : [`A of array[int] | `B of int]
    |}]
;;

let%expect_test "Phase 4a: open row rejected when instantiated with ptr[int]" =
  check
    {|
let dup_rec (r : {`a : array[int]; ..'r}) = copy r
let bad = dup_rec {`a = [| 1 |]; `b = Ptr.make 2}
|};
  [%expect
    {| ERROR: No implicit `Copy` for ptr[int]: raw `ptr[...]` has no automatic `Copy` (use `Shared.t`, `Owned.t`, `{Ptr.Shallow.Copy}`, or `{Ptr.Deep.Copy}`) |}]
;;

let%expect_test "Phase 4a: equirecursive structural variant Copy/Free and \
                 sealed signature companion"
  =
  check
    {|
type tree = [`Leaf of array[int] | `Node of box[tree] * box[tree]]

let dup_tree (t : tree) : tree = copy t
let drop_tree (t : tree) : unit = free t

module Sealed_proto : sig
  module type P = sig
    type t
    val tag : t -> int
  end
  implicit module Int_p : P with type t = int
  val run : {X : P} -> X.t -> int
end = struct
  module type P = sig
    type t
    val tag : t -> int
  end
  implicit module Int_p : P with type t = int = struct
    type t = int
    let tag x = x
  end
  implicit module Hidden_bool_p : P with type t = bool = struct
    type t = bool
    let tag b = match b with | true -> 1 | false -> 0
  end
  let run {X : P} (x : X.t) = X.tag x
end

let ok_sealed = Sealed_proto.run 42
let bad_hidden = Sealed_proto.run true
|};
  [%expect {| ERROR: No implicit `Sealed_proto.P` found for bool |}]
;;

let%expect_test "toplevel implicit alias preserves type_params and \
                 implicit_params"
  =
  check
    {|
module type Show = sig type t val show : t -> string end
type wrap['a] = Wrap of 'a
module Defs = struct
  implicit module Int_show : Show with type t = int = struct
    type t = int
    let show (x : int) = Int.to_string x
  end
  implicit module List_show {E : Show} : Show with type t = list[E.t] = struct
    type t = list[E.t]
    let show (_ : list[E.t]) = "list"
  end
  implicit module Wrap_show ['a] : Show with type t = wrap['a] = struct
    type t = wrap['a]
    let show (_ : wrap['a]) = "wrap"
  end
end
implicit module Int_alias = Defs.Int_show
implicit module List_alias = Defs.List_show
implicit module Wrap_alias = Defs.Wrap_show
let show {S : Show} (x : S.t) = S.show x
let r1 = show [1; 2]
let r2 = show (Wrap true)
|};
  [%expect
    {|
    module type Show = sig
      type t
      val show : t -> string
    end
    type wrap['a] = Wrap of 'a
    module Defs : sig
      implicit module Int_show : Show with type t = int
      implicit module List_show {E : Show} : Show with type t = list[E.t]
      implicit module Wrap_show ['a] : Show with type t = wrap['a]
    end
    implicit module Int_alias : Show with type t = int
    implicit module List_alias {E : Show} : Show with type t = list[E.t]
    implicit module Wrap_alias ['a] : Show with type t = wrap['a]
    val show : {S : Show} -> S.t -> string
    val r1 : string
    val r2 : string
    |}]
;;

let%expect_test "local implicit alias of unpacked package rejected" =
  check
    {|
module type Show = sig type t val show : t -> string end
let bad1 (p : (module Show with type t = int)) =
  let module U = (val p) in
  let implicit module M : Show with type t = int = U in
  ()
let bad2 (p : (module Show with type t = int)) =
  let module U = (val p) in
  let module V = U in
  let implicit module M : Show with type t = int = V in
  ()
|};
  [%expect
    {|
    ERROR: Local implicit module `M` cannot unpack a first-class module `(val ...)`; implicit modules must be static
    ERROR: Local implicit module `M` cannot unpack a first-class module `(val ...)`; implicit modules must be static
    |}]
;;

let%expect_test "recursive local implicit function terminates cleanly" =
  check
    {|
module type Show = sig type t val show : t -> string end
implicit module Int_show : Show with type t = int = struct
  type t = int
  let show (x : int) = Int.to_string x
end
let run n =
  let f {S : Show} (x : S.t) (k : int) : string =
    match Int.le k 0 with
    | true -> S.show x
    | false -> f x (Int.sub k 1)
  in
  f 42 n
|};
  [%expect
    {|
    module type Show = sig
      type t
      val show : t -> string
    end
    implicit module Int_show : Show with type t = int
    val run : int -> string
    |}]
;;
