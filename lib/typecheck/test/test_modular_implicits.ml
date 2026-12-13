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
  let with_output () _ ~f = f ()
  let set_limits () _ = ()
  let set_check_code () _ = ()
  let set_viewpoint_seal () _ = ()
  let set_fresh_type_id () _ = ()
  let add_type_decl () ~name:_ ~decl:_ = ()
  let add_scc () _ ~allocations:_ = ()

  let splice () ~code:_ ~owner:_ ~level:_ ~viewpoint:_ ~entry:_ ~reflect:_ =
    Or_error.error_string "noop interpreter does not splice"
  ;;

  let run () ?viewpoint:_ _ ~level:_ ~reflect:_ =
    Or_error.error_string "noop interpreter does not run"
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
  let f = M.f
end

module Bad_implicit_match (M : Source) : sig
  val f : {E : Eq} -> E.t -> string
end = struct
  let f = M.f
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
