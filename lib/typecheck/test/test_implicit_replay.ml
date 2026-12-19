open! Import
module Replay = Stag_typecheck.Implicit_specialize
module Resolve = Stag_typecheck.Implicit_resolve
module Program_env = Stag_typecheck.Program_env
module Fresh = Stag_types.Fresh

let check_application body =
  print_endline body;
  Test_modular_implicits.check_raw
    ({|
module type Tag = sig type t val tag : string end
let tag {T : Tag} (_x : T.t) = T.tag
let ints {T : Tag with type t = list[int]} (_x : int) = T.tag
implicit module Lift {E : Tag} : Tag with type t = list[E.t] = struct
  type t = list[E.t]
  let tag = E.tag
end
implicit module Ints {E : Tag with type t = int} : Tag with type t = list[int] = struct
  type t = list[int]
  let tag = E.tag
end
implicit module Same {A : Tag} {B : Tag with type t = A.t}
  : Tag with type t = list[A.t] = struct
  type t = list[A.t]
  let tag = B.tag
end
module Ordinary (E : Tag) = struct type t = list[E.t] let tag = E.tag end
let test (s : string) =
  let implicit module I : Tag with type t = int = struct
    type t = int
    let tag = s
  end in
  let implicit module B : Tag with type t = bool = struct
    type t = bool
    let tag = s
  end in
|}
     ^ body)
  |> Option.iter ~f:(fun _ -> print_endline "accepted")
;;

let check src =
  Test_modular_implicits.check_raw src
  |> Option.iter ~f:(fun _ -> print_endline "accepted")
;;

let%expect_test "recursive specialisation checks its generic coroutine frame" =
  check
    {|
module type Tag = sig val tag : int end
module I = struct let tag = 1 end
let f {C : Tag} (n : int) =
  let co = fun (_ : unit) => (yield 0; C.tag) in
  (match n with 0 -> () | _ -> g ());
  co
let g (_ : unit) =
  let mut co = f {I} 0 in
  let _ = resume (&co) () in ()
|};
  [%expect {| accepted |}]
;;

let%expect_test "a local module shadows a functor even with a static argument" =
  check
    {|
module type S = sig val x : int end
module F (X : S) = struct let y = X.x end
module A = struct let x = 1 end
let f (_ : unit) =
  let module F = struct let z = 2 end in
  let module B = F(A) in ()
let g (_ : unit) =
  let module A = struct let x = 3 end in
  let module F = struct let z = 4 end in
  let module B = F(A) in ()
|};
  [%expect {|
    ERROR: F is not a functor
    ERROR: F is not a functor |}]
;;

let%expect_test "recursive local functor application terminates" =
  check
    {|
module type S = sig val x : int end
module F (X : S) = struct let y = let module Y = F(X) in X.x end
let f (_ : unit) =
  let module A = struct let x = 23 end in
  let module B = F(A) in ()
|};
  [%expect
    {| ERROR: Recursive functor application is not supported inside a local module |}]
;;

let%expect_test "a local argument cannot invent required implicit members" =
  check
    {|
module type Tag = sig type t val tag : string end
module type Arg = sig type t implicit module C : Tag with type t = t end
implicit module Lift {E : Arg} : Tag with type t = list[E.t] = struct
  type t = list[E.t]
  let tag = "list"
end
let tag {T : Tag} (_x : T.t) = T.tag
let test _ =
  let module I = struct type t = int end in
  tag {Lift(I)} [1]
|};
  [%expect
    {| ERROR: The implicit module C of the signature is not defined by the module (of the argument to the implicit parameter E) |}]
;;

let%expect_test "an explicit instance cannot recover a hidden richer signature" =
  check
    {|
module type Tag = sig type t val tag : string end
module type Rich = sig include Tag val extra : int end
module M : sig implicit module I : Tag with type t = int end = struct
  implicit module I : Rich with type t = int = struct
    type t = int
    let tag = "i"
    let extra = 1
  end
end
let tag {T : Rich} (_x : T.t) = T.tag
let test = tag {M.I} 1
|};
  [%expect
    {| ERROR: The value extra of the signature is not defined by the module (of the argument to the implicit parameter T) |}]
;;

let%expect_test "fallback introduction follows the functor body" =
  check
    {|
module type Tag = sig type t val tag : string end
module type Arg = sig type t val x : t end
let tag {T : Tag} (_x : T.t) = T.tag
implicit module I : Tag with type t = int = struct type t = int let tag = "i" end
module F (X : Arg) = struct
  let y =
    (let implicit module Local : Tag with type t = X.t = struct
       type t = X.t
       let tag = "local"
     end in tag X.x) [@implicit.fallback]
end
module A = struct type t = int let x = 1 end
module R = F (A)
let y = R.y
|};
  [%expect {| accepted |}]
;;

let%expect_test "row fields replay distinct witnesses in a functor" =
  let test body =
    check
      (Stdlib.Printf.sprintf
         {|
module type Arg = sig
  type t
  val x : t
  implicit module C : Copy with type t = t
end
let row (r : {`a : bool; ..'r} with ..'r : Copy) = %s
implicit module I : Copy with type t = int = struct
  type t = int
  let free (_ : int @ local) = ()
  let copy (x : int) = x
end
implicit module J : Copy with type t = int = struct
  type t = int
  let free (_ : int @ local) = ()
  let copy (x : int) = x
end
module F (X : Arg) = struct
  let y = row {`a = true; `b = X.x; `c = (X.x, true)}
end
module A = struct
  type t = int
  let x = 1
  implicit module C = I
end
module R = F (A)
let y = R.y
|}
         body)
  in
  test "r";
  test "copy r";
  [%expect {|
    accepted
    accepted
    |}]
;;

let%expect_test "nested explicit applications check arguments before \
                 substitution"
  =
  check_application "tag {Lift(Lift(I))} [[1]]";
  check_application "tag {Lift(Ints(B))} [[1]]";
  check_application "tag {Ints(Lift(I))} [1]";
  check_application "tag {Lift(Ordinary(I))} [[1]]";
  check_application "tag {Lift(Lift(I)(I))} [[1]]";
  check_application "tag {Lift(Lift(I))} [[true]]";
  check_application "tag {Same(Lift(I))(Lift(I))} [[1]]";
  check_application "tag {Same(Lift(I))(Lift(B))} [[1]]";
  [%expect
    {|
    tag {Lift(Lift(I))} [[1]]
    accepted
    tag {Lift(Ints(B))} [[1]]
    ERROR: The type t does not match its declaration in the signature (of the argument to the implicit parameter E)
    tag {Ints(Lift(I))} [1]
    ERROR: The type t does not match its declaration in the signature (of the argument to the implicit parameter E)
    tag {Lift(Ordinary(I))} [[1]]
    ERROR: Explicit implicit module argument `Lift(Ordinary(I))` for parameter `T` does not match its signature: expected an implicit functor
    tag {Lift(Lift(I)(I))} [[1]]
    ERROR: Explicit implicit module argument `Lift(Lift(I)(I))` for parameter `T` does not match its signature: expected 1 arguments, got 2
    tag {Lift(Lift(I))} [[true]]
    ERROR: This expression has type bool but an expression was expected of type int
    tag {Same(Lift(I))(Lift(I))} [[1]]
    accepted
    tag {Same(Lift(I))(Lift(B))} [[1]]
    ERROR: The type t does not match its declaration in the signature (of the argument to the implicit parameter B)
    |}]
;;

let%expect_test "explicit applications through a local functor alias" =
  check_application "let implicit module F = Ints in tag {F(I)} [1]";
  check_application "let implicit module F = Ints in tag {F(B)} [1]";
  check_application "let implicit module A = B in tag {Ints(A)} [1]";
  [%expect
    {|
    let implicit module F = Ints in tag {F(I)} [1]
    accepted
    let implicit module F = Ints in tag {F(B)} [1]
    ERROR: The type t does not match its declaration in the signature (of the argument to the implicit parameter E)
    let implicit module A = B in tag {Ints(A)} [1]
    ERROR: The type t does not match its declaration in the signature (of the argument to the implicit parameter E)
    |}]
;;

let%expect_test "result refinement is checked even when the value argument \
                 does not constrain the result module"
  =
  check_application "ints {Lift(I)} 1";
  check_application "ints {Lift(B)} 1";
  [%expect
    {|
    ints {Lift(I)} 1
    accepted
    ints {Lift(B)} 1
    ERROR: This expression has type int but an expression was expected of type bool
    |}]
;;

let%expect_test "a deep unique winner does not search its children again" =
  let depth = 30 in
  let expr = String.make depth '[' ^ "1" ^ String.make depth ']' in
  let src =
    {|
module type Tag = sig type t val tag : string end
implicit module I : Tag with type t = int = struct type t = int let tag = "int" end
implicit module Lift {E : Tag} : Tag with type t = list[E.t] = struct
  type t = list[E.t]
  let tag = E.tag
end
let tag {T : Tag} (_x : T.t) = T.tag
let result = tag |}
    ^ expr
  in
  Option.iter (Test_modular_implicits.check_raw src) ~f:(fun _ ->
    printf "resolved %d lifts\n" depth);
  [%expect {| resolved 30 lifts |}]
;;

let%expect_test "losing candidates force a sealed companion before rollback" =
  let losing =
    {|
implicit module Losing {E : Tag} {D : Missing}
  : Tag with type t = (E.t * D.t) = struct
  type t = (E.t * D.t)
  let tag = E.tag
end
|}
  in
  let winning =
    {|
implicit module Winning : Tag with type t = (A.t * int) = struct
  type t = (A.t * int)
  let tag = "winner"
end
|}
  in
  let check declarations =
    let src =
      {|
module type Tag = sig type t val tag : string end
module type Missing = sig type t end
module A : sig
  type t
  val x : t
  implicit module C : Tag with type t = t
end = struct
  type t = int
  let x = 1
  implicit module C : Tag with type t = int = struct type t = int let tag = "c" end
end
let tag {T : Tag} (_x : T.t) = T.tag
|}
      ^ declarations
      ^ {|
let cold = tag (A.x, 1)
let companion = tag A.x
let warm = tag (A.x, 1)
|}
    in
    Option.iter (Test_modular_implicits.check_raw src) ~f:(fun _ ->
      print_endline "cold and warm accepted")
  in
  check (losing ^ winning);
  check (winning ^ losing);
  [%expect {|
    cold and warm accepted
    cold and warm accepted |}]
;;

let replay_context () : Resolve.Context.t =
  let fresh = Fresh.create () in
  let stamps = Stag_common.Stamp_counter.create () in
  let interpreter =
    Stag_eval.Interpreter.create
      (module Test_modular_implicits.Noop_interpreter)
      ~stamps
  in
  let program =
    Program_env.create
      ~type_env:(fun _ ->
        Stag_typecheck.Type_env.create
          fresh
          ~report:(fun _ -> assert false)
          ~evaluate_splice:(fun _ _ ~loc:_ -> assert false)
          ~on_type_decl:(fun ~name:_ ~decl:_ -> ()))
      ~stamps
      ~modes:(Fresh.modes fresh)
      ~const_toplevels:false
      ~compile_time_c_calls:Stag_ir.Compile_time_c_calls.none
      interpreter
  in
  let viewpoint =
    Module_scope.create_root
      ~types:[]
      ~declare:(fun _ _ ~generated_by:_ () -> ())
      ~force:Stag_typecheck.Prelude_units.no_splices
      ~report:(Program_env.report program)
      ()
  in
  { fresh
  ; program
  ; viewpoint
  ; local_implicits = []
  ; find_local_module_by_path = (fun _ -> None)
  ; rank = 1
  ; fallback = Resolve.Fallback.none
  }
;;

let%expect_test "functor checks choosing different parameters disagree" =
  let { Resolve.Context.program; viewpoint; _ } = replay_context () in
  let key : Program_env.Functor_body_implicit_key.t =
    { body_module = Module_scope.path viewpoint
    ; binding_name = "f"
    ; loc = Loc.none
    ; site = [ 0 ]
    ; slot = Parameter 0
    }
  in
  let choose id =
    Program_env.record_functor_body_implicit
      program
      key
      (Selected (Candidate (Static (Module_path.self id []), [])));
    match Program_env.find_functor_body_implicit program key with
    | Some _ -> print_endline "consistent"
    | None -> print_endline "varies"
  in
  choose 1;
  choose 1;
  choose 2;
  [%expect {|
    consistent
    consistent
    varies |}]
;;

let%expect_test "missing evidence, wrong signature, missing member and late \
                 mismatch all fail closed"
  =
  let ctx = replay_context () in
  let checked =
    Test_modular_implicits.check_raw
      {|
module type Pair = sig type a = int type b = string end
implicit module P : Pair = struct
  type a = int
  type b = string
end
|}
    |> Option.value_exn
  in
  let entry =
    Stag_typecheck.Typecheck.Checked.lexical_implicits
      ~path:[]
      ~sig_name:(Canonical_name.toplevel "Pair")
      checked
    |> List.concat
    |> List.hd_exn
  in
  Stag_typecheck.Implicit_entry.Store.register
    ctx.program.implicit_store
    ~parent:(Module_scope.path ctx.viewpoint)
    entry;
  let replay ?(signature = "Pair") targets evidence =
    let ob : Resolve.Obligation.t =
      { param_name = "X"
      ; sig_name = Some (Canonical_name.toplevel signature)
      ; named_sigs = entry.named_sigs
      ; targets
      ; loc = entry.loc
      }
    in
    match Replay.replay_functor_body_implicit ctx ob evidence with
    | Ok r -> print_endline (Resolve.Resolved.to_string_hum r)
    | Error _ -> print_endline "rejected"
  in
  let proof =
    Stag_typecheck.Implicit_evidence.Candidate (Static entry.path, [])
  in
  let evidence = Some proof in
  let output = Type.TVar (Fresh.var ctx.fresh ~rank:ctx.rank) in
  replay [ "a", Type.int ] None;
  replay
    [ "a", Type.int ]
    (Some
       (Candidate
          (Binder { level = 0; slot = 0; loc = entry.loc; alias = None }, [])));
  replay [ "a", Type.int ] (Some (Candidate (Static entry.path, [ proof ])));
  replay ~signature:"Wrong" [ "a", Type.int ] evidence;
  replay [ "missing", Type.int ] evidence;
  replay [ "a", output; "b", Type.int ] evidence;
  (match Type.canonical_ty output with
   | TVar _ -> print_endline "rolled back"
   | _ -> print_endline "leaked");
  replay [ "a", output; "b", Type.string ] evidence;
  [%expect
    {|
    rejected
    rejected
    rejected
    rejected
    rejected
    rejected
    rolled back
    P |}]
;;

let%expect_test "same-location siblings keep their sites across checking order \
                 and retries"
  =
  let index () =
    let root =
      Stag_syntax.Parser.expr ~file:"test.stag" "f f"
      |> Result.ok
      |> Option.value_exn
    in
    match root.txt with
    | App (f, _) ->
      let root, sites = Replay.index_sites { root with txt = App (f, f) } in
      (match root.txt with
       | App (f, x) -> (fun () -> sites f), fun () -> sites x
       | _ -> assert false)
    | _ -> assert false
  in
  let f, x = index () in
  let g, y = index () in
  print_s
    [%sexp
      (List.map [ f; x; y; y; g ] ~f:(fun get -> get ()) : int list option list)];
  [%expect {| (((0)) ((1)) ((1)) ((1)) ((0))) |}]
;;

let%expect_test "generated occurrences keep their full splice ancestry" =
  let expr =
    Stag_syntax.Parser.expr ~file:"test.stag" "x"
    |> Result.ok
    |> Option.value_exn
  in
  let child parent =
    let e, index = Replay.index_sites ~parent expr in
    Option.value_exn (index e)
  in
  print_s
    [%sexp
      ([ child [ 0 ]; child [ 1 ]; child (child [ 0 ]); child [ 0 ] ]
       : int list list)];
  [%expect {| ((0 0) (0 1) (0 0 0) (0 0)) |}]
;;

let%expect_test "concrete lexical ambiguity cannot displace functor evidence" =
  let result =
    Test_modular_implicits.check_raw
      {|
module type S = sig type t val get : t -> int end
module type Arg = sig
  type t
  val x : t
  implicit module Instance : S with type t = t
end
let get {M : S} (x : M.t) = M.get x
implicit module I : S with type t = int = struct
  type t = int
  let get (_ : int) = 0
end
implicit module J : S with type t = int = struct
  type t = int
  let get (_ : int) = 1
end
implicit module Lift {E : S} : S with type t = list[E.t] = struct
  type t = list[E.t]
  let get (_ : t) = 2
end
module F (X : Arg) = struct
  let y = get X.x
  let z = get {Lift} [X.x]
end
module A = struct
  type t = int
  let x = 1
  implicit module Instance : S with type t = int = struct
    type t = int
    let get (x : int) = x
  end
end
module R = F (A)
let y = R.y
let z = R.z
|}
  in
  if Option.is_some result then print_endline "checked";
  [%expect {| checked |}]
;;

let%expect_test "Sig_companion stays stable when functor target expands to \
                 multi-hop alias"
  =
  let result =
    Test_modular_implicits.check_raw
      {|
module type Arg = sig
  type t
  val x : t
end
module type Sig_owner = sig
  module type S = sig
    type t
    val tag : t -> string
  end
  implicit module Any_s ['a] : S with type t = 'a
end
module Real_owner : Sig_owner = struct
  module type S = sig
    type t
    val tag : t -> string
  end
  implicit module Any_s ['a] : S with type t = 'a = struct
    type t = 'a
    let tag (_ : 'a) = "sig_comp"
  end
end
module F (X : Arg) = struct
  let run _ =
    let module SMod : sig
      module type S = sig
        type t
        val tag : t -> string
      end
      implicit module Any_s ['a] : S with type t = 'a
    end = Real_owner in
    let call {M : SMod.S} (v : M.t) = M.tag v in
    call X.x
end
module Alias_hop = struct
  type inner = int
end
module A = struct
  type mid = Alias_hop.inner
  type t = mid
  let x : t = 1
end
module R = F (A)
let out = R.run ()
|}
  in
  if Option.is_some result then print_endline "checked";
  [%expect {| checked |}]
;;

let%expect_test "generic and row-polymorphic functions inside functors replay \
                 non-parameter-dependent calls"
  =
  let result =
    Test_modular_implicits.check_raw
      {|
module type Tag = sig type t val tag : t -> string end
module type Show = sig type t val show : t -> string end
module type Arg = sig
  type t
  val sample : t
  implicit module T : Tag with type t = t
end
let tag {T : Tag} (x : T.t) = T.tag x
let show {S : Show} (x : S.t) = S.show x
implicit module Int_show : Show with type t = int = struct
  type t = int
  let show (x : int) = Int.to_string x
end
implicit module Lex_tag_a : Tag with type t = int = struct
  type t = int
  let tag (_ : int) = "lex_a"
end
implicit module Lex_tag_b : Tag with type t = int = struct
  type t = int
  let tag (_ : int) = "lex_b"
end
module F (X : Arg) = struct
  let gen {S : Show} (x : S.t) (y : X.t) = (show x, tag y)
  let row_fn (r : {`a : int; ..'r}) (y : X.t) = (copy r, tag y)
end
module A = struct
  type t = int
  let sample = 1
  implicit module T : Tag with type t = int = struct
    type t = int
    let tag (_ : int) = "companion"
  end
end
module R = F (A)
let r1 = R.gen 1 A.sample
let r2 = R.row_fn {`a = 1; `b = "hi"} A.sample
|}
  in
  if Option.is_some result then print_endline "checked";
  [%expect {| checked |}]
;;

let%expect_test "struct quote inside functors replays implicit evidence" =
  let result =
    Test_modular_implicits.check_raw
      {|
module type Tag = sig type t val tag : t -> string end
module type Arg = sig
  type t
  val sample : t
  implicit module T : Tag with type t = t
end
let tag {T : Tag} (x : T.t) = T.tag x
implicit module Lex_a : Tag with type t = int = struct
  type t = int
  let tag (_ : int) = "lex_a"
end
implicit module Lex_b : Tag with type t = int = struct
  type t = int
  let tag (_ : int) = "lex_b"
end
module F (X : Arg) = struct
  let from_quote =
    let _code = .< struct let q = tag X.sample end >. in
    ()
end
module A = struct
  type t = int
  let sample = 7
  implicit module T : Tag with type t = int = struct
    type t = int
    let tag (_ : int) = "comp"
  end
end
module R = F (A)
let v = R.from_quote
|}
  in
  if Option.is_some result then print_endline "checked";
  [%expect {| checked |}]
;;

let%expect_test "polymorphic variant literals inside functors do not mark \
                 replay evidence as Varies"
  =
  let result =
    Test_modular_implicits.check_raw
      {|
module F (A : sig type t end) = struct
  let test _ =
    free (`A 1);
    copy (`B 2)
  let non_escaping _ =
    free (`A 1);
    let _ = copy (`B 2) in
    ()
end
module I = F (struct type t = int end)
let r1 = I.test ()
let r2 = I.non_escaping ()
|}
  in
  if Option.is_some result then print_endline "checked";
  [%expect {| checked |}]
;;
