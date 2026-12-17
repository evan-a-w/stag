open! Import
module Resolve = Stag_typecheck.Implicit_resolve
module Entry = Stag_typecheck.Implicit_entry
module Fresh = Stag_types.Fresh
module Arrow = Stag_types.Arrow_modes
module Mode = Stag_mode
module Program = Stag_typecheck.Program_env
module Sig = Stag_typecheck.Compiled_sig

let entries =
  lazy
    (let checked =
       Test_modular_implicits.check_raw
         {|
module type Tag = sig type t end
module type Pair = sig type a = int type b end
implicit module P : Pair with type b = bool = struct type a = int type b = bool end
implicit module Lift {X : Pair} : Tag with type t = (int * X.b) = struct type t = (int * X.b) end
implicit module I : Tag with type t = int = struct type t = int end
|}
       |> Option.value_exn
     in
     let get signature name =
       Stag_typecheck.Typecheck.Checked.lexical_implicits
         ~path:[]
         ~sig_name:(Canonical_name.toplevel signature)
         checked
       |> List.concat
       |> List.find_exn ~f:(fun (e : Entry.t) -> String.equal e.name name)
     in
     get "Tag" "I", get "Tag" "Lift", get "Pair" "P")
;;

let goal (entry : Entry.t) ty : Resolve.Obligation.t =
  { param_name = "T"
  ; sig_name = Some (Canonical_name.toplevel "Tag")
  ; named_sigs = entry.named_sigs
  ; targets = [ "t", ty ]
  ; loc = entry.loc
  }
;;

let register (ctx : Resolve.Context.t) entry =
  Entry.Store.register
    ctx.program.implicit_store
    ~parent:(Module_scope.path ctx.viewpoint)
    entry
;;

let%expect_test "child output cannot specialise an enclosing input" =
  let ctx = Test_implicit_replay.replay_context () in
  let _, lift, pair = Lazy.force entries in
  register ctx pair;
  let v = Type.TVar (Fresh.var ctx.fresh ~rank:1) in
  let run ty =
    let ob = goal lift (Type.TTuple [ Type.int; ty ]) in
    match Resolve.resolve_explicit_implicit_entry ctx ~entry:lift ob with
    | Ok (r, _) -> print_endline (Resolve.Resolved.to_string_hum r)
    | Error _ -> print_endline "rejected"
  in
  run v;
  print_endline (Type.to_string_hum v);
  run Type.bool;
  [%expect {|
    rejected
    '_a
    Lift(P)
    |}]
;;

let%expect_test "protected inputs inside packages, implicit types and modes" =
  let ctx = Test_implicit_replay.replay_context () in
  let i, _, _ = Lazy.force entries in
  let run name cand target =
    let entry =
      { i with
        sig_ = Stag_typecheck.Compiled_sig.map_types (fun _ -> cand) i.sig_
      }
    in
    let ob = goal entry target in
    let result = Resolve.resolve_explicit_implicit_entry ctx ~entry ob in
    printf
      "%s: %s\n"
      name
      (if Result.is_ok result then "matched" else "rejected")
  in
  let var () = Type.TVar (Fresh.var ctx.fresh ~rank:1) in
  let package ty =
    Type.TPackage
      { self = Module_path.self 1 []
      ; name = None
      ; items = [ PType { name = "t"; params = []; kind = PAlias ty } ]
      }
  in
  let implicit body =
    Type.TImplicit
      { param =
          { param = "X"
          ; self = 1
          ; sig_name = Some (Canonical_name.toplevel "Tag")
          ; named_sigs = i.named_sigs
          ; with_types = []
          ; sig_types = []
          ; inline_sig = None
          }
      ; body
      }
  in
  run "package" (package Type.int) (package (var ()));
  run "implicit" (implicit Type.int) (implicit (var ()));
  let mode () = Mode.Var.create (Fresh.modes ctx.fresh) ~rank:1 in
  let arrow arg =
    Type.TArrow (Type.int, Type.int, { Arrow.default with arg })
  in
  let fixed = arrow Arrow.default.arg in
  let cell m = Type.TCon (Canonical_name.toplevel "cell", [ AMode m ]) in
  (* Candidate outer-scope mode variables stay protected. *)
  run "candidate" (arrow (Var (mode ()))) fixed;
  (* Goal inference mode variables may be constrained by a uniquely matching
     candidate, rejected when incompatible, and rolled back on failed probes. *)
  let m = mode () in
  let before = Mode.Var.Generality.take [ m ] ~rank:1 in
  run
    "failed probe rollback"
    (Type.TTuple [ cell Stag_types.Mode_arg.gc; Type.int ])
    (Type.TTuple [ cell (Var m); Type.bool ]);
  printf "rollback: %b\n" (Result.is_ok (Mode.Var.Generality.check before));
  let m_match = mode () in
  run "mode argument" (cell Stag_types.Mode_arg.gc) (cell (Var m_match));
  let external_ =
    Stag_types.Mode_arg.Fixed
      { stage = Mode.Stage.Nonportable; provenance = Mode.Provenance.External }
  in
  run "mode mismatch" (cell Stag_types.Mode_arg.gc) (cell external_);
  let m_same = mode () in
  run "same" (arrow (Var m_same)) (arrow (Var m_same));
  (* Two competing mode candidates are ambiguous and roll back cleanly. *)
  let make_cand name m_arg =
    { i with
      name
    ; path = Module_path.program [ Name name ]
    ; sig_ = Stag_typecheck.Compiled_sig.map_types (fun _ -> cell m_arg) i.sig_
    }
  in
  register ctx (make_cand "Cell_gc" Stag_types.Mode_arg.gc);
  register ctx (make_cand "Cell_ext" external_);
  let m_ambig = mode () in
  let before_ambig = Mode.Var.Generality.take [ m_ambig ] ~rank:1 in
  let ambig_result = Resolve.resolve ctx (goal i (cell (Var m_ambig))) in
  printf
    "ambiguous modes: %s, rollback=%b\n"
    (match ambig_result with
     | Ok _ -> "matched"
     | Error err ->
       Stag_typecheck.Typecheck_error.message
         (Module_scope.within ctx.viewpoint err))
    (Result.is_ok (Mode.Var.Generality.check before_ambig));
  [%expect
    {|
    package: rejected
    implicit: rejected
    candidate: rejected
    failed probe rollback: rejected
    rollback: true
    mode argument: matched
    mode mismatch: rejected
    same: matched
    ambiguous modes: Ambiguous implicit `Tag` for cell['m0]: matching candidates Cell_gc, Cell_ext (pass an explicit argument `{M}` to disambiguate), rollback=true
    |}]
;;

let%expect_test "a losing probe first demands a companion: declaration modes \
                 survive, in either order"
  =
  let check ~sealed ~reverse ~failure_first =
    let ctx = Test_implicit_replay.replay_context () in
    let viewpoint =
      Module_scope.create_root
        ~types:[]
        ~compiled:
          (Stag_typecheck.Compiled_sig_elab.compiled_hooks
             ctx.fresh
             ctx.program
             ~in_prelude:false)
        ~declare:(fun _ _ ~generated_by:_ () -> ())
        ~force:Stag_typecheck.Prelude_units.no_splices
        ~report:(Program.report ctx.program)
        ()
    in
    let ctx = { ctx with viewpoint } in
    let src =
      if sealed
      then
        {|
module A : sig
  type t
  val f : t @ 'a -> t @ 'b with 'a <= 'b
end = struct end
|}
      else "module A = struct end"
    in
    Module_scope.add
      ctx.viewpoint
      (Stag_syntax.Parser.program ~file:"test.stag" src
       |> Result.ok
       |> Option.value_exn);
    let path = Module_scope.path (Module_scope.enter ctx.viewpoint "A") in
    let cache = ref None in
    Program.set_ensure_module_implicits ctx.program (fun m ->
      if Module_path.equal (Module_scope.path m) path && Option.is_none !cache
      then (
        let v = Mode.Var.create (Fresh.modes ctx.fresh) ~rank:1 in
        let side = Arrow.Side.Var v in
        Arrow.equate_code side Arrow.default.arg
        |> Result.ok
        |> Option.value_exn;
        cache := Some v));
    let state () =
      match Program.find_compiled_seal ctx.program path, !cache with
      | None, None -> "cold"
      | None, Some v ->
        if Mode.Const.equal (Mode.Var.lower v) (Mode.Var.upper v)
        then "fixed"
        else "lost"
      | Some { instantiated = Sig.Sig { items; _ }; errors; _ }, None ->
        List.find_map_exn items ~f:(function
          | Val { scheme = TArrow (_, _, { arg = Var v; _ }); _ } ->
            Some
              (sprintf
                 "generic=%b errors=%d"
                 (Mode.Var.is_generic v)
                 (Queue.length errors))
          | _ -> None)
      | _ -> failwith "unexpected cache"
    in
    let i, lift, _ = Lazy.force entries in
    let ty =
      Type.TTuple [ Type.int; Type.TCon (Canonical_name.create path "t", []) ]
    in
    let winner = { i with sig_ = Sig.map_types (fun _ -> ty) i.sig_ } in
    List.iter
      (if reverse then [ winner; lift ] else [ lift; winner ])
      ~f:(register ctx);
    let ob = goal i ty in
    let resolve () =
      match Resolve.resolve ctx ob with
      | Ok r -> Resolve.Resolved.to_string_hum r, state ()
      | Error err ->
        failwith
          (Stag_typecheck.Typecheck_error.message
             (Module_scope.within ctx.viewpoint err))
    in
    let diagnostic () =
      match Resolve.resolve_explicit_implicit_entry ctx ~entry:lift ob with
      | Ok _ -> failwith "unexpected match"
      | Error err ->
        Stag_typecheck.Typecheck_error.message
          (Module_scope.within ctx.viewpoint err)
    in
    let initial = state () in
    let first = if failure_first then Some (diagnostic ()) else None in
    let winner = resolve () in
    let warm = resolve () in
    let error = diagnostic () in
    initial, winner, warm, Option.value first ~default:error, error
  in
  List.iter [ false; true ] ~f:(fun sealed ->
    let results =
      List.concat_map [ false; true ] ~f:(fun reverse ->
        List.map [ false; true ] ~f:(fun failure_first ->
          check ~sealed ~reverse ~failure_first))
    in
    print_s
      [%sexp
        (List.stable_dedup
           results
           ~compare:
             [%compare:
               string * (string * string) * (string * string) * string * string]
         : (string * (string * string) * (string * string) * string * string)
             list)]);
  [%expect
    {|
    ((cold (I fixed) (I fixed)
      "No implicit `Tag` for int * A.t: via Lift, missing Pair for a = int, b = A.t"
      "No implicit `Tag` for int * A.t: via Lift, missing Pair for a = int, b = A.t"))
    ((cold (I "generic=true errors=0") (I "generic=true errors=0")
      "No implicit `Tag` for int * A.t: via Lift, missing Pair for a = int, b = A.t"
      "No implicit `Tag` for int * A.t: via Lift, missing Pair for a = int, b = A.t"))
    |}]
;;

let%expect_test "Sig_match respects seals on implicits, rejects unregistered \
                 implicits, and checks fallback equivalence"
  =
  let check src =
    match Test_modular_implicits.check_raw src with
    | Some _ -> print_endline "accepted"
    | None -> ()
  in
  (* Seal hides implicitness: re-sealing as implicit must fail. *)
  check
    {|
module type Tag = sig type t val tag : string end
module Inner : sig
  module Imp : Tag with type t = int
end = struct
  implicit module Imp : Tag with type t = int = struct
    type t = int
    let tag = "imp"
  end
end
module Outer : sig
  implicit module Imp : Tag with type t = int
end = Inner
|};
  (* Seal hides parameterised implicitness: re-sealing as implicit must fail. *)
  check
    {|
module type Tag = sig type t val tag : string end
module Inner : sig
  module Lift : sig end
end = struct
  implicit module Lift {E : Tag} : Tag with type t = list[E.t] = struct
    type t = list[E.t]
    let tag = E.tag
  end
end
module Outer : sig
  implicit module Lift {E : Tag} : Tag with type t = list[E.t]
end = Inner
|};
  (* Module type equivalence must compare [@@implicit.fallback]. *)
  check
    {|
module type Tag = sig type t val tag : string end
module type S_regular = sig
  module type Inner = sig
    implicit module I : Tag with type t = int
  end
end
module type S_fallback = sig
  module type Inner = sig
    implicit module I : Tag with type t = int [@@implicit.fallback]
  end
end
module M : S_regular = struct
  module type Inner = sig
    implicit module I : Tag with type t = int
  end
end
module Bad : S_fallback = M
|};
  [%expect
    {|
    ERROR: The implicit module Imp does not match its declaration in the signature: not exported as an implicit module
    ERROR: The implicit module Lift does not match its declaration in the signature: not exported as an implicit module
    ERROR: The module type Inner does not match its declaration in the signature
    |}]
;;

let%expect_test "same-rank goal mode var cannot alias candidate outer mode var" =
  let ctx = Test_implicit_replay.replay_context () in
  let i, _, _ = Lazy.force entries in
  let m_cand = Mode.Var.create (Fresh.modes ctx.fresh) ~rank:ctx.rank in
  let m_goal = Mode.Var.create (Fresh.modes ctx.fresh) ~rank:ctx.rank in
  let cell m = Type.TCon (Canonical_name.toplevel "cell", [ AMode m ]) in
  let entry =
    { i with
      sig_ =
        Sig.map_types (fun _ -> cell (Stag_types.Mode_arg.Var m_cand)) i.sig_
    }
  in
  let distinct =
    Resolve.resolve_explicit_implicit_entry
      ctx
      ~entry
      (goal entry (cell (Stag_types.Mode_arg.Var m_goal)))
  in
  let same =
    Resolve.resolve_explicit_implicit_entry
      ctx
      ~entry
      (goal entry (cell (Stag_types.Mode_arg.Var m_cand)))
  in
  printf
    "distinct=%s same=%s\n"
    (if Result.is_ok distinct then "matched" else "rejected")
    (if Result.is_ok same then "matched" else "rejected");
  [%expect {| distinct=rejected same=matched |}]
;;

let%expect_test "shadowing let module M preserves outer M companion lookup" =
  let result =
    Test_modular_implicits.check_raw
      {|
module type Show = sig type t val show : t -> string end
let show {S : Show} (x : S.t) = S.show x
module type Has_show = sig
  type t
  val v : t
  implicit module S : Show with type t = t
end
module Real : Has_show = struct
  type item = A
  type t = item
  let v = A
  implicit module S : Show with type t = item = struct
    type t = item
    let show (_ : item) = "outer_M"
  end
end
let test _ =
  let module M : Has_show = Real in
  let x = M.v in
  let module M = struct
    type t = B
  end in
  show x
|}
  in
  if Option.is_some result then print_endline "accepted";
  [%expect {| accepted |}]
;;

let%expect_test "cand_modes checks connected_before per axis, not by var_id" =
  let ctx = Test_implicit_replay.replay_context () in
  let i, _, _ = Lazy.force entries in
  let m_cand = Mode.Var.create (Fresh.modes ctx.fresh) ~rank:ctx.rank in
  let m_goal = Mode.Var.create (Fresh.modes ctx.fresh) ~rank:ctx.rank in
  Mode.Var.submode_on
    m_cand
    m_goal
    Locality
    (Mode.Reason.create ~loc:Loc.none "shared locality edge")
  |> Mode.Error.ok_exn;
  let cell m = Type.TCon (Canonical_name.toplevel "cell", [ AMode m ]) in
  let entry =
    { i with
      sig_ =
        Sig.map_types (fun _ -> cell (Stag_types.Mode_arg.Var m_cand)) i.sig_
    }
  in
  let res =
    Resolve.resolve_explicit_implicit_entry
      ctx
      ~entry
      (goal entry (cell (Stag_types.Mode_arg.Var m_goal)))
  in
  print_endline (if Result.is_ok res then "matched" else "rejected");
  [%expect {| rejected |}]
;;

let%expect_test "implicit module mode parameter retains constraints and \
                 isolates siblings"
  =
  let check label src =
    printf "=== %s ===\n" label;
    match Test_modular_implicits.check_raw src with
    | Some _ -> print_endline "accepted"
    | None -> ()
  in
  let header =
    {|
module type Copy = sig
  type t
  val free : t @ local -> unit
  val copy : t -> t
end
|}
  in
  check
    "steal_via_alias"
    (header
     ^ {|
implicit module Steal ['a, 'm : mode] : Copy with type t = ptr['a @@ 'm] = struct
  type t = ptr['a @@ 'm]
  let free (_ : t @ local) : unit = ()
  let copy (p : t) : t =
    let _ : ptr['a @@ gc] = p in
    p
end
|}
    );
  check
    "steal_via_direct_mode"
    (header
     ^ {|
implicit module Steal_direct ['a, 'm : mode] : Copy with type t = ptr['a @@ 'm] = struct
  type t = ptr['a @@ 'm]
  let free (_ : ptr['a @@ 'm] @ local) : unit = ()
  let copy (p : ptr['a @@ 'm]) : ptr['a @@ 'm] =
    let _ : ptr['a @@ portable gc] = p in
    p
end
|}
    );
  check
    "sibling_isolation"
    (header
     ^ {|
implicit module Isolated ['a, 'm : mode] : Copy with type t = ptr['a @@ 'm] = struct
  type t = ptr['a @@ 'm]
  let restrict (p : t) : unit =
    let _ : ptr['a @@ gc] = p in
    ()
  let free (_ : t @ local) : unit = ()
  let copy (p : t) : t = p
end
|}
    );
  check
    "valid_shallow"
    (header
     ^ {|
implicit module Valid ['a, 'm : mode] : Copy with type t = ptr['a @@ 'm] = struct
  type t = ptr['a @@ 'm]
  let free (_ : ptr['a @@ 'm] @ local) : unit = ()
  let copy (p : ptr['a @@ 'm]) : ptr['a @@ 'm] = p
end
|}
    );
  [%expect
    {|
    === steal_via_alias ===
    ERROR: The value copy has type ptr['a] @ 'm0 -> ptr['a] @ exclave('m0) with 'a : unsized, which is not as general as the type ptr['a @@ 'm0] -> ptr['a @@ 'm0] of the signature
    === steal_via_direct_mode ===
    ERROR: The value copy has type ptr['a @@ portable] @ 'm0 -> ptr['a @@ portable] @ exclave('m0) with 'a : unsized, which is not as general as the type ptr['a @@ 'm0] -> ptr['a @@ 'm0] of the signature
    === sibling_isolation ===
    accepted
    === valid_shallow ===
    accepted
    |}]
;;

let%expect_test "active implicit mode variables do not leak onto lazily \
                 checked toplevels or named signatures"
  =
  let check label src =
    printf "=== %s ===\n" label;
    match Test_modular_implicits.check_raw src with
    | Some _ -> print_endline "accepted"
    | None -> ()
  in
  check
    "lazy_helper_and_named_sig"
    {|
module type Copy = sig
  type t
  val free : t @ local -> unit
  val copy : t -> t
end
module type S = sig
  val f : ptr[int @@ 'm] -> ptr[int @@ 'm]
end
implicit module M ['m : mode] : Copy with type t = ptr[int @@ 'm] = struct
  type t = ptr[int @@ 'm]
  let free (_ : t @ local) : unit = ()
  let copy (p : t) : t =
    let _ = helper in
    let module X : S = struct
      let f (q : ptr[int @@ 'n]) : ptr[int @@ 'n] = q
    end in
    let _ = X.f in
    p
end
let helper (p : ptr[int @@ 'm]) : ptr[int @@ 'm] =
  p.* <- 1;
  p
let use_s (p : ptr[int @@ gc]) : ptr[int @@ gc] =
  let module X : S = struct
    let f (q : ptr[int @@ 'n]) : ptr[int @@ 'n] = q
  end in
  X.f p
|};
  check
    "lazy_later_toplevel"
    {|
module type Copy = sig
  type t
  val free : t @ local -> unit
  val copy : t -> t
end
implicit module M ['m : mode] : Copy with type t = ptr[int @@ 'm] = struct
  type t = ptr[int @@ 'm]
  let free (_ : t @ local) : unit = ()
  let copy (p : t) : t =
    let _ = later_helper in
    p
end
let later_helper (p : ptr[int @@ 'm]) : ptr[int @@ 'm] =
  p.* <- 1;
  p
|};
  [%expect
    {|
    === lazy_helper_and_named_sig ===
    accepted
    === lazy_later_toplevel ===
    accepted
    |}]
;;

let%expect_test "recursive local synthesis tracks Recursive_self uses and \
                 isolates free from copy"
  =
  let check label src =
    printf "=== %s ===\n" label;
    match Test_modular_implicits.check_raw src with
    | Some _ -> print_endline "accepted"
    | None -> ()
  in
  check
    "nested_rec_sub_copy_escape_rejected"
    {|
type tree = [`Leaf of ptr[int] | `Node of (box[tree] * box[tree])]
let make_copier _ =
  let x = stack_ (Box.make 1) in
  let implicit module Ptr_c : Copy with type t = ptr[int] = struct
    type t = ptr[int]
    let free (_ : ptr[int] @ local) = ()
    let copy (p : ptr[int] @ borrowed) =
      let _ = x.* in
      Unsafe.assume_owned p
  end in
  let c : tree -> tree = copy in
  c
|};
  check
    "rec_sub_tuple_copy_escape_rejected"
    {|
type tree = [`Leaf of ptr[int] | `Node of (box[tree] * box[tree])]
let make_copier _ =
  let x = stack_ (Box.make 1) in
  let implicit module Ptr_c : Copy with type t = ptr[int] = struct
    type t = ptr[int]
    let free (_ : ptr[int] @ local) = ()
    let copy (p : ptr[int] @ borrowed) =
      let _ = x.* in
      Unsafe.assume_owned p
  end in
  let c : (box[tree] * box[tree]) -> (box[tree] * box[tree]) = copy in
  c
|};
  check
    "direct_rec_copy_escape_rejected"
    {|
type chain = [`Leaf of ptr[int] | `Next of box[chain]]
let make_copier _ =
  let x = stack_ (Box.make 1) in
  let implicit module Ptr_c : Copy with type t = ptr[int] = struct
    type t = ptr[int]
    let free (_ : ptr[int] @ local) = ()
    let copy (p : ptr[int] @ borrowed) =
      let _ = x.* in
      Unsafe.assume_owned p
  end in
  let c : chain -> chain = copy in
  c
|};
  check
    "cyclic_free_not_tainted_by_local_copy"
    {|
type tree = [`Leaf of ptr[int] | `Node of (box[tree] * box[tree])]
let free_via_copy {C : Copy} (t : C.t @ local) = C.free t
let make_freer _ =
  let x = stack_ (Box.make 1) in
  let implicit module Ptr_c : Copy with type t = ptr[int] = struct
    type t = ptr[int]
    let free (_ : ptr[int] @ local) = ()
    let copy (p : ptr[int] @ borrowed) =
      let _ = x.* in
      Unsafe.assume_owned p
  end in
  let f : tree @ local -> unit = free_via_copy in
  f
|};
  [%expect
    {|
    === nested_rec_sub_copy_escape_rejected ===
    ERROR: This is local, because it is allocated by [stack_] (at test.stag:4:10-29), then it is part of the value (at test.stag:4:10-29), then x is captured by a closure (at test.stag:9:14-15), then the closure is made (at test.stag:8:4-10:27), then copy is captured by a closure (at test.stag:12:25-29), then the closure is made (at test.stag:12:25-29), then it is assigned to $copy_slot (at test.stag:12:25-29), then $copy_slot holds it, and is captured by a closure (at test.stag:12:25-29), then C.copy is captured by a closure (at <prelude>:33:49-55), then the closure is made (at test.stag:12:25-29), then c is used (at test.stag:13:2-3), but must be at most regional, because the function returns it, ending its region (return it with [exclave_] instead) (at test.stag:4:2-13:3)
    === rec_sub_tuple_copy_escape_rejected ===
    ERROR: This is local, because it is allocated by [stack_] (at test.stag:4:10-29), then it is part of the value (at test.stag:4:10-29), then x is captured by a closure (at test.stag:9:14-15), then the closure is made (at test.stag:8:4-10:27), then copy is captured by a closure (at test.stag:12:63-67), then the closure is made (at test.stag:12:63-67), then it is assigned to $copy_slot (at test.stag:12:63-67), then $copy_slot holds it, and is captured by a closure (at test.stag:12:63-67), then copy is captured by a closure (at test.stag:12:63-67), then the closure is made (at test.stag:12:63-67), then it is assigned to $copy_slot (at test.stag:12:63-67), then $copy_slot holds it, and is captured by a closure (at test.stag:12:63-67), then copy is captured by a closure (at test.stag:12:63-67), then the closure is made (at test.stag:12:63-67), then it is assigned to $copy_slot (at test.stag:12:63-67), then $copy_slot holds it, and is captured by a closure (at test.stag:12:63-67), then C.copy is captured by a closure (at <prelude>:33:49-55), then the closure is made (at test.stag:12:63-67), then c is used (at test.stag:13:2-3), but must be at most regional, because the function returns it, ending its region (return it with [exclave_] instead) (at test.stag:4:2-13:3)
    === direct_rec_copy_escape_rejected ===
    ERROR: This is local, because it is allocated by [stack_] (at test.stag:4:10-29), then it is part of the value (at test.stag:4:10-29), then x is captured by a closure (at test.stag:9:14-15), then the closure is made (at test.stag:8:4-10:27), then copy is captured by a closure (at test.stag:12:27-31), then the closure is made (at test.stag:12:27-31), then it is assigned to $copy_slot (at test.stag:12:27-31), then $copy_slot holds it, and is captured by a closure (at test.stag:12:27-31), then C.copy is captured by a closure (at <prelude>:33:49-55), then the closure is made (at test.stag:12:27-31), then c is used (at test.stag:13:2-3), but must be at most regional, because the function returns it, ending its region (return it with [exclave_] instead) (at test.stag:4:2-13:3)
    === cyclic_free_not_tainted_by_local_copy ===
    accepted
    |}]
;;

let%expect_test "cross-module inline specialisation does not leak active \
                 implicit mode variables"
  =
  let check label src =
    printf "=== %s ===\n" label;
    match Test_modular_implicits.check_raw src with
    | Some _ -> print_endline "accepted"
    | None -> ()
  in
  check
    "inline_spec_does_not_constrain_caller_mode_param"
    {|
module type Copy = sig
  type t
  val free : t @ local -> unit
  val copy : t -> t
end
module type Show = sig
  type t
  val show : t @ local -> string
end
module Helper = struct
  let helper {Sh : Show} (x : Sh.t @ 'm) (y : Sh.t @ 'm) : string =
    let _ : Sh.t @ global = x in
    String.append (Sh.show x) (Sh.show y)
end
implicit module M ['m : mode] : Copy with type t = ptr[int @@ 'm] = struct
  type t = ptr[int @@ 'm]
  let free (_ : t @ local) : unit = ()
  let copy (p : t) : t =
    let implicit module Local_show : Show with type t = ptr[int] = struct
      type t = ptr[int]
      let show (q : ptr[int] @ local) = Int.to_string q.*
    end in
    let q = Ptr.make 1 in
    let _ = Helper.helper {Local_show} q q in
    p
end
|};
  [%expect
    {|
    === inline_spec_does_not_constrain_caller_mode_param ===
    accepted
    |}]
;;

let%expect_test "let implicit module with fresh abstract types settles pending \
                 implicits before escape check"
  =
  let check label src =
    printf "=== %s ===\n" label;
    match Test_modular_implicits.check_raw src with
    | Some _ -> print_endline "accepted"
    | None -> ()
  in
  let maker_header =
    {|
module type Maker = sig
  type key
  type out
  val make : key -> out
end
let make {M : Maker} (k : M.key) : M.out = M.make k
|}
  in
  check
    "escape_with_outer_maker"
    (maker_header
     ^ {|
implicit module Int_maker : Maker with type key = int with type out = int = struct
  type key = int
  type out = int
  let make (n : int) = n
end
let x =
  let implicit module M : Maker with type key = int = struct
    type key = int
    type out = int
    let make (n : int) = Int.add n 1
  end in
  make 42
|}
    );
  check
    "escape_without_outer_maker"
    (maker_header
     ^ {|
let x =
  let implicit module M : Maker with type key = int = struct
    type key = int
    type out = int
    let make (n : int) = Int.add n 1
  end in
  make 42
|}
    );
  check
    "explicit_outer_type_ok"
    (maker_header
     ^ {|
implicit module Int_maker : Maker with type key = int with type out = int = struct
  type key = int
  type out = int
  let make (n : int) = n
end
let x : int =
  let implicit module M : Maker with type key = int = struct
    type key = int
    type out = int
    let make (n : int) = Int.add n 1
  end in
  make 42
|}
    );
  check
    "escape_default_explicit_arg"
    {|
module type Default = sig
  type t
  val default : t
end
implicit module Int_default : Default with type t = int = struct
  type t = int
  let default = 0
end
let default {D : Default} : D.t = D.default
let x =
  let implicit module M : Default = struct
    type t = int
    let default = 42
  end in
  default {M}
|};
  [%expect
    {|
    === escape_with_outer_maker ===
    ERROR: The abstract type or module M.out would escape its scope
    === escape_without_outer_maker ===
    ERROR: The abstract type or module M.out would escape its scope
    === explicit_outer_type_ok ===
    accepted
    === escape_default_explicit_arg ===
    ERROR: The abstract type or module M.t would escape its scope
    |}]
;;

let%expect_test "enclosing implicit type and mode parameters cannot escape \
                 into exceptions, packages, implicit types, or arrow modes"
  =
  let check label src =
    printf "=== %s ===\n" label;
    match Test_modular_implicits.check_raw src with
    | Some _ -> print_endline "accepted"
    | None -> ()
  in
  check
    "exception_type_param"
    {|
module type Magic = sig
  type t
  val hide : t -> exn
end
implicit module M ['a] : Magic with type t = 'a = struct
  type t = 'a
  exception E of 'a
  let hide (x : 'a) : exn = E x
end
|};
  check
    "exception_mode_param"
    {|
module type S = sig
  type t
  val f : t -> exn
end
implicit module M ['m : mode] : S with type t = ptr[int @@ 'm] = struct
  type t = ptr[int @@ 'm]
  exception E of t
  let f (x : t) : exn = E x
end
|};
  check
    "record_package_type_param"
    {|
module type Box = sig
  type t
  val v : t
end
module type S = sig
  type t
end
implicit module M ['a] : S with type t = 'a = struct
  type t = 'a
  type r = { p : (module Box with type t = 'a) }
end
|};
  check
    "record_implicit_type_param"
    {|
module type Box = sig
  type t
  val v : t
end
module type S = sig
  type t
end
implicit module M ['a] : S with type t = 'a = struct
  type t = 'a
  type r = { f : {X : Box with type t = 'a} -> X.t }
end
|};
  check
    "record_arrow_mode_param"
    {|
module type S = sig
  type t
end
implicit module M ['m : mode] : S with type t = ptr[int @@ 'm] = struct
  type t = ptr[int @@ 'm]
  type r = { f : int @ 'm -> int }
end
|};
  [%expect
    {|
    === exception_type_param ===
    ERROR: Type parameter `'a` of enclosing implicit module cannot escape into nominal type definition `E`
    === exception_mode_param ===
    ERROR: Type parameter `'m` of enclosing implicit module cannot escape into nominal type definition `E`
    === record_package_type_param ===
    ERROR: Type parameter `'a` of enclosing implicit module cannot escape into nominal type definition `r`
    === record_implicit_type_param ===
    ERROR: Implicit module parameters `{M : S} -> ...` may only appear at the top level of a value or function type
    === record_arrow_mode_param ===
    ERROR: Type parameter `'m` of enclosing implicit module cannot escape into nominal type definition `r`
    |}]
;;
