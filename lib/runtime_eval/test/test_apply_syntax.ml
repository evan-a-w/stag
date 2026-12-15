open! Import

let no_reflect : Reflector.t =
  { decl = (fun _ -> Or_error.error_string "no reflector")
  ; type_path = (fun _ -> None)
  }
;;

let parse_program src =
  match Parser.program ~file:"test.stag" src with
  | Ok p -> p
  | Error err -> raise_s [%sexp (err : Parser.Error.t)]
;;

let parse_sig_items src =
  match Parser.interface ~file:"test.stagi" src with
  | Ok iface -> Interface.items iface
  | Error err -> raise_s [%sexp (err : Parser.Error.t)]
;;

let print_sig_items items =
  Printer.program
    [ Located.create
        ~loc:Loc.none
        (Syntax.Toplevel.Module_type
           ( Located.create ~loc:Loc.none "S"
           , Located.create ~loc:Loc.none (Syntax.Module_type.Sig items) ))
    ]
;;

let print_program items = Printer.program items

let find_fn driver name =
  let ident =
    List.find_exn (Driver.eval_order driver) ~f:(fun ident ->
      String.equal (Typed.Toplevel_ident.name ident).name name)
  in
  let interp = Driver.interpreter driver in
  Or_error.ok_exn (Interpreter.eval_toplevel interp ~ident);
  interp, Or_error.ok_exn (Interpreter.find_toplevel interp ~ident)
;;

let run_in_both_interpreters ?limits src fn_name ~f =
  let backends =
    [ "treewalk", Treewalk.interpreter
    ; "runtime_eval", Runtime_eval.interpreter
    ]
  in
  let results =
    List.map backends ~f:(fun (label, interpreter) ->
      let driver =
        match Driver.check ~interpreter ?limits (parse_program src) with
        | Ok d -> d
        | Error failed ->
          raise_s
            [%message "check failed" (failed.errors : Typecheck_error.t list)]
      in
      let interp, fn = find_fn driver fn_name in
      Option.iter limits ~f:(Interpreter.set_limits interp);
      label, f interp fn)
  in
  match results with
  | [ ("treewalk", tw); ("runtime_eval", re) ] ->
    if String.equal tw re
    then printf "both:\n%s\n" tw
    else printf "MISMATCH:\ntreewalk:\n%s\nruntime_eval:\n%s\n" tw re
  | _ -> assert false
;;

let%expect_test "apply_syntax with Stag.Sig combinators (evaluated once, \
                 applied to multiple items)"
  =
  let src =
    {|
let f : Stag.Sig_item.t -> list[Stag.Sig_item.t] = Stag.Sig.const_vals
let g : Stag.Sig_item.t -> list[Stag.Sig_item.t] =
  let dup (item : Stag.Sig_item.t) : list[Stag.Sig_item.t] =
    match item with
    | Stag.Sig_item.Val v ->
      [item; Stag.Sig_item.Val {`name = String.append v.`name "_copy"; `mut_ = v.`mut_; `ty = v.`ty}]
    | _ -> [item]
  in
  Stag.Sig.and_then dup Stag.Sig.const_vals
|}
  in
  let items =
    parse_sig_items
      {|type t
val x : int
val mut y : int
val z : int @@ read_only
|}
  in
  let apply_all interp fn =
    List.concat_map items ~f:(fun item ->
      Interpreter.apply_syntax
        interp
        fn
        ~input_kind:Generated_syntax.Sig_item
        ~input:item
        ~output_kind:Generated_syntax.Sig_items
        ~loc:Loc.none
        ~reflect:no_reflect
      |> Or_error.ok_exn)
    |> print_sig_items
  in
  print_endline "-- Stag.Sig.const_vals --";
  run_in_both_interpreters src "f" ~f:apply_all;
  print_endline "-- Stag.Sig.and_then dup Stag.Sig.const_vals --";
  run_in_both_interpreters src "g" ~f:apply_all;
  [%expect
    {|
    -- Stag.Sig.const_vals --
    both:
    module type S = sig
      type t
      val x : int @@ const
      val mut y : int @@ const
      val z : int @@ read_only
    end

    -- Stag.Sig.and_then dup Stag.Sig.const_vals --
    both:
    module type S = sig
      type t
      val x : int @@ const
      val x_copy : int @@ const
      val mut y : int @@ const
      val mut y_copy : int @@ const
      val z : int @@ read_only
      val z_copy : int @@ read_only
    end
    |}]
;;

let%expect_test "apply_syntax with Toplevel -> Program and region-allocated \
                 result"
  =
  let src =
    {|
let keep (item : Stag.Toplevel.t) : list[Stag.Toplevel.t] = [item]
|}
  in
  let toplevels =
    parse_program
      {|module type S = sig
  type t
  val x : int
end
module M : S = struct
  type t = int
  let x = 1
end
|}
  in
  run_in_both_interpreters src "keep" ~f:(fun interp fn ->
    List.concat_map toplevels ~f:(fun top ->
      Interpreter.apply_syntax
        interp
        fn
        ~input_kind:Generated_syntax.Toplevel
        ~input:top
        ~output_kind:Generated_syntax.Program
        ~loc:Loc.none
        ~reflect:no_reflect
      |> Or_error.ok_exn)
    |> print_program);
  [%expect
    {|
    both:
    module type S = sig
      type t
      val x : int
    end

    module M : S = struct
      type t = int

      let x = 1
    end
    |}]
;;

let%expect_test "apply_syntax error handling: exception, malformed syntax, and \
                 budget limit"
  =
  let loc = Loc.start_of_file (Loc.File.of_string "macro.stag") in
  let item = List.hd_exn (parse_sig_items "val x : int") in
  print_endline "-- exception --";
  run_in_both_interpreters
    {|let boom (_ : Stag.Sig_item.t) : list[Stag.Sig_item.t] = raise (Failure "kaboom")|}
    "boom"
    ~f:(fun interp fn ->
      match
        Interpreter.apply_syntax
          interp
          fn
          ~input_kind:Generated_syntax.Sig_item
          ~input:item
          ~output_kind:Generated_syntax.Sig_items
          ~loc
          ~reflect:no_reflect
      with
      | Ok _ -> "unexpected ok"
      | Error err ->
        (match Runtime_error.of_error err with
         | Some re -> Runtime_error.message re
         | None -> Error.to_string_hum err));
  print_endline "-- malformed syntax --";
  run_in_both_interpreters
    {|let bad (_ : Stag.Sig_item.t) : list[Stag.Sig_item.t] =
  [Stag.Sig_item.Val {`name = "NotLower"; `mut_ = false; `ty = Stag.Type_expr.con "int" []}]|}
    "bad"
    ~f:(fun interp fn ->
      match
        Interpreter.apply_syntax
          interp
          fn
          ~input_kind:Generated_syntax.Sig_item
          ~input:item
          ~output_kind:Generated_syntax.Sig_items
          ~loc
          ~reflect:no_reflect
      with
      | Ok _ -> "unexpected ok"
      | Error err -> Error.to_string_hum err);
  print_endline "-- budget limit --";
  let limits = { Limits.unlimited with fuel = Some 200 } in
  run_in_both_interpreters
    ~limits
    {|let spin (x : Stag.Sig_item.t) : list[Stag.Sig_item.t] = spin x|}
    "spin"
    ~f:(fun interp fn ->
      match
        Interpreter.apply_syntax
          interp
          fn
          ~input_kind:Generated_syntax.Sig_item
          ~input:item
          ~output_kind:Generated_syntax.Sig_items
          ~loc
          ~reflect:no_reflect
      with
      | Ok _ -> "unexpected ok"
      | Error err ->
        (match Runtime_error.of_error err with
         | Some re -> Runtime_error.message re
         | None -> Error.to_string_hum err));
  [%expect
    {|
    -- exception --
    both:
    Uncaught exception Failure "kaboom"
    -- malformed syntax --
    both:
    Malformed syntax: expected a lowercase identifier, got "NotLower", within element 0 > Stag.Module_type.Item.Val > field `name
    -- budget limit --
    both:
    Out of fuel: evaluation took more than 200 steps
    |}]
;;

let%expect_test "apply_syntax lifts Curried_arrow, Bounded, and Package via \
                 Stag.Sig.const_vals"
  =
  let src =
    {|
let transform (item : Stag.Sig_item.t) : list[Stag.Sig_item.t] =
  Stag.Sig.const_vals item
|}
  in
  let items =
    parse_sig_items
      {|val curried : int -> @(local) int -> int
val pkg : (module sig type t val x : t end) -> unit
val bounded :
  'a -> 'a
  where ..'r <= {a : int; ..'s} except [a] under [closure; closure local; region; exclave],
        'p <= 'q,
        'p => 'a = int,
        'p => assign(x : int @ 'm <= 'n under [region])
  with 'm <= 'n
val already_modal : int -> @(portable) int -> int @@ read_only
|}
  in
  run_in_both_interpreters src "transform" ~f:(fun interp fn ->
    List.concat_map items ~f:(fun item ->
      Interpreter.apply_syntax
        interp
        fn
        ~input_kind:Generated_syntax.Sig_item
        ~input:item
        ~output_kind:Generated_syntax.Sig_items
        ~loc:Loc.none
        ~reflect:no_reflect
      |> Or_error.ok_exn)
    |> print_sig_items);
  [%expect
    {|
    both:
    module type S = sig
      val curried : (int -> @(local) int -> int) @@ const
      val pkg :
        ((module sig
                   type t
                   val x : t
                 end) ->
         unit) @@ const
      val bounded :
        ('a -> 'a) @@ const
          where ..'r <= {a : int;
                         ..'s} except [a] under [closure; closure local; region; exclave],
          'p <= 'q,
          'p => 'a = int,
          'p => assign(x : int @ 'm <= 'n under [region]) with 'm <= 'n
      val already_modal : (int -> @(portable) int -> int) @@ read_only
    end
    |}]
;;

let%expect_test "apply_syntax rejects type mismatches and unliftable ASTs \
                 cleanly"
  =
  let loc = Loc.start_of_file (Loc.File.of_string "macro.stag") in
  let items = parse_sig_items "val x : int" in
  let item = List.hd_exn items in
  print_endline "-- list[int] -> list[int] returning ints (both fail) --";
  run_in_both_interpreters
    {|let bad_ints (xs : list[int]) : list[int] = [1]|}
    "bad_ints"
    ~f:(fun interp fn ->
      match
        Interpreter.apply_syntax
          interp
          fn
          ~input_kind:Generated_syntax.Sig_items
          ~input:items
          ~output_kind:Generated_syntax.Sig_items
          ~loc
          ~reflect:no_reflect
      with
      | Ok _ -> "unexpected ok"
      | Error _ -> "rejected");
  print_endline
    "-- list[int] -> list[int] identity (Runtime_eval rejects before call) --";
  let driver =
    match
      Driver.check
        ~interpreter:Runtime_eval.interpreter
        (parse_program {|let bad_id (xs : list[int]) : list[int] = xs|})
    with
    | Ok d -> d
    | Error failed ->
      raise_s [%message "check failed" (failed.errors : Typecheck_error.t list)]
  in
  let rt, fn = find_fn driver "bad_id" in
  (match
     Interpreter.apply_syntax
       rt
       fn
       ~input_kind:Generated_syntax.Sig_items
       ~input:items
       ~output_kind:Generated_syntax.Sig_items
       ~loc
       ~reflect:no_reflect
   with
   | Ok _ -> print_endline "unexpected ok"
   | Error err -> print_endline (Error.to_string_hum err));
  print_endline "-- curried 2-arg function (both fail) --";
  run_in_both_interpreters
    {|let curried (a : Stag.Sig_item.t) (b : Stag.Sig_item.t) : list[Stag.Sig_item.t] = [a; b]|}
    "curried"
    ~f:(fun interp fn ->
      match
        Interpreter.apply_syntax
          interp
          fn
          ~input_kind:Generated_syntax.Sig_item
          ~input:item
          ~output_kind:Generated_syntax.Sig_items
          ~loc
          ~reflect:no_reflect
      with
      | Ok _ -> "unexpected ok"
      | Error _ -> "rejected");
  print_endline "-- unliftable Interface_stub returns Error cleanly --";
  let stub : Syntax.Toplevel.t =
    Located.create
      ~loc:Loc.none
      (Syntax.Toplevel.Sealed_module
         ( Located.create ~loc:Loc.none "M"
         , Located.create ~loc:Loc.none (Syntax.Module_type.Sig [])
         , Interface_stub ))
  in
  run_in_both_interpreters
    {|let keep (item : Stag.Toplevel.t) : list[Stag.Toplevel.t] = [item]|}
    "keep"
    ~f:(fun interp fn ->
      match
        Interpreter.apply_syntax
          interp
          fn
          ~input_kind:Generated_syntax.Toplevel
          ~input:stub
          ~output_kind:Generated_syntax.Program
          ~loc
          ~reflect:no_reflect
      with
      | Ok _ -> "unexpected ok"
      | Error err -> Error.to_string_hum err);
  [%expect
    {|
    -- list[int] -> list[int] returning ints (both fail) --
    both:
    rejected
    -- list[int] -> list[int] identity (Runtime_eval rejects before call) --
    ("Runtime_eval.apply_syntax: function type mismatch"
     (fn_ty "list[int] -> list[int]")
     (expected_input list[Stag.Module_type.Item.t])
     (expected_output list[Stag.Module_type.Item.t]))
    -- curried 2-arg function (both fail) --
    both:
    rejected
    -- unliftable Interface_stub returns Error cleanly --
    both:
    "Lift: interface stub cannot be lifted"
    |}]
;;

let%expect_test "apply_syntax: TImplicit rejected, nested alias accepted, \
                 Value.release and cross-interpreter fn rejected"
  =
  let loc = Loc.start_of_file (Loc.File.of_string "macro.stag") in
  let items = parse_sig_items "val x : int" in
  let item = List.hd_exn items in
  print_endline "-- nested type alias accepted (both) --";
  run_in_both_interpreters
    {|
type my_item = Stag.Sig_item.t
type my_list = list[my_item]
let alias_id (xs : my_list) : list[my_item] = xs
|}
    "alias_id"
    ~f:(fun interp fn ->
      Interpreter.apply_syntax
        interp
        fn
        ~input_kind:Generated_syntax.Sig_items
        ~input:items
        ~output_kind:Generated_syntax.Sig_items
        ~loc
        ~reflect:no_reflect
      |> Or_error.ok_exn
      |> print_sig_items);
  let check_driver interpreter src =
    match Driver.check ~interpreter (parse_program src) with
    | Ok d -> d
    | Error failed ->
      raise_s [%message "check failed" (failed.errors : Typecheck_error.t list)]
  in
  let id_src =
    {|let id (xs : list[Stag.Sig_item.t]) : list[Stag.Sig_item.t] = xs|}
  in
  let rt_driver = check_driver Runtime_eval.interpreter id_src in
  let rt_ident =
    List.find_exn (Driver.eval_order rt_driver) ~f:(fun ident ->
      String.equal (Typed.Toplevel_ident.name ident).name "id")
  in
  let rt_interp = Driver.interpreter rt_driver in
  Or_error.ok_exn (Interpreter.eval_toplevel rt_interp ~ident:rt_ident);
  let rt_state =
    Option.value_exn (Interpreter.state rt_interp Runtime_eval.type_id)
  in
  let rt_val =
    Or_error.ok_exn
      (Runtime_eval.find
         rt_state
         ~ident:(Typed.Toplevel_ident.to_ident rt_ident))
  in
  let snap = Runtime_eval.Value.snapshot rt_val in
  let implicit_sig : Type.Implicit_sig.t =
    { param = "M"
    ; self = -1
    ; sig_name = None
    ; named_sigs = Canonical_name.Set.empty
    ; with_types = []
    ; sig_types = []
    ; inline_sig = None
    }
  in
  let check_implicit_ty label ty =
    print_endline label;
    let fake_val =
      Runtime_eval.Value.of_snapshot
        ~state:(Runtime_eval.runtime_state rt_state)
        ~runtime_types:(Lower.runtime_types (Runtime_eval.lower rt_state))
        { snap with ty }
    in
    match
      Runtime_eval.apply_syntax
        rt_state
        fake_val
        ~input_kind:Generated_syntax.Sig_item
        ~input:item
        ~output_kind:Generated_syntax.Sig_items
        ~loc
        ~reflect:no_reflect
    with
    | Ok _ -> print_endline "unexpected ok"
    | Error err -> print_endline (Error.to_string_hum err)
  in
  check_implicit_ty
    "-- TImplicit return type rejected (Runtime_eval) --"
    (Type.TArrow
       ( Generated_syntax.ty Generated_syntax.Sig_item
       , TImplicit
           { param = implicit_sig
           ; body = Generated_syntax.ty Generated_syntax.Sig_items
           }
       , Arrow_modes.default ));
  check_implicit_ty
    "-- TImplicit param type rejected (Runtime_eval) --"
    (Type.TArrow
       ( TImplicit
           { param = implicit_sig
           ; body = Generated_syntax.ty Generated_syntax.Sig_item
           }
       , Generated_syntax.ty Generated_syntax.Sig_items
       , Arrow_modes.default ));
  check_implicit_ty
    "-- top-level TImplicit rejected (Runtime_eval) --"
    (Type.TImplicit
       { param = implicit_sig
       ; body =
           Type.TArrow
             ( Generated_syntax.ty Generated_syntax.Sig_item
             , Generated_syntax.ty Generated_syntax.Sig_items
             , Arrow_modes.default )
       });
  print_endline "-- Runtime_eval.Value.release rejected --";
  Runtime_eval.Value.release rt_val;
  (match
     Runtime_eval.apply_syntax
       rt_state
       rt_val
       ~input_kind:Generated_syntax.Sig_items
       ~input:items
       ~output_kind:Generated_syntax.Sig_items
       ~loc
       ~reflect:no_reflect
   with
   | Ok _ -> print_endline "unexpected ok"
   | Error err -> print_endline (Error.to_string_hum err));
  print_endline "-- cross-interpreter fn rejected (treewalk -> runtime_eval) --";
  let tw_driver = check_driver Treewalk.interpreter id_src in
  let tw_interp, tw_fn = find_fn tw_driver "id" in
  let rt_driver2 = check_driver Runtime_eval.interpreter id_src in
  let rt_interp2, rt_fn2 = find_fn rt_driver2 "id" in
  (match
     Interpreter.apply_syntax
       rt_interp2
       tw_fn
       ~input_kind:Generated_syntax.Sig_items
       ~input:items
       ~output_kind:Generated_syntax.Sig_items
       ~loc
       ~reflect:no_reflect
   with
   | Ok _ -> print_endline "unexpected ok"
   | Error err -> print_endline (Error.to_string_hum err));
  print_endline "-- cross-interpreter fn rejected (runtime_eval -> treewalk) --";
  (match
     Interpreter.apply_syntax
       tw_interp
       rt_fn2
       ~input_kind:Generated_syntax.Sig_items
       ~input:items
       ~output_kind:Generated_syntax.Sig_items
       ~loc
       ~reflect:no_reflect
   with
   | Ok _ -> print_endline "unexpected ok"
   | Error err -> print_endline (Error.to_string_hum err));
  print_endline
    "-- cross-instance fn rejected (runtime_eval 1 -> runtime_eval 2) --";
  let rt_driver3 = check_driver Runtime_eval.interpreter id_src in
  let rt_interp3, _ = find_fn rt_driver3 "id" in
  (match
     Interpreter.apply_syntax
       rt_interp3
       rt_fn2
       ~input_kind:Generated_syntax.Sig_items
       ~input:items
       ~output_kind:Generated_syntax.Sig_items
       ~loc
       ~reflect:no_reflect
   with
   | Ok _ -> print_endline "unexpected ok"
   | Error err -> print_endline (Error.to_string_hum err));
  [%expect
    {|
    -- nested type alias accepted (both) --
    both:
    module type S = sig
      val x : int
    end

    -- TImplicit return type rejected (Runtime_eval) --
    ("Runtime_eval.apply_syntax: function type mismatch"
     (fn_ty
      "Stag.Module_type.Item.t -> {M : sig end} -> list[Stag.Module_type.Item.t]")
     (expected_input Stag.Module_type.Item.t)
     (expected_output list[Stag.Module_type.Item.t]))
    -- TImplicit param type rejected (Runtime_eval) --
    ("Runtime_eval.apply_syntax: function type mismatch"
     (fn_ty
      "({M : sig end} -> Stag.Module_type.Item.t) -> list[Stag.Module_type.Item.t]")
     (expected_input Stag.Module_type.Item.t)
     (expected_output list[Stag.Module_type.Item.t]))
    -- top-level TImplicit rejected (Runtime_eval) --
    ("Runtime_eval.apply_syntax: expected a function value"
     (got
      "{M : sig end} -> Stag.Module_type.Item.t -> list[Stag.Module_type.Item.t]"))
    -- Runtime_eval.Value.release rejected --
    Runtime_eval.apply_syntax: function value has been released
    -- cross-interpreter fn rejected (treewalk -> runtime_eval) --
    "Interpreter.apply_syntax: function value is from a different interpreter"
    -- cross-interpreter fn rejected (runtime_eval -> treewalk) --
    "Interpreter.apply_syntax: function value is from a different interpreter"
    -- cross-instance fn rejected (runtime_eval 1 -> runtime_eval 2) --
    Runtime_eval.apply_syntax: function value belongs to a different interpreter
    |}]
;;

let%expect_test "syntax decoding rejects misplaced Moded under Maybe_present, \
                 Immut Write_mode, and empty Mode_expr.Bounded in both \
                 interpreters"
  =
  let src =
    {|
let int_ty = Stag.Type_expr.con "int" []
let local_mode = Stag.Mode_expr.Atoms [Stag.Mode_expr.Atom.Local]
let moded_int = Stag.Type_expr.Moded (Ptr.make (int_ty, local_mode))
let maybe_moded = Stag.Type_expr.Maybe_present (Ptr.make ("p", moded_int))

let wrap_val ty =
  [Stag.Sig_item.Val {`name = "x"; `mut_ = false; `ty = ty}]

let bad_record_maybe_moded (_ : Stag.Sig_item.t) : list[Stag.Sig_item.t] =
  wrap_val
    (Stag.Type_expr.Record
       (Stag.Type_expr.Row.Extend
          (Ptr.make ("x", maybe_moded, Stag.Type_expr.Row.Empty))))

let ok_code_maybe_moded (_ : Stag.Sig_item.t) : list[Stag.Sig_item.t] =
  wrap_val
    (Stag.Type_expr.Code
       (Ptr.make
          {`inner = int_ty;
           `context =
             Stag.Type_expr.Row.Extend
               (Ptr.make ("x", maybe_moded, Stag.Type_expr.Row.Empty))}))

let bad_immut_write_mode (_ : Stag.Sig_item.t) : list[Stag.Sig_item.t] =
  let wm = Stag.Type_expr.Write_mode (Ptr.make (int_ty, local_mode)) in
  wrap_val
    (Stag.Type_expr.Code
       (Ptr.make
          {`inner = int_ty;
           `context =
             Stag.Type_expr.Row.Extend
               (Ptr.make
                  ("x", Stag.Type_expr.Immut (Ptr.make wm), Stag.Type_expr.Row.Empty))}))

let bad_empty_bounded_none (_ : Stag.Sig_item.t) : list[Stag.Sig_item.t] =
  let bad_mode = Stag.Mode_expr.Bounded (Ptr.make (None, [])) in
  wrap_val
    (Stag.Type_expr.Arrow
       (Ptr.make
          (Stag.Type_expr.Moded (Ptr.make (int_ty, bad_mode)), int_ty)))

let bad_empty_bounded_some (_ : Stag.Sig_item.t) : list[Stag.Sig_item.t] =
  let bad_mode = Stag.Mode_expr.Bounded (Ptr.make (Some local_mode, [])) in
  wrap_val
    (Stag.Type_expr.Arrow
       (Ptr.make
          (Stag.Type_expr.Moded (Ptr.make (int_ty, bad_mode)), int_ty)))
|}
  in
  let dummy = List.hd_exn (parse_sig_items "val y : int\n") in
  let run fn_name =
    printf "-- %s --\n" fn_name;
    run_in_both_interpreters src fn_name ~f:(fun interp fn ->
      match
        Interpreter.apply_syntax
          interp
          fn
          ~input_kind:Generated_syntax.Sig_item
          ~input:dummy
          ~output_kind:Generated_syntax.Sig_items
          ~loc:Loc.none
          ~reflect:no_reflect
      with
      | Ok items -> "OK:\n" ^ print_sig_items items
      | Error err -> "ERROR:\n" ^ Error.to_string_hum err)
  in
  run "bad_record_maybe_moded";
  run "ok_code_maybe_moded";
  run "bad_immut_write_mode";
  run "bad_empty_bounded_none";
  run "bad_empty_bounded_some";
  [%expect
    {|
    -- bad_record_maybe_moded --
    both:
    ERROR:
    Malformed syntax: expected a type without a mode: a mode is only on a function type's argument or result, a code type's value, or a context entry, got Stag.Type_expr.Moded (Ptr.make (Stag.Type_expr.Con (Stag.Path.Name "int", Nil), Stag.Mode_expr.Atoms (Cons (Box.make (Stag.Mode_expr.Atom.Local, Nil))))), within element 0 > Stag.Module_type.Item.Val > field `ty > Stag.Type_expr.Record > Stag.Type_expr.Row.Extend argument 1 > Stag.Type_expr.Maybe_present argument 1
    -- ok_code_maybe_moded --
    both:
    OK:
    module type S = sig
      val x : <int>{x?'p : int @ local}
    end

    -- bad_immut_write_mode --
    both:
    ERROR:
    Malformed syntax: expected an `immut` context entry without a write mode `<- ...`, got Stag.Type_expr.Immut (Ptr.make (Stag.Type_expr.Write_mode (Ptr.make (Stag.Type_expr.Con (Stag.Path.Name "int", Nil), Stag.Mode_expr.Atoms (Cons (Box.make (Stag.Mode_expr.Atom.Local, Nil))))))), within element 0 > Stag.Module_type.Item.Val > field `ty > Stag.Type_expr.Code > field `context > Stag.Type_expr.Row.Extend argument 1
    -- bad_empty_bounded_none --
    both:
    ERROR:
    Malformed syntax: expected at least one mode bound, got Stag.Mode_expr.Bounded (Ptr.make (None, Nil)), within element 0 > Stag.Module_type.Item.Val > field `ty > Stag.Type_expr.Arrow argument 0 > Stag.Type_expr.Moded argument 1
    -- bad_empty_bounded_some --
    both:
    ERROR:
    Malformed syntax: expected at least one mode bound, got Stag.Mode_expr.Bounded (Ptr.make (Some (Stag.Mode_expr.Atoms (Cons (Box.make (Stag.Mode_expr.Atom.Local, Nil)))), Nil)), within element 0 > Stag.Module_type.Item.Val > field `ty > Stag.Type_expr.Arrow argument 0 > Stag.Type_expr.Moded argument 1
    |}]
;;
