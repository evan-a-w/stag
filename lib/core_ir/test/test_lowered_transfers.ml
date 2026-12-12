open! Import

let lower_and_verify source =
  let parsed =
    match Parser.program ~file:"transfers.stag" source with
    | Ok parsed -> parsed
    | Error error -> raise_s [%message "Parse failed" (error : Parser.Error.t)]
  in
  let driver =
    match Driver.check ~interpreter:Runtime_eval.interpreter parsed with
    | Ok driver -> driver
    | Error failed ->
      raise_s
        [%message
          "Check failed" (failed.errors : Stag_typecheck.Typecheck_error.t list)]
  in
  let rt = Runtime_eval.of_interpreter (Driver.interpreter driver) in
  Exn.protect
    ~finally:(fun () -> Runtime_eval.destroy rt)
    ~f:(fun () ->
      (* Lower with captures enabled. The runner metadata is opaque to Core IR;
         this test never loads the shared library. *)
      let program =
        Core_ir.Lower.of_lower
          (Runtime_eval.lower rt)
          ~state:(Runtime_eval.runtime_state rt)
          ~toplevels:(Driver.eval_order driver)
          ~runtime_codegen:{ program = source; lib = "unused" }
          ()
        |> Or_error.ok_exn
      in
      Or_error.ok_exn (Core_ir.Verify.check_program program);
      program)
;;

let has_op (fn : Core_ir.Fn.t) ~f =
  Array.exists fn.blocks ~f:(fun block ->
    Array.exists block.instrs ~f:(fun instr -> f instr.op))
;;

let defines (fn : Core_ir.Fn.t) v ~f =
  Array.exists fn.blocks ~f:(fun block ->
    Array.exists block.instrs ~f:(fun instr ->
      match instr.dst with
      | Some (dst, _) when Core_ir.Vreg.equal dst v -> f instr.op
      | _ -> false))
;;

let rec from_frame fn v =
  defines fn v ~f:(function
    | Frame_addr -> true
    | Ptr_add { ptr; _ } -> from_frame fn ptr
    | _ -> false)
;;

let has_capture_table fn =
  has_op fn ~f:(function
    | Runtime_call
        { fn = Quote_build_captured; args = [ _; _; _; _; _; _; table; count ] }
      ->
      defines fn count ~f:(function
        | Const_i64 1L -> true
        | _ -> false)
      && defines fn table ~f:(function
        | Scalar_slot_addr _ -> true
        | _ -> false)
      && has_op fn ~f:(function
        | Store { ptr; offset = 0; value; ty = Ptr Raw } ->
          Core_ir.Vreg.equal table ptr && from_frame fn value
        | _ -> false)
    | _ -> false)
;;

let row = {|type row = { key : int; text : string; checksum : int }
|}

let%expect_test "a captured quotation borrows a local table of frame addresses" =
  let program =
    lower_and_verify (row ^ {|let capture_row (r : row @ portable) = .< r >.
|})
  in
  let borrowed_capture = Map.exists program.functions ~f:has_capture_table in
  print_s [%message (borrowed_capture : bool)];
  [%expect {| (borrowed_capture true) |}]
;;

(* A by-value aggregate argument is staged in the caller's own frame. This
   prevents tail transfer even when the result destination is forwarded. A
   scalar argument, in contrast, leaves only the incoming out-pointer. *)
let%expect_test "mixed arguments borrow the frame; tail calls forward only the \
                 caller's result address"
  =
  let program =
    lower_and_verify
      (row
       ^ {|
let update (r : row) : row =
  { key = Int.add r.key 1; text = r.text; checksum = r.checksum }
let direct_row (r : row) : row = update r
let indirect_row (f : row -> row) (r : row) : row = f r

let build (n : int) : row = { key = n; text = "row"; checksum = n }
let direct_scalar (n : int) : row = build n
let indirect_scalar (f : int -> row) (n : int) : row = f n
|}
      )
  in
  let forwards name ~f =
    Map.exists program.functions ~f:(fun fn ->
      String.equal fn.name name
      &&
      match List.last fn.params, fn.ret with
      | Some (out, Ptr Raw), None -> f fn out
      | _ -> false)
  in
  let target id name =
    String.equal (Map.find_exn program.functions id).name name
  in
  let direct_borrow =
    forwards "direct_row" ~f:(fun fn out ->
      has_op fn ~f:(function
        | Direct_call { callee; args = [ arg; dst ] } ->
          target callee "update"
          && from_frame fn arg
          && Core_ir.Vreg.equal dst out
        | _ -> false))
  in
  let indirect_borrow =
    forwards "indirect_row" ~f:(fun fn out ->
      has_op fn ~f:(function
        | Indirect_call { args = [ _; arg; dst ]; ret_ty = None; _ } ->
          from_frame fn arg && Core_ir.Vreg.equal dst out
        | _ -> false))
  in
  let direct_tail =
    forwards "direct_scalar" ~f:(fun fn out ->
      Array.exists fn.blocks ~f:(fun block ->
        match block.term with
        | Tail_call { callee = Direct id; args = [ _; dst ] } ->
          target id "build" && Core_ir.Vreg.equal dst out
        | _ -> false))
  in
  let indirect_tail =
    forwards "indirect_scalar" ~f:(fun fn out ->
      Array.exists fn.blocks ~f:(fun block ->
        match block.term with
        | Tail_call
            { callee = Indirect { ret_ty = None; _ }; args = [ _; _; dst ] } ->
          Core_ir.Vreg.equal dst out
        | _ -> false))
  in
  print_s
    [%message
      (direct_borrow : bool)
        (indirect_borrow : bool)
        (direct_tail : bool)
        (indirect_tail : bool)];
  [%expect
    {|
    ((direct_borrow true) (indirect_borrow true) (direct_tail true)
     (indirect_tail true))
    |}]
;;
