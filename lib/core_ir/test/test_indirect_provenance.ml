open! Import
module B = Core_ir.Builder

let%expect_test "apply roles distinguish aggregate inputs from possible outputs"
  =
  let show params ret =
    let roles = Core_ir.Calling_conv.classify_apply params ret in
    print_s [%sexp (roles : [ `Borrowed | `Output | `Value ] list option)]
  in
  show [ Ptr Gc; Ptr Raw ] (Some I8);
  show [ Ptr Gc; Ptr Raw ] None;
  show [ Ptr Gc; Ptr Raw; Ptr Raw ] None;
  show [ Ptr Gc; Ptr Gc; Ptr Raw ] None;
  [%expect
    {|
    ((Value Borrowed))
    ((Value Output))
    ((Value Borrowed Output))
    ((Value Value Output))
    |}]
;;

let build id name body =
  let b = B.create ~id:(Core_ir.Fn_id.of_int id) ~name ~ret:None in
  let entry, _ = B.new_block b () in
  B.switch_to b entry;
  body b;
  B.finalize b ~entry
;;

let check functions =
  let program =
    Core_ir.Program.of_arrays
      ~statics:[||]
      ~globals:[||]
      ~exn_names:[||]
      ~externs:[||]
      ~functions
      ~init_fns:[]
      ~entry_fn:None
  in
  match Core_ir.Verify.check_program program with
  | Ok () -> print_endline "accepted"
  | Error err ->
    (match Error.sexp_of_t err with
     | List (Atom message :: _) -> print_endline message
     | sexp -> print_s sexp)
;;

let call b fn_ptr args ret_ty =
  let op = Core_ir.Instr.Op.Indirect_call { fn_ptr; args; ret_ty } in
  (match ret_ty with
   | None -> B.emit_void b op
   | Some ty -> ignore (B.emit_val b ty op : Core_ir.Vreg.t));
  B.terminate b (Return None)
;;

let absent body =
  check [| build 0 "caller" (fun b -> body b (B.add_param b (Ptr Raw))) |]
;;

let slot b =
  let id = B.alloc_scalar_slot b ~bytes:16 ~align:8 in
  B.emit_val b (Ptr Raw) (Scalar_slot_addr id)
;;

let%expect_test "absent target borrows aggregate addresses but may retain \
                 values"
  =
  absent (fun b fn -> call b fn [ B.null_ptr b Gc; slot b; slot b ] None);
  absent (fun b fn -> call b fn [ B.null_ptr b Gc; slot b ] (Some I32));
  absent (fun b fn ->
    let word = B.emit_val b I64 (Ptr_to_int (slot b)) in
    call b fn [ B.null_ptr b Gc; word; slot b ] None);
  absent (fun b fn ->
    let closure =
      B.emit_val b (Ptr Gc) (Addr_space_cast { value = slot b; to_ = Gc })
    in
    call b fn [ closure ] None);
  [%expect
    {|
    accepted
    accepted
    Core_ir.Verify: callee may retain a local address
    Core_ir.Verify: callee may retain a local address
    |}]
;;

let%expect_test "unresolved calls require the exact lowered apply shape even \
                 without locals"
  =
  let invalid (params : Core_ir.Ty.t list) ret =
    absent (fun b fn -> call b fn (List.map params ~f:(B.add_param b)) ret)
  in
  invalid [ Ptr Raw ] None;
  invalid [ Ptr Gc; F64 ] None;
  invalid [ Ptr Gc ] (Some (Ptr Raw));
  invalid [ Ptr Gc; I64; Ptr Raw ] (Some I64);
  invalid [ Ptr Gc; Ptr Raw; I64 ] None;
  absent (fun b fn_ptr ->
    B.terminate
      b
      (Tail_call { callee = Indirect { fn_ptr; ret_ty = None }; args = [] }));
  [%expect
    {|
    Core_ir.Verify: unresolved indirect call does not match Stag apply ABI
    Core_ir.Verify: unresolved indirect call does not match Stag apply ABI
    Core_ir.Verify: unresolved indirect call does not match Stag apply ABI
    Core_ir.Verify: unresolved indirect call does not match Stag apply ABI
    Core_ir.Verify: unresolved indirect call does not match Stag apply ABI
    Core_ir.Verify: unresolved indirect call does not match Stag apply ABI
    |}]
;;

let%expect_test "known function address must match both parameters and result" =
  let target =
    build 1 "target" (fun b ->
      ignore (B.add_param b (Ptr Gc) : Core_ir.Vreg.t);
      B.terminate b (Return None))
  in
  let test extra ret =
    let caller =
      build 0 "caller" (fun b ->
        let fn = B.emit_val b (Ptr Raw) (Fn_addr target.id) in
        let args =
          B.null_ptr b Gc :: (if extra then [ B.const_int b 0 ] else [])
        in
        call b fn args ret)
    in
    check [| caller; target |]
  in
  test false None;
  test true None;
  test false (Some I64);
  [%expect
    {|
    accepted
    Core_ir.Verify: indirect target signature mismatch
    Core_ir.Verify: indirect target signature mismatch
    |}]
;;
