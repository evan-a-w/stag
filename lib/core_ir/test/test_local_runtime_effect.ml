open! Import
module R = Core_ir.Runtime_fn
module E = Core_ir.Local_runtime_effect
module Ty = Core_ir.Ty

let%expect_test "quotation borrows the source addresses and retains only their \
                 payloads"
  =
  print_s [%sexp (R.param_tys Quote_build_captured : Ty.t list)];
  List.iter
    [ R.Quote_deserialize; Quote_build; Quote_build_captured ]
    ~f:(fun fn ->
      print_s [%sexp ((E.of_runtime_fn fn).retained : E.source list)]);
  [%expect
    {|
    ((Ptr Gc) I64 (Ptr Gc) (Ptr Raw) I64 I64 (Ptr Raw) I64)
    ((Contents 0) (Contents 2))
    ((Contents 0) (Contents 2) (Contents 3))
    ((Contents 0) (Contents 2) (Contents 3) (Capture_payloads 6))
    |}]
;;

let%expect_test "output dependencies follow the ABI destination" =
  List.iter [ R.Code_erase; Code_erase_run; Jit_run ] ~f:(fun fn ->
    print_s [%sexp (E.of_runtime_fn fn : E.t)]);
  [%expect
    {|
    ((result ()) (retained ()) (writes ((5 ((Contents 0) (Contents 3))))))
    ((result ((Contents 0))) (retained ()) (writes ((2 ((Contents 0))))))
    ((result ()) (retained ()) (writes ((5 ((Contents 3) (Contents 4))))))
    |}]
;;

let%expect_test "scalar bits, copied bytes, and borrows are distinct" =
  List.iter
    [ R.Int_div
    ; String_data
    ; String_get
    ; Alloc_exn_string_len
    ; Exn_fresh_id
    ; Print_string
    ]
    ~f:(fun fn -> print_s [%sexp (E.of_runtime_fn fn : E.t)]);
  [%expect
    {|
    ((result ((Value 0) (Value 1))) (retained ()) (writes ()))
    ((result ((Value 0))) (retained ()) (writes ()))
    ((result ((Contents 0) (Value 1))) (retained ()) (writes ()))
    ((result ()) (retained ((Value 0) (Contents 1))) (writes ()))
    ((result ()) (retained ((Contents 0))) (writes ()))
    ((result ()) (retained ()) (writes ()))
    |}]
;;

let%expect_test "every runtime dependency has a compatible ABI type" =
  let invalid =
    List.filter R.all ~f:(fun fn ->
      let types = Array.of_list (R.param_tys fn) in
      let summary = E.of_runtime_fn fn in
      let valid_source = function
        | E.Value i -> i >= 0 && i < Array.length types
        | Contents i -> Ty.is_ptr types.(i)
        | Capture_payloads i -> Ty.equal types.(i) (Ptr Raw)
      in
      let valid_output (i, sources) =
        Ty.equal types.(i) (Ptr Raw) && List.for_all sources ~f:valid_source
      in
      not
        ((List.is_empty summary.result || Option.is_some (R.ret_ty fn))
         && List.for_all summary.result ~f:valid_source
         && List.for_all summary.retained ~f:valid_source
         && List.for_all summary.writes ~f:valid_output))
  in
  print_s [%sexp (invalid : R.t list)];
  [%expect {| () |}]
;;
