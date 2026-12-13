open! Import

let%expect_test "shadow frame failures leave byte offsets and roots unchanged" =
  let module B = Core_ir.Builder in
  let create () =
    B.create ~id:(Core_ir.Fn_id.of_int 0) ~name:"test" ~ret:None
  in
  let reserve b bytes ptr_bitmap =
    match
      Stag_runtime.Type_desc.catch (fun () ->
        Ok (B.alloc_frame_region b ~bytes ~ptr_bitmap))
    with
    | Ok offset -> printf "offset %d\n" offset
    | Error _ -> print_endline "rejected"
  in
  let show b =
    let entry, _ = B.new_block b () in
    let frame = Option.value_exn (B.finalize b ~entry).frame in
    printf "bytes %d roots " frame.bytes;
    print_s [%sexp (Bitmap.to_word_indices frame.ptr_bitmap : int list)]
  in
  let ptr = Bitmap.single 0 in
  let scalars = Bitmap.empty in
  let b = create () in
  reserve b 1 scalars;
  reserve b Int.max_value scalars;
  reserve b (-8) scalars;
  reserve b 0 ptr;
  reserve b 8 (Bitmap.single 1);
  reserve b 8 ptr;
  show b;
  [%expect
    {|
    offset 0
    rejected
    rejected
    rejected
    rejected
    offset 8
    bytes 16 roots (1)
    |}];
  let max_traced = ((1 lsl 32) - 1) * 8 in
  let b = create () in
  reserve b 8 ptr;
  reserve b (max_traced - 8) scalars;
  reserve b 1 scalars;
  reserve b 8 ptr;
  show b;
  [%expect
    {|
    offset 0
    offset 8
    rejected
    rejected
    bytes 34359738360 roots (0)
    |}];
  (* The first pointer changes the representation of the entire frame. *)
  let b = create () in
  reserve b (max_traced - 8) scalars;
  reserve b 16 ptr;
  reserve b 8 scalars;
  reserve b 8 ptr;
  reserve b 8 scalars;
  show b;
  [%expect
    {|
    offset 0
    rejected
    offset 34359738352
    rejected
    offset 34359738360
    bytes 34359738368 roots ()
    |}]
;;
