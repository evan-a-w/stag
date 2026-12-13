open! Import

let%expect_test "frame overflow rolls back the unpadded cursor and owner bitmap"
  =
  let module B = Frame_layout.Builder in
  let b = B.create ~with_owner:true () in
  let byte : Shape.t = Scalar { scalar = I8; valid = None } in
  let alloc shape =
    let layout = Layout.of_shape shape |> Or_error.ok_exn in
    match Stag_runtime.Type_desc.catch (fun () -> Ok (B.alloc b layout)) with
    | Ok slot -> printf "offset %d\n" slot.offset
    | Error _ -> print_endline "rejected"
  in
  alloc byte;
  alloc (Array { elt = byte; length = (((1 lsl 32) - 1) * 8) - 8 });
  alloc byte;
  alloc Ptr;
  let frame = B.finalize b in
  printf "bytes %d roots " frame.bytes;
  print_s [%sexp (Bitmap.to_word_indices frame.ptr_bitmap : int list)];
  [%expect
    {|
    offset 8
    rejected
    offset 9
    offset 16
    bytes 24 roots (0 2)
    |}]
;;

let%expect_test "fresh frame descriptor errors and body failures unwind both \
                 stacks"
  =
  let t = Runtime_eval.create ~stamps:(Stamp_counter.create ()) () in
  Exn.protect
    ~finally:(fun () -> Runtime_eval.destroy t)
    ~f:(fun () ->
      let rt = Runtime_state.rt (Runtime_eval.runtime_state t) in
      let depths () =
        printf
          "regions %d frames %d\n"
          (Rt.data_stack_depth rt)
          (Rt.shadow_depth rt)
      in
      let run frame ~f =
        let result = Runtime_eval.For_testing.with_fresh_frame t frame ~f in
        print_endline (if Result.is_ok result then "returned" else "rejected");
        depths ();
        Runtime_eval.check_invariants t |> Or_error.ok_exn
      in
      let invalid : Frame_layout.t =
        { bytes = (1 lsl 32) * 8; ptr_bitmap = Bitmap.single 0 }
      in
      let valid : Frame_layout.t =
        { bytes = 16; ptr_bitmap = Bitmap.single 0 }
      in
      run invalid ~f:depths;
      run { valid with bytes = 15 } ~f:depths;
      run valid ~f:(fun () ->
        depths ();
        let (_ : Header.t) =
          Runtime_state.frame_desc_of_layout
            (Runtime_eval.runtime_state t)
            invalid
        in
        ());
      run valid ~f:depths);
  [%expect
    {|
    rejected
    regions 0 frames 0
    rejected
    regions 0 frames 0
    regions 1 frames 1
    rejected
    regions 0 frames 0
    regions 1 frames 1
    returned
    regions 0 frames 0
    |}]
;;

let%expect_test "failure during tail replacement or exclave restores the \
                 enclosing call"
  =
  let module Test = Runtime_eval.For_testing in
  let t = Runtime_eval.create ~stamps:(Stamp_counter.create ()) () in
  Exn.protect
    ~finally:(fun () -> Runtime_eval.destroy t)
    ~f:(fun () ->
      let rt = Runtime_state.rt (Runtime_eval.runtime_state t) in
      let depths () =
        printf
          "regions %d frames %d budget %d\n"
          (Rt.data_stack_depth rt)
          (Rt.shadow_depth rt)
          (Test.budget_depth t)
      in
      let valid : Frame_layout.t =
        { bytes = 16; ptr_bitmap = Bitmap.single 0 }
      in
      let invalid : Frame_layout.t = { valid with bytes = (1 lsl 32) * 8 } in
      let run ~f =
        let result = Test.with_call_frame t valid ~f in
        print_endline (if Result.is_ok result then "returned" else "rejected");
        depths ();
        Runtime_eval.check_invariants t |> Or_error.ok_exn
      in
      run ~f:(fun ~replace:_ ~exclave:_ ->
        run ~f:(fun ~replace ~exclave:_ ->
          depths ();
          replace invalid);
        run ~f:(fun ~replace:_ ~exclave ->
          exclave ~snapshot:(fun () ->
            depths ();
            let (_ : Header.t) =
              Runtime_state.frame_desc_of_layout
                (Runtime_eval.runtime_state t)
                invalid
            in
            ()));
        run ~f:(fun ~replace ~exclave ->
          exclave ~snapshot:depths;
          depths ();
          replace valid;
          depths ())));
  [%expect
    {|
    regions 2 frames 2 budget 2
    rejected
    regions 1 frames 1 budget 1
    regions 2 frames 2 budget 2
    rejected
    regions 1 frames 1 budget 1
    regions 2 frames 2 budget 2
    regions 1 frames 2 budget 2
    regions 1 frames 2 budget 2
    returned
    regions 1 frames 1 budget 1
    returned
    regions 0 frames 0 budget 0
    |}]
;;

let%expect_test "failed tail replacement leaves the active frame and region \
                 intact"
  =
  let module Test = Runtime_eval.For_testing in
  let t = Runtime_eval.create ~stamps:(Stamp_counter.create ()) () in
  Exn.protect
    ~finally:(fun () -> Runtime_eval.destroy t)
    ~f:(fun () ->
      let rt = Runtime_state.rt (Runtime_eval.runtime_state t) in
      let depths () =
        printf
          "regions %d frames %d budget %d\n"
          (Rt.data_stack_depth rt)
          (Rt.shadow_depth rt)
          (Test.budget_depth t)
      in
      let valid : Frame_layout.t =
        { bytes = 16; ptr_bitmap = Bitmap.single 0 }
      in
      let invalid : Frame_layout.t = { valid with bytes = (1 lsl 32) * 8 } in
      let result =
        Test.with_call_frame t valid ~f:(fun ~replace ~exclave:_ ->
          depths ();
          let failed =
            Stag_runtime.Type_desc.catch (fun () -> Ok (replace invalid))
          in
          print_endline (if Result.is_ok failed then "replaced" else "rejected");
          depths ();
          Runtime_eval.check_invariants t |> Or_error.ok_exn)
      in
      print_endline (if Result.is_ok result then "returned" else "failed");
      depths ();
      Runtime_eval.check_invariants t |> Or_error.ok_exn);
  [%expect
    {|
    regions 1 frames 1 budget 1
    rejected
    regions 1 frames 1 budget 1
    returned
    regions 0 frames 0 budget 0
    |}]
;;
