open! Import
module Static_bufs = Core_ir.Lower.Jit.Static_bufs
module Static_id = Core_ir.Static_id

(* Lowers call sites [(site, bytes)] with [static_bufs], making a static
   numbered from [next_static] for each the code has no buffer for. *)
let lower static_bufs sites ~next_static =
  let lowering = Static_bufs.Lowering.create static_bufs in
  let statics =
    List.map sites ~f:(fun (site, bytes) ->
      Or_error.try_with (fun () ->
        Static_bufs.Lowering.find_or_add lowering ~site ~bytes ~add:(fun () ->
          let id = !next_static in
          incr next_static;
          Static_id.of_int id)))
  in
  print_s
    [%sexp
      { statics : Static_id.t Or_error.t list
      ; finish : unit Or_error.t =
          Or_error.try_with (fun () -> Static_bufs.Lowering.finish lowering)
      ; static_bufs : Static_bufs.t
      }]
;;

let%expect_test "call sites lowered again get the buffers they had" =
  let static_bufs = Static_bufs.create () in
  let next_static = ref 100 in
  print_s [%sexp (Static_bufs.is_empty static_bufs : bool)];
  [%expect {| true |}];
  lower static_bufs [ 1, 16; 0, 8; 1, 16 ] ~next_static;
  [%expect
    {|
    ((statics ((Ok 100) (Ok 101) (Ok 100))) (finish (Ok ()))
     (static_bufs
      ((sites ((0 ((bytes 8) (static 101))) (1 ((bytes 16) (static 100)))))
       (known false))))
    |}];
  (* Lowered in another order, each site keeps its buffer. *)
  lower static_bufs [ 0, 8; 1, 16 ] ~next_static;
  [%expect
    {|
    ((statics ((Ok 101) (Ok 100))) (finish (Ok ()))
     (static_bufs
      ((sites ((0 ((bytes 8) (static 101))) (1 ((bytes 16) (static 100)))))
       (known true))))
    |}]
;;

(* Lowering is deterministic, so these are compiler bugs, never expected. *)
let%expect_test "lowering the code again must reach exactly its call sites" =
  let static_bufs = Static_bufs.create () in
  let next_static = ref 100 in
  lower static_bufs [ 0, 8; 1, 16 ] ~next_static;
  [%expect
    {|
    ((statics ((Ok 100) (Ok 101))) (finish (Ok ()))
     (static_bufs
      ((sites ((0 ((bytes 8) (static 100))) (1 ((bytes 16) (static 101)))))
       (known false))))
    |}];
  print_endline "Fewer:";
  lower static_bufs [ 0, 8 ] ~next_static;
  [%expect
    {|
    Fewer:
    ((statics ((Ok 100)))
     (finish
      (Error
       ("Static_bufs: the code lowered again did not reach call sites it had"
        (missing (1)))))
     (static_bufs
      ((sites ((0 ((bytes 8) (static 100))) (1 ((bytes 16) (static 101)))))
       (known true))))
    |}];
  print_endline "More:";
  lower static_bufs [ 0, 8; 1, 16; 2, 8 ] ~next_static;
  [%expect
    {|
    More:
    ((statics
      ((Ok 100) (Ok 101)
       (Error
        ("Static_bufs: the code lowered again reached a call site it did not have"
         (site 2) (bytes 8)))))
     (finish (Ok ()))
     (static_bufs
      ((sites ((0 ((bytes 8) (static 100))) (1 ((bytes 16) (static 101)))))
       (known true))))
    |}];
  print_endline "Another size:";
  lower static_bufs [ 0, 8; 1, 24 ] ~next_static;
  [%expect
    {|
    Another size:
    ((statics
      ((Ok 100)
       (Error
        ("Static_bufs: a call site lowered again has another size" (site 1)
         (existing ((bytes 16) (static 101))) (bytes 24)))))
     (finish (Ok ()))
     (static_bufs
      ((sites ((0 ((bytes 8) (static 100))) (1 ((bytes 16) (static 101)))))
       (known true))))
    |}]
;;
