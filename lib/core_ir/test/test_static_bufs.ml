open! Import
module Static_bufs = Core_ir.Lower.Jit.Static_bufs
module Static_id = Core_ir.Static_id

(* Lowers call sites of [sizes] with [static_bufs], making a static numbered
   from [next_static] for each call site it has no buffer for. *)
let lower static_bufs sizes ~next_static =
  let cursor = Static_bufs.Cursor.create static_bufs in
  let statics =
    List.map sizes ~f:(fun bytes ->
      Or_error.try_with (fun () ->
        Static_bufs.Cursor.next cursor ~bytes ~add:(fun () ->
          let id = !next_static in
          incr next_static;
          Static_id.of_int id)))
  in
  print_s
    [%sexp
      { statics : Static_id.t Or_error.t list
      ; finish : unit Or_error.t = Static_bufs.Cursor.finish cursor
      ; static_bufs : Static_bufs.t
      }]
;;

let%expect_test "call sites lowered again get the buffers they had" =
  let static_bufs = Static_bufs.create () in
  let next_static = ref 100 in
  print_s [%sexp (Static_bufs.is_empty static_bufs : bool)];
  [%expect {| true |}];
  lower static_bufs [ 8; 16 ] ~next_static;
  [%expect
    {|
    ((statics ((Ok 100) (Ok 101))) (finish (Ok ()))
     (static_bufs (((bytes 8) (static 100)) ((bytes 16) (static 101)))))
    |}];
  lower static_bufs [ 8; 16 ] ~next_static;
  [%expect
    {|
    ((statics ((Ok 100) (Ok 101))) (finish (Ok ()))
     (static_bufs (((bytes 8) (static 100)) ((bytes 16) (static 101)))))
    |}];
  (* Lowering is deterministic, so these are compiler bugs, not ever expected. *)
  lower static_bufs [ 8 ] ~next_static;
  [%expect
    {|
    ((statics ((Ok 100)))
     (finish
      (Error
       ("Static_bufs: the code lowered again reached fewer call sites"
        (reached 1) (before 2))))
     (static_bufs (((bytes 8) (static 100)) ((bytes 16) (static 101)))))
    |}];
  lower static_bufs [ 8; 24 ] ~next_static;
  [%expect
    {|
    ((statics
      ((Ok 100)
       (Error
        ("Static_bufs: a call site lowered again has another size" (index 1)
         (site ((bytes 16) (static 101))) (bytes 24)))))
     (finish (Ok ()))
     (static_bufs (((bytes 8) (static 100)) ((bytes 16) (static 101)))))
    |}]
;;
