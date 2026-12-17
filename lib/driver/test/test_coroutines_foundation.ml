open! Import

let check source = File_check.check ~run:false source

let check_warnings source =
  let stamps = Stamp_counter.create () in
  let interpreter = Interpreter.create Treewalk.interpreter ~stamps in
  Interpreter.set_limits interpreter Source_helpers.limits;
  let typecheck =
    Typecheck.create ~stamps ~interpreter ~warnings:Warning.Settings.default ()
  in
  let warnings, errors =
    match
      Typecheck.typecheck typecheck ~program:(Source_helpers.program source)
    with
    | Ok checked -> checked.warnings, []
    | Error { errors; partial } -> partial.warnings, errors
  in
  let line kind (error : Typecheck_error.t) =
    error.loc, sprintf "%s: %s" kind (Typecheck_error.message error)
  in
  match
    List.map warnings ~f:(line "Warning") @ List.map errors ~f:(line "Error")
    |> List.stable_sort ~compare:(fun (a, _) (b, _) -> Loc.compare a b)
  with
  | [] -> print_endline "ok"
  | lines -> List.iter lines ~f:(fun (_, msg) -> print_endline msg)
;;

let check_modes source =
  match Mode_helpers.signature source with
  | Ok s -> print_string s
  | Error errors -> List.iter errors ~f:print_endline
;;

let run_both source =
  List.iter
    [ "treewalk", Treewalk.interpreter
    ; "runtime_eval", Stag_runtime_eval.interpreter
    ]
    ~f:(fun (name, interpreter) ->
      print_endline ("== " ^ name);
      File_check.check ~interpreter ~run:true source;
      print_endline "")
;;

let%expect_test "prelude never, absurd, step, coroutine exceptions, and mode \
                 generality"
  =
  check_modes
    {|
let use_absurd (x : never @ local) : string @ global = absurd x
let use_absurd_ro (x : never @ read_only) : ptr[int] @ writable = absurd x
let use_never_cross (x : never @ local) : never @ global = x
let unwrap_yield (s : step[int, never]) : int =
  match s with
  | Yield y -> y
let mk_done : exn = Coroutine_done
let mk_running : exn = Coroutine_running
let sz_int : int = Stag.Layout.size_of (type int)
|};
  [%expect
    {|
    val use_absurd : never @ 'm0 -> string @ 'm1 with local <= 'm0 and 'm1 <= global
    val use_absurd_ro : never @ _ -> ptr[int] @ 'm0 with 'm0 <= writable
    val use_never_cross : never @ 'm0 -> never @ 'm1 with local <= 'm0 and 'm1 <= global
    val unwrap_yield : step[int, never] @ _ -> int @ _
    val mk_done : exn
    val mk_running : exn
    val sz_int : int
    |}]
;;

let%expect_test "uninhabited exhaustiveness and empty match" =
  check_warnings
    {|
type alias_never = never
type pair_never = { x : never; y : int }
type wrap_step = { n : int; s : step[int, never] }

let f_never (x : never) : int = match x with
let f_alias (x : alias_never) : int = match x with
let f_tuple (x : never * int) : int = match x with
let f_record (x : pair_never) : int = match x with
let f_step_both (x : step[never, never]) : int = match x with
let f_empty_pv (x : []) : int = match x with

let f_yield (s : step[int, never]) : int =
  match s with
  | Yield y -> y

let f_opt_never (o : option[never]) : int =
  match o with
  | None -> 0

let f_opt_step (o : option[step[int, never]]) : int =
  match o with
  | None -> 0
  | Some (Yield y) -> y

let f_tuple_step (p : int * step[int, never]) : int =
  match p with
  | (a, Yield y) -> Int.add a y

let f_rec_step (r : wrap_step) : int =
  match r with
  | { n = a; s = Yield y } -> Int.add a y

let f_box_step (b : box[step[int, never]]) : int =
  match b with
  | *(Yield y) -> y

let f_nested_uninhabited (s : step[int, never * bool]) : int =
  match s with
  | Yield y -> y

let f_pv_uninhabited (v : [`A of int | `B of never]) : int =
  match v with
  | `A n -> n

let f_box_never (b : box[never]) : int = match b with
let f_ptr_never (p : ptr[never]) : int = match p with
let f_step_box_never (s : step[int, box[never]]) : int =
  match s with
  | Yield y -> y

type box_loop = BL of box[box_loop]
let f_box_loop (x : box_loop) : int =
  match x with
  | BL _ -> 1
|};
  [%expect {| ok |}]
;;

let%expect_test "uninhabited exhaustiveness negatives: inhabited, opaque seal, \
                 and unused arms"
  =
  check_warnings {|let f (x : int) : int = match x with|};
  check_warnings
    {|
module Opaque : sig
  type t
end = struct
  type t = never
end
let f (x : Opaque.t) : int = match x with
|};
  check_warnings
    {|
let f (s : step[int, never]) : int =
  match s with
  | Yield y -> y
  | Return r -> absurd r
|};
  check_warnings {|
let f (x : never) : int =
  match x with
  | _ -> 0
|};
  check_warnings
    {|
let f (b : box[never]) : int =
  match b with
  | *x -> absurd x
|};
  check_warnings
    {|
type box_loop = BL of box[box_loop]
let f (x : box_loop) : int = match x with
|};
  [%expect
    {|
    Error: This match is not exhaustive [non-exhaustive]: it does not cover `_`
    Error: This match is not exhaustive [non-exhaustive]: it does not cover `_`
    Warning: This case is unused [unused-arm]: the cases before it match every value it does
    Warning: This case is unused [unused-arm]: the cases before it match every value it does
    Warning: This case is unused [unused-arm]: the cases before it match every value it does
    Error: This match is not exhaustive [non-exhaustive]: it does not cover `_`
    |}]
;;

let%expect_test "Stag.Layout.size_of rejects unsized types" =
  check
    {|
module type S = sig
  type k : unsized
end

let bad_unpacked (m : (module S)) : int =
  let module M = (val m) in
  Stag.Layout.size_of (type M.k)
|};
  check
    {|
module Bad : sig
  val f : Stag.Type.t['a] -> int with 'a : unsized
end = struct
  let f t = Stag.Layout.size_of t
end
|};
  check
    {|
module type S = sig
  type k : unsized
end

let sz_of (t : Stag.Type.t['a]) : int = Stag.Layout.size_of t

let bad_call (m : (module S)) : int =
  let module M = (val m) in
  sz_of (type M.k)
|};
  [%expect
    {|
    File "a.stag", line 8, characters 22-32:
    8 |   Stag.Layout.size_of (type M.k)
                              ^^^^^^^^^^
    Error: The type `M.k` is unsized (contains an abstract type from an unpacked first-class module); wrap it in `box[...]` or `ptr[...]`
    File "a.stag", line 3, characters 2-50:
    3 |   val f : Stag.Type.t['a] -> int with 'a : unsized
          ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Error: The value f has type Stag.Type.t['a] @ _[<= global gc writable owned] -> int @ _, which is not as general as the type Stag.Type.t['a] -> int with 'a : unsized of the signature
    File "a.stag", line 5, characters 2-33:
    5 |   let f t = Stag.Layout.size_of t
          ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
    Note: The module defines it here
    File "a.stag", line 10, characters 8-18:
    10 |   sz_of (type M.k)
                 ^^^^^^^^^^
    Error: The type `M.k` is unsized (contains an abstract type from an unpacked first-class module); wrap it in `box[...]` or `ptr[...]`
    |}]
;;

let%expect_test "mock Coroutine, Callable, Fuse_co, Runner_ops, and Dyn_co \
                 modular implicits"
  =
  run_both
    {|
module type Coroutine = sig
  type t
  type arg
  type yield
  type ret
  val resume : ptr[t] @ local -> arg -> step[yield, ret]
end

let resume {C : Coroutine} (c : ptr[C.t] @ local) (a : C.arg) : step[C.yield, C.ret] =
  C.resume c a

module type Callable = sig
  type t
  type arg
  type ret
  val call : ptr[t] @ local -> arg -> ret
end

implicit module Co_callable {C : Coroutine with type ret = never}
  : Callable with type t = C.t with type arg = C.arg with type ret = C.yield = struct
  type t = C.t
  type arg = C.arg
  type ret = C.yield
  let call (c : ptr[C.t] @ local) (a : C.arg) : C.yield =
    match C.resume c a with
    | Yield y -> y
end

let call {F : Callable} (f : ptr[F.t] @ local) (a : F.arg) : F.ret =
  F.call f a

type fuse['a, 'b] = { a : 'a; b : 'b; in_second : bool }

implicit module Fuse_co
  {A : Coroutine}
  {B : Coroutine with type arg = A.arg with type yield = A.yield}
  : Coroutine
    with type t = fuse[A.t, B.t]
    with type arg = A.arg
    with type yield = A.yield
    with type ret = B.ret = struct
  type t = fuse[A.t, B.t]
  type arg = A.arg
  type yield = A.yield
  type ret = B.ret

  let resume (c : ptr[t] @ local) (x : arg) : step[yield, ret] =
    let st = c.* in
    match st.in_second with
    | false ->
      let mut a = st.a in
      let res = A.resume (&a) x in
      (match res with
       | Yield y ->
         c.* <- { a = a; b = st.b; in_second = false };
         Yield y
       | Return _ ->
         let mut b = st.b in
         let res2 = B.resume (&b) x in
         c.* <- { a = a; b = b; in_second = true };
         res2)
    | true ->
      let mut b = st.b in
      let res = B.resume (&b) x in
      c.* <- { a = st.a; b = b; in_second = true };
      res
end

(* Concrete mock coroutine 1: yields [cur; cur+1] then returns cur+2 *)
type two_step = { cur : int; left : int }

implicit module Two_step_co
  : Coroutine
    with type t = two_step
    with type arg = int
    with type yield = int
    with type ret = int = struct
  type t = two_step
  type arg = int
  type yield = int
  type ret = int

  let resume (c : ptr[t] @ local) (delta : int) : step[int, int] =
    let st = c.* in
    match Int.equal st.left 0 with
    | true -> Return (Int.add st.cur delta)
    | false ->
      let next = Int.add st.cur delta in
      c.* <- { cur = next; left = Int.sub st.left 1 };
      Yield next
end

(* Concrete mock coroutine 2: yields one scaled value then returns total *)
type scale_co = { acc : int; done_ : bool }

implicit module Scale_co
  : Coroutine
    with type t = scale_co
    with type arg = int
    with type yield = int
    with type ret = int = struct
  type t = scale_co
  type arg = int
  type yield = int
  type ret = int

  let resume (c : ptr[t] @ local) (x : int) : step[int, int] =
    let st = c.* in
    match st.done_ with
    | true -> Return st.acc
    | false ->
      let v = Int.mul x 10 in
      c.* <- { acc = Int.add st.acc v; done_ = true };
      Yield v
end

(* Concrete stateful closure: never returns (ret = never) *)
type accum = { total : int }

implicit module Accum_co
  : Coroutine
    with type t = accum
    with type arg = int
    with type yield = int
    with type ret = never = struct
  type t = accum
  type arg = int
  type yield = int
  type ret = never

  let resume (c : ptr[t] @ local) (x : int) : step[int, never] =
    let next = Int.add c.*.total x in
    c.* <- { total = next };
    Yield next
end

(* Type-erased Runner_ops / Dyn_co computing frame_bytes before erasure *)
module type Runner_ops = sig
  type k : unsized
  val frame_bytes : int
  val step_co : ptr[k] @ local -> int -> step[int, int]
end

module type Dyn_co = sig
  type k : unsized
  val ops : (module Runner_ops with type k = k)
  val mut state : k
end

let pack_dyn {C : Coroutine with type arg = int with type yield = int with type ret = int}
  (init : C.t) : (module Dyn_co) =
  let ops : (module Runner_ops with type k = C.t) =
    (module struct
      type k = C.t
      let frame_bytes = Stag.Layout.size_of (type k)
      let step_co (p : ptr[k] @ local) (a : int) : step[int, int] =
        C.resume p a
    end : Runner_ops with type k = C.t)
  in
  (module struct
    type k = C.t
    let nonrec ops = ops
    let mut state = init
  end : Dyn_co)

let drive_dyn (d : (module Dyn_co)) : int =
  let module D = (val d) in
  let module Ops = (val D.ops) in
  let loop acc =
    match Ops.step_co (&D.state) 1 with
    | Yield y -> loop (Int.add acc y)
    | Return r -> Int.add acc (Int.add r Ops.frame_bytes)
  in
  loop 0

let _ =
  (* 1. Fused coroutine: Two_step_co followed by Scale_co *)
  let mut fused : fuse[two_step, scale_co] =
    { a = { cur = 10; left = 2 }
    ; b = { acc = 100; done_ = false }
    ; in_second = false
    }
  in
  let drain acc =
    match resume (&fused) 1 with
    | Yield y ->
      print_int y;
      print_string " ";
      drain (Int.add acc y)
    | Return r ->
      print_string "ret=";
      print_int r;
      print_endline "";
      Int.add acc r
  in
  let total = drain 0 in
  print_int total;
  print_endline "";

  (* 2. Stateful closure via Co_callable (ret = never) *)
  let mut acc : accum = { total = 0 } in
  let v1 = call (&acc) 5 in
  let v2 = call (&acc) 7 in
  print_int v1;
  print_string " ";
  print_int v2;
  print_endline "";

  (* 3. Type-erased Dyn_co / Runner_ops with frame_bytes computed before erasure *)
  let d1 = pack_dyn { cur = 0; left = 2 } in
  let d2 = pack_dyn { a = { cur = 0; left = 1 }; b = { acc = 5; done_ = false }; in_second = false } in
  print_int (drive_dyn d1);
  print_string " ";
  print_int (drive_dyn d2);
  print_endline ""
|};
  [%expect
    {|
    == treewalk
    module A : sig
      module type Coroutine = sig
        type t
        type arg
        type yield
        type ret
        val resume : ptr[t] @ local -> @(local) arg -> step[yield, ret]
      end
      val resume : {C : Coroutine} -> ptr[C.t] @ local -> C.arg -> step[C.yield, C.ret]
      module type Callable = sig
        type t
        type arg
        type ret
        val call : ptr[t] @ local -> @(local) arg -> ret
      end
      implicit module Co_callable {C : Coroutine with type ret = never} : Callable with type t = C.t with type arg = C.arg with type ret = C.yield
      val call : {F : Callable} -> ptr[F.t] @ local -> F.arg -> F.ret
      type fuse['a, 'b] = { a : 'a; b : 'b; in_second : bool }
      implicit module Fuse_co {A : Coroutine} {B : Coroutine with type arg = A.arg with type yield = A.yield} : Coroutine with type t = fuse[A.t, B.t] with type arg = A.arg with type yield = A.yield with type ret = B.ret
      type two_step = { cur : int; left : int }
      implicit module Two_step_co : Coroutine with type t = two_step with type arg = int with type yield = int with type ret = int
      type scale_co = { acc : int; done_ : bool }
      implicit module Scale_co : Coroutine with type t = scale_co with type arg = int with type yield = int with type ret = int
      type accum = { total : int }
      implicit module Accum_co : Coroutine with type t = accum with type arg = int with type yield = int with type ret = never
      module type Runner_ops = sig
        type k : unsized
        val frame_bytes : int
        val step_co : ptr[k] @ local -> @(local) int -> step[int, int]
      end
      module type Dyn_co = sig
        type k : unsized
        val ops : (module sig type k = k val frame_bytes : int val step_co : ptr[k] @ local -> @(local) int -> step[int, int] end)
        val mut state : k
      end
      val pack_dyn : {C : Coroutine with type arg = int with type yield = int with type ret = int} -> C.t -> (module Dyn_co)
      val drive_dyn : (module Dyn_co) -> int
      val _ : unit
    end
    --- output ---
    11 12 10 ret=110
    143
    5 12
    22 66

    == runtime_eval
    module A : sig
      module type Coroutine = sig
        type t
        type arg
        type yield
        type ret
        val resume : ptr[t] @ local -> @(local) arg -> step[yield, ret]
      end
      val resume : {C : Coroutine} -> ptr[C.t] @ local -> C.arg -> step[C.yield, C.ret]
      module type Callable = sig
        type t
        type arg
        type ret
        val call : ptr[t] @ local -> @(local) arg -> ret
      end
      implicit module Co_callable {C : Coroutine with type ret = never} : Callable with type t = C.t with type arg = C.arg with type ret = C.yield
      val call : {F : Callable} -> ptr[F.t] @ local -> F.arg -> F.ret
      type fuse['a, 'b] = { a : 'a; b : 'b; in_second : bool }
      implicit module Fuse_co {A : Coroutine} {B : Coroutine with type arg = A.arg with type yield = A.yield} : Coroutine with type t = fuse[A.t, B.t] with type arg = A.arg with type yield = A.yield with type ret = B.ret
      type two_step = { cur : int; left : int }
      implicit module Two_step_co : Coroutine with type t = two_step with type arg = int with type yield = int with type ret = int
      type scale_co = { acc : int; done_ : bool }
      implicit module Scale_co : Coroutine with type t = scale_co with type arg = int with type yield = int with type ret = int
      type accum = { total : int }
      implicit module Accum_co : Coroutine with type t = accum with type arg = int with type yield = int with type ret = never
      module type Runner_ops = sig
        type k : unsized
        val frame_bytes : int
        val step_co : ptr[k] @ local -> @(local) int -> step[int, int]
      end
      module type Dyn_co = sig
        type k : unsized
        val ops : (module sig type k = k val frame_bytes : int val step_co : ptr[k] @ local -> @(local) int -> step[int, int] end)
        val mut state : k
      end
      val pack_dyn : {C : Coroutine with type arg = int with type yield = int with type ret = int} -> C.t -> (module Dyn_co)
      val drive_dyn : (module Dyn_co) -> int
      val _ : unit
    end
    --- output ---
    11 12 10 ret=110
    143
    5 12
    22 66
    |}]
;;

let%expect_test "recursive Free synthesis through user-defined container \
                 implicits"
  =
  run_both
    {|
let mut wrap_frees = 0
let mut list_frees = 0

module Box_wrap : sig
  type t['a]
  val make : 'a -> t['a]
  implicit module Free {E : Free} : Free with type t = t[E.t]
end = struct
  type t['a] = Wrap of box['a]
  let make x = Wrap (Box.make x)

  implicit module Free {E : Free} : Free with type t = t[E.t] = struct
    type nonrec t = t[E.t]
    let free (w : t) : unit =
      match w with
      | Wrap b ->
        wrap_frees <- Int.add wrap_frees 1;
        E.free b.*
  end
end

type expr = [`Leaf of int | `Node of box[Box_wrap.t[expr]]]

implicit module List_free {E : Free} : Free with type t = list[E.t] = struct
  type t = list[E.t]
  let free (xs : list[E.t]) : unit =
    list_frees <- Int.add list_frees 1;
    let loop ys =
      match ys with
      | [] -> ()
      | Cons *(h, t) ->
        E.free h;
        loop t
    in
    loop xs
end

type rose = [`Rose of list[rose]]

let _ =
  let e : expr = `Node (Box.make (Box_wrap.make (`Node (Box.make (Box_wrap.make (`Leaf 1)))))) in
  free e;
  let r : rose = `Rose [ `Rose []; `Rose [ `Rose [] ] ] in
  free r;
  print_int wrap_frees;
  print_string " ";
  print_int list_frees;
  print_endline ""
|};
  [%expect
    {|
    == treewalk
    module A : sig
      val mut wrap_frees : int
      val mut list_frees : int
      module Box_wrap : sig
        type t['a]
        val make : 'a -> t['a]
        implicit module Free {E : Free} : Free with type t = t[E.t]
      end
      type expr = [`Leaf of int | `Node of box[Box_wrap.t[expr]]]
      implicit module List_free {E : Free} : Free with type t = list[E.t]
      type rose = [`Rose of list[rose]]
      val _ : unit
    end
    --- output ---
    2 4

    == runtime_eval
    module A : sig
      val mut wrap_frees : int
      val mut list_frees : int
      module Box_wrap : sig
        type t['a]
        val make : 'a -> t['a]
        implicit module Free {E : Free} : Free with type t = t[E.t]
      end
      type expr = [`Leaf of int | `Node of box[Box_wrap.t[expr]]]
      implicit module List_free {E : Free} : Free with type t = list[E.t]
      type rose = [`Rose of list[rose]]
      val _ : unit
    end
    --- output ---
    2 4
    |}]
;;
