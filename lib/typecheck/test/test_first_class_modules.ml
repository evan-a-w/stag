open! Import
module Interpreter = Stag_eval.Interpreter
module Interpreter_intf = Stag_eval.Interpreter_intf
module Parser = Stag_syntax.Parser
module Signature = Stag_types.Signature
module Stamp_counter = Stag_common.Stamp_counter
module Typecheck = Stag_typecheck.Typecheck
module Typecheck_error = Stag_typecheck.Typecheck_error

module Noop_interpreter : Interpreter_intf.S = struct
  module Value = struct
    type t = unit [@@deriving sexp_of]

    let to_string_hum ?max_length:_ () = "()"
    let type_id = Type_equal.Id.create ~name:"noop_value" sexp_of_t
    let same () () ~same_name:_ = true

    let to_syntax _ () ~loc:_ =
      Or_error.error_string "noop interpreter does not evaluate"
    ;;
  end

  type t = unit

  let type_id = Type_equal.Id.create ~name:"noop_interp" sexp_of_unit
  let create ~stamps:_ () = ()
  let set_output () _ = ()
  let set_argv () _ = ()
  let with_input () _ ~f = f ()
  let with_output () _ ~f = f ()
  let set_limits () _ = ()
  let set_check_code () _ = ()
  let set_viewpoint_seal () _ = ()
  let set_fresh_type_id () _ = ()
  let set_frames () _ = ()
  let add_type_decl () ~name:_ ~decl:_ = ()
  let add_scc () _ ~allocations:_ = ()

  let splice () ~code:_ ~owner:_ ~level:_ ~viewpoint:_ ~entry:_ ~reflect:_ =
    Or_error.error_string "noop interpreter does not splice"
  ;;

  let run () ?viewpoint:_ _ ~level:_ ~reflect:_ =
    Or_error.error_string "noop interpreter does not run"
  ;;

  let apply_syntax
    ()
    ?viewpoint:_
    ()
    ~input_kind:_
    ~input:_
    ~output_kind:_
    ~loc:_
    ~reflect:_
    =
    Or_error.error_string "noop interpreter does not apply_syntax"
  ;;

  let run_expect_test () _ ~on_expect:_ = Ok ()
  let eval_expr ?bindings:_ () _ = Ok ()
  let eval_toplevel () ~ident:_ = Ok ()
  let find () ~ident:_ = Ok ()
end

let check src =
  match Parser.program ~file:"test.stag" src with
  | Error err -> printf "PARSE ERROR: %s\n" (Parser.Error.message err)
  | Ok toplevels ->
    let stamps = Stamp_counter.create () in
    let interpreter = Interpreter.create (module Noop_interpreter) ~stamps in
    let checker = Typecheck.create ~stamps ~interpreter () in
    (match Typecheck.typecheck checker ~program:toplevels with
     | Ok checked ->
       print_endline
         (Signature.to_string_hum
            ~crosses_access:checked.crosses_access
            checked.signature)
     | Error failed ->
       List.iter failed.errors ~f:(fun err ->
         printf "ERROR: %s\n" (Typecheck_error.message err)))
;;

let%expect_test "basic pack and unpack: named, type-directed, inline struct" =
  check
    {|
module type S = sig
  val x : int
  val f : int -> int
end

module M = struct
  let x = 10
  let f y = Int.add y x
end

let p1 : (module S) = (module M : S)
let p2 : (module S) = (module M)
let p3 = (module struct let x = 1 let f y = Int.add y 2 end : S)
let p4 : (module S) = (module struct let x = 3 let f y = Int.mul y 2 end)

let use1 (p : (module S)) =
  let module M = (val p) in
  M.f M.x

let use2 p =
  let module M = (val p : S) in
  M.f M.x

let use3 p =
  let module M : S = (val p) in
  M.f M.x
|};
  [%expect
    {|
    module type S = sig
      val x : int
      val f : int -> int
    end
    module M : sig
      val x : int
      val f : int -> int
    end
    val p1 : (module S)
    val p2 : (module S)
    val p3 : (module S)
    val p4 : (module S)
    val use1 : (module S) -> int
    val use2 : (module S) -> int
    val use3 : (module S) -> int
    |}]
;;

let%expect_test "with type concrete, polymorphic with type 'a, and with module" =
  check
    {|
module type SHOW = sig
  type t
  val show : t -> string
end

module Int_show = struct
  type t = int
  let show _ = "int"
end

let p_int : (module SHOW with type t = int) = (module Int_show : SHOW with type t = int)

let show_it (p : (module SHOW with type t = 'a)) (x : 'a) : string =
  let module S = (val p) in
  S.show x

let res = show_it p_int 42

module type SUB = sig
  type u
end

module type HAS_SUB = sig
  module Sub : SUB
  val f : Sub.u -> int
end

module A = struct
  type u = int
end

module Impl = struct
  module Sub = A
  let f x = Int.add x 1
end

let p_sub : (module HAS_SUB with module Sub = A) = (module Impl)

let use_sub (p : (module HAS_SUB with module Sub = A)) (x : A.u) =
  let module H = (val p) in
  H.f x
|};
  [%expect
    {|
    module type SHOW = sig
      type t
      val show : t -> string
    end
    module Int_show : sig
      type t = int
      val show : 'a -> string
    end
    val p_int : (module sig type t = int val show : int -> string end)
    val show_it : (module sig type t = 'a val show : 'a -> string end) -> 'a -> string
    val res : string
    module type SUB = sig
      type u
    end
    module type HAS_SUB = sig
      module Sub : sig
        type u
      end
      val f : Sub.u -> int
    end
    module A : sig
      type u = int
    end
    module Impl : sig
      module Sub = A
      val f : int -> int
    end
    val p_sub : (module sig module Sub : sig type u = A.u end val f : A.u -> int end)
    val use_sub : (module sig module Sub : sig type u = A.u end val f : A.u -> int end) -> A.u -> int
    |}]
;;

let%expect_test "abstract types behind box, ptr, Stag.Type.t, and binary ops" =
  check
    {|
module type EXIST = sig
  type t
  val value : box[t]
  val cell : ptr[t]
  val ty : Stag.Type.t[t]
  val eq : box[t] -> box[t] -> bool
  val to_int : box[t] -> int
end

module Impl = struct
  type t = int
  let value = Box.make 42
  let cell = Ptr.make 0
  let ty = type int
  let eq (a : box[t]) (b : box[t]) = Int.equal a.* b.*
  let to_int (a : box[t]) = a.*
end

let pkg : (module EXIST) = (module Impl)

let run (p : (module EXIST)) =
  let module E = (val p) in
  let same = E.eq E.value E.value in
  match same with
  | true -> E.to_int E.value
  | false -> 0
|};
  [%expect
    {|
    module type EXIST = sig
      type t
      val value : box[t]
      val cell : ptr[t]
      val ty : Stag.Type.t[t]
      val eq : box[t] -> box[t] -> bool
      val to_int : box[t] -> int
    end
    module Impl : sig
      type t = int
      val value : box[int]
      val cell : ptr[int]
      val ty : Stag.Type.t[int]
      val eq : box[t] -> box[t] -> bool
      val to_int : box[t] -> t
    end
    val pkg : (module EXIST)
    val run : (module EXIST) -> int
    |}]
;;

let%expect_test "val mut in packages: read, write, address-of" =
  check
    {|
module type COUNTER = sig
  val mut count : int
  val bump : unit -> int
end

module C = struct
  let mut count = 0
  let bump _ =
    count <- Int.add count 1;
    count
end

let make_counter _ : (module COUNTER) = (module C)

let use_counter (p : (module COUNTER)) =
  let module C = (val p) in
  let a = C.count in
  C.count <- Int.add a 10;
  let ptr = &C.count in
  ptr.* <- Int.add ptr.* 1;
  C.bump ()
|};
  [%expect
    {|
    module type COUNTER = sig
      val mut count : int
      val bump : unit -> int
    end
    module C : sig
      val mut count : int
      val bump : 'a -> int
    end
    val make_counter : 'a -> (module COUNTER)
    val use_counter : (module COUNTER) -> int
    |}]
;;

let%expect_test "val mut read_only rejection and local-into-global-mut \
                 rejection"
  =
  check
    {|
module type RO = sig
  val mut x : int @@ read_only
end

let bad_write (p : (module RO)) =
  let module R = (val p) in
  R.x <- 1
|};
  print_endline "---";
  check
    {|
module type BOX_MUT = sig
  val mut b : box[int]
end

let bad_local_store (p : (module BOX_MUT)) =
  let module M = (val p) in
  let local_box = stack_ (Box.make 1) in
  M.b <- local_box
|};
  [%expect
    {|
    ERROR: This is read_only, because R.x is declared read_only in its signature (at test.stag:8:2-10), but must be at most writable, because R.x is assigned, so it must be writable (at test.stag:8:2-10)
    ---
    ERROR: This is local, because it is allocated by [stack_] (at test.stag:8:18-37), then it is part of the value (at test.stag:8:18-37), then local_box is used (at test.stag:9:9-18), but must be at most global, because it is assigned to M.b, which may outlive the current region (at test.stag:9:2-18)
    |}]
;;

let%expect_test "exceptions in packages: construct and match" =
  check
    {|
module type EXN = sig
  exception Boom of int
  val fail : int -> int
end

module E_impl = struct
  exception Boom of int
  let fail n = raise (Boom n)
end

let pkg : (module EXN) = (module E_impl)

let catch_it (p : (module EXN)) =
  let module E = (val p) in
  match E.fail 7 with
  | n -> n
  | exception E.Boom k -> k
|};
  [%expect
    {|
    module type EXN = sig
      exception Boom of int
      val fail : int -> int
    end
    module E_impl : sig
      exception Boom of int
      val fail : int -> 'a
    end
    val pkg : (module EXN)
    val catch_it : (module EXN) -> int
    |}]
;;

let%expect_test "nested modules in packages" =
  check
    {|
module type OUTER = sig
  module Inner : sig
    type t
    val make : int -> box[t]
    val get : box[t] -> int
  end
  val tag : int
end

module Outer_impl = struct
  module Inner = struct
    type t = int
    let make n = Box.make n
    let get (b : box[t]) = b.*
  end
  let tag = 99
end

let p : (module OUTER) = (module Outer_impl)

let use_outer (p : (module OUTER)) =
  let module O = (val p) in
  let b = O.Inner.make O.tag in
  O.Inner.get b
|};
  [%expect
    {|
    module type OUTER = sig
      module Inner : sig
        type t
        val make : int -> box[t]
        val get : box[t] -> int
      end
      val tag : int
    end
    module Outer_impl : sig
      module Inner : sig
        type t = int
        val make : 'a -> box['a]
        val get : box[t] -> t
      end
      val tag : int
    end
    val p : (module OUTER)
    val use_outer : (module OUTER) -> int
    |}]
;;

let%expect_test "local modules and stack_ package locality" =
  check
    {|
module type GET = sig
  val get : unit -> int
end

let local_struct_ok n =
  let module M = struct
    type t = { v : int }
    let make _ = { v = Int.add n 1 }
    let read r = r.v
  end in
  M.read (M.make ())

let stack_pkg_ok _ =
  let b = stack_ (Box.make 123) in
  let p = stack_ (module struct let get _ = b.* end : GET) in
  let module G = (val p) in
  G.get () [@nontail]

let global_pkg_eager_read_ok _ : (module sig val x : int end) =
  let scratch = stack_ (Box.make 42) in
  (module struct let x = scratch.* end)
|};
  print_endline "---";
  check
    {|
module type GET = sig
  val get : unit -> int
end

let global_pkg_captures_local _ : (module GET) =
  let b = stack_ (Box.make 123) in
  (module struct let get _ = b.* end : GET)
|};
  [%expect
    {|
    module type GET = sig
      val get : unit -> int
    end
    val local_struct_ok : int -> int
    val stack_pkg_ok : 'a -> int
    val global_pkg_eager_read_ok : 'a -> (module sig val x : int end)

    ---
    ERROR: This is local, because it is allocated by [stack_] (at test.stag:7:10-31), then it is part of the value (at test.stag:7:10-31), then b is captured by a closure (at test.stag:8:29-30), then the closure is made (at test.stag:8:17-32), then get is used (at test.stag:8:2-43), then get is stored in the module package (at test.stag:8:2-43), then the module package is made (at test.stag:8:2-43), but must be at most regional, because the function returns it, ending its region (return it with [exclave_] instead) (at test.stag:7:2-8:43)
    |}]
;;

let%expect_test "escape checks: direct return, indirect via ptr, indirect via \
                 closure"
  =
  print_endline "=== direct return ===";
  check
    {|
module type T = sig
  type t
  val x : box[t]
end

let bad_direct (p : (module T)) =
  let module S = (val p) in
  S.x
|};
  print_endline "=== indirect via outer ptr ===";
  check
    {|
module type T = sig
  type t
  val x : box[t]
end

let bad_ptr (p : (module T)) =
  let r = Ptr.make None in
  let _ =
    let module S = (val p) in
    r.* <- Some S.x
  in
  r.*
|};
  print_endline "=== indirect via outer closure ===";
  check
    {|
module type T = sig
  type t
  val x : box[t]
end

let bad_closure (p : (module T)) =
  let f = Ptr.make None in
  let _ =
    let module S = (val p) in
    f.* <- Some (fun _ -> S.x)
  in
  f.*
|};
  print_endline "=== nested local struct type escape ===";
  check
    {|
let bad_nested_local _ =
  let module M = struct
    module Sub = struct
      type t = A
    end
  end in
  M.Sub.A
|};
  [%expect
    {|
    === direct return ===
    ERROR: The abstract type or module S.t would escape its scope
    === indirect via outer ptr ===
    ERROR: The abstract type or module S.t would escape its scope
    === indirect via outer closure ===
    ERROR: The abstract type or module S.t would escape its scope
    === nested local struct type escape ===
    ERROR: The abstract type or module M.Sub.t would escape its scope
    |}]
;;

let%expect_test "rejection rules: polymorphic val, mode-poly val, unsized \
                 abstract val, functor sig, non-package unpack, unknown pack"
  =
  print_endline "=== polymorphic val rejected ===";
  check
    {|
module type POLY = sig
  val id : 'a -> 'a
end
let f (p : (module POLY)) = p
|};
  print_endline "=== non-unique mode-poly val rejected ===";
  check
    {|
module type MODE_POLY_BAD = sig
  val id : string @ 'm -> string @ 'm
end
let f (p : (module MODE_POLY_BAD)) = p
|};
  print_endline "=== unique mode-poly val accepted ===";
  check
    {|
module type MODE_POLY_OK = sig
  val len : string @ 'm -> int
end
module Impl = struct
  let len (s : string @ local) = 0
end
let p : (module MODE_POLY_OK) = (module Impl)
|};
  print_endline "=== unsized abstract val rejected ===";
  check
    {|
module type UNSIZED = sig
  type t
  val x : t
end
let f (p : (module UNSIZED)) = p
|};
  print_endline "=== unsized abstract fn arg rejected ===";
  check
    {|
module type UNSIZED_FN = sig
  type t
  val f : t -> int
end
let g (p : (module UNSIZED_FN)) = p
|};
  print_endline "=== functor sig rejected ===";
  check
    {|
module type F = functor (X : sig type t end) -> sig type u end
let g (p : (module F)) = p
|};
  print_endline "=== non-package unpack rejected ===";
  check {|
let g (x : int) =
  let module M = (val x) in
  ()
|};
  print_endline "=== unknown pack type rejected ===";
  check {|
module M = struct let x = 1 end
let p = (module M)
|};
  print_endline "=== coupled mode-poly val rejected ===";
  check
    {|
module type COUPLED = sig
  val f : string @ 'a -> string @ 'b with 'a <= 'b
end
let g (p : (module COUPLED)) = p
|};
  print_endline "=== unsized option/array/tuple/exception rejected ===";
  check
    {|
module type U_OPT = sig type t val x : option[t] end
let g (p : (module U_OPT)) = p
|};
  check
    {|
module type U_ARR = sig type t val x : array[t] end
let g (p : (module U_ARR)) = p
|};
  check
    {|
module type U_TUP = sig type t val x : t * int end
let g (p : (module U_TUP)) = p
|};
  check
    {|
module type U_EXN = sig type t exception E of t end
let g (p : (module U_EXN)) = p
|};
  [%expect
    {|
    === polymorphic val rejected ===
    ERROR: The value `id` in a first-class module package cannot be polymorphic
    === non-unique mode-poly val rejected ===
    ERROR: The value `id` in a first-class module package is mode-polymorphic without a unique most-general monomorphic mode; annotate its modes explicitly
    === unique mode-poly val accepted ===
    module type MODE_POLY_OK = sig
      val len : string -> int
    end
    module Impl : sig
      val len : string @ local -> int
    end
    val p : (module MODE_POLY_OK)

    === unsized abstract val rejected ===
    module type UNSIZED = sig
      type t
      val x : t
    end
    val f : (module UNSIZED) -> (module UNSIZED)

    === unsized abstract fn arg rejected ===
    ERROR: The value `f` of type `t -> int` in a first-class module package has an abstract unsized type; wrap it in `box[...]` or `ptr[...]`, or expose its definition with `with type ... = ...`
    === functor sig rejected ===
    ERROR: A first-class module package cannot have a functor signature
    === non-package unpack rejected ===
    ERROR: This expression has type int, which is not a first-class module package
    === unknown pack type rejected ===
    ERROR: Cannot determine the module type of this first-class module; annotate it as `(module M : S)`
    === coupled mode-poly val rejected ===
    ERROR: The value `f` in a first-class module package is mode-polymorphic without a unique most-general monomorphic mode; annotate its modes explicitly
    === unsized option/array/tuple/exception rejected ===
    module type U_OPT = sig
      type t
      val x : option[t]
    end
    val g : (module U_OPT) -> (module U_OPT)

    module type U_ARR = sig
      type t
      val x : array[t]
    end
    val g : (module U_ARR) -> (module U_ARR)

    module type U_TUP = sig
      type t
      val x : t * int
    end
    val g : (module U_TUP) -> (module U_TUP)

    ERROR: The exception `E` of type `t` in a first-class module package has an abstract unsized type; wrap it in `box[...]` or `ptr[...]`, or expose its definition with `with type ... = ...`
    |}]
;;

let%expect_test "repacking, heterogeneous collections, local sealing, functor \
                 apply, and local type in with-type"
  =
  check
    {|
module type BIG = sig
  type t
  val x : box[t]
  val mut c : int
  exception Boom of int
  val show : box[t] -> string
end

module type SMALL = sig
  type t
  val x : box[t]
  val mut c : int
  exception Boom of int
end

let narrow (p : (module BIG)) : (module SMALL) =
  let module B = (val p) in
  (module B : SMALL)

let unpack_repack (p : (module BIG)) : (module SMALL) =
  (module (val p) : SMALL)

module type SHOW_INT = sig
  val show : int -> string
end

module S1 = struct let show _ = "one" end
module S2 = struct let show _ = "two" end

let hetero : array[(module SHOW_INT)] =
  [| (module S1); (module S2); (module struct let show _ = "three" end) |]

module F (X : sig val k : int end) = struct
  let x = Int.add X.k 1
  let f y = Int.add y x
end

module Arg = struct let k = 10 end

module type S = sig
  val x : int
  val f : int -> int
end

let from_functor : (module S) = (module F (Arg))

let local_with_type _ =
  let module Local = struct
    type t = int
    let x = 5
  end in
  let p : (module sig type u val v : u end with type u = Local.t) =
    (module struct type u = Local.t let v = Local.x end)
  in
  let module R = (val p) in
  Int.add R.v 1

let local_struct_full _ =
  let module M = struct
    type t = A of int | B
    exception Local_err of int
    let mut counter = 0
    module Sub = struct
      let bump _ =
        counter <- Int.add counter 1;
        counter
    end
    let run _ =
      let n = Sub.bump () in
      match A n with
      | A k -> k
      | B -> raise (Local_err 0)
  end in
  M.run ()
|};
  print_endline "---";
  check
    {|
module type ABS = sig
  type t
  val x : box[t]
end

let local_seal_hides_type _ =
  let module M : ABS = struct
    type t = int
    let x = Box.make 1
  end in
  Int.add M.x.* 1
|};
  [%expect
    {|
    module type BIG = sig
      type t
      val x : box[t]
      val mut c : int
      exception Boom of int
      val show : box[t] -> string
    end
    module type SMALL = sig
      type t
      val x : box[t]
      val mut c : int
      exception Boom of int
    end
    val narrow : (module BIG) -> (module SMALL)
    val unpack_repack : (module BIG) -> (module SMALL)
    module type SHOW_INT = sig
      val show : int -> string
    end
    module S1 : sig
      val show : 'a -> string
    end
    module S2 : sig
      val show : 'a -> string
    end
    val hetero : array[(module SHOW_INT)]
    module F (X : sig
      val k : int
    end) : sig
      val x : int
      val f : int -> int
    end
    module Arg : sig
      val k : int
    end
    module type S = sig
      val x : int
      val f : int -> int
    end
    val from_functor : (module S)
    val local_with_type : 'a -> int
    val local_struct_full : 'a -> int

    ---
    ERROR: This expression has type M.t but an expression was expected of type int
    |}]
;;

let check_with_ir src =
  match Parser.program ~file:"test.stag" src with
  | Error err ->
    printf "PARSE ERROR: %s\n" (Parser.Error.message err);
    Error ()
  | Ok toplevels ->
    let recorded_decls = Queue.create () in
    let module Recording_interpreter : Interpreter_intf.S = struct
      include Noop_interpreter

      let add_type_decl _ ~name ~decl =
        if Stag_types.Module_path.is_local
             name.Stag_types.Canonical_name.module_
        then Queue.enqueue recorded_decls (name, decl)
      ;;
    end
    in
    let stamps = Stamp_counter.create () in
    let interpreter =
      Interpreter.create (module Recording_interpreter) ~stamps
    in
    let checker = Typecheck.create ~stamps ~interpreter () in
    (match Typecheck.typecheck checker ~program:toplevels with
     | Ok checked -> Ok (checked, Queue.to_list recorded_decls)
     | Error failed ->
       List.iter failed.errors ~f:(fun err ->
         printf "ERROR: %s\n" (Typecheck_error.message err));
       Error ())
;;

let%expect_test "Blocking #5a: rejecting deref/store/pattern on unsized \
                 abstract Local types"
  =
  print_endline "=== deref box[D.t] ===";
  check
    {|
module type S = sig
  type t
  val v : box[t]
end
let f (p : (module S)) =
  let module D = (val p) in
  let _ = D.v.* in
  ()
|};
  print_endline "=== store ptr[D.t] ===";
  check
    {|
module type S = sig
  type t
  val c : ptr[t]
  val v : box[t]
end
let f (p : (module S)) =
  let module D = (val p) in
  D.c.* <- D.v.*
|};
  print_endline "=== pattern deref on box[D.t] ===";
  check
    {|
module type S = sig
  type t
  val v : box[t]
end
let f (p : (module S)) =
  let module D = (val p) in
  match D.v with
  | *_ -> ()
|};
  print_endline "=== pattern deref on ptr[D.t] ===";
  check
    {|
module type S = sig
  type t
  val c : ptr[t]
end
let f (p : (module S)) =
  let module D = (val p) in
  match D.c with
  | *x -> let _ = x in ()
|};
  [%expect
    {|
    === deref box[D.t] ===
    ERROR: The type `D.t` is unsized (contains an abstract type from an unpacked first-class module); wrap it in `box[...]` or `ptr[...]`
    === store ptr[D.t] ===
    ERROR: The type `D.t` is unsized (contains an abstract type from an unpacked first-class module); wrap it in `box[...]` or `ptr[...]`
    ERROR: The type `D.t` is unsized (contains an abstract type from an unpacked first-class module); wrap it in `box[...]` or `ptr[...]`
    === pattern deref on box[D.t] ===
    ERROR: The type `D.t` is unsized (contains an abstract type from an unpacked first-class module); wrap it in `box[...]` or `ptr[...]`
    === pattern deref on ptr[D.t] ===
    ERROR: The type `D.t` is unsized (contains an abstract type from an unpacked first-class module); wrap it in `box[...]` or `ptr[...]`
    |}]
;;

let%expect_test "Blocking #5b: check_sized on nested TPackage, TCode, outer \
                 Local abstract, parameterized recursive r[t]"
  =
  print_endline "=== nested TPackage smuggling outer abstract t ===";
  check
    {|
module type S = sig
  type t
  val inner : (module sig val x : t end)
end
let f (p : (module S)) = p
|};
  print_endline "=== TCode smuggling abstract t ===";
  check
    {|
module type S = sig
  type t
  val c : <t>{}
end
let f (p : (module S)) = p
|};
  print_endline
    "=== outer unpacked Local abstract t smuggled into new package ===";
  check
    {|
module type OUTER = sig
  type t
  val v : box[t]
end
let f (p : (module OUTER)) =
  let module D = (val p) in
  let g (q : (module sig val x : D.t end)) = q in
  let _ = g in
  ()
|};
  print_endline "=== parameterized recursive r[r[t]] smuggling abstract t ===";
  check
    {|
type rec_list['a] = Nil | Cons of 'a * array[rec_list['a]]
module type S = sig
  type t
  val xs : rec_list[rec_list[t]]
end
let f (p : (module S)) = p
|};
  print_endline
    "=== parameterized recursive with second-occurrence unsized arg ===";
  check
    {|
module type S = sig
  type t
  type r['a] = Empty | Node of int * array[r[t]]
  val x : r[int]
end
let f (p : (module S)) = p
|};
  [%expect
    {|
    === nested TPackage smuggling outer abstract t ===
    ERROR: The value `x` of type `t` in a first-class module package has an abstract unsized type; wrap it in `box[...]` or `ptr[...]`, or expose its definition with `with type ... = ...`
    === TCode smuggling abstract t ===
    module type S = sig
      type t
      val c : <t>{}
    end
    val f : (module S) -> (module S)

    === outer unpacked Local abstract t smuggled into new package ===
    module type OUTER = sig
      type t
      val v : box[t]
    end
    val f : (module OUTER) -> unit

    === parameterized recursive r[r[t]] smuggling abstract t ===
    type rec_list['a] = Nil | Cons of 'a * array[rec_list['a]]
    module type S = sig
      type t
      val xs : rec_list[rec_list[t]]
    end
    val f : (module S) -> (module S)

    === parameterized recursive with second-occurrence unsized arg ===
    module type S = sig
      type t
      type r['a] = Empty | Node of int * array[r[t]]
      val x : r[int]
    end
    val f : (module S) -> (module S)
    |}]
;;

let%expect_test "Blocking #2: side effects inside (module struct ... end : S) \
                 under @ const"
  =
  print_endline "=== nonportable effect inside packed struct under @ const ===";
  check
    {|
module type S = sig val x : int end
let mut counter = 0
let bump _ =
  counter <- Int.add counter 1;
  counter
let p : (module S) @ const =
  (module struct
    let _ = bump ()
    let x = 1
  end : S)
|};
  [%expect
    {|
    === nonportable effect inside packed struct under @ const ===
    ERROR: This is portable, because it applies a function (at test.stag:9:12-19), then _ is bound (at test.stag:9:4-19), then the module expression is evaluated to pack a module (at test.stag:8:2-11:10), but must be at most const, because it is annotated const (at test.stag:7:21-26), then it is bound by an annotated let (at test.stag:7:21-26)
    |}]
;;

let%expect_test "Blocking #3: sealing modality enforcement & mut_ hiding" =
  print_endline "=== sealing weaker modality package as stronger rejected ===";
  check
    {|
module type WEAK = sig
  val arr : array[int] @@ nonportable gc read_only
end
module type STRONG = sig
  val arr : array[int] @@ const static writable
end
let f (p : (module WEAK)) =
  let module M = (val p) in
  let module S : STRONG = M in
  S.arr
|};
  print_endline "=== sealing read_only val mut as writable rejected ===";
  check
    {|
module type RO_MUT = sig
  val mut x : int @@ nonportable gc read_only
end
module type RW_MUT = sig
  val mut x : int @@ nonportable gc writable
end
let f (p : (module RO_MUT)) =
  let module M = (val p) in
  let module S : RW_MUT = M in
  S.x <- 2
|};
  print_endline "=== sealing let mut as immutable val rejects assignment ===";
  check
    {|
module type IMMUT = sig
  val x : int
end
let f _ =
  let module M : IMMUT = struct
    let mut x = 1
  end in
  M.x <- 2
|};
  print_endline
    "=== sealing let mut as immutable val gives read-only address-of ===";
  check
    {|
module type IMMUT = sig
  val x : int
end
let f _ =
  let module M : IMMUT = struct
    let mut x = 1
  end in
  let p = &M.x in
  p.* <- 2
|};
  print_endline
    "=== sealing let mut as immutable val allows reading via address-of ===";
  check
    {|
module type IMMUT = sig
  val x : int
end
let f _ =
  let module M : IMMUT = struct
    let mut x = 1
  end in
  let p = &M.x in
  p.*
|};
  [%expect
    {|
    === sealing weaker modality package as stronger rejected ===
    ERROR: This is nonportable, because arr is read from the module package (at test.stag:10:17-23), then arr is used (at test.stag:10:17-23), but must be at most const, because the signature requires arr to fit its modality (at test.stag:10:17-23)
    === sealing read_only val mut as writable rejected ===
    ERROR: This is read_only, because it is annotated read_only (at test.stag:10:17-23), but must be at most writable, because the signature requires mutable x to fit its modality (at test.stag:10:17-23)
    === sealing let mut as immutable val rejects assignment ===
    ERROR: The variable M.x is not mutable: only one bound by [let mut] can be assigned to
    === sealing let mut as immutable val gives read-only address-of ===
    ERROR: This is read_only, because M.x is sealed with its signature's access mode (at test.stag:9:10-14), then it is the address of M.x (at test.stag:9:10-14), then p is used (at test.stag:10:2-3), then it is read from a pointer's cell, which may hold it (at test.stag:10:2-5), then it is dereferenced (at test.stag:10:2-5), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at test.stag:10:2-5)
    === sealing let mut as immutable val allows reading via address-of ===
    module type IMMUT = sig
      val x : int
    end
    val f : 'a -> int
    |}]
;;

let%expect_test "Blocking #4: lock crossing in pack_mut and address_var" =
  print_endline "=== packing let mut inside portable closure rejected ===";
  check
    {|
module type CELL = sig
  val mut x : int
end
let f _ =
  let module M = struct let mut x = 1 end in
  let g : (unit -> (module CELL)) @ portable = fun _ ->
    (module M : CELL)
  in
  g
|};
  print_endline "=== packing let mut across quote rejected ===";
  check
    {|
module type CELL = sig
  val mut x : int
end
let f _ =
  let module M = struct let mut x = 1 end in
  .< (module M : CELL) >.
|};
  print_endline "=== packing local-holding let mut out of region rejected ===";
  check
    {|
module type CELL = sig
  val mut x : array[int]
end
let f _ =
  region_ (
    let arr = stack_ [| 1 |] in
    let module M = struct let mut x = arr end in
    exclave_ (module M : CELL)
  )
|};
  print_endline "=== &M.x on stage-0 package inside quote rejected ===";
  check
    {|
module type CELL = sig
  val mut x : int
end
let f (p : (module CELL) @ portable) =
  let module M = (val p) in
  .< &M.x >.
|};
  [%expect
    {|
    === packing let mut inside portable closure rejected ===
    ERROR: This is nonportable, because x is mutable (at test.stag:6:24-37), then x is captured by a closure (at test.stag:8:4-21), then the closure is made (at test.stag:7:47-8:21), then it is bound by an annotated let (at test.stag:7:36-44), but must be at most portable, because it is annotated portable (at test.stag:7:36-44)
    === packing let mut across quote rejected ===
    ERROR: The mutable variable x is bound at runtime (level 0) but used at inside 1 quote(s) (level 1): a [let mut] local can only be used by the code that binds it, not in a quote or at compile time
    === packing local-holding let mut out of region rejected ===
    ERROR: This is local, because it is allocated by [stack_] (at test.stag:7:14-28), then it is part of the value (at test.stag:7:14-28), then arr is used (at test.stag:8:38-41), then it initializes x (at test.stag:8:26-41), then x holds it (at test.stag:8:26-41), then mutable x is stored in the module package (at test.stag:9:13-30), then the module package is made (at test.stag:9:13-30), then the [region_] gives it (at test.stag:9:4-30), then the [region_] gives it (at test.stag:6:2-10:3), but must be at most regional, because the function returns it, ending its region (return it with [exclave_] instead) (at test.stag:6:2-10:3)
    ERROR: This is local, because it is allocated by [stack_] (at test.stag:7:14-28), then it is part of the value (at test.stag:7:14-28), then arr is used (at test.stag:8:38-41), then it initializes x (at test.stag:8:26-41), then x is used in an [exclave_] (at test.stag:9:13-30), but must be at most regional, because the [exclave_] has ended its region (at test.stag:9:13-30)
    ERROR: This is local, because it is allocated by [stack_] (at test.stag:7:14-28), then it is part of the value (at test.stag:7:14-28), then arr is used (at test.stag:8:38-41), then it initializes x (at test.stag:8:26-41), but must be at most global, because mutable x is stored in the module package (at test.stag:9:13-30)
    === &M.x on stage-0 package inside quote rejected ===
    ERROR: This has no address to take: the variable is bound at another stage
    |}]
;;

let%expect_test "Blocking #10: PModule_alias, PModule_type, intra-package \
                 alias, and concrete slot_kinds"
  =
  print_endline "=== PModule_alias mismatch rejected ===";
  check
    {|
module A = struct let x = 1 end
module B = struct let x = 2 end
module type WANT_A = sig
  module Sub = A
end
let bad : (module WANT_A) =
  (module struct module Sub = B end : WANT_A)
|};
  print_endline "=== PModule_type mismatch rejected ===";
  check
    {|
module type WANT_MT = sig
  module type T = sig val x : int end
end
let bad : (module WANT_MT) =
  (module struct
    module type T = sig val x : string end
  end : WANT_MT)
|};
  print_endline "=== intra-package module B = A works ===";
  check
    {|
module type INTRA = sig
  module A : sig
    type t = int
    val x : t
  end
  module B = A
end
let ok (p : (module INTRA)) =
  let module M = (val p) in
  Int.add M.A.x M.B.x
|};
  print_endline "=== aliased submodule produces concrete slot_kinds ===";
  (match
     check_with_ir
       {|
module Other = struct
  type t = int
  let v = Box.make 42
end
module type S = sig
  module Sub : sig
    type t
    val v : box[t]
  end
end
let pack_it _ : (module S) =
  (module struct
    module Sub = Other
  end : S)
|}
   with
   | Error () -> ()
   | Ok (checked, _) ->
     let has_valid_slot_kind =
       List.exists checked.program.sccs ~f:(fun scc ->
         List.exists scc.members ~f:(fun m ->
           let rec find (e : Stag_ir.Typed.Expr.t) =
             match e.desc with
             | Pack { slot_kinds; _ } ->
               List.exists slot_kinds ~f:(fun s ->
                 match s.kind with
                 | Val ty ->
                   let printed = Stag_types.Type.to_string_hum ty in
                   printf "slot_kind: %s\n" printed;
                   String.is_substring printed ~substring:"box["
                   && not (String.is_substring printed ~substring:"#local")
                 | _ -> false)
             | _ -> List.exists (Stag_ir.Typed.Expr.sub_exprs e) ~f:find
           in
           find m.body))
     in
     printf "concrete_slot_kinds: %b\n" has_valid_slot_kind);
  [%expect
    {|
    === PModule_alias mismatch rejected ===
    ERROR: The module Sub does not match its declaration in the signature: it must be an alias of A
    === PModule_type mismatch rejected ===
    ERROR: The module type T does not match its declaration in the signature
    === intra-package module B = A works ===
    module type INTRA = sig
      module A : sig
        type t = int
        val x : t
      end
      module B = A
    end
    val ok : (module INTRA) -> int

    === aliased submodule produces concrete slot_kinds ===
    slot_kind: box[int]
    concrete_slot_kinds: true
    |}]
;;

let%expect_test "Blocking #5c: concrete local module sealed with abstract type \
                 emits concrete runtime decl"
  =
  (match
     check_with_ir
       {|
let run _ =
  let module M : sig
    type t
    val x : t
    val f : t -> t
  end = struct
    type t = int
    let x = 1
    let f y = y
  end in
  let _ = M.f M.x in
  ()
|}
   with
   | Error () -> ()
   | Ok (_, decls) ->
     List.iter decls ~f:(fun (name, (decl : Signature.Type_decl.t)) ->
       let kind_tag =
         match decl.kind with
         | Abstract -> "Abstract"
         | Abstract_unsized -> "Abstract_unsized"
         | Alias _ -> "Alias"
         | Variant _ -> "Variant"
         | Record _ -> "Record"
       in
       printf
         "local_type %s: %s\n"
         (Stag_types.Canonical_name.to_string name)
         kind_tag));
  [%expect
    {|
    local_type #local6.t: Alias
    local_type #local12.t: Alias
    |}]
;;

let%expect_test "Blocking #7: CSP of unpacked stage-0 package emits Persistent \
                 refs"
  =
  (match
     check_with_ir
       {|
module type S = sig
  val x : int
  exception E of int
end
let csp_val (p : (module S) @ portable) =
  let module M = (val p) in
  .< M.x >.
let csp_exn (p : (module S) @ portable) =
  let module M = (val p) in
  .< match raise (M.E 1) with
     | exception M.E n -> n
     | _ -> 0 >.
|}
   with
   | Error () -> ()
   | Ok (checked, _) ->
     let rec has_persistent_var (e : Stag_ir.Typed.Expr.t) =
       match e.desc with
       | Var (Persistent (Local _), _) -> true
       | _ -> List.exists (Stag_ir.Typed.Expr.sub_exprs e) ~f:has_persistent_var
     in
     let rec has_persistent_pat (e : Stag_ir.Typed.Expr.t) =
       match e.desc with
       | Match { exception_cases; _ } ->
         List.exists exception_cases ~f:(fun (p, _) ->
           match p.desc with
           | Dynamic_exception
               { tag = Package_slot { pkg = Persistent (Local _); _ }; _ } ->
             true
           | _ -> false)
         || List.exists (Stag_ir.Typed.Expr.sub_exprs e) ~f:has_persistent_pat
       | _ -> List.exists (Stag_ir.Typed.Expr.sub_exprs e) ~f:has_persistent_pat
     in
     List.iter checked.program.sccs ~f:(fun scc ->
       List.iter scc.members ~f:(fun m ->
         printf
           "%s: persistent_var=%b persistent_exn_pat=%b\n"
           (Stag_ir.Typed.Toplevel_ident.name m.ident).name
           (has_persistent_var m.body)
           (has_persistent_pat m.body))));
  [%expect
    {|
    csp_val: persistent_var=true persistent_exn_pat=false
    raise: persistent_var=false persistent_exn_pat=false
    csp_exn: persistent_var=true persistent_exn_pat=true
    |}]
;;

let%expect_test "Blocking #1: generative local exception emits Fresh_exn, \
                 Dynamic_exn_construct, Dynamic_exception"
  =
  (match
     check_with_ir
       {|
let f _ =
  let module M = struct
    exception Boom of int
    let throw n = raise (Boom n)
  end in
  match M.throw 7 with
  | exception M.Boom k -> k
  | _ -> 0
|}
   with
   | Error () -> ()
   | Ok (checked, _) ->
     let has_fresh_exn = ref false in
     let has_dyn_ctor = ref false in
     let has_dyn_pat = ref false in
     let rec walk (e : Stag_ir.Typed.Expr.t) =
       (match e.desc with
        | Fresh_exn _ -> has_fresh_exn := true
        | Dynamic_exn_construct { source = Local _; _ } -> has_dyn_ctor := true
        | Match { exception_cases; _ } ->
          List.iter exception_cases ~f:(fun (p, _) ->
            match p.desc with
            | Dynamic_exception { tag = Local _; arg_tys = [ _ ]; _ } ->
              has_dyn_pat := true
            | _ -> ())
        | _ -> ());
       List.iter (Stag_ir.Typed.Expr.sub_exprs e) ~f:walk
     in
     List.iter checked.program.sccs ~f:(fun scc ->
       List.iter scc.members ~f:(fun m -> walk m.body));
     printf
       "fresh_exn=%b dyn_ctor=%b dyn_pat=%b\n"
       !has_fresh_exn
       !has_dyn_ctor
       !has_dyn_pat);
  [%expect {| fresh_exn=true dyn_ctor=true dyn_pat=true |}]
;;

let check_warnings src =
  match Parser.program ~file:"test.stag" src with
  | Error err -> printf "PARSE ERROR: %s\n" (Parser.Error.message err)
  | Ok toplevels ->
    let stamps = Stamp_counter.create () in
    let interpreter = Interpreter.create (module Noop_interpreter) ~stamps in
    let checker = Typecheck.create ~stamps ~interpreter () in
    (match Typecheck.typecheck checker ~program:toplevels with
     | Ok checked ->
       printf "warnings=%d\n" (List.length checked.warnings);
       List.iter checked.warnings ~f:(fun w ->
         printf "WARN: %s\n" (Typecheck_error.message w))
     | Error failed ->
       List.iter failed.errors ~f:(fun err ->
         printf "ERROR: %s\n" (Typecheck_error.message err)))
;;

let%expect_test "Round 2 #1: sealing val mut package slot to immutable val" =
  print_endline "=== read sealed val mut emits Package_get_mut ===";
  (match
     check_with_ir
       {|
module type S_MUT = sig
  val mut x : int
end
let read_sealed (p : (module S_MUT)) =
  let module M : sig val x : int end = (val p) in
  M.x
|}
   with
   | Error () -> ()
   | Ok (checked, _) ->
     let has_get_mut = ref false in
     let has_get = ref false in
     let rec walk (e : Stag_ir.Typed.Expr.t) =
       (match e.desc with
        | Package_get_mut _ -> has_get_mut := true
        | Package_get _ -> has_get := true
        | _ -> ());
       List.iter (Stag_ir.Typed.Expr.sub_exprs e) ~f:walk
     in
     List.iter checked.program.sccs ~f:(fun scc ->
       List.iter scc.members ~f:(fun m -> walk m.body));
     printf "get_mut=%b get=%b\n" !has_get_mut !has_get);
  print_endline "=== assign to sealed val mut rejected ===";
  check
    {|
module type S_MUT = sig
  val mut x : int
end
let assign_sealed (p : (module S_MUT)) =
  let module M : sig val x : int end = (val p) in
  M.x <- 2
|};
  print_endline "=== read sealed val mut in const toplevel rejected ===";
  check
    {|
module type S_MUT = sig
  val mut x : int
end
let p : (module S_MUT) = (module struct let mut x = 1 end : S_MUT)
let read_const @ const =
  let module M : sig val x : int end = (val p) in
  M.x
|};
  [%expect
    {|
    === read sealed val mut emits Package_get_mut ===
    get_mut=true get=false
    === assign to sealed val mut rejected ===
    ERROR: The variable M.x is not mutable: only one bound by [let mut] can be assigned to
    === read sealed val mut in const toplevel rejected ===
    ERROR: This is nonportable, because x is mutable (at test.stag:5:25-66), then mutable x is packed into a module package (at test.stag:5:25-66), then the module expression is evaluated to pack a module (at test.stag:5:25-66), then p is used (at test.stag:7:44-45), then the module package is unpacked (at test.stag:7:39-46), but must be at most const, because it is annotated const (at test.stag:6:17-22), then it is bound by an annotated let (at test.stag:6:17-22)
    |}]
;;

let%expect_test "Round 2 #3: principled sizedness enforcement and TVar watcher" =
  print_endline "=== id and id_box pass ===";
  check
    {|
module type S = sig
  type t
  val make : unit -> box[t]
end
let id (x : 'a) : 'a = x
let id_box (b : box['a]) : box['a] with 'a : unsized = b
let ok (p : (module S)) =
  let module M = (val p) in
  let _ = id (M.make ()) in
  let _ = id_box (M.make ()) in
  ()
|};
  print_endline "=== id_box without : unsized rejects box[M.t] ===";
  check
    {|
module type S = sig
  type t
  val make : unit -> box[t]
end
let id_box_sized (b : box['a]) : box['a] = b
let bad (p : (module S)) =
  let module M = (val p) in
  let _ = id_box_sized (M.make ()) in
  ()
|};
  print_endline "=== unbox (M.make ()) rejected ===";
  check
    {|
module type S = sig
  type t
  val make : unit -> box[t]
end
let unbox (b : box['a]) : 'a = b.*
let bad (p : (module S)) =
  let module M = (val p) in
  let _ = unbox (M.make ()) in
  ()
|};
  print_endline "=== discard (M.make ()) rejected ===";
  check
    {|
module type S = sig
  type t
  val make : unit -> box[t]
end
let discard (b : box['a]) : unit =
  let _ = b.* in
  ()
let bad (p : (module S)) =
  let module M = (val p) in
  discard (M.make ())
|};
  print_endline "=== empty_arr (M.make ()) rejected ===";
  check
    {|
module type S = sig
  type t
  val make : unit -> box[t]
end
let empty_arr (_ : box['a]) : array['a] = [||]
let bad (p : (module S)) =
  let module M = (val p) in
  let _ = empty_arr (M.make ()) in
  ()
|};
  print_endline "=== [||] : array[M.t] rejected ===";
  check
    {|
module type S = sig
  type t
  val make : unit -> box[t]
end
let bad (p : (module S)) =
  let module M = (val p) in
  let _ : array[M.t] = [||] in
  ()
|};
  print_endline "=== None : option[M.t] rejected ===";
  check
    {|
module type S = sig
  type t
  val make : unit -> box[t]
end
let bad (p : (module S)) =
  let module M = (val p) in
  let _ : option[M.t] = None in
  ()
|};
  print_endline "=== fun (x : M.t) -> () rejected ===";
  check
    {|
module type S = sig
  type t
  val make : unit -> box[t]
end
let bad (p : (module S)) =
  let module M = (val p) in
  let _ = fun (x : M.t) -> () in
  ()
|};
  print_endline "=== sealed alias type s = U.t rejected on deref ===";
  check
    {|
module type S = sig
  type t
  val make : unit -> box[t]
end
let bad (p : (module S)) =
  let module U = (val p) in
  let module M : sig
    type s
    val v : box[s]
  end = struct
    type s = U.t
    let v = U.make ()
  end in
  let _ = M.v.* in
  ()
|};
  print_endline "=== sealed variant type s = T of U.t rejected on deref ===";
  check
    {|
module type S = sig
  type t
  val make : unit -> box[t]
end
let bad (p : (module S)) =
  let module U = (val p) in
  let module M : sig
    type s
    val v : box[s]
  end = struct
    type s = T of U.t
    let v : box[s] = raise (Failure "unreached")
  end in
  let _ = M.v.* in
  ()
|};
  [%expect
    {|
    === id and id_box pass ===
    module type S = sig
      type t
      val make : unit -> box[t]
    end
    val id : 'a -> 'a
    val id_box : box['a] -> box['a] with 'a : unsized
    val ok : (module S) -> unit

    === id_box without : unsized rejects box[M.t] ===
    ERROR: The type `M.t` is unsized (contains an abstract type from an unpacked first-class module); wrap it in `box[...]` or `ptr[...]`
    === unbox (M.make ()) rejected ===
    ERROR: The type `M.t` is unsized (contains an abstract type from an unpacked first-class module); wrap it in `box[...]` or `ptr[...]`
    === discard (M.make ()) rejected ===
    ERROR: The type `M.t` is unsized (contains an abstract type from an unpacked first-class module); wrap it in `box[...]` or `ptr[...]`
    === empty_arr (M.make ()) rejected ===
    ERROR: The type `M.t` is unsized (contains an abstract type from an unpacked first-class module); wrap it in `box[...]` or `ptr[...]`
    === [||] : array[M.t] rejected ===
    ERROR: The type `M.t` is unsized (contains an abstract type from an unpacked first-class module); wrap it in `box[...]` or `ptr[...]`
    === None : option[M.t] rejected ===
    ERROR: The type `M.t` is unsized (contains an abstract type from an unpacked first-class module); wrap it in `box[...]` or `ptr[...]`
    === fun (x : M.t) -> () rejected ===
    ERROR: The type `M.t` is unsized (contains an abstract type from an unpacked first-class module); wrap it in `box[...]` or `ptr[...]`
    === sealed alias type s = U.t rejected on deref ===
    ERROR: The type s does not match its declaration in the signature
    ERROR: The type `M.s` is unsized (contains an abstract type from an unpacked first-class module); wrap it in `box[...]` or `ptr[...]`
    === sealed variant type s = T of U.t rejected on deref ===
    ERROR: The type s does not match its declaration in the signature
    ERROR: The type `M.s` is unsized (contains an abstract type from an unpacked first-class module); wrap it in `box[...]` or `ptr[...]`
    |}]
;;

let%expect_test "Round 2 #4: mode soundness in pack_mut, pack_val, \
                 local_address"
  =
  print_endline "=== packing toplevel let mut into const rejected ===";
  check
    {|
module type S_MUT = sig
  val mut c : int
end
module M = struct
  let mut c = 0
end
let bad : (module S_MUT) @ const = (module M : S_MUT)
|};
  print_endline "=== packing toplevel let mut inside portable fn rejected ===";
  check
    {|
module type S_MUT = sig
  val mut c : int
end
module M = struct
  let mut c = 0
end
let bad (_ : unit) @ portable = (module M : S_MUT)
|};
  print_endline "=== packing S_mut into S_imm inside portable fn rejected ===";
  check
    {|
module type S_MUT = sig
  val mut x : int
end
module type S_IMM = sig
  val x : int
end
let bad (p : (module S_MUT) @ portable) @ portable =
  let module M = (val p) in
  (module M : S_IMM)
|};
  print_endline "=== &M.x write on sealed val mut @@ read_only rejected ===";
  check
    {|
let bad (_ : unit) =
  let module M : sig
    val mut x : int @@ read_only
  end = struct
    let mut x = 1
  end in
  (&M.x).* <- 99
|};
  print_endline "=== &M.x read on sealed val mut @@ read_only passes ===";
  check
    {|
let ok (_ : unit) =
  let module M : sig
    val mut x : int @@ read_only
  end = struct
    let mut x = 1
  end in
  (&M.x).*
|};
  [%expect
    {|
    === packing toplevel let mut into const rejected ===
    ERROR: This is nonportable, because c is mutable (at test.stag:8:35-53), then mutable c is packed into a module package (at test.stag:8:35-53), then the module expression is evaluated to pack a module (at test.stag:8:35-53), but must be at most const, because it is annotated const (at test.stag:8:27-32), then it is bound by an annotated let (at test.stag:8:27-32)
    === packing toplevel let mut inside portable fn rejected ===
    ERROR: This is nonportable, because c is mutable (at test.stag:8:32-50), then mutable c is packed into a module package (at test.stag:8:32-50), then the module expression is evaluated to pack a module (at test.stag:8:32-50), then the function returns it (at test.stag:8:32-50), but must be at most portable, because it is annotated portable (at test.stag:8:21-29)
    === packing S_mut into S_imm inside portable fn rejected ===
    ERROR: This is nonportable, because x is mutable (at test.stag:10:2-20), then x is stored in the module package (at test.stag:10:2-20), then the module expression is evaluated to pack a module (at test.stag:10:2-20), then the function returns it (at test.stag:9:17-24), but must be at most portable, because it is annotated portable (at test.stag:8:42-50)
    === &M.x write on sealed val mut @@ read_only rejected ===
    ERROR: This is read_only, because M.x is sealed with its signature's access mode (at test.stag:8:2-8), then it is the address of M.x (at test.stag:8:2-8), then it is read from a pointer's cell, which may hold it (at test.stag:8:2-10), then it is dereferenced (at test.stag:8:2-10), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at test.stag:8:2-10)
    === &M.x read on sealed val mut @@ read_only passes ===
    val ok : unit -> int
    |}]
;;

let%expect_test "Round 2 #5 & NB #1 & NB #2: submodule type_map, dynamic exn \
                 exhaustiveness, outer local PModule_alias"
  =
  print_endline "=== submodule Sub.t referenced by sibling in pack and seal ===";
  check
    {|
module type S = sig
  module Sub : sig
    type t
    val make : unit -> box[t]
  end
  val get : box[Sub.t] -> int
end
let pack_it (_ : unit) : (module S) =
  (module struct
    module Sub = struct
      type t = int
      let make (_ : unit) = Box.make 42
    end
    let get (b : box[Sub.t]) = b.*
  end : S)
let seal_it (_ : unit) =
  let module M : S = struct
    module Sub = struct
      type t = int
      let make (_ : unit) = Box.make 42
    end
    let get (b : box[Sub.t]) = b.*
  end in
  M.get (M.Sub.make ())
|};
  print_endline "=== two distinct dynamic exceptions: zero warnings ===";
  check_warnings
    {|
module type E = sig
  exception E1
  exception E2
  val f : unit -> int
end
let run (p : (module E)) =
  let module M = (val p) in
  match M.f () with
  | n -> n
  | exception M.E1 -> 1
  | exception M.E2 -> 2
|};
  print_endline
    "=== two payload patterns on same dynamic exn: zero warnings ===";
  check_warnings
    {|
module type E = sig
  exception E of int
  val f : unit -> int
end
let run (p : (module E)) =
  let module M = (val p) in
  match M.f () with
  | n -> n
  | exception M.E 1 -> 1
  | exception M.E 2 -> 2
|};
  print_endline "=== redundant arm on same dynamic exn still warns ===";
  check_warnings
    {|
module type E = sig
  exception E of int
  val f : unit -> int
end
let run (p : (module E)) =
  let module M = (val p) in
  match M.f () with
  | n -> n
  | exception M.E _ -> 1
  | exception M.E 2 -> 2
|};
  print_endline "=== outer local module target in PModule_alias ===";
  check
    {|
let run (_ : unit) =
  let module Outer = struct
    let x = 42
  end in
  let module Inner : sig
    module B = Outer
  end = struct
    module B = Outer
  end in
  Inner.B.x
|};
  [%expect
    {|
    === submodule Sub.t referenced by sibling in pack and seal ===
    module type S = sig
      module Sub : sig
        type t
        val make : unit -> box[t]
      end
      val get : box[Sub.t] -> int
    end
    val pack_it : unit -> (module S)
    val seal_it : unit -> int

    === two distinct dynamic exceptions: zero warnings ===
    warnings=0
    === two payload patterns on same dynamic exn: zero warnings ===
    warnings=0
    === redundant arm on same dynamic exn still warns ===
    warnings=1
    WARN: This exception case is unused [unused-arm]: the exception cases before it match every exception it does
    === outer local module target in PModule_alias ===
    val run : unit -> int
    |}]
;;

let check_with_splices ?(transform_program = Fn.id) src =
  match Parser.program ~file:"test.stag" src with
  | Error err -> printf "PARSE ERROR: %s\n" (Parser.Error.message err)
  | Ok toplevels ->
    let toplevels = transform_program toplevels in
    let stamps = Stamp_counter.create () in
    let module Quote_splice_interpreter : Interpreter_intf.S = struct
      include Noop_interpreter

      let splice
        _
        ~(code : Stag_ir.Typed.Expr.t)
        ~owner
        ~level:_
        ~viewpoint
        ~entry
        ~reflect:_
        =
        match code.desc with
        | Quote { body; viewpoint = code_viewpoint } ->
          let ctx : Stag_eval.Code_instantiate.Ctx.t =
            { stamps
            ; budget = Stag_eval.Budget.create Stag_common.Limits.unlimited
            }
          in
          Or_error.map
            (Stag_eval.Code_instantiate.toplevel_splice
               ctx
               body
               ~owner
               ~code_viewpoint
               ~splice_viewpoint:viewpoint
               ~entry)
            ~f:(fun expr -> expr, Stag_eval.Captures.of_bound [])
        | _ -> Or_error.error_string "expected quote literal in splice"
      ;;
    end
    in
    let interpreter =
      Interpreter.create (module Quote_splice_interpreter) ~stamps
    in
    let checker = Typecheck.create ~stamps ~interpreter () in
    (match Typecheck.typecheck checker ~program:toplevels with
     | Ok checked ->
       print_endline
         (Signature.to_string_hum
            ~crosses_access:checked.crosses_access
            checked.signature)
     | Error failed ->
       List.iter failed.errors ~f:(fun err ->
         printf "ERROR: %s\n" (Typecheck_error.message err)))
;;

let%expect_test "Round 3 #1: Offset and Addr (through) sizedness checks" =
  print_endline
    "=== offset (.y) on nominal record with unsized abstract field ===";
  check
    {|
module type S = sig
  type t
  type r = { x : t; y : int }
end
let bad_nom_offset (p : (module S)) =
  let module M = (val p) in
  let _ : offset[M.r, int] = (.M.y) in
  ()
|};
  print_endline
    "=== offset (.`y) on poly record with unsized abstract field ===";
  check
    {|
module type S = sig
  type t
end
let bad_poly_offset (p : (module S)) =
  let module M = (val p) in
  let _ : offset[{ `x : M.t; `y : int }, int] = (.`y) in
  ()
|};
  print_endline
    "=== &(M.b.*).y on box of record with unsized abstract field ===";
  check
    {|
module type S = sig
  type t
  type r = { x : t; y : int }
  val b : box[r]
end
let bad_addr_field (p : (module S)) =
  let module M = (val p) in
  &(M.b.*).y
|};
  print_endline
    "=== &(M.b.*).`y on box of poly record with unsized abstract field ===";
  check
    {|
module type S = sig
  type t
  val b : box[{ `x : t; `y : int }]
end
let bad_addr_poly_field (p : (module S)) =
  let module M = (val p) in
  &(M.b.*).`y
|};
  print_endline "=== &(M.b.*) on box of unsized abstract type ===";
  check
    {|
module type S = sig
  type t
  val b : box[t]
end
let bad_addr_box (p : (module S)) =
  let module M = (val p) in
  let _ = &(M.b.*) in
  ()
|};
  print_endline
    "=== &(M.p.*).y on ptr of record with unsized abstract field ===";
  check
    {|
module type S = sig
  type t
  type r = { x : t; y : int }
  val p : ptr[r]
end
let bad_addr_ptr_field (pkg : (module S)) =
  let module M = (val pkg) in
  &(M.p.*).y
|};
  [%expect
    {|
    === offset (.y) on nominal record with unsized abstract field ===
    ERROR: The type `M.t` is unsized (contains an abstract type from an unpacked first-class module); wrap it in `box[...]` or `ptr[...]`
    === offset (.`y) on poly record with unsized abstract field ===
    ERROR: The type `M.t` is unsized (contains an abstract type from an unpacked first-class module); wrap it in `box[...]` or `ptr[...]`
    === &(M.b.*).y on box of record with unsized abstract field ===
    ERROR: The type `M.t` is unsized (contains an abstract type from an unpacked first-class module); wrap it in `box[...]` or `ptr[...]`
    === &(M.b.*).`y on box of poly record with unsized abstract field ===
    ERROR: The type `M.t` is unsized (contains an abstract type from an unpacked first-class module); wrap it in `box[...]` or `ptr[...]`
    === &(M.b.*) on box of unsized abstract type ===
    module type S = sig
      type t
      val b : box[t]
    end
    val bad_addr_box : (module S) -> unit

    === &(M.p.*).y on ptr of record with unsized abstract field ===
    ERROR: The type `M.t` is unsized (contains an abstract type from an unpacked first-class module); wrap it in `box[...]` or `ptr[...]`
    |}]
;;

let%expect_test "Round 3 #3: spliced Dynamic_exn_construct preserves argument \
                 modalities"
  =
  let attach_const_to_local_exns toplevels =
    let module S = Stag_syntax.Syntax in
    let const_mode loc : S.Mode_expr.t =
      Stag_common.Located.create ~loc (S.Mode_expr.Atoms [ Const ])
    in
    let rec map_expr (e : S.Expr.t) : S.Expr.t =
      let txt : S.Expr.desc =
        match e.txt with
        | Let (b, ips, args, annot, body, in_) ->
          Let (b, ips, args, annot, map_expr body, map_expr in_)
        | Splice { expr; subs } -> Splice { expr = map_expr expr; subs }
        | Quote body -> Quote (map_expr body)
        | Let_module { name; mty; mod_expr; body; implicit_ } ->
          Let_module
            { name
            ; mty
            ; mod_expr = map_mod_expr mod_expr
            ; body = map_expr body
            ; implicit_
            }
        | other -> other
      in
      { e with txt }
    and map_mod_expr (m : S.Module_expr.t) : S.Module_expr.t =
      let txt : S.Module_expr.desc =
        match m.txt with
        | Struct items -> Struct (List.map items ~f:map_top)
        | other -> other
      in
      { m with txt }
    and map_top (item : S.Toplevel.t) : S.Toplevel.t =
      let txt : S.Toplevel.desc =
        match item.txt with
        | Let (b, ips, args, annot, body) ->
          Let (b, ips, args, annot, map_expr body)
        | Exception (name, args) ->
          let args =
            List.map args ~f:(fun (arg : S.Type_expr.t) ->
              Stag_common.Located.create
                ~loc:arg.loc
                (S.Type_expr.Modality (arg, const_mode arg.loc)))
          in
          Exception (name, args)
        | other -> other
      in
      { item with txt }
    in
    List.map toplevels ~f:map_top
  in
  print_endline "=== spliced local exn with local payload succeeds ===";
  check_with_splices
    {|
let ok_local =
  .~(.<
    let module M = struct
      exception E of box[int]
    end in
    let f (b : box[int] @ local) =
      let _ = M.E b in
      0
    in
    f (stack_ (Box.make 1))
  >.)
|};
  print_endline "=== spliced local exn with @@ const accepts const argument ===";
  check_with_splices
    ~transform_program:attach_const_to_local_exns
    {|
let ok_const =
  let s @ const = "hello" in
  .~(.<
    let module M = struct
      exception E of string
    end in
    let _ = M.E s in
    0
  >.)
|};
  print_endline
    "=== spliced local exn with @@ const rejects non-const argument ===";
  check_with_splices
    ~transform_program:attach_const_to_local_exns
    {|
let bad_nonconst (s : string) =
  .~(.<
    let module M = struct
      exception E of string
    end in
    let _ = M.E s in
    0
  >.)
|};
  [%expect
    {|
    === spliced local exn with local payload succeeds ===
    val ok_local : int

    === spliced local exn with @@ const accepts const argument ===
    val ok_const : int

    === spliced local exn with @@ const rejects non-const argument ===
    ERROR: This is portable, because s is a parameter, which may differ between calls (at test.stag:3:2-9:5), then s is used (at test.stag:3:2-9:5), but must be at most const, because it is held by a field or argument with a modality (at test.stag:7:16-17), then its type turned out to be string, which has pointers, then s is used (at test.stag:7:16-17)
    |}]
;;

let%expect_test "Milestone 3 Phase 1+2: type t : unsized in seals, sigs, \
                 functors, with type"
  =
  print_endline "=== viewpoint-aware seal: sized inside, unsized outside ===";
  check
    {|
module type HIDDEN = sig
  type t : unsized
  val make : unit -> box[t]
end
module M : HIDDEN = struct
  type t = int * int
  let make (_ : unit) =
    let pair : t = (1, 2) in
    Box.make pair
end
let ok_ptr (b : box[M.t]) = &(b.*)
|};
  print_endline "=== outside seal: reading M.t by value rejected ===";
  check
    {|
module type HIDDEN = sig
  type t : unsized
  val make : unit -> box[t]
end
module M : HIDDEN = struct
  type t = int
  let make (_ : unit) = Box.make 1
end
let bad (_ : unit) = (M.make ()).*
|};
  print_endline "=== compound type u = M.t * int outside seal is unsized ===";
  check
    {|
module type HIDDEN = sig
  type t : unsized
end
module M : HIDDEN = struct
  type t = int
end
type u = M.t * int
let bad (b : box[u]) = b.*
|};
  print_endline "=== sig matching: unsized does NOT satisfy sized ===";
  check
    {|
module type UNSIZED_T = sig
  type t : unsized
end
module type SIZED_T = sig
  type t
end
module F (X : UNSIZED_T) : SIZED_T = struct
  type t = X.t
end
|};
  print_endline "=== sig matching: sized satisfies unsized ===";
  check
    {|
module type UNSIZED_T = sig
  type t : unsized
end
module type SIZED_T = sig
  type t
end
module F (X : SIZED_T) : UNSIZED_T = struct
  type t = X.t
end
|};
  print_endline "=== with type strengthens Abstract_unsized to sized ===";
  check
    {|
module type UNSIZED_T = sig
  type t : unsized
  val b : box[t]
end
module M : UNSIZED_T with type t = int = struct
  type t = int
  let b = Box.make 42
end
let ok = M.b.*
|};
  print_endline "=== with type rejects unsized RHS for sized Abstract ===";
  check
    {|
module type UNSIZED_T = sig
  type t : unsized
end
module type SIZED_T = sig
  type t
end
module F (X : UNSIZED_T) (Y : SIZED_T with type t = X.t) = struct
end
|};
  print_endline "=== type t : unsized rejected in struct toplevel ===";
  check {|
type t : unsized
|};
  print_endline "=== type t : unsized rejected in local struct ===";
  check
    {|
let f (_ : unit) =
  let module L = struct
    type t : unsized
  end in
  ()
|};
  [%expect
    {|
    === viewpoint-aware seal: sized inside, unsized outside ===
    module type HIDDEN = sig
      type t : unsized
      val make : unit -> box[t]
    end
    module M : sig
      type t : unsized
      val make : unit -> box[t]
    end
    val ok_ptr : box[M.t] -> box[M.t]

    === outside seal: reading M.t by value rejected ===
    ERROR: The type `M.t` is unsized (contains an abstract type from an unpacked first-class module); wrap it in `box[...]` or `ptr[...]`
    === compound type u = M.t * int outside seal is unsized ===
    ERROR: The type `M.t` is unsized (contains an abstract type from an unpacked first-class module); wrap it in `box[...]` or `ptr[...]`
    === sig matching: unsized does NOT satisfy sized ===
    ERROR: The type t does not match its declaration in the signature
    === sig matching: sized satisfies unsized ===
    module type UNSIZED_T = sig
      type t : unsized
    end
    module type SIZED_T = sig
      type t
    end
    module F (X : sig
      type t
    end) : sig
      type t : unsized
    end

    === with type strengthens Abstract_unsized to sized ===
    module type UNSIZED_T = sig
      type t : unsized
      val b : box[t]
    end
    module M : sig
      type t = int
      val b : box[t]
    end
    val ok : M.t

    === with type rejects unsized RHS for sized Abstract ===
    ERROR: The type t is sized in the signature, so it can't be constrained to an unsized type
    === type t : unsized rejected in struct toplevel ===
    ERROR: The type t cannot be declared `: unsized` in a structure: `type t : unsized` is only allowed in signatures
    === type t : unsized rejected in local struct ===
    ERROR: The type t cannot be declared `: unsized` in a structure: `type t : unsized` is only allowed in signatures
    |}]
;;

let%expect_test "Milestone 3 Phase 1+2: 'a : unsized constraints, generality, \
                 prelude"
  =
  print_endline "=== 'a : unsized and ..'r : unsized in annotations ===";
  check
    {|
let id_ptr (p : ptr['a]) : ptr['a] with 'a : unsized = p
let id_row (p : ptr[{..'r}]) : ptr[{..'r}] with ..'r : unsized = p
|};
  print_endline "=== pointer_free + unsized conflict rejected (both orders) ===";
  check
    {|
module type BAD1 = sig
  val f : ptr['a] -> unit with 'a : pointer_free and 'a : unsized
end
|};
  check
    {|
module type BAD2 = sig
  val f : ptr['a] -> unit with 'a : unsized and 'a : pointer_free
end
|};
  print_endline "=== unbound 'a : unsized rejected ===";
  check
    {|
module type BAD_UNBOUND = sig
  val f : int -> int with 'a : unsized
end
|};
  print_endline "=== Layout_generality: unsized impl satisfies sized sig ===";
  check
    {|
module type SIZED_SIG = sig
  val f : ptr['a] -> ptr['a]
end
module M : SIZED_SIG = struct
  let f (p : ptr['a]) : ptr['a] with 'a : unsized = p
end
|};
  print_endline "=== Layout_generality: sized impl rejected by unsized sig ===";
  check
    {|
module type UNSIZED_SIG = sig
  val f : ptr['a] -> ptr['a] with 'a : unsized
end
module M : UNSIZED_SIG = struct
  let f (p : ptr['a]) : ptr['a] = p
end
|};
  print_endline "=== Stag.Type.expr and Ptr.at / Box.at accept unsized M.t ===";
  check
    {|
module type HIDDEN = sig
  type t : unsized
  val p : ptr[t]
  val b : box[t]
end
module M : HIDDEN = struct
  type t = int
  let p = Ptr.make 1
  let b = Box.make 1
end
let reflect_t (_ : unit) = Stag.Type.expr (type M.t)
let pass_ptr (o : offset[M.t, int]) = Ptr.at M.p o
let pass_box (o : offset[M.t, int]) = Box.at M.b o
|};
  [%expect
    {|
    === 'a : unsized and ..'r : unsized in annotations ===
    val id_ptr : ptr['a] -> ptr['a] with 'a : unsized
    val id_row : ptr[{..'a}] -> ptr[{..'a}] with ..'a : unsized

    === pointer_free + unsized conflict rejected (both orders) ===
    ERROR: This mode is invalid: 'a cannot be both pointer_free and unsized
    ERROR: This mode is invalid: 'a cannot be both pointer_free and unsized
    === unbound 'a : unsized rejected ===
    ERROR: The constrained variable 'a is not in the type
    === Layout_generality: unsized impl satisfies sized sig ===
    module type SIZED_SIG = sig
      val f : ptr['a] -> ptr['a]
    end
    module M : sig
      val f : ptr['a] -> ptr['a]
    end

    === Layout_generality: sized impl rejected by unsized sig ===
    ERROR: The value f has type ptr['a] @ 'm0 -> ptr['a] @ exclave('m0), which is not as general as the type ptr['a] -> ptr['a] with 'a : unsized of the signature
    === Stag.Type.expr and Ptr.at / Box.at accept unsized M.t ===
    module type HIDDEN = sig
      type t : unsized
      val p : ptr[t]
      val b : box[t]
    end
    module M : sig
      type t : unsized
      val p : ptr[t]
      val b : box[t]
    end
    val reflect_t : unit -> Stag.Type_expr.t
    val pass_ptr : offset[M.t, int] -> ptr[int]
    val pass_box : offset[M.t, int] -> box[int]
    |}]
;;

let%expect_test "Milestone 3 Phase 1+2: unsized package vals, &S.x, repacking" =
  print_endline
    "=== (module sig type t ... end) == (module sig type t : unsized ... end) \
     ===";
  check
    {|
module type PKG_IMPLICIT = sig
  type t
  val x : t
  val show : ptr[t] @ read_only -> int
end
module type PKG_EXPLICIT = sig
  type t : unsized
  val x : t
  val show : ptr[t] @ read_only -> int
end
let coerce (p : (module PKG_IMPLICIT)) : (module PKG_EXPLICIT) = p
|};
  print_endline
    "=== nested TPackage allowed when outer declares type t : unsized ===";
  check
    {|
module type NESTED_OK = sig
  type t : unsized
  val inner : (module sig val x : t end)
end
let id (p : (module NESTED_OK)) = p
|};
  print_endline
    "=== &S.x on immutable val is read_only, works on unsized val ===";
  check
    {|
module type UNSIZED_VAL = sig
  type t : unsized
  val x : t
  val show : ptr[t] @ read_only -> int
end
let use_val (p : (module UNSIZED_VAL)) =
  let module S = (val p) in
  S.show (&S.x)
|};
  print_endline
    "=== writing through &S.x on immutable val rejected (read_only) ===";
  check
    {|
module type IMMUT_INT = sig
  val x : int
end
let bad_write (p : (module IMMUT_INT)) =
  let module S = (val p) in
  let ptr_x = &S.x in
  ptr_x.* <- 2
|};
  print_endline
    "=== &S.x on val mut works on unsized val mut; S.x <- rejected ===";
  check
    {|
module type UNSIZED_MUT = sig
  type t : unsized
  val mut x : t
  val bump : ptr[t] -> unit
end
let ok_mut (p : (module UNSIZED_MUT)) =
  let module S = (val p) in
  S.bump (&S.x)
|};
  check
    {|
module type UNSIZED_MUT = sig
  type t : unsized
  val mut x : t
  val make : unit -> box[t]
end
let bad_set (p : (module UNSIZED_MUT)) =
  let module S = (val p) in
  S.x <- (S.make ()).*
|};
  print_endline "=== &S.x.f on unsized record rejected ===";
  check
    {|
module type UNSIZED_REC = sig
  type t : unsized
  type r = { a : t; b : int }
  val x : r
end
let bad_field (p : (module UNSIZED_REC)) =
  let module S = (val p) in
  let _ = &S.x.b in
  ()
|};
  print_endline "=== repacking unsized val -> val and val mut -> val mut ok ===";
  check
    {|
module type UNSIZED_VAL = sig
  type t : unsized
  val x : t
end
module type UNSIZED_MUT = sig
  type t : unsized
  val mut x : t
end
let repack_val (p : (module UNSIZED_VAL)) : (module UNSIZED_VAL) =
  let module S = (val p) in
  (module S : UNSIZED_VAL)
let repack_mut (p : (module UNSIZED_MUT)) : (module UNSIZED_MUT) =
  let module S = (val p) in
  (module S : UNSIZED_MUT)
|};
  print_endline "=== repacking unsized val mut -> immutable val rejected ===";
  check
    {|
module type UNSIZED_VAL = sig
  type t : unsized
  val x : t
end
module type UNSIZED_MUT = sig
  type t : unsized
  val mut x : t
end
let bad_snapshot (p : (module UNSIZED_MUT)) : (module UNSIZED_VAL) =
  let module S = (val p) in
  (module S : UNSIZED_VAL)
|};
  print_endline "=== reading unsized S.x by value rejected ===";
  check
    {|
module type UNSIZED_VAL = sig
  type t : unsized
  val x : t
end
let bad_read (p : (module UNSIZED_VAL)) =
  let module S = (val p) in
  let _ = S.x in
  ()
|};
  [%expect
    {|
    === (module sig type t ... end) == (module sig type t : unsized ... end) ===
    module type PKG_IMPLICIT = sig
      type t
      val x : t
      val show : ptr[t] @ read_only -> int
    end
    module type PKG_EXPLICIT = sig
      type t : unsized
      val x : t
      val show : ptr[t] @ read_only -> int
    end
    val coerce : (module PKG_IMPLICIT) -> (module PKG_EXPLICIT)

    === nested TPackage allowed when outer declares type t : unsized ===
    module type NESTED_OK = sig
      type t : unsized
      val inner : (module sig val x : t end)
    end
    val id : (module NESTED_OK) -> (module NESTED_OK)

    === &S.x on immutable val is read_only, works on unsized val ===
    module type UNSIZED_VAL = sig
      type t : unsized
      val x : t
      val show : ptr[t] @ read_only -> int
    end
    val use_val : (module UNSIZED_VAL) -> int

    === writing through &S.x on immutable val rejected (read_only) ===
    ERROR: This is read_only, because it is the address of package field S.x (at test.stag:7:14-18), then it is the address of S.x (at test.stag:7:14-18), then ptr_x is used (at test.stag:8:2-7), then it is read from a pointer's cell, which may hold it (at test.stag:8:2-9), then it is dereferenced (at test.stag:8:2-9), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at test.stag:8:2-9)
    === &S.x on val mut works on unsized val mut; S.x <- rejected ===
    module type UNSIZED_MUT = sig
      type t : unsized
      val mut x : t
      val bump : ptr[t] -> unit
    end
    val ok_mut : (module UNSIZED_MUT) -> unit

    ERROR: The type `S.t` is unsized (contains an abstract type from an unpacked first-class module); wrap it in `box[...]` or `ptr[...]`
    ERROR: The type `S.t` is unsized (contains an abstract type from an unpacked first-class module); wrap it in `box[...]` or `ptr[...]`
    === &S.x.f on unsized record rejected ===
    ERROR: The type `S.t` is unsized (contains an abstract type from an unpacked first-class module); wrap it in `box[...]` or `ptr[...]`
    === repacking unsized val -> val and val mut -> val mut ok ===
    module type UNSIZED_VAL = sig
      type t : unsized
      val x : t
    end
    module type UNSIZED_MUT = sig
      type t : unsized
      val mut x : t
    end
    val repack_val : (module UNSIZED_VAL) -> (module UNSIZED_VAL)
    val repack_mut : (module UNSIZED_MUT) -> (module UNSIZED_MUT)

    === repacking unsized val mut -> immutable val rejected ===
    ERROR: The type `S.t` is unsized (contains an abstract type from an unpacked first-class module); wrap it in `box[...]` or `ptr[...]`
    === reading unsized S.x by value rejected ===
    ERROR: The type `S.t` is unsized (contains an abstract type from an unpacked first-class module); wrap it in `box[...]` or `ptr[...]`
    |}]
;;

let%expect_test "M3 audit: local/regional &M.x locality escape vs crossing vs \
                 val mut"
  =
  print_endline
    "=== &M.x on local package with non-crossing box[int] rejected ===";
  check
    {|
module type BOX_VAL = sig
  val x : box[int]
end
let bad_local_box (p : (module BOX_VAL) @ local) =
  let module M = (val p) in
  let q = &M.x in
  q.*
|};
  print_endline "=== &M.x on local package with unsized val rejected ===";
  check
    {|
module type UNSIZED_VAL = sig
  type t : unsized
  val x : t
  val show : ptr[t] @ local read_only -> int
end
let bad_local_unsized (p : (module UNSIZED_VAL) @ local) =
  let module M = (val p) in
  M.show (&M.x)
|};
  print_endline
    "=== &M.x on local package with crossing int allowed (ptr stays local) ===";
  check
    {|
module type INT_VAL = sig
  val x : int
end
let ok_local_int (p : (module INT_VAL) @ local) =
  let module M = (val p) in
  (&M.x).*
|};
  print_endline "=== &M.x on local package with crossing int cannot escape ===";
  check
    {|
module type INT_VAL = sig
  val x : int
end
let bad_escape_int (p : (module INT_VAL) @ local) : ptr[int] @ global read_only =
  let module M = (val p) in
  &M.x
|};
  print_endline "=== &M.x on local package with val mut allowed ===";
  check
    {|
module type UNSIZED_MUT = sig
  type t : unsized
  val mut x : t
  val show : ptr[t] @ local read_only -> int
end
let ok_local_mut (p : (module UNSIZED_MUT) @ local) =
  let module M = (val p) in
  M.show (&M.x)
|};
  [%expect
    {|
    === &M.x on local package with non-crossing box[int] rejected ===
    ERROR: This is regional, because it is annotated local (at test.stag:5:42-47), then p is passed to the function (at test.stag:6:2-8:5), then p is used (at test.stag:6:22-23), then M.x is used (at test.stag:7:10-14), but must be at most global, because the address of immutable package field M.x yields a pointer whose cell is global (at test.stag:7:10-14)
    === &M.x on local package with unsized val rejected ===
    ERROR: This is regional, because it is annotated local (at test.stag:7:50-55), then p is passed to the function (at test.stag:8:2-9:15), then p is used (at test.stag:8:22-23), then M.x is used (at test.stag:9:9-15), but must be at most global, because the address of immutable package field M.x yields a pointer whose cell is global (at test.stag:9:9-15)
    === &M.x on local package with crossing int allowed (ptr stays local) ===
    module type INT_VAL = sig
      val x : int
    end
    val ok_local_int : (module INT_VAL) @ local -> int

    === &M.x on local package with crossing int cannot escape ===
    ERROR: This is local, because it is annotated local (at test.stag:5:43-48), then p is passed to the function (at test.stag:6:2-7:6), then p is used (at test.stag:6:22-23), then M.x is used (at test.stag:7:2-6), then it is the address of package field M.x (at test.stag:7:2-6), then it is the address of M.x (at test.stag:7:2-6), then the function returns it (at test.stag:6:17-24), but must be at most global, because it is annotated global (at test.stag:5:63-79)
    === &M.x on local package with val mut allowed ===
    module type UNSIZED_MUT = sig
      type t : unsized
      val mut x : t
      val show : ptr[t] @ local read_only -> int
    end
    val ok_local_mut : (module UNSIZED_MUT) @ local -> int
    |}]
;;

let%expect_test "M3 audit: nested TPackage type aliases and abstract types" =
  print_endline
    "=== nested TPackage with type u = t and val f : u -> int rejected ===";
  check
    {|
module type NESTED_ALIAS_ARROW = sig
  type t
  val inner : (module sig
    type u = t
    val f : u -> int
  end)
end
let f (x : (module NESTED_ALIAS_ARROW)) = x
|};
  print_endline
    "=== nested TPackage with own abstract u and val f : u -> int rejected ===";
  check
    {|
module type NESTED_INNER_ABSTRACT_ARROW = sig
  val inner : (module sig
    type u
    val f : u -> int
  end)
end
let f (x : (module NESTED_INNER_ABSTRACT_ARROW)) = x
|};
  print_endline "=== nested TPackage with type u = t and val x : u allowed ===";
  check
    {|
module type NESTED_ALIAS_VAL = sig
  type t : unsized
  val inner : (module sig
    type u = t
    val x : u
  end)
end
let f (x : (module NESTED_ALIAS_VAL)) = x
|};
  [%expect
    {|
    === nested TPackage with type u = t and val f : u -> int rejected ===
    ERROR: The value `f` of type `t -> int` in a first-class module package has an abstract unsized type; wrap it in `box[...]` or `ptr[...]`, or expose its definition with `with type ... = ...`
    === nested TPackage with own abstract u and val f : u -> int rejected ===
    ERROR: The value `f` of type `u -> int` in a first-class module package has an abstract unsized type; wrap it in `box[...]` or `ptr[...]`, or expose its definition with `with type ... = ...`
    === nested TPackage with type u = t and val x : u allowed ===
    module type NESTED_ALIAS_VAL = sig
      type t : unsized
      val inner : (module sig type u = t val x : t end)
    end
    val f : (module NESTED_ALIAS_VAL) -> (module NESTED_ALIAS_VAL)
    |}]
;;

let%expect_test "M3 audit: sig matching, with module, and local module sealing \
                 of unsized types"
  =
  print_endline
    "=== match_compiled_sig rejects sig type t = U.t end against sig type t \
     end ===";
  check
    {|
module type SIZED_PARAM = sig
  type t
end
module F (X : SIZED_PARAM) = struct
  type r = X.t
end
module G (U : sig type t : unsized end) (M : sig type t = U.t end) = struct
  module R = F (M)
end
|};
  print_endline
    "=== S with module X = M rejects M with type t : unsized (underlying int) \
     ===";
  check
    {|
module M : sig
  type t : unsized
end = struct
  type t = int
end
module type OUTER_SIZED = sig
  module X : sig
    type t
  end
end
module type BAD_WITH = OUTER_SIZED with module X = M
|};
  print_endline
    "=== let module L : sig type t end = M rejects M with type t : unsized ===";
  check
    {|
module M : sig
  type t : unsized
end = struct
  type t = int
end
let bad_local (_ : unit) =
  let module L : sig type t end = M in
  ()
|};
  print_endline "=== concrete parameterized local module seal stays sized ===";
  check
    {|
let ok_param_local (_ : unit) =
  let module M : sig
    type t['a]
    val make : 'a -> t['a]
    val get : t['a] -> 'a
  end = struct
    type t['a] = 'a
    let make x = x
    let get x = x
  end in
  let v : M.t[int] = M.make 42 in
  M.get v
|};
  [%expect
    {|
    === match_compiled_sig rejects sig type t = U.t end against sig type t end ===
    ERROR: The argument for the parameter X of F does not match its signature: The type t does not match its declaration in the signature
    === S with module X = M rejects M with type t : unsized (underlying int) ===
    ERROR: The type t does not match its declaration in the signature
    === let module L : sig type t end = M rejects M with type t : unsized ===
    ERROR: The type t does not match its declaration in the signature
    === concrete parameterized local module seal stays sized ===
    val ok_param_local : unit -> int
    |}]
;;

let%expect_test "M3 audit: unsized exceptions, package exn inner arrow, and \
                 polymorphic recursion"
  =
  print_endline "=== regular sig exception with unsized payload rejected ===";
  check
    {|
module type EXN_SIG = sig
  type t : unsized
  exception E of t
end
|};
  print_endline "=== toplevel exception with unsized payload rejected ===";
  check
    {|
module U : sig
  type t : unsized
end = struct
  type t = int
end
exception E of U.t
|};
  print_endline "=== local struct exception with unsized payload rejected ===";
  check
    {|
module U : sig
  type t : unsized
end = struct
  type t = int
end
let f (_ : unit) =
  let module L = struct
    exception E of U.t
  end in
  ()
|};
  print_endline "=== package exception E of box[t -> int] rejected ===";
  check
    {|
module type PKG_EXN_ARROW = sig
  type t
  exception E of box[t -> int]
end
let f (x : (module PKG_EXN_ARROW)) = x
|};
  print_endline
    "=== package polymorphic recursion reaching unsized arrow rejected ===";
  check
    {|
module type PKG_POLY_REC_BAD = sig
  type t
  type bad['a] = Leaf of ('a -> int) | Node of box[bad[t]]
  val x : box[bad[int]]
end
let f (x : (module PKG_POLY_REC_BAD)) = x
|};
  print_endline "=== package polymorphic recursion staying sized allowed ===";
  check
    {|
module type PKG_POLY_REC_OK = sig
  type t
  type ok['a] = Leaf of ('a -> int) | Node of box[ok[box['a]]]
  val x : box[ok[int]]
end
let f (x : (module PKG_POLY_REC_OK)) = x
|};
  [%expect
    {|
    === regular sig exception with unsized payload rejected ===
    ERROR: The type `#self0.t` is unsized (contains an abstract type from an unpacked first-class module); wrap it in `box[...]` or `ptr[...]`
    === toplevel exception with unsized payload rejected ===
    ERROR: The type `U.t` is unsized (contains an abstract type from an unpacked first-class module); wrap it in `box[...]` or `ptr[...]`
    === local struct exception with unsized payload rejected ===
    ERROR: The type `U.t` is unsized (contains an abstract type from an unpacked first-class module); wrap it in `box[...]` or `ptr[...]`
    === package exception E of box[t -> int] rejected ===
    ERROR: The exception `E` of type `box[t -> int]` in a first-class module package has an abstract unsized type; wrap it in `box[...]` or `ptr[...]`, or expose its definition with `with type ... = ...`
    === package polymorphic recursion reaching unsized arrow rejected ===
    ERROR: The value `x` of type `box[bad[int]]` in a first-class module package has an abstract unsized type; wrap it in `box[...]` or `ptr[...]`, or expose its definition with `with type ... = ...`
    === package polymorphic recursion staying sized allowed ===
    module type PKG_POLY_REC_OK = sig
      type t
      type ok['a] = Leaf of ('a -> int) | Node of box[ok[box['a]]]
      val x : box[ok[int]]
    end
    val f : (module PKG_POLY_REC_OK) -> (module PKG_POLY_REC_OK)
    |}]
;;

let%expect_test "M3 audit: repacking toplevel unsized val mut vs quoted \
                 immutable toplevel unsized val"
  =
  print_endline
    "=== packing toplevel unsized val mut into immutable val rejected ===";
  check
    {|
module M : sig
  type t : unsized
  val mut x : t
end = struct
  type t = int
  let mut x = 1
end
module type IMMUT_PKG = sig
  type t : unsized
  val x : t
end
let bad_pack (_ : unit) : (module IMMUT_PKG) = (module M : IMMUT_PKG)
|};
  print_endline
    "=== quoted & spliced pack of immutable toplevel unsized val allowed ===";
  check_with_splices
    {|
module M : sig
  type t : unsized
  val x : t
end = struct
  type t = int
  let x = 1
end
module type IMMUT_PKG = sig
  type t : unsized
  val x : t
end
let p : (module IMMUT_PKG) = .~( .<(module M : IMMUT_PKG)>. )
|};
  [%expect
    {|
    === packing toplevel unsized val mut into immutable val rejected ===
    ERROR: The type `M.t` is unsized (contains an abstract type from an unpacked first-class module); wrap it in `box[...]` or `ptr[...]`
    === quoted & spliced pack of immutable toplevel unsized val allowed ===
    module M : sig
      type t : unsized
      val x : t
    end
    module type IMMUT_PKG = sig
      type t : unsized
      val x : t
    end
    val p : (module IMMUT_PKG)
    |}]
;;

let%expect_test "M3 audit: function_type rejects unsized-annotated var forced \
                 sized"
  =
  print_endline "=== returning unsized 'a by value rejected ===";
  check {|
let bad_ret (p : ptr['a]) : 'a with 'a : unsized = p.*
|};
  print_endline "=== taking unsized 'a by value rejected ===";
  check {|
let bad_arg (x : 'a) : unit with 'a : unsized = ()
|};
  print_endline "=== ptr['a] -> ptr['a] with 'a : unsized allowed ===";
  check {|
let ok_ptr (p : ptr['a]) : ptr['a] with 'a : unsized = p
|};
  [%expect
    {|
    === returning unsized 'a by value rejected ===
    ERROR: This mode is invalid: 'a is already constrained to be sized
    === taking unsized 'a by value rejected ===
    ERROR: This mode is invalid: 'a is already constrained to be sized
    === ptr['a] -> ptr['a] with 'a : unsized allowed ===
    val ok_ptr : ptr['a] -> ptr['a] with 'a : unsized
    |}]
;;

let%expect_test "Round 2 audit: nested module type in package, forward sneaky \
                 type, and with module = local unpacked package"
  =
  print_endline
    "=== nested module type in package rejects unsized arrow value ===";
  check
    {|
module type OUTER_BAD_FN = sig
  module type INNER = sig
    type u
    val x : u
    val f : u -> int
  end
end
let use_outer (p : (module OUTER_BAD_FN)) = p
|};
  print_endline
    "=== nested module type in package rejects unsized exception ===";
  check
    {|
module type OUTER_BAD_EXN = sig
  module type INNER = sig
    type u
    val x : u
    exception E of u
  end
end
let use_outer (p : (module OUTER_BAD_EXN)) = p
|};
  print_endline
    "=== valid nested module type in package marks val unsized matching direct \
     elaboration ===";
  check
    {|
module type DIRECT_INNER = sig
  type u
  val x : u
end
module type OUTER_OK = sig
  module type INNER = sig
    type u
    val x : u
  end
end
let roundtrip (p : (module OUTER_OK)) : (module DIRECT_INNER) =
  let module O = (val p) in
  let q : (module O.INNER) =
    (module struct
      type u = int
      let x = 42
    end : O.INNER)
  in
  q
module type WRAPPER = sig
  val p : (module OUTER_OK)
end
let use_wrapper (w : (module WRAPPER)) = w
|};
  print_endline
    "=== forward-referenced sneaky type inside box in package rejected ===";
  check
    {|
module type S = sig
  type t
  val x : box[sneaky[t]]
end
type u = (module S)
type sneaky['a] = Sneaky of ('a -> int)
|};
  print_endline
    "=== with module = local unpacked package with unsized type rejected ===";
  check
    {|
module type INNER_UNSIZED = sig
  type t : unsized
end
module type OUTER_SIZED = sig
  module X : sig
    type t
  end
  val f : X.t -> int
end
let bad_with_mod (p : (module INNER_UNSIZED)) =
  let module M = (val p) in
  let g (_ : (module OUTER_SIZED with module X = M)) = () in
  ()
|};
  [%expect
    {|
    === nested module type in package rejects unsized arrow value ===
    ERROR: The value `f` of type `u -> int` in a first-class module package has an abstract unsized type; wrap it in `box[...]` or `ptr[...]`, or expose its definition with `with type ... = ...`
    === nested module type in package rejects unsized exception ===
    ERROR: The exception `E` of type `u` in a first-class module package has an abstract unsized type; wrap it in `box[...]` or `ptr[...]`, or expose its definition with `with type ... = ...`
    === valid nested module type in package marks val unsized matching direct elaboration ===
    module type DIRECT_INNER = sig
      type u
      val x : u
    end
    module type OUTER_OK = sig
      module type INNER = sig
        type u
        val x : u
      end
    end
    val roundtrip : (module OUTER_OK) -> (module DIRECT_INNER)
    module type WRAPPER = sig
      val p : (module OUTER_OK)
    end
    val use_wrapper : (module WRAPPER) -> (module WRAPPER)

    === forward-referenced sneaky type inside box in package rejected ===
    ERROR: The value `x` of type `box[sneaky[t]]` in a first-class module package has an abstract unsized type; wrap it in `box[...]` or `ptr[...]`, or expose its definition with `with type ... = ...`
    === with module = local unpacked package with unsized type rejected ===
    ERROR: The type t does not match its declaration in the signature
    |}]
;;

let%expect_test "Round 3 audit: recursive unsized package type, local \
                 submodule alias in with module, and inline Include shadowing"
  =
  print_endline
    "=== recursive type containing unsized package (val x : u) does not \
     stack-overflow ===";
  check {|
type u = U of (module sig
  type t : unsized
  val x : u
end)
|};
  print_endline
    "=== recursive type containing unsized package (val x : box[u]) does not \
     stack-overflow ===";
  check {|
type u = U of (module sig
  type t : unsized
  val x : box[u]
end)
|};
  print_endline
    "=== with module = local module aliasing unpacked package in submodule \
     rejected ===";
  check
    {|
module type INNER_UNSIZED = sig
  type t : unsized
end
module type OUTER_SUB_SIZED = sig
  module X : sig
    module Sub : sig
      type t
    end
  end
  val f : X.Sub.t -> int
end
let bad_sub_alias (p : (module INNER_UNSIZED)) =
  let module M = (val p) in
  let module N = struct
    module Sub = M
  end in
  let g (_ : (module OUTER_SUB_SIZED with module X = N)) = () in
  ()
|};
  print_endline
    "=== with module = chained local submodule alias to unpacked package \
     rejected ===";
  check
    {|
module type INNER_UNSIZED = sig
  type t : unsized
end
module type OUTER_DEEP_SIZED = sig
  module X : sig
    module Mid : sig
      module Leaf : sig
        type t
      end
    end
  end
  val f : X.Mid.Leaf.t -> int
end
let bad_deep_alias (p : (module INNER_UNSIZED)) =
  let module M = (val p) in
  let module Inner = struct
    module Leaf = M
  end in
  let module Outer = struct
    module Mid = Inner
  end in
  let g (_ : (module OUTER_DEEP_SIZED with module X = Outer)) = () in
  ()
|};
  print_endline
    "=== inline Include (Sig ...) shadows outer type inside package signature \
     ===";
  check
    {|
module type OUTER_INCLUDE_SHADOW_BAD = sig
  type t = int
  val p : (module sig
    include sig
      type t
    end
    val f : t -> int
  end)
end
|};
  print_endline
    "=== inline Include (Sig ...) shadows outer type inside valid package \
     signature ===";
  check
    {|
module type OUTER_INCLUDE_SHADOW_OK = sig
  type t = int
  val p : (module sig
    include sig
      type t
    end
    val x : box[t]
  end)
end
|};
  [%expect
    {|
    === recursive type containing unsized package (val x : u) does not stack-overflow ===
    type u = U of (module sig type t val x : u end)

    === recursive type containing unsized package (val x : box[u]) does not stack-overflow ===
    type u = U of (module sig type t val x : box[u] end)

    === with module = local module aliasing unpacked package in submodule rejected ===
    ERROR: The type t does not match its declaration in the signature
    === with module = chained local submodule alias to unpacked package rejected ===
    ERROR: The type t does not match its declaration in the signature
    === inline Include (Sig ...) shadows outer type inside package signature ===
    ERROR: The value `f` of type `t -> int` in a first-class module package has an abstract unsized type; wrap it in `box[...]` or `ptr[...]`, or expose its definition with `with type ... = ...`
    === inline Include (Sig ...) shadows outer type inside valid package signature ===
    module type OUTER_INCLUDE_SHADOW_OK = sig
      type t = int
      val p : (module sig type t val x : box[t] end)
    end
    |}]
;;

let%expect_test "Round 4 audit: static decl checking clears local_lookup and \
                 resolve_segments uses entry.local"
  =
  print_endline
    "=== forward-referenced static type cannot capture local module M ===";
  check
    {|
module M : sig
  type t
end = struct
  type t = string
end

let spoof (_ : unit) =
  let module M = struct
    type t = int
  end in
  let _ : (module sig
    type u
    val x : box[fwd]
  end) -> unit = fun _ -> ()
  in
  ()

type fwd = F of M.t

let forged : fwd = F 42
|};
  print_endline
    "=== local module with submodule alias to unpacked package aliased in \
     package sig rejects unsized arrow ===";
  check
    {|
module type INNER_UNSIZED = sig
  type t : unsized
end
let bad_alias_in_sig (p : (module INNER_UNSIZED)) =
  let module M = (val p) in
  let module N = struct
    module Sub = M
  end in
  let _ : (module sig
    module A = N
    val f : A.Sub.t -> int
  end) -> unit = fun _ -> ()
  in
  ()
|};
  print_endline
    "=== local module aliased in package sig reports unbound missing type ===";
  check
    {|
module type INNER_UNSIZED = sig
  type t : unsized
end
let bad_missing_type (p : (module INNER_UNSIZED)) =
  let module M = (val p) in
  let module N = struct
    module Sub = M
  end in
  let _ : (module sig
    module A = N
    val f : A.Sub.nonexistent -> int
  end) -> unit = fun _ -> ()
  in
  ()
|};
  [%expect
    {|
    === forward-referenced static type cannot capture local module M ===
    ERROR: This expression has type int but an expression was expected of type M.t
    === local module with submodule alias to unpacked package aliased in package sig rejects unsized arrow ===
    ERROR: The value `f` of type `M.t -> int` in a first-class module package has an abstract unsized type; wrap it in `box[...]` or `ptr[...]`, or expose its definition with `with type ... = ...`
    === local module aliased in package sig reports unbound missing type ===
    ERROR: Unbound type A.Sub.nonexistent
    |}]
;;

let%expect_test "Round 5 audit: compile_named and compile_seal never inherit \
                 caller local_lookup"
  =
  print_endline
    "=== static module type S forced inside shadowing local module M cannot \
     capture local M ===";
  check
    {|
module M : sig
  type t
end = struct
  type t = string
end

let trigger (_ : unit) = spoof ()

module type S = sig
  val x : M.t
end

let spoof (_ : unit) =
  let module M = struct
    type t = int
  end in
  let _ : (module S) -> unit = fun _ -> () in
  ()

let forged : (module S) =
  (module struct
    let x = 42
  end : S)
|};
  print_endline
    "=== static sealed module forced inside shadowing local module M cannot \
     capture local M ===";
  check
    {|
module M : sig
  type t
  val v : t
end = struct
  type t = string
  let v = "ok"
end

module F (X : sig end) : sig
  type u = M.t
  val x : M.t
end = struct
  type u = M.t
  let x = M.v
end

module Arg = struct end

let trigger (_ : unit) = spoof ()

module Sealed = F (Arg)

let spoof (_ : unit) =
  let module M = struct
    type t = int
  end in
  let _ : (module sig
    module A = Sealed
    val y : A.u
  end) -> unit = fun _ -> ()
  in
  ()

let forged : int = Sealed.x
|};
  print_endline
    "=== static sealed module forced inside shadowing local module M resolves \
     to top-level M.t ===";
  check
    {|
module M : sig
  type t
  val v : t
end = struct
  type t = string
  let v = "ok"
end

module F (X : sig end) : sig
  type u = M.t
  val x : M.t
end = struct
  type u = M.t
  let x = M.v
end

module Arg = struct end

let trigger (_ : unit) = spoof ()

module Sealed = F (Arg)

let spoof (_ : unit) =
  let module M = struct
    type t = int
  end in
  let _ : (module sig
    module A = Sealed
    val y : A.u
  end) -> unit = fun _ -> ()
  in
  ()

let ok : M.t = Sealed.x
|};
  [%expect
    {|
    === static module type S forced inside shadowing local module M cannot capture local M ===
    ERROR: This expression has type int but an expression was expected of type M.t
    === static sealed module forced inside shadowing local module M cannot capture local M ===
    ERROR: This expression has type M.t but an expression was expected of type int
    === static sealed module forced inside shadowing local module M resolves to top-level M.t ===
    module M : sig
      type t
      val v : t
    end
    module F (X : sig end) : sig
      type u = M.t
      val x : M.t
    end
    module Arg : sig end
    val trigger : unit -> unit
    module Sealed = F(Arg)
    val spoof : unit -> unit
    val ok : M.t
    |}]
;;
