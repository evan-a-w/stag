open! Import

let show source =
  match Mode_helpers.signature source with
  | Ok signature -> print_string signature
  | Error errors -> List.iter errors ~f:print_endline
;;

let%expect_test "a pointer-free signature variable crosses locality" =
  show
    {|
module B : sig
  val id2 : 'a @ local -> 'a with 'a : pointer_free
end = struct
  let id2 (x : 'a @ local) : 'a = x
end
module C : sig
  val id2 : 'a @ local -> 'a with 'a : pointer_free
end = struct
  let id2 x = x
end
module D : sig
  val pair : ('a * 'b) @ local -> 'a * 'b with 'a : pointer_free and 'b : pointer_free
end = struct
  let pair x = x
end
let kept (x : int @ local) = B.id2 x
|};
  [%expect
    {|
    module B : sig
      val id2 : 'a @ local -> 'a with 'a : pointer_free
    end
    module C : sig
      val id2 : 'a @ local -> 'a with 'a : pointer_free
    end
    module D : sig
      val pair : 'a * 'b @ local -> 'a * 'b with 'a : pointer_free and 'b : pointer_free
    end
    val kept : int @ 'm0 -> int @ _ with local <= 'm0
    |}]
;;

let%expect_test "a signature variable not annotated pointer-free doesn't cross" =
  show
    {|
module B : sig
  val id2 : 'a @ local -> 'a
end = struct
  let id2 x = x
end
|};
  show
    {|
module C : sig
  val pair : ('a * 'b) @ local -> 'a * 'b with 'a : pointer_free
end = struct
  let pair x = x
end
|};
  show
    {|
module E : sig
  val id2 : 'a @ local -> 'a
end = struct
  let id2 : 'a @ local -> 'a with 'a : pointer_free = fun x -> x
end
|};
  show
    {|
module B : sig
  val id2 : 'a @ local -> 'a with 'a : pointer_free
end = struct
  let id2 (x : 'a @ local) : 'a = x
end
let leak = B.id2 (Ptr.make 1)
|};
  [%expect
    {|
    The value id2 has type 'a -> 'a, which is not as general as the type 'a @ local -> 'a of the signature
    The value pair has type 'a -> 'a, which is not as general as the type 'a * 'b @ local -> 'a * 'b with 'a : pointer_free of the signature
    The value id2 has type 'a @ local -> 'a with 'a : pointer_free, which is not as general as the type 'a @ local -> 'a of the signature
    This type has pointers, because its type turned out to be ptr['_a], which has pointers (at t.stag:7:17-29), but must be pointer-free, because it is annotated 'a : pointer_free (at t.stag:3:12-51)
    |}]
;;

let%expect_test "a module type is expanded once, however often it is included" =
  let source n =
    "module type A0 = sig val x : int end\n"
    ^ String.concat
        (List.init n ~f:(fun i ->
           sprintf
             "module type A%d = sig include A%d include A%d end\n"
             (i + 1)
             i
             i))
    ^ sprintf "module M : A%d = struct let x = 1 end\nlet y = M.x\n" n
  in
  print_s
    [%message
      ""
        ~growth:
          (Work.Private.growth ~net_of:1 ~small:5 ~large:20 (fun n ->
             snd
               (Work.Private.measure (fun () ->
                  assert (Result.is_ok (Mode_helpers.checked (source n))))))
           : Work.Private.Growth.t String.Map.t)];
  [%expect
    {|
    (growth
     ((allocated_words Linear) (syntax.format Linear)
      (typecheck.module_types Linear)))
    |}]
;;

let%expect_test "a module or module type nested beside an [include] is \
                 elaborated once"
  =
  let nested ~item n =
    "module type E = sig type e end\nmodule type T = "
    ^ String.concat (List.init n ~f:(fun _ -> "sig include E " ^ item ^ " "))
    ^ "sig type t end"
    ^ String.concat (List.init n ~f:(fun _ -> " end"))
    ^ "\n"
  in
  let growth source =
    Work.Private.growth ~net_of:1 ~small:5 ~large:20 (fun n ->
      snd
        (Work.Private.measure (fun () ->
           assert (Result.is_ok (Mode_helpers.checked (source n))))))
  in
  print_s
    [%message
      ""
        ~modules:
          (growth (nested ~item:"module M :")
           : Work.Private.Growth.t String.Map.t)
        ~module_types:
          (growth (nested ~item:"module type K =")
           : Work.Private.Growth.t String.Map.t)];
  [%expect
    {|
    ((modules
      ((allocated_words Linear) (syntax.format Linear)
       (typecheck.module_types Linear)))
     (module_types
      ((allocated_words Linear) (syntax.format Linear)
       (typecheck.module_types Linear))))
    |}]
;;

let%expect_test "a module or module type an [include] reaches is elaborated \
                 once"
  =
  (* Each level wraps the next: [before ^ inner ^ after]. *)
  let nested ~prelude ~base ~before ~after n =
    prelude
    ^ "module type T = "
    ^ String.concat (List.init n ~f:(fun _ -> before))
    ^ base
    ^ String.concat (List.init n ~f:(fun _ -> after))
    ^ "\n"
  in
  let growth source =
    Work.Private.growth ~net_of:1 ~small:5 ~large:20 (fun n ->
      snd
        (Work.Private.measure (fun () ->
           assert (Result.is_ok (Mode_helpers.checked (source n))))))
  in
  print_s
    [%message
      ""
        ~with_type_of_module:
          (growth
             (nested
                ~prelude:"module type S = sig type t end\n"
                ~base:"sig type x end"
                ~before:"sig type x module M : "
                ~after:" include S with type t = M.x end")
           : Work.Private.Growth.t String.Map.t)
        ~module_type_of_module:
          (growth
             (nested
                ~prelude:""
                ~base:"sig type x end"
                ~before:"sig type x module M : "
                ~after:" module type K = sig type t = M.x end include K end")
           : Work.Private.Growth.t String.Map.t)
        ~module_type_in_module:
          (growth
             (nested
                ~prelude:""
                ~base:"sig module type K = sig type t end end"
                ~before:"sig module type K = sig type t end module M : "
                ~after:" include M.K end")
           : Work.Private.Growth.t String.Map.t)
        ~with_module:
          (growth
             (nested
                ~prelude:"module type R = sig module N : sig type t end end\n"
                ~base:"sig type t end"
                ~before:"sig type t module M : "
                ~after:" include R with module N = M end")
           : Work.Private.Growth.t String.Map.t)];
  [%expect
    {|
    ((with_type_of_module
      ((allocated_words Linear) (syntax.format Linear)
       (typecheck.module_types Linear)))
     (module_type_of_module
      ((allocated_words Linear) (syntax.format Linear)
       (typecheck.module_types Linear)))
     (module_type_in_module
      ((allocated_words Linear) (syntax.format Linear)
       (typecheck.module_types Linear)))
     (with_module
      ((allocated_words Linear) (syntax.format Linear)
       (typecheck.module_types Linear))))
    |}]
;;

let%expect_test "what an [include] elaborates sees the types declared before it"
  =
  (* [S] is elaborated once, by the [include]: it sees [a], declared before. *)
  show
    {|
module M : sig
  type a
  module type S = sig type t val y : a end
  include S
  module N : S
end = struct
  type a = int
  module type S = sig type t val y : a end
  type t = int
  let y = 1
  module N = struct type t = int let y = 2 end
end
let n : string = M.N.y
|};
  [%expect
    {| This expression has type M.a but an expression was expected of type string |}];
  (* A type before an [include] sees the types it includes. *)
  show
    {|
module type S = sig type u = t include sig type t end end
module M : S = struct type t = int type u = t end
let x : M.u -> M.t = fun x -> x
|};
  [%expect
    {|
    module type S = sig
      type u = t
      type t
    end
    module M : sig
      type u = t
      type t
    end
    val x : M.u -> M.t
    |}];
  (* [b] is declared after the [include] elaborating [S]: an error, not [y]
     silently left out of the signature. *)
  show
    {|
module type S1 = sig module type S = sig val y : b end include S type b = int end
module X : S1 = struct module type S = sig val y : int end let y = "s" type b = int end
|};
  [%expect {| Unbound type b |}]
;;

let%expect_test "a repeated [val] replaces the earlier, as in OCaml" =
  show
    {|
module type S = sig val x : int end
module type T = sig include S include S val x : string end
module M : T = struct let x = "a" end
let s : string = M.x
module N : sig include S include S end = struct let x = 1 end
|};
  [%expect
    {|
    module type S = sig
      val x : int
    end
    module type T = sig
      val x : string
    end
    module M : sig
      val x : string
    end
    val s : string
    module N : sig
      val x : int
    end
    |}];
  show
    {|
module M : sig
  val x : int
  val x : string
end = struct let x = 1 end
|};
  show
    {|
module type S = sig type t module N : sig end end
module M : sig include S include S end = struct type t = int module N = struct end end
|};
  [%expect
    {|
    The value x has type int, which is not as general as the type string of the signature
    The signature already declares the type t
    The signature already declares the module N
    |}]
;;

let%expect_test "a partial application holding a [read_only] argument may be \
                 writable, as a function crosses access"
  =
  show
    {|
let a : ptr[int] @ read_only -> (int -> int) @ writable =
  fun (p : ptr[int] @ read_only) (y : int) -> Int.add p.* y
module M : sig
  val a : ptr[int] @ read_only -> (int -> int) @ writable
end = struct
  let a (p : ptr[int] @ read_only) (y : int) = Int.add p.* y
end
|};
  [%expect
    {|
    val a : ptr[int] @ read_only -> int -> int
    module M : sig
      val a : ptr[int] @ read_only -> int -> int
    end
    |}];
  show {|
let set (p : ptr[int] @ read_only) (y : int) = p.* <- y
|};
  [%expect
    {| This is read_only, because it is annotated read_only (at t.stag:2:24-33), then p is passed to the function (at t.stag:2:47-55), then p is used (at t.stag:2:47-48), then it is read from a pointer's cell, which may hold it (at t.stag:2:47-50), then it is dereferenced (at t.stag:2:47-50), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at t.stag:2:47-50) |}]
;;
