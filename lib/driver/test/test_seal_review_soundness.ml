open! Import

let show source =
  match Mode_helpers.signature source with
  | Ok signature -> print_string signature
  | Error errors -> List.iter errors ~f:print_endline
;;

let%expect_test "a weakly polymorphic value doesn't match a polymorphic val" =
  show
    {|
module M : sig
  val id : 'a -> 'a
end = struct
  let id =
    let mut c = Nil in
    fun x -> (match c with [y] -> (c <- [x]; y) | _ -> (c <- [x]; x))
end
let a = M.id 1
let b = M.id "s"
|};
  [%expect
    {| The value id has type '_a -> '_a, which is not as general as the type 'a -> 'a of the signature |}]
;;

let%expect_test "a let mut's weak type doesn't match a polymorphic val" =
  show
    {|
module M : sig
  val r : list['a]
  val set_any : 'a -> unit
end = struct
  let mut r = Nil
  let set_any x = r <- [x]
end
|};
  [%expect
    {|
    The value r has type list['_a], which is not as general as the type list['a] of the signature
    The value set_any has type '_a -> unit, which is not as general as the type 'a -> unit of the signature
    |}];
  show
    {|
module M : sig
  val r : list[int]
  val set : int -> unit
end = struct
  let mut r = Nil
  let set x = r <- [x]
end
let a : list[int] = M.r
|};
  [%expect
    {|
    module M : sig
      val r : list[int]
      val set : int -> unit
    end
    val a : list[int]
    |}]
;;

let%expect_test "val mut types are monomorphic" =
  show
    {|
module M : sig
  val mut f : 'a -> 'a
end = struct
  let mut f = fun x -> x
end
let g _ = M.f <- (fun (x : int) -> x)
let s = M.f "s"
|};
  [%expect
    {| The value f has type '_a -> '_a, which is not as general as the type 'a -> 'a of the signature |}];
  show
    {|
module M : sig
  val mut f : int -> int
end = struct
  let mut f = fun x -> x
end
let g _ = M.f <- (fun (x : int) -> x)
|};
  [%expect
    {|
    module M : sig
      val mut f : int -> int
    end
    val g : 'a @ _ -> unit @ _
    |}]
;;

let%expect_test "reflection shows a sealed manifest type as its signature does" =
  Source_helpers.run
    ~eval:false
    {|[@@@warning "-non-exhaustive"]
let head ty =
  match Stag.Type.expr ty with
  | Stag.Type_expr.Con (Stag.Path.Ref r, _) -> r
let name (e : Stag.Type_expr.t) =
  match e with
  | Stag.Type_expr.Con (Stag.Path.Ref r, _) -> Stag.Type_ref.name r
  | _ -> "other"
let kind (d : Stag.Type.Decl.t) = d.kind
let show ty =
  match Stag.Type.decl (head ty) with
  | None -> "abstract"
  | Some d ->
    (match kind d with
     | Stag.Type.Kind.Alias e -> name e
     | _ -> "declared")
module O : sig
  module P : sig type q end
  type pq = P.q
  type r = { f : P.q }
  val inside : string
end = struct
  module P = struct type q = list[string] end
  type pq = list[string]
  type r = { f : list[string] }
  let inside = .~(Stag.Expr.string (show (type pq)))
end
let pq = .~(Stag.Expr.string (show (type O.pq)))
let q = .~(Stag.Expr.string (show (type O.P.q)))
let field =
  .~(match Stag.Type.decl (head (type O.r)) with
     | Some { kind = Stag.Type.Kind.Record [(_, e)]; _ } ->
       Stag.Expr.string (name e)
     | _ -> Stag.Expr.string "none")
let shown = (O.inside, pq, q, field)
include .~(let _ = shown in Nil)
|};
  [%expect
    {|
    val head : Stag.Type.t['a] -> Stag.Type_ref.t
    val name : Stag.Type_expr.t -> string
    val kind : Stag.Type.Decl.t -> Stag.Type.Kind.t
    val show : Stag.Type.t['a] -> string
    module O : sig
      module P : sig
        type q
      end
      type pq = P.q
      type r = { f : P.q }
      val inside : string
    end
    val pq : string
    val q : string
    val field : string
    val shown : string * string * string * string
    -- evaluated at compile time
    (head <fun>)
    (name <fun>)
    (kind <fun>)
    (show <fun>)
    (O.inside (String list))
    (pq (String q))
    (q (String abstract))
    (field (String q))
    (shown (Tuple (String list) (String q) (String abstract) (String q)))
    |}]
;;
