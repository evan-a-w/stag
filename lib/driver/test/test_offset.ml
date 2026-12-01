open! Import

(* The errors of [source], else its signature with modes. *)
let check source =
  match Mode_helpers.located_errors source with
  | Error errors ->
    List.iter errors ~f:(fun (loc, message) ->
      printf "%s: %s\n" (Loc.to_string loc) message)
  | Ok () ->
    (match Mode_helpers.signature source with
     | Ok signature -> print_string signature
     | Error errors -> List.iter errors ~f:print_endline)
;;

let types = {|
type t = { a : int; b : int }
type u = { t : t; n : int }
|}

let%expect_test "literals" =
  check
    (types
     ^ {|
let b = (.b)
let deep = (.t.b)
module M = struct type r = { f : int } end
let qualified = (.M.f)
let rooted = (.(.M.f))
let poly = (.`a.`b)
let mixed (u : unit) = (.`x.b)
|}
    );
  [%expect
    {|
    type t = { a : int; b : int }
    type u = { t : t; n : int }
    val b : offset[t, int]
    val deep : offset[u, int]
    module M : sig
      type r = { f : int }
    end
    val qualified : offset[M.r, int]
    val rooted : offset[M.r, int]
    val poly : offset[{`a : {`b : 'a; ..'b}; ..'c}, 'a]
    val mixed : unit @ _ -> offset[{`x : t; ..'a}, int] @ _
    |}]
;;

let%expect_test "an offset is const, static, and crosses every axis" =
  check
    (types
     ^ {|
let literal (u : unit) = (.b)
let global (o : offset[t, int] @ local nonportable) = let g @ global portable = o in g
let read_only (o : offset[t, int] @ read_only) (p : ptr[t]) = p.*.@o <- 1
let int_read_only (o : int @ read_only) (p : ptr[t]) = p.*.b <- o
let quoted (o : offset[t, int]) = .< (fun (p : ptr[t]) -> p.*.@o) >.
|}
    );
  [%expect
    {|
    type t = { a : int; b : int }
    type u = { t : t; n : int }
    val literal : unit @ _ -> offset[t, int] @ _
    val global : offset[t, int] @ 'm0 -> offset[t, int] @ _ with local nonportable <= 'm0
    val read_only : offset[t, int] @ 'm0 -> (ptr[t] @ 'm2 -> unit @ _) @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and 'm2 <= writable and gc <= 'm1
    val int_read_only : int @ 'm0 -> (ptr[t] @ 'm2 -> unit @ _) @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and 'm2 <= writable and gc <= 'm1
    val quoted : offset[t, int] @ _ -> <ptr[t] @ _ -> int @ _>{..'a} @ 'm0 with gc <= 'm0
    |}]
;;

let%expect_test "[Offset.compose], [Ptr.at] and [Box.at]" =
  check
    (types
     ^ {|
let tb = Offset.compose (.t) (.b)
let at (p : ptr[u]) = Ptr.at p tb
let box_at (b : box[u]) = Box.at b (.t)
let poly_at p = Ptr.at p (.`x)
|}
    );
  [%expect
    {|
    type t = { a : int; b : int }
    type u = { t : t; n : int }
    val tb : offset[u, int]
    val at : ptr[u] @ 'm0 -> ptr[int] @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
    val box_at : box[u] @ 'm0 -> box[t] @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
    val poly_at : ptr[{`x : 'a; ..'b} @@ 'm1] @ 'm0 -> ptr['a @@ 'm1] @ 'm2 with 'm0 <= 'm2 and release(locality('m0)) <= locality('m2)
    |}]
;;

let%expect_test "[.@] reads, stores and takes addresses" =
  check
    (types
     ^ {|
let read (p : ptr[u]) (o : offset[u, int]) = p.*.@o
let store (p : ptr[u]) (o : offset[u, int]) = p.*.@o <- 1
let addr (p : ptr[u]) (o : offset[u, t]) = &p.*.@o
let addr_field (p : ptr[u]) (o : offset[u, t]) = &p.*.@o.b
let then_offset (p : ptr[u]) = &p.*.t.@(.b)
let is_at (p : ptr[u]) = Ptr.at p (.t)
let var (o : offset[t, int]) = let mut x = { a = 1; b = 2 } in x.@o <- 3; x.@o
let box_read (b : box[u]) = b.*.@(.t.b)
|}
    );
  [%expect
    {|
    type t = { a : int; b : int }
    type u = { t : t; n : int }
    val read : ptr[u] @ 'm0 -> (offset[u, int] @ _ -> int @ _) @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and gc <= 'm1
    val store : ptr[u] @ 'm0 -> (offset[u, int] @ _ -> unit @ _) @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and 'm0 <= writable and gc <= 'm1
    val addr : ptr[u] @ 'm0 -> (offset[u, t] @ _ -> ptr[t] @ 'm2) @ 'm1 with 'm0 <= 'm2 and release(locality('m0)) <= locality('m2) and 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and gc <= 'm1
    val addr_field : ptr[u] @ 'm0 -> (offset[u, t] @ _ -> ptr[int] @ 'm2) @ 'm1 with 'm0 <= 'm2 and release(locality('m0)) <= locality('m2) and 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and gc <= 'm1
    val then_offset : ptr[u] @ 'm0 -> ptr[int] @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
    val is_at : ptr[u] @ 'm0 -> ptr[t] @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
    val var : offset[t, int] @ _ -> int @ _
    val box_read : box[u] @ _ -> int @ _
    |}]
;;

let%expect_test "the derived pointer takes its base's modes" =
  check
    (types
     ^ {|
let read_only_store (p : ptr[t] @ read_only) = p.*.@(.b) <- 1
let read_only_at (p : ptr[t] @ read_only) = (Ptr.at p (.b)).* <- 1
let box_store (b : box[t]) = b.*.@(.b) <- 1
let local_escape (u : unit) = let mut x = { a = 1; b = 2 } in &x.@(.b)
|}
    );
  [%expect
    {|
    t.stag:5:47-56: This is read_only, because it is annotated read_only (at t.stag:5:34-43), then p is passed to the function (at t.stag:5:47-61), then p is used (at t.stag:5:47-48), then it is read from a pointer's cell, which may hold it (at t.stag:5:47-56), then it is dereferenced (at t.stag:5:47-56), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at t.stag:5:47-56)
    t.stag:6:44-61: This is read_only, because it is annotated read_only (at t.stag:6:31-40), then p is passed to the function (at t.stag:6:44-66), then p is used (at t.stag:6:52-53), then it is passed to a function (at t.stag:6:45-53), then p is passed to the function (at <prelude>:90:15-22), then p is used (at <prelude>:90:16-17), then its type turned out to be ptr['_a], which has pointers, then the function returns it (at <prelude>:90:15-22), then the function returns it (at t.stag:6:44-59), then it is read from a pointer's cell, which may hold it (at t.stag:6:44-61), then it is dereferenced (at t.stag:6:44-61), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at t.stag:6:44-61)
    t.stag:7:29-43: A box is immutable: only a pointer ([ptr]) can be stored to
    t.stag:8:30-70: This is local, because it is the address of x, which may be in its region (at t.stag:8:63-64), then it is the address of x (at t.stag:8:63-64), but must be at most regional, because the function returns it, ending its region (return it with [exclave_] instead) (at t.stag:8:30-70)
    |}];
  check
    {|
type t = { a : int; b : int }
type g = { x : string @@ gc; y : t }
let local_ok (p : ptr[t] @ local) = (Ptr.at p (.b)).*
let cell_modality (p : ptr[g @@ external]) = Ptr.at p (.y.b)
let compose_cell (p : ptr[g @@ external]) = Ptr.at p (Offset.compose (.y) (.b))
|};
  [%expect
    {|
    type t = { a : int; b : int }
    type g = { x : string @@ gc; y : t }
    val local_ok : ptr[t] @ 'm0 -> int @ _ with local <= 'm0
    val cell_modality : ptr[g @@ external] @ 'm0 -> ptr[int @@ external] @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
    val compose_cell : ptr[g @@ external] @ 'm0 -> ptr[int @@ external] @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
    |}]
;;

let%expect_test "errors" =
  check
    (types
     ^ {|
type g = { x : string @@ gc; y : string }
type h = { g : g }
let modality = (.x)
let deep_modality = (.g.x)
let immutable (u : unit) = let x = { a = 1; b = 2 } in x.@(.b)
let wrong (p : ptr[u]) = p.*.@(.b)
let not_offset (p : ptr[u]) = p.*.@1
|}
    );
  [%expect
    {|
    t.stag:7:17-18: An offset can't pass through field x, which has a modality: an offset carries none, so a store through it could break it. Take the field's address directly, as [&p.*.x]
    t.stag:8:24-25: An offset can't pass through field x, which has a modality: an offset carries none, so a store through it could break it. Take the field's address directly, as [&p.*.x]
    t.stag:9:55-56: This has no address to take: the variable is not mutable: bind it with [let mut]
    t.stag:10:32-33: The record type u has no field b
    t.stag:11:35-36: This expression has type int but an expression was expected of type offset[u, '_a]
    |}]
;;
