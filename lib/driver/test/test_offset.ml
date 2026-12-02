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
    t.stag:6:44-61: This is read_only, because it is annotated read_only (at t.stag:6:31-40), then p is passed to the function (at t.stag:6:44-66), then p is used (at t.stag:6:52-53), then it is passed to a function (at t.stag:6:45-53), then p is passed to the function (at <prelude>:107:84-91), then p is used (at <prelude>:107:85-86), then the function returns it (at <prelude>:107:84-91), then the function returns it (at t.stag:6:44-59), then it is read from a pointer's cell, which may hold it (at t.stag:6:44-61), then it is dereferenced (at t.stag:6:44-61), but must be at most writable, because it is stored to, so the pointer it is reached through is writable (at t.stag:6:44-61)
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
    t.stag:9:55-56: This has no address to take: the variable is not mutable: bind it with [let mut]
    t.stag:10:32-33: The record type u has no field b
    t.stag:11:35-36: This expression has type int but an expression was expected of type offset[u, '_a @@ 'm0]
    |}]
;;

let%expect_test "offsets through modalities" =
  check
    {|
type g = { x : string @@ gc; s : string @@ static; n : int }
type h = { g : g @@ portable; k : int }
let x = (.x)
let deep = (.g.s)
let composed = Offset.compose (.g) (.x)
let at (p : ptr[h]) = Ptr.at p (.g.x)
let addr (p : ptr[h]) = &p.*.g.x
let at_static (p : ptr[g]) = Ptr.at p (.s)
let addr_static (p : ptr[g]) = &p.*.s
let box_at (b : box[g]) = Box.at b (.x)
let place (p : ptr[g]) = p.*.@(.x)
let store (p : ptr[g]) (s : string) = p.*.@(.x) <- s
let annotated (o : offset[g, string @@ gc]) (p : ptr[g]) = &p.*.@o
let generic p o = Ptr.at p o
|};
  [%expect
    {|
    type g = { x : string @@ gc; s : string @@ static; n : int }
    type h = { g : g @@ portable; k : int }
    val x : offset[g, string @@ gc]
    val deep : offset[h, string @@ portable static]
    val composed : offset[h, string @@ portable gc]
    val at : ptr[h] @ 'm0 -> ptr[string @@ portable] @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
    val addr : ptr[h] @ 'm0 -> ptr[string @@ portable] @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
    val at_static : ptr[g] @ 'm0 -> ptr[string @@ static] @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
    val addr_static : ptr[g] @ 'm0 -> ptr[string @@ static] @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
    val box_at : box[g] @ 'm0 -> box[string] @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
    val place : ptr[g] @ 'm0 -> string @ 'm1 with access('m0) <= access('m1) and nonportable gc <= 'm1
    val store : ptr[g] @ 'm0 -> (string @ 'm2 -> unit @ _) @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and 'm0 <= writable and 'm2 <= global gc writable and gc <= 'm1
    val annotated : offset[g, string @@ gc] @ 'm0 -> (ptr[g] @ 'm2 -> ptr[string] @ 'm3) @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and 'm2 <= 'm3 and release(locality('m2)) <= locality('m3) and gc <= 'm1
    val generic : ptr['a @@ 'm1] @ 'm0 -> (offset['a, 'b @@ 'm3] @ _ -> ptr['b @@ 'm5] @ 'm4) @ 'm2 with 'm0 <= 'm4 and release(locality('m0)) <= locality('m4) and 'm0 <= 'm2 and release(locality('m0)) <= locality('m2) and 'm5 <= 'm1 and 'm5 <= 'm3 and meet(stage('m1), stage('m3)) <= stage('m5) and meet(provenance('m1), provenance('m3)) <= provenance('m5) and gc <= 'm2
    |}];
  check
    {|
type g = { x : string @@ gc; s : string @@ static }
let store_static (p : ptr[g]) (s : string @ gc) = p.*.@(.s) <- s
let read_static (p : ptr[g]) = let v @ static = p.*.@(.x) in v
let drop (o : offset[g, string @@ static]) = (o : offset[g, string])
let wrong_annot : offset[g, string] = (.x)
|};
  [%expect
    {|
    t.stag:3:63-64: This is gc, because it is annotated gc (at t.stag:3:44-46), then s is passed to the function (at t.stag:3:50-64), then s is used (at t.stag:3:63-64), but must be at most static, because it is stored into a cell, which holds only what fits its modality (at t.stag:3:63-64)
    t.stag:4:39-45: This is gc, because it is read from a pointer's cell, which may hold it (at t.stag:4:48-57), then it is dereferenced (at t.stag:4:48-57), then it is bound by an annotated let (at t.stag:4:39-45), but must be at most static, because it is annotated static (at t.stag:4:39-45)
    t.stag:5:45-68: This expression has type offset[g, string @@ static] but an expression was expected of type offset[g, string]
    Their modes differ: The modes external and static must be equal, because the types are unified
    t.stag:6:38-42: This expression has type offset[g, string @@ gc] but an expression was expected of type offset[g, string]
    Their modes differ: The modes external and gc must be equal, because the types are unified
    |}]
;;

let%expect_test "[Ptr.at] and [Offset.compose] are first class" =
  check
    {|
type g = { x : string @@ gc; s : string @@ static }
type h = { g : g @@ portable; k : int }
let at = Ptr.at
let compose = Offset.compose
let both (p : ptr[g]) = (at p (.x), at p (.s))
let composed = compose (.g) (.x)
let through (p : ptr[h]) = at p (compose (.g) (.s))
let passed (f : ptr[g] -> offset[g, string @@ static] -> ptr[string @@ static]) (p : ptr[g]) = f p (.s)
let applied (p : ptr[g]) = passed Ptr.at p
|};
  [%expect
    {|
    type g = { x : string @@ gc; s : string @@ static }
    type h = { g : g @@ portable; k : int }
    val at : ptr['a @@ 'm1] @ 'm0 -> (offset['a, 'b @@ 'm3] @ _ -> ptr['b @@ 'm5] @ 'm4) @ 'm2 with 'm0 <= 'm4 and release(locality('m0)) <= locality('m4) and 'm0 <= 'm2 and release(locality('m0)) <= locality('m2) and 'm5 <= 'm1 and 'm5 <= 'm3 and meet(stage('m1), stage('m3)) <= stage('m5) and meet(provenance('m1), provenance('m3)) <= provenance('m5) and gc <= 'm2
    val compose : offset['a, 'b @@ 'm0] -> offset['b, 'c @@ 'm1] -> offset['a, 'c @@ 'm2] with 'm2 <= 'm0 and 'm2 <= 'm1 and meet(stage('m0), stage('m1)) <= stage('m2) and meet(provenance('m0), provenance('m1)) <= provenance('m2)
    val both : ptr[g] @ 'm0 -> ptr[string] * ptr[string @@ static] @ 'm1 with 'm0 <= 'm1 and 'm0 <= global
    val composed : offset[h, string @@ portable gc]
    val through : ptr[h] @ 'm0 -> ptr[string @@ portable static] @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1)
    val passed : (ptr[g] -> offset[g, string @@ static] -> ptr[string @@ static]) @ 'm0 -> (ptr[g] @ 'm2 -> ptr[string @@ static] @ 'm3) @ 'm1 with 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and 'm2 <= global gc writable and nonportable gc <= 'm3 and gc <= 'm1
    val applied : ptr[g] @ 'm0 -> ptr[string @@ static] @ 'm1 with 'm0 <= global gc writable and nonportable gc <= 'm1
    |}]
;;

let%expect_test "offsets in run code" =
  File_check.check
    ~run:true
    {|
type t = { a : int; b : int }
type u = { t : t; n : int }
let code = .< fun (u : u) ->
  let mut v = u in
  let p = &v.@(.t) in
  let q = Ptr.at p (.b) in
  let r = Ptr.at (&v) (Offset.compose (.t) (.a)) in
  Int.add q.* (Int.mul 10 r.*) >.
let shown = print_int (Stag.Code.run code { t = { a = 1; b = 2 }; n = 3 })
|};
  [%expect
    {|
    module A : sig
      type t = { a : int; b : int }
      type u = { t : t; n : int }
      val code : <u -> int>{..'a}
      val shown : unit
    end
    --- output ---
    12
    |}]
;;

let%expect_test "printing the modes of partial applications of [Ptr.at] and \
                 [Offset.compose]"
  =
  check
    {|
type t = { a : int; b : string }
type u = { t : t }
let store (s : string @ external) p o = (Ptr.at p o).* <- s
let at p = Ptr.at p
let at_b (p : ptr[t]) = Ptr.at p
let compose o = Offset.compose o
let compose_t (o : offset[u, t]) = Offset.compose o (.b)
|};
  [%expect
    {|
    type t = { a : int; b : string }
    type u = { t : t }
    val store : string @ 'm0 -> (ptr['a @@ 'm3] @ 'm2 -> (offset['a, string @@ 'm5] @ _ -> unit @ _) @ 'm4) @ 'm1 with external <= 'm0 and 'm0 <= 'm3 and 'm0 <= 'm5 and 'm0 <= 'm4 and 'm0 <= 'm1 and 'm0 <= global writable and 'm2 <= 'm4 and release(locality('m2)) <= locality('m4) and 'm2 <= writable
    val at : ptr['a @@ 'm1] @ 'm0 -> (offset['a, 'b @@ 'm3] @ _ -> ptr['b @@ 'm5] @ 'm4) @ 'm2 with 'm0 <= 'm4 and release(locality('m0)) <= locality('m4) and 'm0 <= 'm2 and release(locality('m0)) <= locality('m2) and 'm5 <= 'm1 and 'm5 <= 'm3 and meet(stage('m1), stage('m3)) <= stage('m5) and meet(provenance('m1), provenance('m3)) <= provenance('m5) and gc <= 'm2
    val at_b : ptr[t] @ 'm0 -> (offset[t, 'a @@ 'm2] @ _ -> ptr['a @@ 'm4] @ 'm3) @ 'm1 with 'm0 <= 'm3 and release(locality('m0)) <= locality('m3) and 'm0 <= 'm1 and release(locality('m0)) <= locality('m1) and stage('m2) <= stage('m4) and meet(provenance('m2), gc) <= provenance('m4) and 'm4 <= 'm2 and 'm4 <= gc and gc <= 'm1
    val compose : offset['a, 'b @@ 'm0] @ _ -> (offset['b, 'c @@ 'm2] -> offset['a, 'c @@ 'm3]) @ 'm1 with 'm3 <= 'm0 and 'm3 <= 'm2 and meet(stage('m0), stage('m2)) <= stage('m3) and meet(provenance('m0), provenance('m2)) <= provenance('m3) and nonportable gc <= 'm1
    val compose_t : offset[u, t] @ _ -> offset[u, string] @ _
    |}]
;;

(* [twice]'s and [comp3]'s results are below meets of three. *)
let%expect_test "the meets of hidden variables are eliminated, and read back" =
  Mode_helpers.round_trip
    {|
type t = { a : int; b : string }
let store (s : string @ external) p o = (Ptr.at p o).* <- s
let read p o = (Ptr.at p o).*
let twice p o o' = Ptr.at (Ptr.at p o) o'
let comp3 a b c = Offset.compose (Offset.compose a b) c
let at p = Ptr.at p
|}
    ~show:`Signature;
  [%expect
    {|
    type t = { a : int; b : string }
    val store : string @ 'm0 -> (ptr['a @@ 'm3] @ 'm2 -> (offset['a, string @@ 'm5] @ _ -> unit @ _) @ 'm4) @ 'm1 with external <= 'm0 and 'm0 <= 'm3 and 'm0 <= 'm5 and 'm0 <= 'm4 and 'm0 <= 'm1 and 'm0 <= global writable and 'm2 <= 'm4 and release(locality('m2)) <= locality('m4) and 'm2 <= writable
    val read : ptr['a @@ 'm1] @ 'm0 -> (offset['a, 'b @@ 'm3] @ _ -> 'b @ 'm4) @ 'm2 with access('m0) <= access('m4) and 'm0 <= 'm2 and release(locality('m0)) <= locality('m2) and meet(stage('m1), stage('m3)) <= stage('m4) and meet(provenance('m1), provenance('m3)) <= provenance('m4) and gc <= 'm2
    val twice : ptr['a @@ 'm1] @ 'm0 -> (offset['a, 'b @@ 'm4] @ 'm3 -> (offset['b, 'c @@ 'm6] @ _ -> ptr['c @@ 'm8] @ 'm7) @ 'm5) @ 'm2 with 'm0 <= 'm7 and 'm0 <= 'm5 and 'm0 <= 'm2 and 'm0 <= global and 'm3 <= 'm5 and release(locality('m3)) <= locality('m5) and 'm8 <= 'm1 and 'm8 <= 'm4 and 'm8 <= 'm6 and meet(stage('m1), stage('m4), stage('m6)) <= stage('m8) and meet(provenance('m1), provenance('m4), provenance('m6)) <= provenance('m8) and gc <= 'm5 and gc <= 'm2
    val comp3 : offset['a, 'b @@ 'm1] @ 'm0 -> (offset['b, 'c @@ 'm4] @ 'm3 -> (offset['c, 'd @@ 'm6] @ _ -> offset['a, 'd @@ 'm7] @ _) @ 'm5) @ 'm2 with 'm0 <= 'm5 and release(locality('m0)) <= locality('m5) and 'm0 <= 'm2 and release(locality('m0)) <= locality('m2) and 'm3 <= 'm5 and release(locality('m3)) <= locality('m5) and 'm7 <= 'm1 and 'm7 <= 'm4 and 'm7 <= 'm6 and meet(stage('m1), stage('m4), stage('m6)) <= stage('m7) and meet(provenance('m1), provenance('m4), provenance('m6)) <= provenance('m7) and gc <= 'm5 and gc <= 'm2
    val at : ptr['a @@ 'm1] @ 'm0 -> (offset['a, 'b @@ 'm3] @ _ -> ptr['b @@ 'm5] @ 'm4) @ 'm2 with 'm0 <= 'm4 and release(locality('m0)) <= locality('m4) and 'm0 <= 'm2 and release(locality('m0)) <= locality('m2) and 'm5 <= 'm1 and 'm5 <= 'm3 and meet(stage('m1), stage('m3)) <= stage('m5) and meet(provenance('m1), provenance('m3)) <= provenance('m5) and gc <= 'm2
    |}]
;;
