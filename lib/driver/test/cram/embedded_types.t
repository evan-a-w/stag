A splice's code may embed a value only at the type it was made at: one whose
type has a weak (type, row or presence) variable not known when the splice ran
is rejected, whatever the type.

  $ cat > unknown_fn.stag <<'X'
  > let mk _ = fun x -> x
  > let id_int = .~(let f = mk () in .< f >.)
  > let main = print_int (id_int 42); print_endline ""
  > X
  $ stag run unknown_fn.stag 2>&1 | grep -E '^(Error|[0-9]+$)'
  Error: The code embeds f, of type '_a -> '_a, whose type variables were not known when the splice ran, so it was made at another type than it may be used at. Annotate f's type

  $ cat > unknown_offset.stag <<'X'
  > let mk _ = Offset.compose (.`a) (.`b)
  > let o_poly = .~(let o = mk () in .< o >.)
  > let main = let p = Ptr.make { `a = { `x = 1; `b = 20 }; `y = 2 } in print_int p.*.@o_poly; print_endline ""
  > X
  $ stag run unknown_offset.stag 2>&1 | grep -E '^(Error|[0-9]+$)'
  Error: The code embeds o, of type offset[{`a : {`b : '_a; ..'_b}; ..'_c}, '_a], whose type variables were not known when the splice ran, so it was made at another type than it may be used at. Annotate o's type

  $ cat > fn_record.stag <<'X'
  > type fn_rec['a] = { f : 'a -> 'a }
  > let mk _ = { f = fun x -> x }
  > let r = .~(let r = mk () in .< r >.)
  > let main = print_int (r.f 42); print_endline ""
  > X
  $ stag run fn_record.stag 2>&1 | grep -E '^(Error|[0-9]+$)'
  Error: The code embeds r, of type Fn_record.fn_rec['_a], whose type variables were not known when the splice ran, so it was made at another type than it may be used at. Annotate r's type

  $ cat > offset_variant.stag <<'X'
  > type off_var['a, {..'r}] = O of offset[{ `a : { `b : 'a; ..'r } }, 'a]
  > let mk _ = O (Offset.compose (.`a) (.`b))
  > let v = .~(let v = mk () in .< v >.)
  > let main = match v with O o -> let p = Ptr.make { `a = { `x = 1; `b = 20 } } in print_int p.*.@o; print_endline ""
  > X
  $ stag run offset_variant.stag 2>&1 | grep -E '^(Error|[0-9]+$)'
  Error: The code embeds v, of type Offset_variant.off_var['_a, {..'_b}], whose type variables were not known when the splice ran, so it was made at another type than it may be used at. Annotate v's type

  $ cat > shared_var.stag <<'X'
  > let mk_p (a : option['a]) = let b : option['a] = a in let f : 'a -> 'a = fun y -> y in (b, f)
  > let mk_q _ =
  >   let x = None in let p = mk_p x in let y = None in
  >   let _ = match (x, y) with (Some u, Some v) -> Some (match false with true -> u | false -> v) | _ -> None in
  >   p
  > let pair = .~(let p = mk_q () in .< p >.)
  > let main = match pair with (_, f) -> print_int (f 42); print_endline ""
  > X
  $ stag run shared_var.stag 2>&1 | grep -E '^(Error|[0-9]+$)'
  Error: The code embeds p, of type option['_a] * ('_a -> '_a), whose type variables were not known when the splice ran, so it was made at another type than it may be used at. Annotate p's type

Recursive declarations: [b]'s variable reaches a function only through a box
of the mutually recursive [a], and in [w] after [a] was already seen.

  $ cat > mutual.stag <<'X'
  > type a['x] = A1 of box[b['x]] | A2 of ('x -> 'x)
  > type b['x] = B1 of box[a['x]]
  > let mk _ = B1 (Box.make (A2 (fun x -> x)))
  > let v = .~(let v = mk () in .< v >.)
  > let mk2 _ = (A2 (fun x -> Core.Int.add x 1), B1 (Box.make (A2 (fun x -> x))))
  > let w = .~(let w = mk2 () in .< w >.)
  > let main = match w with (_, B1 bx) -> (match bx.* with A2 f -> print_int (f 42) | A1 _ -> ()); print_endline ""
  > X
  $ stag run mutual.stag 2>&1 | grep -E '^(Error|[0-9]+$)'
  Error: The code embeds v, of type Mutual.b['_a], whose type variables were not known when the splice ran, so it was made at another type than it may be used at. Annotate v's type
  Error: The code embeds w, of type Mutual.a[int] * Mutual.b['_a], whose type variables were not known when the splice ran, so it was made at another type than it may be used at. Annotate w's type

Code: its own embedded values were made when it was, at its types then.

  $ cat > code.stag <<'X'
  > let id (x @ portable) = x
  > let mk _ = let f = id (fun x -> x) in .< f >.
  > let c = .~(let c = mk () in .< c >.)
  > let main = print_int ((Stag.Code.run c) 42); print_endline ""
  > X
  $ stag run code.stag 2>&1 | grep -E '^(Error|[0-9]+$)'
  Error: The code embeds c, of type <'_a -> '_a>{..'_b}, whose type variables were not known when the splice ran, so it was made at another type than it may be used at. Annotate c's type

Presence variables: [f] would be made where [`x] is absent from the record.

  $ cat > presence.stag <<'X'
  > let mk _ =
  >   let k (c : <int>{..'r}) (r : {..'r}) = let _ = .<.~c.{x = 1}>. in r in
  >   k
  > let f = .~(let f = mk () in .< f >.)
  > let main = let x = 5 in print_int (f .<x>. {`x = 42}).`x; print_endline ""
  > X
  $ stag run presence.stag 2>&1 | grep -E '^(Error|[0-9]+$)'
  Error: The code embeds f, of type <int>{x?'_a : immut int} -> {`x?'_a : int} -> {`x?'_a : int}, whose type variables were not known when the splice ran, so it was made at another type than it may be used at. Annotate f's type

Data, and reflected types, too.

  $ cat > data.stag <<'X'
  > let mk _ = `A 1
  > let v = .~(let v = mk () in .< v >.)
  > let mkn _ = None
  > let n = .~(let wrap (n @ portable) = .< n >. in wrap (mkn ()))
  > let mkb _ = Box.make []
  > let b = .~(let b = mkb () in .< b >.)
  > let mkt _ = type list['a]
  > let t = .~(let t = mkt () in .< t >.)
  > X
  $ stag run data.stag 2>&1 | grep -E '^(Error|[0-9]+$)'
  Error: The code embeds v, of type [`A of int; ..'_a], whose type variables were not known when the splice ran, so it was made at another type than it may be used at. Annotate v's type
  Error: The code embeds n, of type option['_a], whose type variables were not known when the splice ran, so it was made at another type than it may be used at. Annotate n's type
  Error: The code embeds b, of type box[list['_a]], whose type variables were not known when the splice ran, so it was made at another type than it may be used at. Annotate b's type
  Error: The code embeds t, of type Stag.Type.t[list['_a]], whose type variables were not known when the splice ran, so it was made at another type than it may be used at. Annotate t's type

Annotated, or generalized (made anew at each type the code uses it at), they
run.

  $ cat > annotated.stag <<'X'
  > let mk _ = fun x -> x
  > let id_int : int -> int = .~(let f : int -> int = mk () in .< f >.)
  > let mk2 _ = Offset.compose (.`a) (.`b)
  > let o : offset[{ `a : { `x : int; `b : int }; `y : int }, int] = .~(let o : offset[{ `a : { `x : int; `b : int }; `y : int }, int] = mk2 () in .< o >.)
  > let mkl _ = []
  > let l : list[int] = .~(let l : list[int] = mkl () in .< l >.)
  > let nil : list[int -> int] = .~(let l = [] in .< l >.)
  > let none : option[int -> int] = .~(let n = None in .< n >.)
  > let poly : int -> int = .~(let f x = x in .< f >.)
  > let main = let p = Ptr.make { `a = { `x = 1; `b = 20 }; `y = 2 } in print_int (id_int 42); print_int p.*.@o; print_int (Core.List.length l); print_int (Core.List.length nil); (match none with None -> print_int 0 | Some _ -> print_int 1); print_int (poly 7); print_endline ""
  > X
  $ stag run annotated.stag 2>&1 | grep -E '^(Error|[0-9]+$)'
  42200007

  $ cat > annotated_repros.stag <<'X'
  > type a['x] = A1 of box[b['x]] | A2 of ('x -> 'x)
  > type b['x] = B1 of box[a['x]]
  > let mk _ = (A2 (fun x -> Core.Int.add x 1), B1 (Box.make (A2 (fun x -> x))))
  > let w : a[int] * b[int] = .~(let w : a[int] * b[int] = mk () in .< w >.)
  > let id (x @ portable) = x
  > let mkc _ = let f = id (fun x -> x) in .< f >.
  > let c : <int -> int>{} = .~(let c : <int -> int>{} = mkc () in .< c >.)
  > let mkf _ =
  >   let k (c : <int>{..'r}) (r : {..'r}) = let _ = .<.~c.{x = 1}>. in r in
  >   k
  > let f : <int>{x : int} -> {`x : int} -> {`x : int} = .~(let f : <int>{x : int} -> {`x : int} -> {`x : int} = mkf () in .< f >.)
  > let mkt _ = type list['a]
  > let t : Stag.Type.t[list[int]] = .~(let t : Stag.Type.t[list[int]] = mkt () in .< t >.)
  > let main =
  >   (match w with (_, B1 bx) -> (match bx.* with A2 g -> print_int (g 42) | A1 _ -> ()));
  >   print_int ((Stag.Code.run c) 42);
  >   (let x = 5 in print_int (f .<x>. {`x = 43}).`x);
  >   (match Stag.Type.expr t with Con (_, args) -> print_int (Core.List.length args) | _ -> print_int 0);
  >   print_endline ""
  > X
  $ stag run annotated_repros.stag 2>&1 | grep -E '^(Error|[0-9]+$)'
  4242431

Whether code assigns a context entry is no part of a value's representation:
written [x : int], it may be either, so [cs] is accepted ([ds] is not, for its
other variables).

  $ cat > assigned.stag <<'Y'
  > let mk _ = [.< x >.]
  > let cs : list[<int>{x : int}] = .~(let cs : list[<int>{x : int}] = mk () in .< cs >.)
  > let ds = .~(let ds = mk () in .< ds >.)
  > Y
  $ stag check assigned.stag 2>&1 | grep -E '^(Error|  val)'
  Error: The code embeds ds, of type list[<'_a>{x : '_a; ..'_b}], whose type variables were not known when the splice ran, so it was made at another type than it may be used at. Annotate ds's type

Polymorphic helper embedding its parameter: a weak variable instantiated at the
call site is rejected (even when a concrete call at the defaulted type preceded
it), while a concrete value keeps its instantiated type when re-checked and
compiled (no re-instantiation of the parameter's generic variable).

  $ cat > poly_wrap_weak.stag <<'X'
  > let wrap (x @ portable) = .< x >.
  > let ok : option[unit] = .~(wrap (Some ()))
  > let bad = .~(let c = wrap None in c)
  > X
  $ stag check poly_wrap_weak.stag 2>&1 | grep -E '^(Error|  val)'
  Error: The code embeds x, of type option['_a], whose type variables were not known when the splice ran, so it was made at another type than it may be used at. Annotate x's type

  $ cat > poly_wrap_concrete.stag <<'X'
  > let wrap (x @ portable) = .< let b = Box.make x in 1 >.
  > let r = .~(wrap (42, "hello"))
  > let main = print_int r; print_endline ""
  > X
  $ stag run poly_wrap_concrete.stag
  1
  $ stag compile poly_wrap_concrete.stag -o poly_wrap_concrete && ./poly_wrap_concrete
  1

Polymorphic embedded function transitively capturing a weak local is rejected
before re-checking generated code (both when the weak type appears in the
function's signature and when it is only used internally).

  $ cat > poly_fn_weak_capture.stag <<'X'
  > let mk _ = fun z -> z
  > let q_and_h =
  >   let f = mk () in
  >   let h (_ : 'b) = let _ = Box.make f in 42 in
  >   (f, .< h 1 >.)
  > let a = .~(match q_and_h with (_, q) -> q)
  > let force_int : int * string -> int * string = match q_and_h with (f, _) -> f
  > let main = print_int a; print_endline ""
  > X
  $ stag check poly_fn_weak_capture.stag 2>&1 | grep -E '^(Error|  val)'
  Error: The code embeds f, of type '_a -> '_a, whose type variables were not known when the splice ran, so it was made at another type than it may be used at. Annotate f's type

  $ cat > poly_fn_hidden_weak_capture.stag <<'X'
  > let mk _ = None
  > let make _ =
  >   let f = mk () in
  >   let h y = let _ = f in y in
  >   .< (h 1, h "a") >.
  > let r = .~(make ())
  > X
  $ stag check poly_fn_hidden_weak_capture.stag 2>&1 | grep -E '^(Error|  val)'
  Error: The code embeds f, of type option['_a], whose type variables were not known when the splice ran, so it was made at another type than it may be used at. Annotate f's type

An expected type on a toplevel splice constrains the splice's result type
before the splice runs, so .< k >., .< (k : ...) >., .< k () >., and
.< fun _ -> h >. all behave consistently, while an unannotated splice leaving
the captured weak variables unknown is still rejected.

  $ cat > poly_fn_weak_unannotated.stag <<'X'
  > let mk _ = (None, None)
  > let bad = .~(let wrap (h @ portable) = let k _ = h in .< k >. in wrap (mk ()))
  > X
  $ stag check poly_fn_weak_unannotated.stag 2>&1 | grep -E '^(Error|  val)'
  Error: The code embeds h, of type option['_a] * option['_b], whose type variables were not known when the splice ran, so it was made at another type than it may be used at. Annotate h's type

  $ cat > poly_fn_constrained_ok.stag <<'X'
  > let mk _ = (None, None)
  > let f0 : unit -> option[string] * option[int] =
  >   .~(let h = mk () in let k _ = h in .< k >.)
  > let f1 : unit -> option[string * int * string] * option[int] =
  >   .~(let h = mk () in let k _ = h in .< (k : unit -> option[string * int * string] * option[int]) >.)
  > let g : option[string] * option[int] = .~(let h = mk () in let k _ = h in .< k () >.)
  > let h : unit -> option[string] * option[int] = .~(let h = mk () in .< fun _ -> h >.)
  > let main =
  >   (match f0 () with (None, None) -> print_string "ok0 " | _ -> print_string "bad0 ");
  >   (match f1 () with (None, None) -> print_string "ok1 " | _ -> print_string "bad1 ");
  >   (match g with (None, None) -> print_string "ok2 " | _ -> print_string "bad2 ");
  >   (match h () with (None, None) -> print_endline "ok3" | _ -> print_endline "bad3")
  > X
  $ stag run poly_fn_constrained_ok.stag
  ok0 ok1 ok2 ok3
  $ stag compile poly_fn_constrained_ok.stag -o poly_fn_constrained_ok && ./poly_fn_constrained_ok
  ok0 ok1 ok2 ok3

An annotation on the splice constrains it as a binding's type does.

  $ cat > poly_fn_annotated_ok.stag <<'X'
  > let mk _ = (None, None)
  > let r = (.~(let h = mk () in let k _ = h in .< k >.) : unit -> option[string * int * string] * option[int])
  > let main =
  >   match r () with (None, None) -> print_endline "ok" | _ -> print_endline "bad"
  > X
  $ stag run poly_fn_annotated_ok.stag
  ok
  $ stag compile poly_fn_annotated_ok.stag -o poly_fn_annotated_ok && ./poly_fn_annotated_ok
  ok

A type only known after the splice ran does not constrain it.

  $ cat > poly_fn_constrained_later.stag <<'X'
  > let mk _ = (None, None)
  > let r = .~(let h = mk () in let k _ = h in .< k >.)
  > let _ : unit -> option[string * int * string] * option[int] = r
  > X
  $ stag check poly_fn_constrained_later.stag 2>&1 | grep -E '^(Error|  val)'
  Error: The code embeds h, of type option['_a] * option['_b], whose type variables were not known when the splice ran, so it was made at another type than it may be used at. Annotate h's type

An annotation's type splices run before the splices of what it annotates:

  $ cat > annotation_splice_order.stag <<'X'
  > let v = (.~(print_endline "expr splice"; .< 1 >.) : .~(print_endline "type splice"; Stag.Type.expr (type int)))
  > let main = print_int v; print_endline ""
  > X
  $ stag run annotation_splice_order.stag
  type splice
  expr splice
  1
