A splice's code may embed a value only at the type it was made at: one whose
layout depends on type variables unknown when the splice ran is rejected.

  $ cat > unknown_fn.stag <<'X'
  > let mk _ = fun x -> x
  > let id_int : int -> int = .~(let f = mk () in .< f >.)
  > let main = print_int (id_int 42); print_endline ""
  > X
  $ stag run unknown_fn.stag 2>&1 | grep -E '^(Error|[0-9]+$)'
  Error: The code embeds f, of type '_a -> '_a, whose type variables were not known when the splice ran, so it was made at another type than it may be used at. Annotate f's type

  $ cat > unknown_offset.stag <<'X'
  > let mk _ = Offset.compose (.`a) (.`b)
  > let o_poly : offset[{ `a : { `x : int; `b : int }; `y : int }, int] = .~(let o = mk () in .< o >.)
  > let main = let p = Ptr.make { `a = { `x = 1; `b = 20 }; `y = 2 } in print_int p.*.@o_poly; print_endline ""
  > X
  $ stag run unknown_offset.stag 2>&1 | grep -E '^(Error|[0-9]+$)'
  Error: The code embeds o, of type offset[{`a : {`b : '_a; ..'_b}; ..'_c}, '_a], whose type variables were not known when the splice ran, so it was made at another type than it may be used at. Annotate o's type

Annotated, or as data, which is re-encoded, they run.

  $ cat > annotated.stag <<'X'
  > let mk _ = fun x -> x
  > let id_int : int -> int = .~(let f : int -> int = mk () in .< f >.)
  > let mk2 _ = Offset.compose (.`a) (.`b)
  > let o : offset[{ `a : { `x : int; `b : int }; `y : int }, int] = .~(let o : offset[{ `a : { `x : int; `b : int }; `y : int }, int] = mk2 () in .< o >.)
  > let mkl _ = []
  > let l : list[int] = .~(let l = mkl () in .< l >.)
  > let main = let p = Ptr.make { `a = { `x = 1; `b = 20 }; `y = 2 } in print_int (id_int 42); print_int p.*.@o; print_int (Core.List.length l); print_endline ""
  > X
  $ stag run annotated.stag 2>&1 | grep -E '^(Error|[0-9]+$)'
  42200


Through the declarations of records and variants, and wherever a variable
is reached from.

  $ cat > fn_record.stag <<'X'
  > type fn_rec['a] = { f : 'a -> 'a }
  > let mk _ = { f = fun x -> x }
  > let r : fn_rec[int] = .~(let r = mk () in .< r >.)
  > let main = print_int (r.f 42); print_endline ""
  > X
  $ stag run fn_record.stag 2>&1 | grep -E '^(Error|[0-9]+$)'
  Error: The code embeds r, of type Fn_record.fn_rec['_a], whose type variables were not known when the splice ran, so it was made at another type than it may be used at. Annotate r's type

  $ cat > offset_variant.stag <<'X'
  > type off_var['a, {..'r}] = O of offset[{ `a : { `b : 'a; ..'r } }, 'a]
  > let mk _ = O (Offset.compose (.`a) (.`b))
  > let v : off_var[int, { `x : int }] = .~(let v = mk () in .< v >.)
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
  > let pair : option[int] * (int -> int) = .~(let p = mk_q () in .< p >.)
  > let main = match pair with (_, f) -> print_int (f 42); print_endline ""
  > X
  $ stag run shared_var.stag 2>&1 | grep -E '^(Error|[0-9]+$)'
  Error: The code embeds p, of type option['_a] * ('_a -> '_a), whose type variables were not known when the splice ran, so it was made at another type than it may be used at. Annotate p's type

Data, and functions of known types in it, are re-encoded.

  $ cat > data.stag <<'X'
  > let mk _ = `A 1
  > let v : [`A of int | `B of string] = .~(let v = mk () in .< v >.)
  > let mkn _ = None
  > let n : option[int -> int] = .~(let n = mkn () in .< n >.)
  > let mkb _ = Box.make []
  > let b : box[list[string]] = .~(let b = mkb () in .< b >.)
  > let main = (match v with `A i -> print_int i | `B s -> print_endline s); (match n with None -> print_int 0 | Some _ -> print_int 1); print_int (Core.List.length b.*); print_endline ""
  > X
  $ stag run data.stag 2>&1 | grep -E '^(Error|[0-9]+$)'
  100

