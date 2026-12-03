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

