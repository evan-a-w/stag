An offset literal, erased, is spliced as written.

  $ cat > offsets.stag <<'X'
  > type r = { a : int; b : int }
  > let o : offset[{`x : int; `y : int}, int] = .~(Stag.Code.erase .< (.`y) >.)
  > let o2 : offset[r, int] = .~(Stag.Code.erase .< (.b) >.)
  > let main = let p = Ptr.make { `x = 1; `y = 2 } in print_int p.*.@o; let q = Ptr.make { a = 3; b = 4 } in print_int q.*.@o2; print_endline ""
  > X
  $ stag run offsets.stag
  24
