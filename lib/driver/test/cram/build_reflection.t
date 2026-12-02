Reflection sees a sealed manifest type as its signature declares it, so
checking against the interface (build) and the whole program (exec) agree.

  $ touch stag-project
  $ mkdir lib bin
  $ echo '(library (name lib))' > lib/stag
  $ cat > lib/ops.stag <<'X'
  > module P = struct type q = list[string] end
  > type pq = list[string]
  > X
  $ cat > lib/lib.stagi <<'X'
  > module Ops : sig
  >   module P : sig type q end
  >   type pq = P.q
  > end
  > X
  $ echo '(executable (name main) (libraries lib))' > bin/stag
  $ cat > bin/main.stag <<'X'
  > [@@@warning "-non-exhaustive"]
  > let head ty =
  >   match Stag.Type.expr ty with
  >   | Stag.Type_expr.Con (Stag.Path.Ref r, _) -> r
  > let kind (d : Stag.Type.Decl.t) = d.kind
  > let main =
  >   print_endline
  >     .~(match Stag.Type.decl (head (type Lib.Ops.pq)) with
  >        | Some d ->
  >          (match kind d with
  >           | Stag.Type.Kind.Alias (Stag.Type_expr.Con (Stag.Path.Ref r, _)) ->
  >             (match Stag.Type_ref.name r with
  >              | "q" -> Stag.Expr.string "alias of P.q"
  >              | _ -> Stag.Expr.int 1)
  >           | _ -> Stag.Expr.string "other")
  >        | None -> Stag.Expr.string "abstract")
  > X
  $ stag-build build -explain
  lib: checked
  main: checked without lib/ops.stag
  $ stag-build exec main
  alias of P.q
