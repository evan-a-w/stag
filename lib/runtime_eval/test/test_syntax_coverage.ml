open! Import

(* Programs that together use every constructor of the prelude's syntax types,
   each round tripped through the representation of each runtime. *)
let sources =
  [ {stag|
[@@@warning "-all"]
type nat = Z | S of nat
type list['a] = Nil | Cons of box['a * list['a]]
type with_x[{..'r}] = {`x : int; ..'r}
type point = {x : int; y : M.t}
type t
type u_abs : unsized
type behind['a : unsized] = Behind of ptr['a]
type nonrec u = t
type f = int -> bool * string
type tags[{..'r}] = [`A of int | `B; ..'r]
type code['a] = <'a>{x : int; y : bool; ..'r} -> <int>{}
type assigns = <unit>{x : mut int; y : mut (int -> int); z : immut int; w : mut ptr[int] <- local}
type moded_code = <int @ _[>= portable]>{x : mut int @ local <- global; y : immut int @ _; z?'p : mut?'a int @ _; ..'r}
type moded['m : mode] = {f : (int @ local -> int @ 'm) @@ global; g : int @@ external}
type args = moded[local const] * with_x[{`y : int}] * list[{}]
type spliced = .~kind
type presences = <unit>{x?'p : mut?'a int; -y; ..'r} -> (list['b] as 'b)
type anonymous = int @ _ -> int
type inline = int @ 'm -> int @ (exclave('m) <= regional >= portable)
exception E of int * string
external c_abs : int -> int = "abs"
module M = struct
  let x = 1
end
module N = M.Sub
module G = .~(gen 1)
include .~gen
let%expect_test "test" =
  [%expect {| |}]
let%bench "b" = ()
let%bench "b2" n in [1; 2] = n
let f x = x [@@warning "-all"]
let f_u (p : ptr['a]) : ptr['a] with 'a : unsized = p
let nonrec g = g
let mut c : int = 0
|stag}
  ; {|
let lits = (1, true, 'c', "s", ())
let app = f x (y : int) ((z : int @ local) : int)
let fns = fun x (y : int) -> x
let l = let z = 1 in let nonrec w = z in let mut v = 0 in v <- 1; M.c <- v
let places = ((p.* <- 1), &p.*, a.[0], (a.[0] <- 1), [|1; 2|], p.*.@o, (p.*.@o <- 1), (.x.`y))
let c = (C, M.C (1, 2))
let r = ({x = 1; M.y = 2}, r.x, {r with x = 1})
let poly = ({`x = 1}, r.`x, {`x = v | r}, r \ `x, {r with `x = v}, `A, `A e)
let staged = (.< .~e >., .~(f x), .~e.{x = e1; y})
let quoted = .< struct let x = 1 end >.
let types = (type (int * t), fun (x : .~ty) -> x, fun (x : list[_]) -> x)
let exp = [%expect "out"]
let markers = region_ (exclave_ stack_ (f x [@nontail]))
let forgotten = forget x, y in x
let attributed = f x [@warning "-all"]
let m =
  match e with
  | _ -> 1
  | x -> 2
  | 'c' -> 3
  | (a, b) -> 4
  | [|a; b|] -> 5
  | [|a; ..|] -> 6
  | *p -> 7
  | C -> 8
  | M.C (p, q) -> 9
  | {x = p; M.y = q} -> 10
  | `A -> 11
  | `A p -> 12
  | {`x = p} -> 13
  | {`x = p; ..} -> 14
  | {`x = p; ..rest} -> 15
  | A | B -> 16
  | exception E -> 17
|}
  ; {|
let modes
  (a : int @ const static global writable)
  (b : int @ portable gc regional read_only)
  (c : int @ nonportable external local)
  (d : int @ local 'm)
  (e : int @ meet('m, 'n))
  (f : int @ 'm[<= global, >= portable, <= 'n, >= stage('a, 'b)])
  = ()
let row_constrained (r : {..'r} with ..'r : pointer_free) = r
let constrained (x : 'a with 'm <= portable and 'a : pointer_free) =
  (x : int with provenance('m) <= static_if_const(stage('n))
           and stage('m) <= const_if_static(provenance('n))
           and release(meet(locality('m), global)) <= locality('n)
           and meet(access('m), access('n)) <= access('o)
           and stage('m, 'n) <= stage('o))
|}
  ; {|
let row_imp (r : {..'r} with ..'r : Copy) = r
let imp_ty (f : {M : Show} -> M.t -> string) = f
let tf {M : Show with type A.t['a] = 'a with module Sub = N} x = M.show x
let nonrec tg {M : sig
  type t
  val x : int
  val mut y : int
  val curried : int -> @(local) int -> int
  val pkg : (module S) -> unit
  val bounded :
    (int -> int)
    where ..'r <= {a : int; ..'s} except [a] under [closure; closure local; region; exclave],
          'p <= 'q,
          'p => 'a = int,
          'p => assign(x : int @ 'm <= 'n under [region])
    with 'm <= 'n
  exception E of int
  module Sub : S
  module A = M
  module F (X : S) : T
  implicit module I ['a] {E : S} : S with type t = 'a
  module type T = S
  include S
  include .~(sig_gen 1)
  val%apply.M.wrap w : int
  include%apply.(f 1) (sig
    val z : int
  end)
  default %apply.M.const_vals
  %%apply.M.rest
end} x = x
module type Top_sig = sig
  type t
  val x : int
end
module Sealed : Top_sig = struct
  type t = int
  let x = 1
end
module Sealed_alias : Top_sig = Sealed
module Fun (X : Top_sig) : Top_sig = struct
  type t = X.t
  let x = X.x
end
module App : Top_sig = Fun (Sealed) (struct let y = 2 end)
let imp_exprs =
  let f {M : Show} x = M.show x in
  let nonrec g {M : Show} x = M.show x in
  let h = fun {M : Show} x -> M.show x in
  let a = f {Int_show} 1 in
  let module L1 = struct let x = 1 end in
  let module L2 : S = M in
  let module L3 = F (M) in
  let module L4 = (val p : S) in
  let module L5 = (M : S) in
  let implicit module L6 : S = struct let x = 1 end in
  (g 1, h 1, a, L1.x, L2.x, L3.x, L4.x, L5.x, L6.x)
implicit module Im1 ['a] {E : S} : S with type t = 'a = struct
  type t = 'a
end
implicit module Im2 = M
implicit module Im3 = F (M) (struct let x = 1 end)
let%apply.M.wrap m_let =
  let%apply.M.bind x = 1 in
  let%apply.(f 2) y = x in
  y
include%apply.M.block (struct
  let a = 1
end)
default %apply.M.def
%%apply.(M.rest 1)
type co_t['k] = (int @ local =[string @ global]=> bool @ local)['k]
type co_wild = (int =[string]=> bool)[_]
type co_bare = int =[string]=> bool
type co_named = (unit =[req]=> int)[Read_k]
type uarr_t['k] = (int @ local => string @ local)['k]
type uarr_wild = (int => string)[_]
type uarr_bare = int => string
let co_e = fun x => yield x
let co_unit = fun () : int => yield_from (&c) 1
let uclos_e = fun (a, b) =>> f a b
let co_annot = fun (x : int @ local) => yield (f x)
|}
  ]
;;

let parse source =
  match Parser.program ~file:"t.stag" source with
  | Ok program -> program
  | Error error -> raise_s [%sexp (error : Parser.Error.t)]
;;

(* [Decl_path.Resolved] and [Resolved_module] aren't written in source: they're
   made by erasure and generated code. *)
let resolved : Syntax.Program.t =
  let at txt = Located.create ~loc:Loc.none txt in
  let resolved name =
    at (Syntax.Decl_path.Resolved (Syntax.Decl_name.of_canonical name))
  in
  let expr desc : Syntax.Expr.t = at desc in
  [ at
      (Syntax.Toplevel.Let
         ( at "resolved"
         , []
         , []
         , Syntax.Annot.none
         , expr
             (Tuple
                [ expr
                    (Var
                       ( Resolved
                           (Syntax.Decl_name.of_canonical
                              (Canonical_name.create
                                 (Module_path.of_names Program [ "A" ])
                                 "x"))
                       , Syntax.Annot.none ))
                ; expr
                    (Construct
                       ( resolved
                           (Canonical_name.create
                              (Module_path.of_names Program [ "A" ])
                              "C")
                       , [] ))
                ; expr
                    (Field
                       ( expr
                           (Var (Path (Syntax.Path.name "v"), Syntax.Annot.none))
                       , resolved
                           (Canonical_name.create
                              (Module_path.of_names Program [ "A" ])
                              "f") ))
                ; expr
                    (Type
                       (at
                          (Syntax.Type_expr.Con
                             ( resolved
                                 (Canonical_name.create
                                    (Module_path.of_names Program [ "A" ])
                                    "t")
                             , [] ))))
                ; expr
                    (In_viewpoint
                       { viewpoint = Module_path.of_names Program [ "A" ]
                       ; sealed_ty = Some Type.int
                       ; expr = expr (Lit (Int 42L))
                       })
                ]) ))
  ; at
      (Syntax.Toplevel.Module_alias
         ( at "In_program"
         , None
         , at
             (Syntax.Decl_path.Resolved_module
                (Module_path.of_names Program [ "A"; "B" ])) ))
  ; at
      (Syntax.Toplevel.Module_alias
         ( at "In_prelude"
         , None
         , at
             (Syntax.Decl_path.Resolved_module
                (Module_path.of_names Prelude [ "Stag" ])) ))
  ; at
      (Syntax.Toplevel.Module_alias
         ( at "Applied"
         , None
         , at
             (Syntax.Decl_path.Resolved_module
                { root = Program
                ; segments =
                    [ Apply (Name "F", [ Module_path.of_names Program [ "A" ] ])
                    ; Name "B"
                    ]
                }) ))
  ]
;;

let programs = List.map sources ~f:parse @ [ resolved ]

(* The constructors [value] uses, by name. *)
let rec constructors_of (value : Treewalk.Value.t) =
  let union values =
    List.map values ~f:constructors_of |> Canonical_name.Set.union_list
  in
  match value with
  | Construct (ref, args) -> Set.add (union args) ref.name
  | Tuple values -> union values
  | Poly_record fields -> union (Map.data fields)
  | Ptr { cell; path } ->
    constructors_of (Treewalk.Value.load ~cell ~path |> Or_error.ok_exn)
  | Box value -> constructors_of value
  | _ -> Canonical_name.Set.empty
;;

(* The constructors of the prelude's syntax types: those of [Stag] but its
   reflection of declarations ([Type] and [Type_ref]). *)
let syntax_constructors =
  lazy
    (let stamps = Stamp_counter.create () in
     let signature =
       Typecheck.prelude_signature
         (Typecheck.create
            ~stamps
            ~interpreter:(Interpreter.create Treewalk.interpreter ~stamps)
            ())
     in
     let rec go path (items : Signature.t) =
       List.concat_map items ~f:(function
         | Module { name; items } ->
           (match path, name with
            | [ "Stag" ], ("Type" | "Type_ref") -> []
            | _ -> go (path @ [ name ]) items)
         | Type { kind = Variant constructors; _ }
           when List.is_prefix path ~prefix:[ "Stag" ] ~equal:String.equal ->
           List.map constructors ~f:(fun { name; _ } ->
             Canonical_name.prelude path name)
         | _ -> [])
     in
     go [] signature |> Canonical_name.Set.of_list)
;;

let%expect_test "every syntax constructor round trips in every runtime" =
  let runtime_types = force Test_values.prelude_runtime_types in
  let used =
    Test_values.with_state (fun state ->
      List.map programs ~f:(fun program ->
        let value = Treewalk.Syntax_value.Program.to_value program in
        let treewalk =
          Treewalk.Syntax_value.Program.of_value value ~loc:Loc.none
          |> Or_error.map ~f:(Syntax.Program.equal program)
        in
        let runtime_eval =
          let value = Syntax_lift.program ~state ~runtime_types program in
          let decoded =
            Value.to_syntax Program value ~loc:Loc.none
            |> Or_error.map ~f:(Syntax.Program.equal program)
          in
          Value.release value;
          decoded
        in
        print_s
          [%message
            (treewalk : bool Or_error.t) (runtime_eval : bool Or_error.t)];
        constructors_of value)
      |> Canonical_name.Set.union_list)
  in
  let unused = Set.diff (force syntax_constructors) used in
  let unknown =
    Set.filter used ~f:(fun (name : Canonical_name.t) ->
      match name.module_ with
      | { root = Prelude; segments = Name "Stag" :: _ } -> true
      | _ -> false)
    |> Fn.flip Set.diff (force syntax_constructors)
  in
  print_s
    [%message (unused : Canonical_name.Set.t) (unknown : Canonical_name.Set.t)];
  [%expect
    {|
    ((treewalk (Ok true)) (runtime_eval (Ok true)))
    ((treewalk (Ok true)) (runtime_eval (Ok true)))
    ((treewalk (Ok true)) (runtime_eval (Ok true)))
    ((treewalk (Ok true)) (runtime_eval (Ok true)))
    ((treewalk (Ok true)) (runtime_eval (Ok true)))
    ((unused
      (prelude.Stag.Mode_expr.Atom.Borrowed prelude.Stag.Mode_expr.Atom.Owned
       prelude.Stag.Mode_expr.Axis.Ownership
       prelude.Stag.Type_expr.Frame_ability.Copy
       prelude.Stag.Type_expr.Frame_ability.Free))
     (unknown ()))
    |}]
;;

let%expect_test "Sig_item, Sig_items, and Toplevel round trip in every runtime" =
  let runtime_types = force Test_values.prelude_runtime_types in
  let items =
    match
      Parser.interface
        ~file:"t.stagi"
        {|default %apply.Stag.Sig.const_vals
type t
val x : int
val mut y : string @@ read_only
include S
include .~(gen 1)
|}
    with
    | Ok iface -> Interface.items iface
    | Error err -> raise_s [%sexp (err : Parser.Error.t)]
  in
  let toplevels =
    parse
      {|module type S = sig type t include .~e end
module Sealed : S = struct type t = int end
module Sealed_alias : S = Sealed
module F (X : S) : S = struct type t = X.t end
module A : S = F (Sealed)
|}
  in
  Test_values.with_state (fun state ->
    let sig_item_ok =
      List.for_all items ~f:(fun item ->
        let tw =
          Treewalk.Syntax_value.Sig_item.to_value item
          |> Treewalk.Syntax_value.Sig_item.of_value ~loc:Loc.none
          |> Or_error.ok_exn
        in
        let rv = Syntax_lift.sig_item ~state ~runtime_types item in
        let re = Value.to_syntax Sig_item rv ~loc:Loc.none |> Or_error.ok_exn in
        Value.release rv;
        Syntax.Module_type.Item.equal item tw
        && Syntax.Module_type.Item.equal item re)
    in
    let sig_items_ok =
      let tw =
        Treewalk.Syntax_value.Sig_items.to_value items
        |> Treewalk.Syntax_value.Sig_items.of_value ~loc:Loc.none
        |> Or_error.ok_exn
      in
      let rv = Syntax_lift.sig_items ~state ~runtime_types items in
      let re = Value.to_syntax Sig_items rv ~loc:Loc.none |> Or_error.ok_exn in
      Value.release rv;
      List.equal Syntax.Module_type.Item.equal items tw
      && List.equal Syntax.Module_type.Item.equal items re
    in
    let toplevel_ok =
      List.for_all toplevels ~f:(fun top ->
        let tw =
          Treewalk.Syntax_value.Toplevel.to_value top
          |> Treewalk.Syntax_value.Toplevel.of_value ~loc:Loc.none
          |> Or_error.ok_exn
        in
        let rv = Syntax_lift.toplevel ~state ~runtime_types top in
        let re = Value.to_syntax Toplevel rv ~loc:Loc.none |> Or_error.ok_exn in
        Value.release rv;
        Syntax.Toplevel.equal top tw && Syntax.Toplevel.equal top re)
    in
    print_s
      [%message (sig_item_ok : bool) (sig_items_ok : bool) (toplevel_ok : bool)]);
  [%expect {| ((sig_item_ok true) (sig_items_ok true) (toplevel_ok true)) |}]
;;
