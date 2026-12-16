open! Import
open Syntax
module Lift = Stag_syntax.Lift

(* The constructors of the prelude's [Stag] whose one argument is a [ptr], with
   how many components it points to, as [Lift.indirect_arity] has them. *)
let indirect_constructors program =
  let rec toplevels prefix (items : Toplevel.t list) =
    List.concat_map items ~f:(fun item ->
      match item.txt with
      | Module (name, items) -> toplevels (prefix @ [ name.txt ]) items
      | Type { kind = Variant constructors; _ } ->
        List.filter_map constructors ~f:(fun (name, args) ->
          match args with
          | [ { txt = Con ({ txt = Path path; _ }, [ pointee ]); _ } ]
            when [%equal: string list option] (Path.names path) (Some [ "ptr" ])
            ->
            let arity =
              (* [ptr[{`x : t}]] parses as a row argument. *)
              match pointee with
              | Ty { txt = Tuple components; _ } -> List.length components
              | Ty _ | Row _ | Mode _ -> 1
            in
            Some
              ( Canonical_name.create
                  (Module_path.of_names Prelude prefix)
                  name.txt
              , arity )
          | _ -> None)
      | _ -> [])
  in
  toplevels [] program
  |> List.filter ~f:(fun ((name : Canonical_name.t), _) ->
    match name.module_.segments with
    | Name "Stag" :: _ -> true
    | _ -> false)
;;

let%expect_test "Lift.indirect_arity matches the prelude's declarations" =
  let path = "../../../stdlib/prelude/prelude.stag" in
  let program =
    match Parser.program ~file:path (In_channel.read_all path) with
    | Ok program -> program
    | Error _ -> failwith "the prelude doesn't parse"
  in
  let declared = indirect_constructors program in
  let sort = List.sort ~compare:[%compare: Canonical_name.t * int] in
  print_s [%sexp (declared : (Canonical_name.t * int) list)];
  print_s
    [%message
      "equal"
        ~_:
          ([%equal: (Canonical_name.t * int) list]
             (sort declared)
             (sort Lift.indirect_constructors)
           : bool)];
  [%expect
    {|
    ((prelude.Stag.Mode_expr.Exclave 1) (prelude.Stag.Mode_expr.Bounded 2)
     (prelude.Stag.Mode_expr.Term.Meet 2)
     (prelude.Stag.Mode_expr.Term.Meet_terms 2)
     (prelude.Stag.Mode_expr.Term.Release 1)
     (prelude.Stag.Mode_expr.Term.Static_if_const 1)
     (prelude.Stag.Mode_expr.Term.Const_if_static 1)
     (prelude.Stag.Mode_expr.Constraint.Submode 2)
     (prelude.Stag.Type_expr.Arrow 2) (prelude.Stag.Type_expr.Implicit_arrow 3)
     (prelude.Stag.Type_expr.Code 1) (prelude.Stag.Type_expr.Mut 1)
     (prelude.Stag.Type_expr.Immut 1) (prelude.Stag.Type_expr.Maybe_mut 2)
     (prelude.Stag.Type_expr.Maybe_present 2)
     (prelude.Stag.Type_expr.Recursive 2) (prelude.Stag.Type_expr.Splice 1)
     (prelude.Stag.Type_expr.Moded 2) (prelude.Stag.Type_expr.Write_mode 2)
     (prelude.Stag.Type_expr.Constrained 2) (prelude.Stag.Type_expr.Modality 2)
     (prelude.Stag.Type_expr.Curried_arrow 3) (prelude.Stag.Type_expr.Bounded 2)
     (prelude.Stag.Type_expr.Coroutine 1)
     (prelude.Stag.Type_expr.Unboxed_arrow 1)
     (prelude.Stag.Type_expr.Row.Extend 3) (prelude.Stag.Type_expr.Row.Absent 2)
     (prelude.Stag.Module_type.Item.Apply 2) (prelude.Stag.Module_type.With 2)
     (prelude.Stag.Module_type.Functor 3) (prelude.Stag.Module_expr.Apply 2)
     (prelude.Stag.Module_expr.Unpack 2) (prelude.Stag.Module_expr.Constrained 2)
     (prelude.Stag.Pattern.Deref 1) (prelude.Stag.Pattern.Poly_variant 2)
     (prelude.Stag.Pattern.Exception 1) (prelude.Stag.Pattern.Or 2)
     (prelude.Stag.Expr.App 2) (prelude.Stag.Expr.Implicit_app 2)
     (prelude.Stag.Expr.Let 6) (prelude.Stag.Expr.Let_nonrec 6)
     (prelude.Stag.Expr.Seq 2) (prelude.Stag.Expr.Let_mut 4)
     (prelude.Stag.Expr.Assign 2) (prelude.Stag.Expr.Store 2)
     (prelude.Stag.Expr.Fun 3) (prelude.Stag.Expr.Splice 1)
     (prelude.Stag.Expr.Quote 1) (prelude.Stag.Expr.Index 2)
     (prelude.Stag.Expr.Index_set 3) (prelude.Stag.Expr.Deref 1)
     (prelude.Stag.Expr.Field 2) (prelude.Stag.Expr.Record_update 2)
     (prelude.Stag.Expr.Match 2) (prelude.Stag.Expr.Poly_field 2)
     (prelude.Stag.Expr.Poly_extend 2) (prelude.Stag.Expr.Poly_restrict 2)
     (prelude.Stag.Expr.Poly_update 2) (prelude.Stag.Expr.Poly_variant 2)
     (prelude.Stag.Expr.Stack 1) (prelude.Stag.Expr.Exclave 1)
     (prelude.Stag.Expr.Region 1) (prelude.Stag.Expr.Nontail 1)
     (prelude.Stag.Expr.Annotated 2) (prelude.Stag.Expr.Forget 2)
     (prelude.Stag.Expr.Attributed 2) (prelude.Stag.Expr.Addr 1)
     (prelude.Stag.Expr.At_offset 2) (prelude.Stag.Expr.Let_module 1)
     (prelude.Stag.Expr.Apply_macro 2) (prelude.Stag.Expr.Coroutine 1)
     (prelude.Stag.Expr.Yield 1) (prelude.Stag.Expr.Yield_from 2)
     (prelude.Stag.Toplevel.Attributed 2) (prelude.Stag.Toplevel.Apply 2))
    (equal true)
    |}]
;;
