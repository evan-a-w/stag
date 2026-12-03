open! Import

(* [ty] with its resolved names blanked, and the names in order. *)
let blanked ty =
  let names = Queue.create () in
  let visitor =
    { (Traverse.Visitor.default ~enter:(fun () _ -> ()) ~into_expansions:true) with
      decl_path =
        (fun () _ (path : Syntax.Decl_path.t Located.t) ->
          match path.txt with
          | Resolved name ->
            Queue.enqueue names name;
            { path with txt = Resolved "" }
          | Path _ | Root _ -> path)
    }
  in
  let ty = Traverse.type_expr visitor () ty in
  ty, Queue.to_list names
;;

let same_type_expr a b ~same_name =
  let a, a_names = blanked a in
  let b, b_names = blanked b in
  Syntax.Type_expr.equal a b
  &&
  match List.for_all2 a_names b_names ~f:same_name with
  | Ok same -> same
  | Unequal_lengths -> false
;;

let same_decl_ref (a : Decl_ref.t) (b : Decl_ref.t) ~same_name =
  Decl_ref.Kind.equal a.kind b.kind && same_name a.name b.name
;;
