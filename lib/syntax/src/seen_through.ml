open! Import
open Syntax

let canonical ?(own = []) name views =
  { Decl_name.name
  ; views =
      Decl_name.add_views
        name
        (Decl_name.add_views name [] ~added:own)
        ~added:views
  }
;;

let name ?own name views = canonical ?own (Canonical_name.of_string name) views

let decl_path views (path : Decl_path.t) : Decl_path.t =
  match path with
  | Resolved decl -> Resolved (canonical decl.name views ~own:decl.views)
  | Path _ | Root _ | Resolved_module _ -> path
;;

let type_expr views ty =
  match views with
  | [] -> ty
  | _ :: _ ->
    Traverse.type_expr
      { (Traverse.Visitor.default
           ~enter:(fun () (_ : Traverse.Child.t) -> ())
           ~into_expansions:false)
        with
        decl_path =
          (fun () (_ : Traverse.Namespace.t) path ->
            { path with txt = decl_path views path.txt })
      }
      ()
      ty
;;
