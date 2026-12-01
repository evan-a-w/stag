open! Import

module Leaf = struct
  type t =
    | Value of Type.ty
    | Array_buffer
end

type t =
  { leaves : Leaf.t Int.Table.t
  ; taken : Int.Hash_set.t
  }

let create () = { leaves = Int.Table.create (); taken = Int.Hash_set.create () }
let add_leaf t ~word leaf = Hashtbl.set t.leaves ~key:word ~data:leaf

let take_pending t =
  let pending =
    Hashtbl.to_alist t.leaves
    |> List.filter ~f:(fun (word, _) -> not (Hash_set.mem t.taken word))
    |> List.sort ~compare:(fun (a, _) (b, _) -> Int.compare a b)
  in
  List.iter pending ~f:(fun (word, _) -> Hash_set.add t.taken word);
  pending
;;
