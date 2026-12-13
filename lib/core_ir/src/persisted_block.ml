open! Import

module Leaf = struct
  type t =
    | Value of Type.ty
    | Array_buffer

  let key = function
    | Value ty -> Some (Mono_type.Subst.key_of_concrete_ty ty)
    | Array_buffer -> None
  ;;

  let to_string_hum = function
    | Value ty -> Type.to_string_hum ty
    | Array_buffer -> "an array's buffer"
  ;;
end

type t =
  { leaves : Leaf.t Int.Table.t
  ; taken : Int.Hash_set.t
  ; exn_tags : Int.Hash_set.t
  ; taken_exn_tags : Int.Hash_set.t
  }

let create () =
  { leaves = Int.Table.create ()
  ; taken = Int.Hash_set.create ()
  ; exn_tags = Int.Hash_set.create ()
  ; taken_exn_tags = Int.Hash_set.create ()
  }
;;

let add_leaf t ~word leaf =
  match Hashtbl.find t.leaves word with
  | None ->
    Hashtbl.set t.leaves ~key:word ~data:leaf;
    Ok ()
  | Some existing ->
    if [%equal: Mono_type.Key.t option] (Leaf.key existing) (Leaf.key leaf)
    then Ok ()
    else
      Or_error.error_s
        [%message
          "Persistent_lift: a heap word is reached at two types"
            (word : int)
            ~first:(Leaf.to_string_hum existing : string)
            ~then_:(Leaf.to_string_hum leaf : string)]
;;

let add_exn_tag t ~byte_offset = Hash_set.add t.exn_tags byte_offset

let take_pending t =
  let pending =
    Hashtbl.to_alist t.leaves
    |> List.filter ~f:(fun (word, _) -> not (Hash_set.mem t.taken word))
    |> List.sort ~compare:(fun (a, _) (b, _) -> Int.compare a b)
  in
  List.iter pending ~f:(fun (word, _) -> Hash_set.add t.taken word);
  pending
;;

let take_pending_exn_tags t =
  let pending =
    Hash_set.to_list t.exn_tags
    |> List.filter ~f:(fun off -> not (Hash_set.mem t.taken_exn_tags off))
    |> List.sort ~compare:Int.compare
  in
  List.iter pending ~f:(fun off -> Hash_set.add t.taken_exn_tags off);
  pending
;;
