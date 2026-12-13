open! Import

type t =
  { path : Module_path.t
  ; name : string
  ; type_params : (string * Type.arg) list
  ; implicit_params : Compiled_sig.Param.t list
  ; sig_ : Compiled_sig.t
  ; named_sigs : Canonical_name.Set.t
  ; direct_sigs : Canonical_name.Set.t
  ; loc : Loc.t
  }
[@@deriving sexp_of]

let of_compiled_item ~parent (im : Compiled_sig.Implicit_module.t) : t =
  { path = Module_path.child parent (Name im.name)
  ; name = im.name
  ; type_params = im.type_params
  ; implicit_params = im.implicit_params
  ; sig_ = im.sig_
  ; named_sigs = Compiled_sig.named_sigs im.sig_
  ; direct_sigs = Compiled_sig.direct_sigs im.sig_
  ; loc = im.loc
  }
;;

let to_signature_item (t : t) : Signature.Item.t =
  Implicit_module
    { name = t.name
    ; type_params = List.map t.type_params ~f:snd
    ; implicit_params =
        List.map t.implicit_params ~f:(fun { name; self; sig_; loc = _ } ->
          ( name
          , Module_path.self self []
          , Compiled_sig.to_implicit_module_type sig_ ))
    ; body = Compiled_sig.to_implicit_module_type t.sig_
    }
;;

let is_ground t = List.is_empty t.type_params && List.is_empty t.implicit_params
let matches_sig t sig_name = Set.mem t.named_sigs sig_name
let matches_sig_direct t sig_name = Set.mem t.direct_sigs sig_name

type entry = t

module Slice = struct
  type t = (Module_path.t * entry list) list

  let empty = []
  let entries t = t
end

module Store = struct
  type t =
    { by_parent : entry list Module_path.Table.t
    ; by_path : entry Module_path.Table.t
    }

  let create () =
    { by_parent = Module_path.Table.create ()
    ; by_path = Module_path.Table.create ()
    }
  ;;

  let register t ~parent (entry : entry) =
    Hashtbl.set t.by_path ~key:entry.path ~data:entry;
    Hashtbl.update t.by_parent parent ~f:(fun prev ->
      let prev = Option.value prev ~default:[] in
      let replaced = ref false in
      let updated =
        List.map prev ~f:(fun existing ->
          if Module_path.equal existing.path entry.path
          then (
            replaced := true;
            entry)
          else existing)
      in
      if !replaced then updated else updated @ [ entry ])
  ;;

  let in_module t parent =
    Hashtbl.find t.by_parent parent |> Option.value ~default:[]
  ;;

  let find t path = Hashtbl.find t.by_path path

  let slice t ~own : Slice.t =
    Hashtbl.fold t.by_parent ~init:[] ~f:(fun ~key:parent ~data:entries acc ->
      if own parent then (parent, entries) :: acc else acc)
    |> List.sort ~compare:(fun (a, _) (b, _) -> Module_path.compare a b)
  ;;

  let add_slice t (slice : Slice.t) =
    List.iter slice ~f:(fun (parent, entries) ->
      List.iter entries ~f:(register t ~parent))
  ;;
end
