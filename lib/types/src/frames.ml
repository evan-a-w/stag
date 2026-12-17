open! Import

module Sealed = struct
  module Instances = struct
    type t =
      { free : Canonical_name.t
      ; copy : Canonical_name.t option
      }
  end

  type t =
    { witness : Frame_witness.t
    ; owner : Module_path.t
    }
end

module Instance_type = struct
  type t =
    { param : int
    ; segments : Module_path.segment list
    ; name : string
    }
  [@@deriving sexp_of, equal]
end

module Instance_types = struct
  type t =
    | Held of Instance_type.t list
    | Constructors_held
  [@@deriving sexp_of]
end

type t =
  { literals : (Coroutine_id.t * Frame_decl.t) Coroutine_id.Table.t
  ; sealed : Sealed.t Frame_id.Table.t
  ; not_by_type : Coroutine_id.Hash_set.t
  ; instance_types : Instance_types.t Coroutine_id.Table.t
  }

let create () =
  { literals = Coroutine_id.Table.create ()
  ; sealed = Frame_id.Table.create ()
  ; not_by_type = Coroutine_id.Hash_set.create ()
  ; instance_types = Coroutine_id.Table.create ()
  }
;;

let record_instance_types t id types =
  Hashtbl.set t.instance_types ~key:id ~data:types
;;

let instance_types t id = Hashtbl.find t.instance_types id
let record_literal t id decl = Hashtbl.set t.literals ~key:id ~data:(id, decl)

module Copy_mismatch = struct
  type t =
    | Other_literal of { recorded : Loc.t }
    | Other_shape
end

let record_copy t (id : Coroutine_id.t) decl =
  Hash_set.add t.not_by_type id;
  match Hashtbl.find t.literals id with
  | None ->
    Hashtbl.set t.literals ~key:id ~data:(id, decl);
    Ok ()
  | Some (recorded, _) when not (Loc.equal recorded.loc id.loc) ->
    Error (Copy_mismatch.Other_literal { recorded = recorded.loc })
  | Some (_, recorded) ->
    if Frame_decl.same_shape recorded decl then Ok () else Error Other_shape
;;

let find_literal t id = Option.map (Hashtbl.find t.literals id) ~f:snd

let close_literal t id ~id:fresh_id =
  Hashtbl.change t.literals id ~f:(function
    | None -> None
    | Some (literal, decl) ->
      Some (literal, Frame_decl.abstract_self_types decl ~id:fresh_id))
;;

let mark_resumed_through_frame t id = Hash_set.add t.not_by_type id
let resumes_by_type t id = not (Hash_set.mem t.not_by_type id)

let record_sealed t id (sealed : Sealed.t) =
  match Hashtbl.add t.sealed ~key:id ~data:sealed with
  | `Duplicate | `Ok -> ()
;;

let find_sealed t id = Hashtbl.find t.sealed id
let sealed t = Hashtbl.to_alist t.sealed

let expand_sealed t ~id frame args =
  let%map.Option { Sealed.witness; owner = _ } = find_sealed t frame in
  Frame_witness.instantiate witness ~id args
;;

let resolve t ~id ty =
  let rec go ~seen (ty : Type.ty) =
    match Type.canonical_ty ty with
    | TFrame { id = Sealed _ as frame_id; args } as frame ->
      if List.mem seen frame_id ~equal:Frame_id.equal
      then frame
      else (
        match expand_sealed t ~id frame_id args with
        | Some ty -> go ~seen:(frame_id :: seen) ty
        | None -> frame)
    | ty -> ty
  in
  go ~seen:[] ty
;;

let resolve_deep t ~id ty =
  let rec go ty ~seen =
    Type.rewrite_frames
      ty
      ~id
      ~needs_rewrite:(fun frame ->
        (match frame with
         | Sealed _ -> true
         | Literal _ -> false)
        && (not (List.mem seen frame ~equal:Frame_id.equal))
        && Hashtbl.mem t.sealed frame)
      ~rewrite_frame:(fun frame args ->
        match expand_sealed t ~id frame args with
        | Some ty -> go ty ~seen:(frame :: seen)
        | None -> TFrame { id = frame; args })
  in
  go ty ~seen:[]
;;
