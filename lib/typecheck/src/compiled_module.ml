open! Import

type 'other t =
  | Sig of
      { path : Module_path.t
      ; sig_ : Compiled_sig.t
      ; describes : 'other option
      }
  | Other of 'other

module Unresolved = struct
  type t =
    | Unbound
    | Cycle of Module_path.t
  [@@deriving sexp_of]
end

let rec resolve' fresh ~lookup ~member ~following path =
  match lookup path with
  | Some resolved -> Ok resolved
  | None ->
    (match Module_path.split_last path with
     | None -> Error Unresolved.Unbound
     | Some (parent, segment) ->
       let%bind.Result parent =
         resolve' fresh ~lookup ~member ~following parent
       in
       step fresh ~lookup ~member ~following parent segment)

and step fresh ~lookup ~member ~following parent segment =
  let unbound = Error Unresolved.Unbound in
  match parent, (segment : Module_path.segment) with
  | Other other, Name name ->
    Result.of_option (member other name) ~error:Unresolved.Unbound
  | Other _, (Apply _ | Struct_arg _) | Sig _, Struct_arg _ -> unbound
  | Sig { sig_ = Functor _; _ }, (Name _ | Apply _) -> unbound
  | Sig { path; sig_ = Sig { items; _ }; describes }, Name name ->
    (match
       List.find_map items ~f:(function
         | Compiled_sig.Item.Module { name = name'; sig_; _ }
           when String.equal name' name -> Some (`Sig sig_)
         | Module_alias { name = name'; target; _ } when String.equal name' name
           -> Some (`Alias target)
         | _ -> None)
     with
     | Some (`Sig sig_) ->
       let path = Module_path.child path segment in
       let describes =
         Option.bind describes ~f:(fun other ->
           match member other name with
           | Some (Other other) -> Some other
           | Some (Sig { describes; _ }) -> describes
           | None -> None)
       in
       Ok
         (Sig
            { path
            ; sig_ = Compiled_sig.instantiate_top fresh ~target:path sig_
            ; describes
            })
     | Some (`Alias target) ->
       if Set.mem following target
       then Error (Unresolved.Cycle target)
       else
         resolve'
           fresh
           ~lookup
           ~member
           ~following:(Set.add following target)
           target
     | None -> unbound)
  | Sig { path; sig_ = Sig _ as sig_; describes = _ }, Apply _ ->
    (match Compiled_sig.descend fresh sig_ [ segment ] with
     | Some sig_ ->
       Ok
         (Sig { path = Module_path.child path segment; sig_; describes = None })
     | None -> unbound)
;;

let resolve fresh ~lookup ~member path =
  resolve' fresh ~lookup ~member ~following:Module_path.Set.empty path
;;

let descend fresh ~lookup ~member start segments =
  List.fold_result segments ~init:start ~f:(fun parent segment ->
    step fresh ~lookup ~member ~following:Module_path.Set.empty parent segment)
;;
