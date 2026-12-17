open! Import

module Point = struct
  type t = T : 'a Mode.Axis.t * 'a -> t
end

let axis : Syntax.Mode_expr.Axis.t -> Mode.Axis.Any.t = function
  | Stage -> T Stage
  | Provenance -> T Provenance
  | Locality -> T Locality
  | Access -> T Access
  | Ownership -> T Ownership
;;

let point : Syntax.Mode_expr.Atom.t -> Point.t = function
  | Const -> T (Stage, Const)
  | Portable -> T (Stage, Portable)
  | Nonportable -> T (Stage, Nonportable)
  | Static -> T (Provenance, Static)
  | Gc -> T (Provenance, Gc)
  | External -> T (Provenance, External)
  | Global -> T (Locality, Global)
  | Regional -> T (Locality, Regional)
  | Local -> T (Locality, Local)
  | Writable -> T (Access, Writable)
  | Read_only -> T (Access, Read_only)
  | Owned -> T (Ownership, Owned)
  | Borrowed -> T (Ownership, Borrowed)
;;

let invalid (atoms : Syntax.Mode_expr.Atom.t list) =
  let has atom = List.mem atoms atom ~equal:Syntax.Mode_expr.Atom.equal in
  if not (has Const)
  then None
  else
    List.find_map
      [ "gc", Syntax.Mode_expr.Atom.Gc; "external", External ]
      ~f:(fun (name, atom) ->
        Option.some_if
          (has atom)
          (sprintf
             "const and %s can't be combined: what is const is computed \
              without running code, so is static"
             name))
;;

let declared ~(default : Mode.Const.t) atoms ~loc =
  match invalid atoms with
  | Some why -> Error (Typecheck_error.create ~loc (Invalid_mode why))
  | None ->
    let const =
      List.fold atoms ~init:default ~f:(fun const atom ->
        let (T (axis, point)) = point atom in
        Mode.Const.set const axis point)
    in
    (match const.stage with
     | Const -> Ok { const with provenance = Static }
     | Portable | Nonportable -> Ok const)
;;

let locality : Syntax.Mode_expr.Atom.t -> Mode.Locality.t = function
  | Global -> Global
  | Regional -> Regional
  | Local -> Local
  | ( Const
    | Portable
    | Nonportable
    | Static
    | Gc
    | External
    | Writable
    | Read_only
    | Owned
    | Borrowed ) as atom ->
    raise_s
      [%message
        "not a locality, as written with a mode variable"
          (atom : Syntax.Mode_expr.Atom.t)]
;;

let modality_error atoms : Typecheck_error.Kind.t option =
  if List.exists atoms ~f:(fun (atom : Syntax.Mode_expr.Atom.t) ->
       match atom with
       | Regional | Local -> true
       | Global
       | Const
       | Portable
       | Nonportable
       | Static
       | Gc
       | External
       | Writable
       | Read_only
       | Owned
       | Borrowed -> false)
  then Some Relative_locality_modality
  else if List.mem atoms Writable ~equal:Syntax.Mode_expr.Atom.equal
  then Some Writable_modality
  else if List.mem atoms Owned ~equal:Syntax.Mode_expr.Atom.equal
  then Some Owned_modality
  else None
;;
