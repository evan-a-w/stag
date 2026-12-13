open! Import

type t =
  { ty_map : Type.ty Int.Map.t
  ; row_map : Type.row Int.Map.t
  ; pres_map : Type.presence Int.Map.t
  ; modes : Mode_instance.t
  }

let empty =
  { ty_map = Int.Map.empty
  ; row_map = Int.Map.empty
  ; pres_map = Int.Map.empty
  ; modes = Mode_instance.empty
  }
;;

let modes t = t.modes
let empty_global = { empty with modes = Mode_instance.empty_global }
let global t = { t with modes = Mode_instance.to_lower_unpinned t.modes }

let is_empty t =
  Map.is_empty t.ty_map && Map.is_empty t.row_map && Map.is_empty t.pres_map
;;

let rec apply_ty t ~fresh_id ~resolving ty =
  if is_empty t then ty else Type.map_ty (mapper t ~fresh_id ~resolving) ty

and apply_row t ~fresh_id ~resolving row =
  if is_empty t then row else Type.map_row (mapper t ~fresh_id ~resolving) row

and apply_pres t ~resolving pres =
  match Type.canonical_presence pres with
  | (Present | Absent) as p -> p
  | PVar var ->
    (match Map.find t.pres_map var.id with
     | Some bound when not (Set.mem resolving var.id) ->
       apply_pres t ~resolving:(Set.add resolving var.id) bound
     | Some _ | None -> PVar var)

and mapper t ~fresh_id ~resolving : Type.Mapper.t =
  { keeps =
      (fun var ->
        (not (Map.mem t.ty_map var.id))
        && (not (Map.mem t.row_map var.id))
        && not (Map.mem t.pres_map var.id))
  ; ty =
      (fun var ->
        match Map.find t.ty_map var.id with
        | Some bound when not (Set.mem resolving var.id) ->
          apply_ty t ~fresh_id ~resolving:(Set.add resolving var.id) bound
        | Some _ | None -> TVar var)
  ; row =
      (fun var ->
        match Map.find t.row_map var.id with
        | Some bound when not (Set.mem resolving var.id) ->
          apply_row t ~fresh_id ~resolving:(Set.add resolving var.id) bound
        | Some _ | None -> RVar var)
  ; presence =
      (fun var ->
        match Map.find t.pres_map var.id with
        | Some bound when not (Set.mem resolving var.id) ->
          apply_pres t ~resolving:(Set.add resolving var.id) bound
        | Some _ | None -> PVar var)
  ; mode = Fn.id
  ; id = fresh_id
  }
;;

let apply t ~fresh_id ty = apply_ty t ~fresh_id ~resolving:Int.Set.empty ty

let expand_alias_once aliases ~fresh_id name args =
  Alias_expansion.expand_once
    ~find:(Runtime_types.Resolver.find aliases)
    ~fresh_id
    name
    args
;;

let match_scheme ~aliases ~fresh_id ~parent ~caller ~observed ~scheme ~instance =
  let inst = apply caller ~fresh_id instance in
  let expand = expand_alias_once aliases ~fresh_id in
  let matched =
    Type_match.match_vars
      ~expand
      ~preserve_tail:true
      ~init:
        { ty_map = parent.ty_map
        ; row_map = parent.row_map
        ; pres_map = parent.pres_map
        }
      ~scheme
      ~instance:inst
  in
  let same_maps =
    phys_equal matched.ty_map parent.ty_map
    && phys_equal matched.row_map parent.row_map
    && phys_equal matched.pres_map parent.pres_map
  in
  let modes =
    if observed
    then
      Mode_instance.match_
        ~expand
        ~parent:parent.modes
        ~caller:caller.modes
        ~nested:true
        ~observed:true
        ~scheme
        ~instance:inst
    else parent.modes
  in
  if same_maps && Mode_instance.equal modes parent.modes
  then parent
  else
    { ty_map = matched.ty_map
    ; row_map = matched.row_map
    ; pres_map = matched.pres_map
    ; modes = (if observed then modes else Mode_instance.empty)
    }
;;

(* The mode variables of the types substituted are those of the trees the
   instances were made from: what the instance fixes of them is in [modes]. *)
let same a b =
  let same_var _ _ = true in
  phys_equal a b
  || (Map.equal (Type.same_ty_structurally ~same_var) a.ty_map b.ty_map
      && Map.equal (Type.same_row ~same_var) a.row_map b.row_map
      && Map.equal Type.same_presence a.pres_map b.pres_map
      && Mode_instance.equal a.modes b.modes)
;;
