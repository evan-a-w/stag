open! Import

module Call_signature = struct
  module T = struct
    type t =
      { params : Ty.t list
      ; ret : Ty.t option
      }
    [@@deriving compare, hash, sexp_of]
  end

  include T
  include Hashable.Make_plain (T)
end

let register_info (fn : Func.t) =
  let types = Vreg.Table.create () in
  let fn_addrs = Vreg.Table.create () in
  let record (v, ty) = Hashtbl.set types ~key:v ~data:ty in
  List.iter fn.params ~f:record;
  Array.iter fn.blocks ~f:(fun (block : Block.t) ->
    List.iter block.params ~f:record;
    Array.iter block.instrs ~f:(fun (instr : Instr.t) ->
      Option.iter instr.dst ~f:record;
      match instr.dst, instr.op with
      | Some (v, _), Fn_addr id -> Hashtbl.set fn_addrs ~key:v ~data:id
      | _ -> ()));
  types, fn_addrs
;;

let callees (fn : Func.t) ~direct ~indirect =
  let info = lazy (register_info fn) in
  let targets = ref [] in
  let add vertex = targets := vertex :: !targets in
  let add_direct id = Option.iter (direct id) ~f:add in
  let add_indirect fn_ptr args ret =
    let types, fn_addrs = Lazy.force info in
    match Hashtbl.find fn_addrs fn_ptr with
    | Some id -> add_direct id
    | None ->
      Option.iter
        (List.map args ~f:(Hashtbl.find types) |> Option.all)
        ~f:(fun params -> add (indirect { Call_signature.params; ret }))
  in
  Array.iter fn.blocks ~f:(fun (block : Block.t) ->
    Array.iter block.instrs ~f:(fun (instr : Instr.t) ->
      match instr.op with
      | Direct_call { callee; _ } -> add_direct callee
      | Indirect_call { fn_ptr; args; ret_ty } ->
        add_indirect fn_ptr args ret_ty
      | _ -> ());
    match block.term with
    | Tail_call { callee = Direct id; _ } -> add_direct id
    | Tail_call { callee = Indirect { fn_ptr; ret_ty }; args } ->
      add_indirect fn_ptr args ret_ty
    | _ -> ());
  !targets
;;

let recursive_of_array (functions : Func.t array) =
  let n = Array.length functions in
  let ids = Fn_id.Table.create ~size:n () in
  Array.iteri functions ~f:(fun i fn -> Hashtbl.set ids ~key:fn.id ~data:i);
  (* Vertices after the functions share the fan-out of all indirect calls with
     the same signature. *)
  let signatures = Call_signature.Table.create () in
  let indirect signature =
    Hashtbl.find_or_add signatures signature ~default:(fun () ->
      n + Hashtbl.length signatures)
  in
  let direct = Hashtbl.find ids in
  let calls = Array.map functions ~f:(callees ~direct ~indirect) in
  let successors =
    Array.append calls (Array.create ~len:(Hashtbl.length signatures) [])
  in
  if not (Hashtbl.is_empty signatures)
  then
    Array.iteri functions ~f:(fun i fn ->
      let signature =
        { Call_signature.params = List.map fn.params ~f:snd; ret = fn.ret }
      in
      Option.iter (Hashtbl.find signatures signature) ~f:(fun v ->
        successors.(v) <- i :: successors.(v)));
  let add acc v = if v < n then Set.add acc functions.(v).id else acc in
  Stag_common.Scc.topological_components ~successors
  |> List.fold ~init:Fn_id.Set.empty ~f:(fun acc -> function
    | [ v ] when not (List.mem successors.(v) v ~equal:Int.equal) -> acc
    | component -> List.fold component ~init:acc ~f:add)
;;

let recursive_functions (program : Program.t) =
  recursive_of_array (Array.of_list (Map.data program.functions))
;;

let recursive_functions_subset (program : Program.t) subset =
  let functions =
    Set.to_list subset
    |> List.filter_map ~f:(Map.find program.functions)
    |> Array.of_list
  in
  recursive_of_array functions
;;
