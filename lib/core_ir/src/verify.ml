open! Import
open Or_error.Let_syntax

module Def_loc = struct
  type t =
    | Fn_param
    | Block_param of Block_id.t
    | Instr of Block_id.t * int
end

let is_power_of_two n = n > 0 && n land (n - 1) = 0

let check_bounds ~what ~idx ~len =
  if idx >= 0 && idx < len
  then Ok ()
  else
    Or_error.error_s
      [%message
        "Core_ir.Verify: out of bounds" (what : string) (idx : int) (len : int)]
;;

let find_defined ~what map id ~sexp_of_id =
  match Map.find map id with
  | Some x -> Ok x
  | None ->
    Or_error.error_s
      [%message
        "Core_ir.Verify: undefined" (what : string) ~id:(sexp_of_id id : Sexp.t)]
;;

let find_fn ~what (program : Program.t) fid =
  find_defined ~what program.functions fid ~sexp_of_id:Fn_id.sexp_of_t
;;

let find_static ~what (program : Program.t) sid =
  find_defined ~what program.statics sid ~sexp_of_id:Static_id.sexp_of_t
;;

let find_global ~what (program : Program.t) gid =
  find_defined ~what program.globals gid ~sexp_of_id:Global_id.sexp_of_t
;;

(* Each item [iter_names] reports is defined. *)
let check_names_defined ~what (program : Program.t) iter_names =
  let errors = ref [] in
  iter_names ~f:(fun (name : Name.t) ->
    let defined =
      match name with
      | Fn fid -> Map.mem program.functions fid
      | Static sid -> Map.mem program.statics sid
      | Global gid -> Map.mem program.globals gid
      | Extern eid ->
        let idx = Extern_id.to_int eid in
        idx >= 0 && idx < Array.length program.externs
    in
    if not defined then errors := name :: !errors);
  match !errors with
  | [] -> Ok ()
  | undefined ->
    Or_error.error_s
      [%message
        "Core_ir.Verify: undefined" (what : string) (undefined : Name.t list)]
;;

let compute_dominators (fn : Func.t) =
  let n = Array.length fn.blocks in
  let entry_idx = Block_id.to_int fn.entry in
  let visited = Array.create ~len:n false in
  let postorder = Queue.create () in
  let rec dfs idx =
    if not visited.(idx)
    then (
      visited.(idx) <- true;
      Terminator.iter_targets fn.blocks.(idx).term ~f:(fun target _ ->
        let t = Block_id.to_int target in
        if t >= 0 && t < n then dfs t);
      Queue.enqueue postorder idx)
  in
  dfs entry_idx;
  let rpo = Queue.to_list postorder |> List.rev |> Array.of_list in
  let rpo_num = Array.create ~len:n (-1) in
  Array.iteri rpo ~f:(fun pos b -> rpo_num.(b) <- pos);
  let preds = Array.init n ~f:(fun _ -> []) in
  Array.iter rpo ~f:(fun b ->
    Terminator.iter_targets fn.blocks.(b).term ~f:(fun target _ ->
      let t = Block_id.to_int target in
      if t >= 0 && t < n && visited.(t) then preds.(t) <- b :: preds.(t)));
  let idom = Array.create ~len:n (-1) in
  idom.(entry_idx) <- entry_idx;
  let intersect b1 b2 =
    let f1 = ref b1 in
    let f2 = ref b2 in
    while !f1 <> !f2 do
      while rpo_num.(!f1) > rpo_num.(!f2) do
        f1 := idom.(!f1)
      done;
      while rpo_num.(!f2) > rpo_num.(!f1) do
        f2 := idom.(!f2)
      done
    done;
    !f1
  in
  let changed = ref true in
  while !changed do
    changed := false;
    for i = 1 to Array.length rpo - 1 do
      let b = rpo.(i) in
      let new_idom =
        List.fold preds.(b) ~init:(-1) ~f:(fun acc p ->
          if idom.(p) = -1 then acc else if acc = -1 then p else intersect p acc)
      in
      if new_idom <> -1 && idom.(b) <> new_idom
      then (
        idom.(b) <- new_idom;
        changed := true)
    done
  done;
  let dominates a b =
    if a = b
    then true
    else if not (visited.(a) && visited.(b))
    then false
    else (
      let cur = ref b in
      let found = ref false in
      while (not !found) && !cur <> entry_idx && !cur <> -1 do
        let next = idom.(!cur) in
        if next = a then found := true;
        if next = !cur then cur := -1 else cur := next
      done;
      !found || a = entry_idx)
  in
  visited, dominates
;;

let check_ty_eq ~ctx ~expected ~got =
  if Ty.equal expected got
  then Ok ()
  else
    Or_error.error_s
      [%message
        "Core_ir.Verify: type mismatch"
          (ctx : string)
          (expected : Ty.t)
          (got : Ty.t)]
;;

let check_dst ~ctx (dst : (Vreg.t * Ty.t) option) (expected : Ty.t option) =
  match dst, expected with
  | None, None -> Ok ()
  | Some (_, got), Some exp -> check_ty_eq ~ctx ~expected:exp ~got
  | Some (_, got), None ->
    Or_error.error_s
      [%message
        "Core_ir.Verify: unexpected result for void op"
          (ctx : string)
          (got : Ty.t)]
  | None, Some exp ->
    Or_error.error_s
      [%message
        "Core_ir.Verify: missing result for value-producing op"
          (ctx : string)
          (exp : Ty.t)]
;;

let check_bitmap_bounds ~what ~size_words ~ptr_bitmap =
  if Bitmap.ptrdata_words ptr_bitmap > size_words
  then
    Or_error.error_s
      [%message
        "Core_ir.Verify: ptr_bitmap exceeds size_words"
          (what : string)
          (size_words : int)
          ~ptrdata_words:(Bitmap.ptrdata_words ptr_bitmap : int)]
  else Ok ()
;;

let check_type_desc_ref
  ~what
  (program : Program.t)
  ~size_words
  ~ptr_bitmap
  ~desc
  =
  let%bind () = check_bitmap_bounds ~what ~size_words ~ptr_bitmap in
  let needs_desc =
    (not (Bitmap.is_empty ptr_bitmap))
    && (not (Bitmap.is_all_ones ptr_bitmap ~size_words))
    && not (Bitmap.fits_inline ptr_bitmap ~size_words)
  in
  match needs_desc, desc with
  | false, None -> Ok ()
  | false, Some sid ->
    Or_error.error_s
      [%message
        "Core_ir.Verify: unexpected type_desc for inline/homogeneous layout"
          (what : string)
          (sid : Static_id.t)
          (size_words : int)]
  | true, None ->
    Or_error.error_s
      [%message
        "Core_ir.Verify: missing type_desc for >50-word mixed layout"
          (what : string)
          (size_words : int)]
  | true, Some sid ->
    let%bind s = find_static ~what program sid in
    (match s.kind with
     | Type_desc { size_words = dw; ptr_bitmap = dbm }
       when dw = size_words && Bitmap.equal dbm ptr_bitmap -> Ok ()
     | _ ->
       Or_error.error_s
         [%message
           "Core_ir.Verify: type_desc mismatch"
             (what : string)
             (sid : Static_id.t)
             (size_words : int)
             (ptr_bitmap : Bitmap.t)
             ~got:(s.kind : Static_data.Kind.t)])
;;

let check_fn (program : Program.t) (fn : Func.t) : unit Or_error.t =
  let fn_ctx = sprintf "fn %s (fn%d)" fn.name (Fn_id.to_int fn.id) in
  let%bind () =
    match fn.frame with
    | None -> Ok ()
    | Some { bytes; ptr_bitmap } ->
      let%bind () =
        if bytes <= 0 || bytes % 8 <> 0
        then
          Or_error.error_s
            [%message
              "Core_ir.Verify: invalid frame bytes (must be positive multiple \
               of 8)"
                (fn_ctx : string)
                (bytes : int)]
        else Ok ()
      in
      check_bitmap_bounds ~what:fn_ctx ~size_words:(bytes / 8) ~ptr_bitmap
  in
  let%bind () =
    if fn.exn_slots < 0
    then
      Or_error.error_s
        [%message
          "Core_ir.Verify: negative exn_slots"
            (fn_ctx : string)
            (fn.exn_slots : int)]
    else Ok ()
  in
  let%bind () =
    Array.foldi fn.scalar_slots ~init:(Ok ()) ~f:(fun i acc { bytes; align } ->
      let%bind () = acc in
      if bytes < 0 || not (is_power_of_two align)
      then
        Or_error.error_s
          [%message
            "Core_ir.Verify: invalid scalar slot"
              (fn_ctx : string)
              (i : int)
              (bytes : int)
              (align : int)]
      else Ok ())
  in
  let n_blocks = Array.length fn.blocks in
  let%bind () =
    if n_blocks = 0
    then
      Or_error.error_s
        [%message "Core_ir.Verify: function has no blocks" (fn_ctx : string)]
    else Ok ()
  in
  let%bind () =
    check_bounds
      ~what:"entry block"
      ~idx:(Block_id.to_int fn.entry)
      ~len:n_blocks
  in
  let%bind () =
    if List.is_empty fn.blocks.(Block_id.to_int fn.entry).params
    then Ok ()
    else
      Or_error.error_s
        [%message
          "Core_ir.Verify: entry block must not have parameters"
            (fn_ctx : string)
            ~entry:(fn.entry : Block_id.t)]
  in
  let vreg_ty = Vreg.Table.create () in
  let vreg_def = Vreg.Table.create () in
  let define_vreg v ty loc =
    match Hashtbl.find vreg_ty v with
    | Some _ ->
      Or_error.error_s
        [%message
          "Core_ir.Verify: duplicate Vreg definition"
            (fn_ctx : string)
            (v : Vreg.t)]
    | None ->
      Hashtbl.set vreg_ty ~key:v ~data:ty;
      Hashtbl.set vreg_def ~key:v ~data:loc;
      Ok ()
  in
  let%bind () =
    List.fold_result fn.params ~init:() ~f:(fun () (v, ty) ->
      define_vreg v ty Def_loc.Fn_param)
  in
  let%bind () =
    Array.foldi fn.blocks ~init:(Ok ()) ~f:(fun i acc (bb : Block.t) ->
      let%bind () = acc in
      let%bind () =
        if Block_id.to_int bb.id <> i
        then
          Or_error.error_s
            [%message
              "Core_ir.Verify: block id mismatch"
                (fn_ctx : string)
                ~expected:(i : int)
                ~got:(Block_id.to_int bb.id : int)]
        else Ok ()
      in
      let%bind () =
        List.fold_result bb.params ~init:() ~f:(fun () (v, ty) ->
          define_vreg v ty (Def_loc.Block_param bb.id))
      in
      Array.foldi bb.instrs ~init:(Ok ()) ~f:(fun j acc (ins : Instr.t) ->
        let%bind () = acc in
        match ins.dst with
        | None -> Ok ()
        | Some (v, ty) -> define_vreg v ty (Def_loc.Instr (bb.id, j))))
  in
  (* Check terminator target bounds before dominators. *)
  let%bind () =
    Array.fold fn.blocks ~init:(Ok ()) ~f:(fun acc (bb : Block.t) ->
      let%bind () = acc in
      let err = ref None in
      Terminator.iter_targets bb.term ~f:(fun target _ ->
        if Option.is_none !err
        then (
          match
            check_bounds
              ~what:(sprintf "%s bb%d target" fn_ctx (Block_id.to_int bb.id))
              ~idx:(Block_id.to_int target)
              ~len:n_blocks
          with
          | Ok () -> ()
          | Error e -> err := Some e));
      match !err with
      | None -> Ok ()
      | Some e -> Error e)
  in
  let reachable, dominates = compute_dominators fn in
  (* Track VRegs whose value is a pointer into this function's local stack frame
     (scalar/shadow/exn slot), propagated through [Ptr_add], [Addr_space_cast],
     and block parameters so [Tail_call] cannot escape them. *)
  let local_slot_vregs =
    let s = Vreg.Hash_set.create () in
    let add v =
      if Hash_set.mem s v
      then false
      else (
        Hash_set.add s v;
        true)
    in
    Array.iter fn.blocks ~f:(fun (bb : Block.t) ->
      Array.iter bb.instrs ~f:(fun (ins : Instr.t) ->
        match ins.dst, ins.op with
        | Some (v, _), (Scalar_slot_addr _ | Frame_addr | Exn_slot_addr _) ->
          ignore (add v : bool)
        | _ -> ()));
    let changed = ref true in
    while !changed do
      changed := false;
      Array.iter fn.blocks ~f:(fun (bb : Block.t) ->
        Array.iter bb.instrs ~f:(fun (ins : Instr.t) ->
          match ins.dst, ins.op with
          | Some (v, _), Ptr_add { ptr; offset = _ } when Hash_set.mem s ptr ->
            if add v then changed := true
          | Some (v, _), Addr_space_cast { value; to_ = _ }
            when Hash_set.mem s value -> if add v then changed := true
          | _ -> ());
        Terminator.iter_targets bb.term ~f:(fun target args ->
          let target_bb = fn.blocks.(Block_id.to_int target) in
          if List.length target_bb.params = List.length args
          then
            List.iter2_exn target_bb.params args ~f:(fun (param_v, _) arg_v ->
              if Hash_set.mem s arg_v && add param_v then changed := true)))
    done;
    s
  in
  let check_use ~bb_idx ~instr_idx v =
    match Hashtbl.find vreg_ty v, Hashtbl.find vreg_def v with
    | Some ty, Some def_loc ->
      let dominated =
        match def_loc with
        | Fn_param -> true
        | Block_param def_b ->
          if not reachable.(bb_idx)
          then true
          else dominates (Block_id.to_int def_b) bb_idx
        | Instr (def_b, def_idx) ->
          let def_b_idx = Block_id.to_int def_b in
          if def_b_idx = bb_idx
          then def_idx < instr_idx
          else if not reachable.(bb_idx)
          then true
          else dominates def_b_idx bb_idx
      in
      if dominated
      then Ok ty
      else
        Or_error.error_s
          [%message
            "Core_ir.Verify: Vreg use not dominated by definition"
              (fn_ctx : string)
              ~block:(bb_idx : int)
              ~instr:(instr_idx : int)
              (v : Vreg.t)]
    | _ ->
      Or_error.error_s
        [%message
          "Core_ir.Verify: use of undefined Vreg"
            (fn_ctx : string)
            ~block:(bb_idx : int)
            ~instr:(instr_idx : int)
            (v : Vreg.t)]
  in
  let check_args ~ctx ~bb_idx ~instr_idx expected_tys args =
    if List.length expected_tys <> List.length args
    then
      Or_error.error_s
        [%message
          "Core_ir.Verify: argument count mismatch"
            (ctx : string)
            ~expected:(List.length expected_tys : int)
            ~got:(List.length args : int)]
    else
      List.fold2_exn expected_tys args ~init:(Ok ()) ~f:(fun acc exp v ->
        let%bind () = acc in
        let%bind got = check_use ~bb_idx ~instr_idx v in
        check_ty_eq ~ctx ~expected:exp ~got)
  in
  let check_instr ~bb_idx ~instr_idx (ins : Instr.t) =
    let ctx = sprintf "%s bb%d#%d" fn_ctx bb_idx instr_idx in
    let use v = check_use ~bb_idx ~instr_idx v in
    match ins.op with
    | Const_i64 _ -> check_dst ~ctx ins.dst (Some I64)
    | Const_i32 _ -> check_dst ~ctx ins.dst (Some I32)
    | Const_i16 _ -> check_dst ~ctx ins.dst (Some I16)
    | Const_i8 _ -> check_dst ~ctx ins.dst (Some I8)
    | Const_f64 _ -> check_dst ~ctx ins.dst (Some F64)
    | Null_ptr as_ -> check_dst ~ctx ins.dst (Some (Ptr as_))
    | Static_addr sid ->
      let%bind s = find_static ~what:ctx program sid in
      let as_ = Static_data.addr_space s in
      check_dst ~ctx ins.dst (Some (Ptr as_))
    | Fn_addr fid ->
      let%bind (_ : Func.t) = find_fn ~what:ctx program fid in
      check_dst ~ctx ins.dst (Some (Ptr Raw))
    | Global_addr gid ->
      let%bind g = find_global ~what:ctx program gid in
      let%bind () =
        if g.bytes > 0
        then Ok ()
        else
          Or_error.error_s
            [%message
              "Core_ir.Verify: global_addr on global with 0 bytes"
                (ctx : string)
                (gid : Global_id.t)]
      in
      check_dst ~ctx ins.dst (Some (Ptr Raw))
    | Scalar_slot_addr slot ->
      let%bind () =
        check_bounds
          ~what:ctx
          ~idx:(Scalar_slot.to_int slot)
          ~len:(Array.length fn.scalar_slots)
      in
      check_dst ~ctx ins.dst (Some (Ptr Raw))
    | Frame_addr ->
      let%bind () =
        match fn.frame with
        | Some _ -> Ok ()
        | None ->
          Or_error.error_s
            [%message
              "Core_ir.Verify: frame_addr in function without frame"
                (ctx : string)]
      in
      check_dst ~ctx ins.dst (Some (Ptr Raw))
    | Exn_slot_addr slot ->
      let%bind () =
        check_bounds ~what:ctx ~idx:(Exn_slot.to_int slot) ~len:fn.exn_slots
      in
      check_dst ~ctx ins.dst (Some (Ptr Raw))
    | Binop { op = _; lhs; rhs } ->
      let%bind tl = use lhs in
      let%bind tr = use rhs in
      let%bind () =
        if Ty.is_int tl
        then Ok ()
        else
          Or_error.error_s
            [%message
              "Core_ir.Verify: binop requires integer operand"
                (ctx : string)
                (tl : Ty.t)]
      in
      let%bind () = check_ty_eq ~ctx ~expected:tl ~got:tr in
      check_dst ~ctx ins.dst (Some tl)
    | Icmp { pred = _; lhs; rhs } ->
      let%bind tl = use lhs in
      let%bind tr = use rhs in
      let%bind () =
        if Ty.is_int tl || Ty.is_ptr tl
        then Ok ()
        else
          Or_error.error_s
            [%message
              "Core_ir.Verify: icmp requires integer or pointer operand"
                (ctx : string)
                (tl : Ty.t)]
      in
      let%bind () = check_ty_eq ~ctx ~expected:tl ~got:tr in
      check_dst ~ctx ins.dst (Some I8)
    | Neg v | Not v ->
      let%bind tv = use v in
      let%bind () =
        if Ty.is_int tv
        then Ok ()
        else
          Or_error.error_s
            [%message
              "Core_ir.Verify: unary int op requires integer"
                (ctx : string)
                (tv : Ty.t)]
      in
      check_dst ~ctx ins.dst (Some tv)
    | Trunc { value; to_ } ->
      let%bind tv = use value in
      (match Ty.int_bits tv, Ty.int_bits to_ with
       | Some from_b, Some to_b when from_b > to_b ->
         check_dst ~ctx ins.dst (Some to_)
       | _ ->
         Or_error.error_s
           [%message
             "Core_ir.Verify: invalid trunc"
               (ctx : string)
               ~from:(tv : Ty.t)
               (to_ : Ty.t)])
    | Zext { value; to_ } | Sext { value; to_ } ->
      let%bind tv = use value in
      (match Ty.int_bits tv, Ty.int_bits to_ with
       | Some from_b, Some to_b when from_b < to_b ->
         check_dst ~ctx ins.dst (Some to_)
       | _ ->
         Or_error.error_s
           [%message
             "Core_ir.Verify: invalid extend"
               (ctx : string)
               ~from:(tv : Ty.t)
               (to_ : Ty.t)])
    | Ptr_to_int v ->
      let%bind tv = use v in
      let%bind () =
        if Ty.is_ptr tv
        then Ok ()
        else
          Or_error.error_s
            [%message
              "Core_ir.Verify: ptr_to_int requires pointer"
                (ctx : string)
                (tv : Ty.t)]
      in
      check_dst ~ctx ins.dst (Some I64)
    | Int_to_ptr { value; addr_space } ->
      let%bind tv = use value in
      let%bind () = check_ty_eq ~ctx ~expected:I64 ~got:tv in
      check_dst ~ctx ins.dst (Some (Ptr addr_space))
    | Addr_space_cast { value; to_ } ->
      let%bind tv = use value in
      let%bind () =
        match tv with
        | Ptr from_ when not (Addr_space.equal from_ to_) -> Ok ()
        | Ptr _ ->
          Or_error.error_s
            [%message
              "Core_ir.Verify: no-op addrspace_cast"
                (ctx : string)
                ~from:(tv : Ty.t)
                (to_ : Addr_space.t)]
        | _ ->
          Or_error.error_s
            [%message
              "Core_ir.Verify: addrspace_cast requires pointer"
                (ctx : string)
                (tv : Ty.t)]
      in
      check_dst ~ctx ins.dst (Some (Ptr to_))
    | Ptr_add { ptr; offset } ->
      let%bind tp = use ptr in
      let%bind toff = use offset in
      let%bind () =
        if Ty.is_ptr tp
        then Ok ()
        else
          Or_error.error_s
            [%message
              "Core_ir.Verify: ptr_add requires pointer"
                (ctx : string)
                (tp : Ty.t)]
      in
      let%bind () = check_ty_eq ~ctx ~expected:I64 ~got:toff in
      check_dst ~ctx ins.dst (Some tp)
    | Load { ptr; offset = _; ty } ->
      let%bind tp = use ptr in
      let%bind () =
        if Ty.is_ptr tp
        then Ok ()
        else
          Or_error.error_s
            [%message
              "Core_ir.Verify: load requires pointer" (ctx : string) (tp : Ty.t)]
      in
      check_dst ~ctx ins.dst (Some ty)
    | Store { ptr; offset = _; value; ty } ->
      let%bind tp = use ptr in
      let%bind () =
        if Ty.is_ptr tp
        then Ok ()
        else
          Or_error.error_s
            [%message
              "Core_ir.Verify: store requires pointer"
                (ctx : string)
                (tp : Ty.t)]
      in
      let%bind tv = use value in
      let%bind () = check_ty_eq ~ctx ~expected:ty ~got:tv in
      check_dst ~ctx ins.dst None
    | Memcpy { dst; src; bytes } ->
      let%bind td = use dst in
      let%bind ts = use src in
      let%bind tb = use bytes in
      let%bind () = check_ty_eq ~ctx ~expected:(Ptr Raw) ~got:td in
      let%bind () = check_ty_eq ~ctx ~expected:(Ptr Raw) ~got:ts in
      let%bind () = check_ty_eq ~ctx ~expected:I64 ~got:tb in
      check_dst ~ctx ins.dst None
    | Memzero { dst; bytes } ->
      let%bind td = use dst in
      let%bind tb = use bytes in
      let%bind () = check_ty_eq ~ctx ~expected:(Ptr Raw) ~got:td in
      let%bind () = check_ty_eq ~ctx ~expected:I64 ~got:tb in
      check_dst ~ctx ins.dst None
    | Clear_region_ptrs { first_word; count } ->
      let frame_words =
        Option.value_map fn.frame ~default:0 ~f:Func.Frame_desc.size_words
      in
      let%bind () =
        if first_word < 0 || count < 0 || first_word + count > frame_words
        then
          Or_error.error_s
            [%message
              "Core_ir.Verify: clear_region_ptrs out of bounds"
                (ctx : string)
                (first_word : int)
                (count : int)
                (frame_words : int)]
        else Ok ()
      in
      check_dst ~ctx ins.dst None
    | Clear_all_dead_region_ptrs -> check_dst ~ctx ins.dst None
    | Gc_alloc { header } | Region_alloc { header } ->
      let%bind th = use header in
      let%bind () = check_ty_eq ~ctx ~expected:I64 ~got:th in
      check_dst ~ctx ins.dst (Some (Ptr Gc))
    | Gc_alloc_array { desc; capacity } | Region_alloc_array { desc; capacity }
      ->
      let%bind td = use desc in
      let%bind tc = use capacity in
      let%bind () = check_ty_eq ~ctx ~expected:(Ptr Raw) ~got:td in
      let%bind () = check_ty_eq ~ctx ~expected:I64 ~got:tc in
      check_dst ~ctx ins.dst (Some (Ptr Gc))
    | Region_enter -> check_dst ~ctx ins.dst (Some I64)
    | Region_exit mark ->
      let%bind tm = use mark in
      let%bind () = check_ty_eq ~ctx ~expected:I64 ~got:tm in
      check_dst ~ctx ins.dst None
    | Direct_call { callee; args } ->
      let%bind target_fn = find_fn ~what:ctx program callee in
      let%bind () =
        check_args
          ~ctx
          ~bb_idx
          ~instr_idx
          (List.map target_fn.params ~f:snd)
          args
      in
      check_dst ~ctx ins.dst target_fn.ret
    | Indirect_call { fn_ptr; args; ret_ty } ->
      let%bind tf = use fn_ptr in
      let%bind () = check_ty_eq ~ctx ~expected:(Ptr Raw) ~got:tf in
      let%bind () =
        List.fold_result args ~init:() ~f:(fun () v ->
          let%map _ = use v in
          ())
      in
      check_dst ~ctx ins.dst ret_ty
    | Runtime_call { fn = rt_fn; args } ->
      let%bind () =
        check_args ~ctx ~bb_idx ~instr_idx (Runtime_fn.param_tys rt_fn) args
      in
      check_dst ~ctx ins.dst (Runtime_fn.ret_ty rt_fn)
    | Extern_c_call { extern; args } ->
      let idx = Extern_id.to_int extern in
      let%bind () =
        check_bounds ~what:ctx ~idx ~len:(Array.length program.externs)
      in
      let ext = program.externs.(idx) in
      let%bind () = check_args ~ctx ~bb_idx ~instr_idx ext.param_tys args in
      check_dst ~ctx ins.dst ext.ret_ty
    | Exn_push slot | Exn_pop slot ->
      let%bind () =
        check_bounds ~what:ctx ~idx:(Exn_slot.to_int slot) ~len:fn.exn_slots
      in
      check_dst ~ctx ins.dst None
    | Exn_setjmp slot ->
      let%bind () =
        check_bounds ~what:ctx ~idx:(Exn_slot.to_int slot) ~len:fn.exn_slots
      in
      check_dst ~ctx ins.dst (Some I32)
    | Opaque v ->
      let%bind (_ : Ty.t) = use v in
      check_dst ~ctx ins.dst None
  in
  let check_target_args ~ctx ~bb_idx target args =
    let target_bb = fn.blocks.(Block_id.to_int target) in
    check_args
      ~ctx
      ~bb_idx
      ~instr_idx:Int.max_value
      (List.map target_bb.params ~f:snd)
      args
  in
  Array.foldi fn.blocks ~init:(Ok ()) ~f:(fun bb_idx acc (bb : Block.t) ->
    let%bind () = acc in
    let%bind () =
      Array.foldi bb.instrs ~init:(Ok ()) ~f:(fun instr_idx acc ins ->
        let%bind () = acc in
        check_instr ~bb_idx ~instr_idx ins)
    in
    let ctx = sprintf "%s bb%d term" fn_ctx bb_idx in
    let use v = check_use ~bb_idx ~instr_idx:Int.max_value v in
    match bb.term with
    | Jump { target; args } -> check_target_args ~ctx ~bb_idx target args
    | Branch { cond; then_; then_args; else_; else_args } ->
      let%bind tc = use cond in
      let%bind () = check_ty_eq ~ctx ~expected:I8 ~got:tc in
      let%bind () = check_target_args ~ctx ~bb_idx then_ then_args in
      check_target_args ~ctx ~bb_idx else_ else_args
    | Switch { scrutinee; cases; default; default_args } ->
      let%bind ts = use scrutinee in
      let%bind check_and_norm_key =
        match ts with
        | I8 ->
          Ok
            (fun k ->
              if Int64.(k >= -128L && k <= 255L)
              then Ok Int64.(k land 0xFFL)
              else
                Or_error.error_s
                  [%message
                    "Core_ir.Verify: switch case out of range for scrutinee \
                     type"
                      (ctx : string)
                      (ts : Ty.t)
                      (k : int64)])
        | I16 ->
          Ok
            (fun k ->
              if Int64.(k >= -32768L && k <= 65535L)
              then Ok Int64.(k land 0xFFFFL)
              else
                Or_error.error_s
                  [%message
                    "Core_ir.Verify: switch case out of range for scrutinee \
                     type"
                      (ctx : string)
                      (ts : Ty.t)
                      (k : int64)])
        | I32 ->
          Ok
            (fun k ->
              if Int64.(k >= -2147483648L && k <= 4294967295L)
              then Ok Int64.(k land 0xFFFF_FFFFL)
              else
                Or_error.error_s
                  [%message
                    "Core_ir.Verify: switch case out of range for scrutinee \
                     type"
                      (ctx : string)
                      (ts : Ty.t)
                      (k : int64)])
        | I64 -> Ok (fun k -> Ok k)
        | F64 | Ptr _ ->
          Or_error.error_s
            [%message
              "Core_ir.Verify: switch scrutinee must be integer"
                (ctx : string)
                (ts : Ty.t)]
      in
      let seen = Int64.Hash_set.create () in
      let%bind () =
        List.fold_result cases ~init:() ~f:(fun () (k, target, args) ->
          let%bind norm_k = check_and_norm_key k in
          if Hash_set.mem seen norm_k
          then
            Or_error.error_s
              [%message
                "Core_ir.Verify: duplicate switch case"
                  (ctx : string)
                  (ts : Ty.t)
                  (k : int64)]
          else (
            Hash_set.add seen norm_k;
            check_target_args ~ctx ~bb_idx target args))
      in
      check_target_args ~ctx ~bb_idx default default_args
    | Return v_opt ->
      (match v_opt, fn.ret with
       | None, None -> Ok ()
       | Some v, Some exp ->
         let%bind got = use v in
         check_ty_eq ~ctx ~expected:exp ~got
       | Some v, None ->
         let%bind got = use v in
         Or_error.error_s
           [%message
             "Core_ir.Verify: return value in void function"
               (ctx : string)
               (got : Ty.t)]
       | None, Some exp ->
         Or_error.error_s
           [%message
             "Core_ir.Verify: missing return value"
               (ctx : string)
               ~expected:(exp : Ty.t)])
    | Tail_call { callee; args } ->
      let%bind () =
        List.fold_result args ~init:() ~f:(fun () v ->
          if Hash_set.mem local_slot_vregs v
          then
            Or_error.error_s
              [%message
                "Core_ir.Verify: tail_call argument escapes local stack slot"
                  (ctx : string)
                  (v : Vreg.t)]
          else Ok ())
      in
      (match callee with
       | Direct fid ->
         let%bind target_fn = find_fn ~what:ctx program fid in
         let%bind () =
           check_args
             ~ctx
             ~bb_idx
             ~instr_idx:Int.max_value
             (List.map target_fn.params ~f:snd)
             args
         in
         if [%equal: Ty.t option] target_fn.ret fn.ret
         then Ok ()
         else
           Or_error.error_s
             [%message
               "Core_ir.Verify: tail_call return type mismatch"
                 (ctx : string)
                 ~callee_ret:(target_fn.ret : Ty.t option)
                 ~fn_ret:(fn.ret : Ty.t option)]
       | Indirect { fn_ptr; ret_ty } ->
         let%bind tf = use fn_ptr in
         let%bind () = check_ty_eq ~ctx ~expected:(Ptr Raw) ~got:tf in
         let%bind () =
           List.fold_result args ~init:() ~f:(fun () v ->
             let%map _ = use v in
             ())
         in
         if [%equal: Ty.t option] ret_ty fn.ret
         then Ok ()
         else
           Or_error.error_s
             [%message
               "Core_ir.Verify: indirect tail_call return type mismatch"
                 (ctx : string)
                 (ret_ty : Ty.t option)
                 ~fn_ret:(fn.ret : Ty.t option)])
    | Raise v ->
      let%bind tv = use v in
      check_ty_eq ~ctx ~expected:(Ptr Gc) ~got:tv
    | Unreachable -> Ok ())
;;

let check_program (program : Program.t) : unit Or_error.t =
  let%bind () =
    Map.fold
      program.statics
      ~init:(Ok ())
      ~f:(fun ~key:sid ~data:(s : Static_data.t) acc ->
        let%bind () = acc in
        let i = Static_id.to_int sid in
        let%bind () =
          if not (Static_id.equal s.id sid)
          then
            Or_error.error_s
              [%message
                "Core_ir.Verify: static id mismatch"
                  ~expected:(sid : Static_id.t)
                  ~got:(s.id : Static_id.t)]
          else Ok ()
        in
        let%bind () =
          check_names_defined ~what:"static" program (Static_data.iter_names s)
        in
        match s.kind with
        | Bytes _ | C_string _ -> Ok ()
        | Zero_buf len ->
          if len >= 0
          then Ok ()
          else
            Or_error.error_s
              [%message
                "Core_ir.Verify: negative Zero_buf length" (i : int) (len : int)]
        | Type_desc { size_words; ptr_bitmap } ->
          if size_words < 0 || Bitmap.ptrdata_words ptr_bitmap > size_words
          then
            Or_error.error_s
              [%message
                "Core_ir.Verify: invalid Type_desc"
                  (i : int)
                  (size_words : int)
                  (ptr_bitmap : Bitmap.t)]
          else Ok ()
        | Array_desc { elem_bytes; elem_bitmap } ->
          if elem_bytes <= 0
             || elem_bytes % 8 <> 0
             || Bitmap.ptrdata_words elem_bitmap > elem_bytes / 8
          then
            Or_error.error_s
              [%message
                "Core_ir.Verify: invalid Array_desc"
                  (i : int)
                  (elem_bytes : int)
                  (elem_bitmap : Bitmap.t)]
          else Ok ()
        | Scanned { words; ptr_bitmap; header_desc } ->
          let size_words = Array.length words in
          let%bind () =
            check_type_desc_ref
              ~what:(sprintf "static s%d" i)
              program
              ~size_words
              ~ptr_bitmap
              ~desc:header_desc
          in
          Array.foldi words ~init:(Ok ()) ~f:(fun wi acc w ->
            let%bind () = acc in
            if Bitmap.mem ptr_bitmap wi
            then (
              match w with
              | Static_data.Word.Null -> Ok ()
              | Tag n ->
                if n > 0 && n < 4096
                then Ok ()
                else
                  Or_error.error_s
                    [%message
                      "Core_ir.Verify: static scanned ptr word tag out of range"
                        (i : int)
                        (wi : int)
                        (n : int)]
              | Static_addr sid ->
                let%bind target =
                  find_static ~what:"static ptr word" program sid
                in
                (match Static_data.addr_space target with
                 | Gc -> Ok ()
                 | Raw ->
                   Or_error.error_s
                     [%message
                       "Core_ir.Verify: static scanned ptr word points to Raw \
                        static"
                         (i : int)
                         (wi : int)
                         (sid : Static_id.t)])
              | Int64 _ | Fn_addr _ ->
                Or_error.error_s
                  [%message
                    "Core_ir.Verify: non-pointer word at pointer bitmap index"
                      (i : int)
                      (wi : int)
                      (w : Static_data.Word.t)])
            else (
              match w with
              | Static_data.Word.Int64 _ | Fn_addr _ | Static_addr _ | Null ->
                Ok ()
              | Tag n ->
                Or_error.error_s
                  [%message
                    "Core_ir.Verify: Tag word at non-pointer bitmap index"
                      (i : int)
                      (wi : int)
                      (n : int)])))
  in
  let%bind () =
    Map.fold
      program.globals
      ~init:(Ok ())
      ~f:(fun ~key:gid ~data:(g : Global.t) acc ->
        let%bind () = acc in
        let i = Global_id.to_int gid in
        if (not (Global_id.equal g.id gid))
           || g.bytes < 0
           || not (is_power_of_two g.align)
        then
          Or_error.error_s
            [%message "Core_ir.Verify: invalid global" (i : int) (g : Global.t)]
        else (
          let size_words = (g.bytes + 7) / 8 in
          let%bind () =
            check_bitmap_bounds
              ~what:(sprintf "global g%d" i)
              ~size_words
              ~ptr_bitmap:g.ptr_bitmap
          in
          let%bind () =
            check_names_defined ~what:"global" program (Global.iter_names g)
          in
          match g.init with
          | Zero -> Ok ()
          | Bytes bytes ->
            if String.length bytes = g.bytes && Bitmap.is_empty g.ptr_bitmap
            then Ok ()
            else
              Or_error.error_s
                [%message
                  "Core_ir.Verify: global Bytes init mismatch"
                    (i : int)
                    ~bytes_len:(String.length bytes : int)
                    (g : Global.t)]
          | Words words ->
            if (not (Bitmap.is_empty g.ptr_bitmap))
               || g.bytes <= 0
               || Array.length words <> size_words
            then
              Or_error.error_s
                [%message
                  "Core_ir.Verify: global Words init mismatch"
                    (i : int)
                    ~words_len:(Array.length words : int)
                    ~expected_words:(size_words : int)
                    (g : Global.t)]
            else Ok ()))
  in
  let%bind () =
    Array.foldi
      program.externs
      ~init:(Ok ())
      ~f:(fun i acc (e : Extern_decl.t) ->
        let%bind () = acc in
        if Extern_id.to_int e.id <> i || String.is_empty e.symbol
        then
          Or_error.error_s
            [%message
              "Core_ir.Verify: invalid extern" (i : int) (e : Extern_decl.t)]
        else Ok ())
  in
  let%bind () =
    List.fold_result program.init_fns ~init:() ~f:(fun () fid ->
      let%bind fn = find_fn ~what:"init_fn" program fid in
      if List.is_empty fn.params && Option.is_none fn.ret
      then Ok ()
      else
        Or_error.error_s
          [%message
            "Core_ir.Verify: init_fn must have () -> void signature"
              ~name:(fn.name : string)])
  in
  let%bind () =
    match program.entry_fn with
    | None -> Ok ()
    | Some entry_fn ->
      let%bind fn = find_fn ~what:"entry_fn" program entry_fn in
      if List.is_empty fn.params && Option.is_none fn.ret
      then Ok ()
      else
        Or_error.error_s
          [%message
            "Core_ir.Verify: entry_fn must have () -> void signature"
              ~name:(fn.name : string)]
  in
  let extern_syms =
    Array.to_list program.externs
    |> List.map ~f:(fun (e : Extern_decl.t) -> e.symbol)
    |> String.Set.of_list
  in
  let export_syms = String.Hash_set.create () in
  let stag_ty_of_c_arg : C_signature.Arg.t -> Ty.t Or_error.t = function
    | Int | C_int _ | Raw_ptr -> Ok Ty.I64
    | Bool | Char -> Ok Ty.I8
    | String ->
      Or_error.error_string
        "Core_ir.Verify: exported function cannot take a Stag string parameter"
  in
  let stag_ty_of_c_result : C_signature.Result.t -> Ty.t option = function
    | Int | C_int _ | Raw_ptr -> Some Ty.I64
    | Bool | Char -> Some Ty.I8
    | Unit -> None
  in
  Map.fold
    program.functions
    ~init:(Ok ())
    ~f:(fun ~key:fid ~data:(fn : Func.t) acc ->
      let%bind () = acc in
      let%bind () =
        if not (Fn_id.equal fn.id fid)
        then
          Or_error.error_s
            [%message
              "Core_ir.Verify: fn id mismatch"
                ~expected:(fid : Fn_id.t)
                ~got:(fn.id : Fn_id.t)]
        else Ok ()
      in
      let%bind () =
        match fn.export with
        | None -> Ok ()
        | Some (sym, sig_) ->
          if String.is_empty sym || String.mem sym '\000'
          then
            Or_error.error_s
              [%message "Core_ir.Verify: invalid export symbol" (sym : string)]
          else if Hash_set.mem export_syms sym
          then
            Or_error.error_s
              [%message
                "Core_ir.Verify: duplicate export symbol" (sym : string)]
          else if Set.mem extern_syms sym
          then
            Or_error.error_s
              [%message
                "Core_ir.Verify: export symbol collides with external symbol"
                  (sym : string)]
          else (
            Hash_set.add export_syms sym;
            let%bind expected_params =
              List.map sig_.args ~f:stag_ty_of_c_arg |> Or_error.all
            in
            let actual_params = List.map fn.params ~f:snd in
            let expected_ret = stag_ty_of_c_result sig_.result in
            if (not ([%equal: Ty.t list] actual_params expected_params))
               || not ([%equal: Ty.t option] fn.ret expected_ret)
            then
              Or_error.error_s
                [%message
                  "Core_ir.Verify: export signature mismatch"
                    (sym : string)
                    ~fn_name:(fn.name : string)
                    (expected_params : Ty.t list)
                    (actual_params : Ty.t list)
                    (expected_ret : Ty.t option)
                    ~actual_ret:(fn.ret : Ty.t option)]
            else Ok ())
      in
      check_fn program fn)
;;

let check_freestanding (program : Program.t) : unit Or_error.t =
  let%bind () = check_program program in
  let%bind () =
    if not (List.is_empty program.init_fns)
    then
      Or_error.error_s
        [%message
          "Freestanding verification failed: program has runtime global \
           initializers"
            ~count:(List.length program.init_fns : int)]
    else Ok ()
  in
  let%bind () =
    match program.entry_fn with
    | None -> Ok ()
    | Some fid ->
      Or_error.error_s
        [%message
          "Freestanding verification failed: program has an entry_fn"
            (fid : Fn_id.t)]
  in
  let%bind () =
    Map.fold
      program.statics
      ~init:(Ok ())
      ~f:(fun ~key:_ ~data:(s : Static_data.t) acc ->
        let%bind () = acc in
        match s.kind with
        | C_string _ | Zero_buf _ -> Ok ()
        | Bytes _ | Scanned _ | Type_desc _ | Array_desc _ ->
          Or_error.error_s
            [%message
              "Freestanding verification failed: managed static data not \
               allowed"
                ~id:(s.id : Static_id.t)])
  in
  let%bind () =
    if Array.length program.exn_names > 0
    then
      Or_error.error_s
        [%message
          "Freestanding verification failed: exception names table not allowed"
            ~count:(Array.length program.exn_names : int)]
    else Ok ()
  in
  let%bind () =
    Map.fold
      program.globals
      ~init:(Ok ())
      ~f:(fun ~key:_ ~data:(g : Global.t) acc ->
        let%bind () = acc in
        if not (Bitmap.is_empty g.ptr_bitmap)
        then
          Or_error.error_s
            [%message
              "Freestanding verification failed: global contains traced GC \
               pointers"
                ~name:(g.name : string)
                ~ptr_bitmap:(g.ptr_bitmap : Bitmap.t)]
        else Ok ())
  in
  Map.fold
    program.functions
    ~init:(Ok ())
    ~f:(fun ~key:_ ~data:(fn : Func.t) acc ->
      let%bind () = acc in
      let%bind () =
        match fn.frame with
        | Some frame ->
          Or_error.error_s
            [%message
              "Freestanding verification failed: function uses shadow stack"
                ~fn:(fn.name : string)
                (frame : Func.Frame_desc.t)]
        | None -> Ok ()
      in
      let%bind () =
        if fn.exn_slots > 0
        then
          Or_error.error_s
            [%message
              "Freestanding verification failed: function uses exception frames"
                ~fn:(fn.name : string)
                ~exn_slots:(fn.exn_slots : int)]
        else Ok ()
      in
      Array.fold fn.blocks ~init:(Ok ()) ~f:(fun acc (bb : Block.t) ->
        let%bind () = acc in
        let%bind () =
          Array.fold bb.instrs ~init:(Ok ()) ~f:(fun acc (ins : Instr.t) ->
            let%bind () = acc in
            match ins.op with
            | Runtime_call { fn = rfn; _ } ->
              Or_error.error_s
                [%message
                  "Freestanding verification failed: runtime call not allowed"
                    ~fn:(fn.name : string)
                    ~runtime_fn:(rfn : Runtime_fn.t)]
            | Gc_alloc _ | Gc_alloc_array _ ->
              Or_error.error_s
                [%message
                  "Freestanding verification failed: GC allocation not allowed"
                    ~fn:(fn.name : string)]
            | Region_alloc _
            | Region_alloc_array _
            | Region_enter
            | Region_exit _ ->
              Or_error.error_s
                [%message
                  "Freestanding verification failed: region operation not \
                   allowed"
                    ~fn:(fn.name : string)]
            | Frame_addr | Clear_region_ptrs _ | Clear_all_dead_region_ptrs ->
              Or_error.error_s
                [%message
                  "Freestanding verification failed: shadow stack operation \
                   not allowed"
                    ~fn:(fn.name : string)]
            | Exn_push _ | Exn_pop _ | Exn_setjmp _ ->
              Or_error.error_s
                [%message
                  "Freestanding verification failed: exception handling not \
                   allowed"
                    ~fn:(fn.name : string)]
            | Addr_space_cast _
            | Null_ptr Gc
            | Int_to_ptr { addr_space = Gc; _ } ->
              Or_error.error_s
                [%message
                  "Freestanding verification failed: GC pointer operation not \
                   allowed"
                    ~fn:(fn.name : string)
                    ~op:(ins.op : Instr.Op.t)]
            | _ -> Ok ())
        in
        match bb.term with
        | Raise _ ->
          Or_error.error_s
            [%message
              "Freestanding verification failed: raising an exception is not \
               allowed"
                ~fn:(fn.name : string)]
        | Jump _ | Branch _ | Switch _ | Return _ | Tail_call _ | Unreachable ->
          Ok ()))
;;

let check_program program =
  Timings.record Core_ir (fun () -> check_program program)
;;

let check_freestanding program =
  Timings.record Core_ir (fun () -> check_freestanding program)
;;
