open! Import

module Allocation = struct
  type t =
    | Frame of int
    | Scalar of Scalar_slot.t * int
    | Exn of Exn_slot.t
  [@@deriving compare, equal, sexp_of]

  let size = function
    | Frame n | Scalar (_, n) -> n
    | Exn _ -> Exn_slot.bytes
  ;;
end

module Span = struct
  type t =
    { lo : int
    ; hi : int
    }
  [@@deriving compare, equal, sexp_of]

  let whole slot = { lo = 0; hi = Allocation.size slot }

  let intersect a b =
    let lo = Int.max a.lo b.lo
    and hi = Int.min a.hi b.hi in
    if lo < hi then Some { lo; hi } else None
  ;;
end

module Origin = struct
  module T = struct
    type t =
      | Local of Allocation.t
      | Argument of int
      | Contents of int * Span.t option
      | Payloads of int
    [@@deriving compare, equal, sexp_of]
  end

  include T
  include Comparable.Make_plain (T)

  (* Recursive calls can repeatedly offset their arguments. Widen conflicting
     slices of a symbolic input to an unbounded read at summary joins, just as
     we do for outputs. Local memory still has byte-precise intervals. *)
  let widen a b =
    let bits = Core.Set.union a b in
    let ranges = Int.Table.create () in
    Core.Set.fold bits ~init:bits ~f:(fun acc -> function
      | Contents (i, span) as origin ->
        (match Hashtbl.find ranges i with
         | None ->
           Hashtbl.set ranges ~key:i ~data:span;
           acc
         | Some prev ->
           Core.Set.add
             (Core.Set.remove (Core.Set.remove acc origin) (Contents (i, prev)))
             (Contents (i, None)))
      | _ -> acc)
  ;;
end

let has_local bits =
  Set.exists bits ~f:(function
    | Origin.Local _ -> true
    | Argument _ | Contents _ | Payloads _ -> false)
;;

module Address = struct
  type t =
    { root : Origin.t
    ; offset : int
    }
  [@@deriving equal]

  let shift t n =
    Option.map
      (Int64.to_int Int64.(of_int t.offset + of_int n))
      ~f:(fun offset -> { t with offset })
  ;;
end

module Value = struct
  type t =
    { bits : Origin.Set.t
    ; address : Address.t option
    ; may_be_external : bool
    }

  let equal a b =
    Set.equal a.bits b.bits && Option.equal Address.equal a.address b.address
    && Bool.equal a.may_be_external b.may_be_external
  ;;

  let data bits = { bits; address = None; may_be_external = true }
  let clean = data Origin.Set.empty

  let base root =
    { bits = Origin.Set.singleton root; address = Some { root; offset = 0 }; may_be_external=false }
  ;;

  let join a b =
    { bits = Set.union a.bits b.bits
    ; may_be_external = a.may_be_external || b.may_be_external
    ; address =
        (if Option.equal Address.equal a.address b.address
         then a.address
         else None)
    }
  ;;

  let shift t n =
    { t with address = Option.bind t.address ~f:(fun a -> Address.shift a n) }
  ;;
end

(* Store one interval per origin, not one fact per byte. Boundedness matters
   even when the program being checked could not actually allocate its slots. *)
module Fact = struct
  module T = struct
    type t =
      { slot : Allocation.t
      ; span : Span.t
      ; origin : Origin.t
      }
    [@@deriving compare, sexp_of]
  end

  include T
  include Comparable.Make_plain (T)
end

module Memory_facts = struct
  type t = Fact.Set.t

  let clear mem slot span =
    Set.fold mem ~init:Fact.Set.empty ~f:(fun m (f : Fact.t) ->
      match Span.intersect span f.span with
      | Some i when Allocation.equal slot f.slot ->
        let add m lo hi =
          if lo < hi then Set.add m { f with span = { lo; hi } } else m
        in
        add (add m f.span.lo i.lo) i.hi f.span.hi
      | _ -> Set.add m f)
  ;;

  let add mem slot span bits =
    Set.fold bits ~init:mem ~f:(fun m origin ->
      Set.add m { Fact.slot; span; origin })
  ;;

  let slice mem slot span ~f =
    Set.iter mem ~f:(fun (fact : Fact.t) ->
      if Allocation.equal fact.slot slot
      then
        Option.iter (Span.intersect fact.span span) ~f:(fun part ->
          f part fact.origin))
  ;;

  let join ~backedge prev next =
    if not backedge
    then Set.union prev next
    else
      (* On a cyclic edge a new range for an already present pair may slide by a
         single byte at each iteration. Widen that pair only. *)
      Set.fold next ~init:prev ~f:(fun acc (fact : Fact.t) ->
        if Set.mem acc fact
        then acc
        else (
          let seen =
            Set.exists prev ~f:(fun (old : Fact.t) ->
              Allocation.equal old.slot fact.slot
              && Origin.equal old.origin fact.origin)
          in
          Set.add
            acc
            (if seen then { fact with span = Span.whole fact.slot } else fact)))
  ;;
end

module Output = struct
  type t =
    { bits : Origin.Set.t
    ; span : Span.t option
    }

  let equal a b =
    Set.equal a.bits b.bits && Option.equal Span.equal a.span b.span
  ;;

  let join ~widen a b =
    { bits = (if widen then Origin.widen else Set.union) a.bits b.bits
    ; span = (if Option.equal Span.equal a.span b.span then a.span else None)
    }
  ;;
end

module Summary = struct
  type t =
    { result : Origin.Set.t
    ; retained : Origin.Set.t
    ; writes : Output.t Int.Map.t
    }

  let equal a b =
    Set.equal a.result b.result
    && Set.equal a.retained b.retained
    && Map.equal Output.equal a.writes b.writes
  ;;

  let empty =
    { result = Origin.Set.empty
    ; retained = Origin.Set.empty
    ; writes = Int.Map.empty
    }
  ;;

  let join ~widen a b =
    let union = if widen then Origin.widen else Set.union in
    { result = union a.result b.result
    ; retained = union a.retained b.retained
    ; writes =
        Map.merge_skewed a.writes b.writes ~combine:(fun ~key:_ -> Output.join ~widen)
    }
  ;;

  let runtime fn =
    let source = function
      | Local_runtime_effect.Value i -> Origin.Argument i
      | Contents i -> Contents (i, None)
      | Capture_payloads i -> Payloads i
    in
    let bits xs = Origin.Set.of_list (List.map xs ~f:source) in
    let e = Local_runtime_effect.of_runtime_fn fn in
    { result = bits e.result
    ; retained = bits e.retained
    ; writes =
        Int.Map.of_alist_exn
          (List.map e.writes ~f:(fun (i, xs) ->
             i, { Output.bits = bits xs; span = None }))
    }
  ;;
end

module Point = struct
  module T = struct
    type t =
      { block : int
      ; first : int
      }
    [@@deriving compare, hash, sexp_of]
  end

  include T
  include Hashable.Make_plain (T)
end

module Handler = struct
  module T = struct
    type t =
      { slot : Exn_slot.t
      ; point : Point.t
      }
    [@@deriving compare, sexp_of]
  end

  include T
  include Comparable.Make_plain (T)
end

module State = struct
  type t =
    { mem : Memory_facts.t
    ; handlers : Handler.Set.t
    }

  let empty = { mem = Fact.Set.empty; handlers = Handler.Set.empty }

  let join ~backedge a b =
    { mem = Memory_facts.join ~backedge a.mem b.mem
    ; handlers = Set.union a.handlers b.handlers
    }
  ;;

  let equal a b = Set.equal a.mem b.mem && Set.equal a.handlers b.handlers
end

module Target = struct
  module T = struct
    type t =
      | Direct of Fn_id.t
      | Signature of Ty.t list * Ty.t option
    [@@deriving compare, hash, sexp_of]
  end

  include T
  include Hashable.Make_plain (T)
end

exception Escape of Error.t

let reject msg = raise (Escape (Error.create_s msg))

let analyse (fn : Func.t) ~lookup ~signature =
  let fn_ctx = sprintf "fn %s (fn%d)" fn.name (Fn_id.to_int fn.id) in
  let summary = ref Summary.empty in
  let types = Vreg.Table.create ()
  and constants = Vreg.Table.create ()
  and targets = Vreg.Table.create () in
  let record (v, ty) = Hashtbl.set types ~key:v ~data:ty in
  List.iter fn.params ~f:record;
  Array.iter fn.blocks ~f:(fun (bb : Block.t) ->
    List.iter bb.params ~f:record;
    Array.iter bb.instrs ~f:(fun (ins : Instr.t) ->
      Option.iter ins.dst ~f:record;
      match ins.dst, ins.op with
      | Some (v, _), Const_i64 c ->
        Option.iter (Int64.to_int c) ~f:(fun n ->
          Hashtbl.set constants ~key:v ~data:n)
      | Some (v, _), Fn_addr id -> Hashtbl.set targets ~key:v ~data:id
      | _ -> ()));
  let const = Hashtbl.find constants in
  let queue = Queue.create ()
  and pending = Point.Hash_set.create ()
  and entries = Point.Table.create () in
  let enqueue point =
    if not (Hash_set.mem pending point)
    then (
      Hash_set.add pending point;
      Queue.enqueue queue point)
  in
  let send ~from (point : Point.t) state =
    match Hashtbl.find entries point with
    | None ->
      Hashtbl.set entries ~key:point ~data:state;
      enqueue point
    | Some old ->
      let next = State.join ~backedge:(point.block <= from) old state in
      if not (State.equal old next)
      then (
        Hashtbl.set entries ~key:point ~data:next;
        enqueue point)
  in
  (* Only requeue consumers of a widened SSA value. Every CFG cycle contains an
     edge to an earlier or equal block index, independent of block order. *)
  let readers = Vreg.Table.create ()
  and values = Vreg.Table.create () in
  let define v next =
    let old = Hashtbl.find values v in
    let next = Option.value_map old ~default:next ~f:(Value.join next) in
    if not (Option.exists old ~f:(Value.equal next))
    then (
      Hashtbl.set values ~key:v ~data:next;
      Option.iter (Hashtbl.find readers v) ~f:(fun uses ->
        Hash_set.iter uses ~f:enqueue))
  in
  List.iteri fn.params ~f:(fun i (v, _) -> define v (Value.base (Argument i)));
  send ~from:(-1) { block = Block_id.to_int fn.entry; first = 0 } State.empty;
  while not (Queue.is_empty queue) do
    let point : Point.t = Queue.dequeue_exn queue in
    Hash_set.remove pending point;
    let bb = fn.blocks.(point.block) in
    let initial : State.t = Hashtbl.find_exn entries point in
    let mem = ref initial.mem
    and handlers = ref initial.handlers in
    let state () : State.t = { mem = !mem; handlers = !handlers } in
    let value v : Value.t =
      Hash_set.add
        (Hashtbl.find_or_add readers v ~default:Point.Hash_set.create)
        point;
      Hashtbl.find_exn values v
    in
    let bits v = (value v).bits in
    let ctx = sprintf "%s bb%d term" fn_ctx point.block in
    let block = bb.id in
    let escaping_write dst =
      reject
        [%message
          "Core_ir.Verify: local address may escape via write to untracked \
           memory"
            (fn_ctx : string)
            (block : Block_id.t)
            (dst : Vreg.t)]
    in
    let retain origins =
      if has_local origins
      then
        reject
          [%message
            "Core_ir.Verify: callee may retain a local address" (ctx : string)];
      summary
      := { !summary with retained = Set.union !summary.retained origins }
    in
    let on_exit origins =
      if has_local origins
      then
        reject
          [%message
            "Core_ir.Verify: local address escapes function" (ctx : string)];
      summary := { !summary with result = Set.union !summary.result origins }
    in
    let shape (addr : Value.t) len =
      Option.bind addr.address ~f:(fun a ->
        Option.bind len ~f:(fun n ->
          if n < 0 || a.offset < 0 || n > Int.max_value - a.offset
          then None
          else Some (a.root, { Span.lo = a.offset; hi = a.offset + n })))
    in
    let range_for addr len slot =
      match shape addr len with
      | Some (Local _, span) -> span
      | _ -> Span.whole slot
    in
    let read (addr : Value.t) len =
      if Option.equal Int.equal len (Some 0)
      then Origin.Set.empty
      else
        Set.fold addr.bits ~init:Origin.Set.empty ~f:(fun acc -> function
          | Local slot ->
            let out = ref acc in
            Memory_facts.slice
              !mem
              slot
              (range_for addr len slot)
              ~f:(fun _ source -> out := Set.add !out source);
            !out
          | Argument i ->
            let span = Option.map (shape addr len) ~f:snd in
            let out = Set.add acc (Origin.Contents (i, span)) in
            Option.value_map
              (Map.find !summary.writes i)
              ~default:out
              ~f:(fun output ->
                match output.span, span with
                | Some a, Some b when Option.is_none (Span.intersect a b) -> out
                | _ -> Set.union out output.bits)
          | Contents (i, _) | Payloads i -> Set.add acc (Origin.Payloads i))
    in
    let write ~strong dst (addr : Value.t) len origins =
      if not (Option.equal Int.equal len (Some 0))
      then (
        let precise = shape addr len in
        let local_target =
          match precise with
          | Some (Local slot, span) when span.hi <= Allocation.size slot -> true
          | _ -> false
        in
        if has_local origins && not local_target then escaping_write dst;
        if addr.may_be_external then retain origins;
        Set.iter addr.bits ~f:(function
          | Local slot ->
            let span = range_for addr len slot in
            if strong && local_target
            then mem := Memory_facts.clear !mem slot span;
            mem := Memory_facts.add !mem slot span origins
          | Argument i ->
            let output =
              { Output.bits = origins; span = Option.map precise ~f:snd }
            in
            let writes =
              Map.update !summary.writes i ~f:(function
                | None -> output
                | Some prev -> Output.join ~widen:false prev output)
            in
            summary := { !summary with writes }
          | Contents _ | Payloads _ -> retain origins))
    in
    let copy dst src bytes =
      let from = value src
      and dest = value dst
      and len = const bytes in
      match shape from len, shape dest len with
      | Some (Local a, sa), Some (Local b, sb)
        when sa.hi <= Allocation.size a && sb.hi <= Allocation.size b ->
        let before = !mem in
        mem := Memory_facts.clear before b sb;
        Memory_facts.slice before a sa ~f:(fun part origin ->
          let slide i = sb.lo + (i - sa.lo) in
          let span = { Span.lo = slide part.lo; hi = slide part.hi } in
          mem := Set.add !mem { Fact.slot = b; span; origin })
      | _ -> write ~strong:true dst dest len (read from len)
    in
    let exceptional () =
      Set.iter !handlers ~f:(fun (handler : Handler.t) ->
        send
          ~from:point.block
          handler.point
          { mem = !mem; handlers = Set.remove !handlers handler })
    in
    let apply (s : Summary.t) args =
      let args = Array.of_list args in
      let region i = function
        | None -> value args.(i), None
        | Some (span : Span.t) ->
          Value.shift (value args.(i)) span.lo, Some (span.hi - span.lo)
      in
      let payloads i =
        (* The capture vector is a borrowed array of source addresses. Boxing
           copies the values at those addresses, never the addresses themselves.
           Deeper symbolic reads also widen to Payloads; include the reachable
           closure beyond the first dereference, stopping at cycles. *)
        let addresses = read (value args.(i)) None in
        let rec visit seen pending =
          let more = Set.diff (read (Value.data pending) None) seen in
          if Set.is_empty more then seen else visit (Set.union seen more) more
        in
        visit Origin.Set.empty addresses
      in
      let resolve origins =
        Set.fold origins ~init:Origin.Set.empty ~f:(fun acc -> function
          | Origin.Argument i -> Set.union acc (bits args.(i))
          | Contents (i, span) ->
            let addr, len = region i span in
            Set.union acc (read addr len)
          | Payloads i -> Set.union acc (payloads i)
          | Local _ -> assert false)
      in
      (* Output dependencies are unordered. At this call two formal parameters
         may denote the same storage: saturate weak writes before checking
         anything retained or returned. No new addresses are generated here:
         destinations are fixed and writes only union existing input facts. *)
      if not (Map.is_empty s.writes)
      then (
        let changed = ref true in
        while !changed do
          let before = !mem
          and writes = !summary.writes in
          Map.iteri s.writes ~f:(fun ~key:i ~data:(out : Output.t) ->
            let addr, len = region i out.span in
            write ~strong:false args.(i) addr len (resolve out.bits));
          changed
          := not
               (Set.equal !mem before
                && Map.equal Output.equal writes !summary.writes)
        done);
      retain (resolve s.retained);
      exceptional ();
      Value.data (resolve s.result)
    in
    let call (callee : Instr.Callee.t) args =
      let target =
        match callee with
        | Direct id -> Target.Direct id
        | Indirect { fn_ptr; ret_ty } ->
          if has_local (bits fn_ptr)
          then
            reject
              [%message
                "Core_ir.Verify: local address used as indirect target"
                  (ctx : string)];
          let params = List.map args ~f:(Hashtbl.find_exn types) in
          (match Hashtbl.find targets fn_ptr with
           | Some id ->
             let expected_params, expected_ret = signature id in
             if not
                  (List.equal Ty.equal params expected_params
                   && Option.equal Ty.equal ret_ty expected_ret)
             then
               reject
                 [%message
                   "Core_ir.Verify: indirect target signature mismatch"
                     (ctx : string)];
             Target.Direct id
           | None -> Signature (params, ret_ty))
      in
      apply (lookup target) args
    in
    let width ty = Some (Option.value (Ty.int_bits ty) ~default:64 / 8) in
    let add a b =
      match const b with
      | Some n -> Value.shift (value a) n
      | None -> Value.data (Set.union (bits a) (bits b))
    in
    let transfer i (op : Instr.Op.t) =
      match op with
      | Scalar_slot_addr slot ->
        Value.base
          (Local
             (Scalar (slot, fn.scalar_slots.(Scalar_slot.to_int slot).bytes)))
      | Frame_addr ->
        Value.base (Local (Frame (Option.value_exn fn.frame).bytes))
      | Exn_slot_addr slot -> Value.base (Local (Exn slot))
      | Ptr_add { ptr; offset } | Binop { op = Add; lhs = ptr; rhs = offset } ->
        add ptr offset
      | Addr_space_cast { value = v; _ }
      | Ptr_to_int v
      | Int_to_ptr { value = v; _ } -> value v
      (* Comparison bits can be reassembled by shifts, unlike control-only uses
         of a condition. Account for all explicit scalar dependencies. *)
      | Binop _ | Icmp _ | Neg _ | Not _ | Trunc _ | Zext _ | Sext _ ->
        let deps = ref Origin.Set.empty in
        Instr.Op.iter_uses op ~f:(fun v -> deps := Set.union !deps (bits v));
        Value.data !deps
      | Load { ptr; offset; ty } ->
        Value.data (read (Value.shift (value ptr) offset) (width ty))
      | Store { ptr; offset; value = v; ty } ->
        write
          ~strong:true
          ptr
          (Value.shift (value ptr) offset)
          (width ty)
          (bits v);
        Value.clean
      | Memcpy { src; dst; bytes } ->
        copy dst src bytes;
        Value.clean
      | Memzero { dst; bytes } ->
        write ~strong:true dst (value dst) (const bytes) Origin.Set.empty;
        Value.clean
      | Direct_call { callee; args } -> call (Direct callee) args
      | Indirect_call { fn_ptr; args; ret_ty } ->
        call (Indirect { fn_ptr; ret_ty }) args
      | Runtime_call { fn; args } -> apply (Summary.runtime fn) args
      | Extern_c_call { args; _ } ->
        List.iter args ~f:(fun v ->
          retain (bits v);
          retain (read (value v) None));
        exceptional ();
        Value.clean
      | Exn_setjmp slot ->
        handlers
        := Set.add !handlers { slot; point = { point with first = i + 1 } };
        Value.clean
      | Exn_pop slot ->
        handlers
        := Set.filter !handlers ~f:(fun h -> not (Exn_slot.equal slot h.slot));
        Value.clean
      | Gc_alloc _ | Gc_alloc_array _ | Region_alloc _ | Region_alloc_array _ ->
        exceptional ();
        Value.clean
      | Const_i64 _
      | Const_i32 _
      | Const_i16 _
      | Const_i8 _
      | Const_f64 _
      | Null_ptr _
      | Static_addr _
      | Fn_addr _
      | Global_addr _
      | Clear_region_ptrs _
      | Clear_all_dead_region_ptrs
      | Region_enter
      | Region_exit _
      | Exn_push _
      | Opaque _ -> Value.clean
    in
    for i = point.first to Array.length bb.instrs - 1 do
      let ins = bb.instrs.(i) in
      let result = transfer i ins.op in
      Option.iter ins.dst ~f:(fun (v, _) -> define v result)
    done;
    match bb.term with
    | (Return (Some v) | Raise v) when has_local (bits v) ->
      reject
        [%message
          "Core_ir.Verify: local address escapes function"
            (ctx : string)
            (v : Vreg.t)]
    | Return (Some v) -> on_exit (bits v)
    | Raise v ->
      retain (bits v);
      exceptional ()
    | Tail_call { callee; args } ->
      Terminator.iter_uses bb.term ~f:(fun v ->
        if has_local (bits v)
        then
          reject
            [%message
              "Core_ir.Verify: tail_call argument escapes local stack slot"
                (ctx : string)
                (v : Vreg.t)]);
      on_exit (call callee args).bits
    | Jump _ | Branch _ | Switch _ ->
      Terminator.iter_targets bb.term ~f:(fun target args ->
        let block = Block_id.to_int target in
        List.iter2_exn fn.blocks.(block).params args ~f:(fun (param, _) arg ->
          define param (value arg));
        send ~from:point.block { block; first = 0 } (state ()))
    | Return None | Unreachable -> ()
  done;
  !summary
;;

let check_program (program : Program.t) =
  (* Direct edges read a single summary. An indirect target is constrained by
     the Stag calling convention to a function of the same lowered signature.
     Maintain the join per signature, not a quadratic set of indirect edges. *)
  let summaries = Target.Table.create ()
  and callers = Target.Table.create () in
  let queue = Queue.create ()
  and pending = Fn_id.Hash_set.create () in
  let enqueue id =
    if not (Hash_set.mem pending id)
    then (
      Hash_set.add pending id;
      Queue.enqueue queue id)
  in
  let get target =
    Option.value (Hashtbl.find summaries target) ~default:Summary.empty
  in
  let recursive = Local_call_graph.recursive_functions program in
  let publish ~widen target s =
    let old = get target in
    let next = Summary.join ~widen old s in
    if not (Summary.equal old next)
    then (
      Hashtbl.set summaries ~key:target ~data:next;
      Option.iter (Hashtbl.find callers target) ~f:(fun ids ->
        Hash_set.iter ids ~f:enqueue))
  in
  Map.iter_keys program.functions ~f:enqueue;
  let signature id =
    let fn = Map.find_exn program.functions id in
    List.map fn.params ~f:snd, fn.ret
  in
  try
    while not (Queue.is_empty queue) do
      let id = Queue.dequeue_exn queue in
      Hash_set.remove pending id;
      let fn = Map.find_exn program.functions id in
      let lookup target =
        Hash_set.add
          (Hashtbl.find_or_add callers target ~default:Fn_id.Hash_set.create)
          id;
        get target
      in
      let s = analyse fn ~lookup ~signature in
      publish ~widen:(Set.mem recursive id) (Direct id) s;
      publish ~widen:false (Signature (List.map fn.params ~f:snd, fn.ret)) (get (Direct id))
    done;
    Ok ()
  with
  | Escape err -> Error err
;;
