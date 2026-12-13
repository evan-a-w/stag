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

  let subsume bits =
    let unbounded = Int.Hash_set.create () in
    Core.Set.iter bits ~f:(function
      | Contents (i, None) -> Hash_set.add unbounded i
      | _ -> ());
    if Hash_set.is_empty unbounded
    then bits
    else
      Core.Set.filter bits ~f:(function
        | Contents (i, Some _) -> not (Hash_set.mem unbounded i)
        | _ -> true)
  ;;

  let union a b = subsume (Core.Set.union a b)

  (* Recursive calls can repeatedly offset their arguments. Widen conflicting
     slices of a symbolic input to an unbounded read at summary joins, just as
     we do for outputs. Local memory still has byte-precise intervals. *)
  let widen a b =
    let bits = Core.Set.union a b in
    let seen = Int.Table.create () in
    let widened = Int.Hash_set.create () in
    Core.Set.iter bits ~f:(function
      | Contents (i, None) -> Hash_set.add widened i
      | Contents (i, Some span) ->
        (match Hashtbl.find seen i with
         | None -> Hashtbl.set seen ~key:i ~data:span
         | Some prev when Span.equal prev span -> ()
         | Some _ -> Hash_set.add widened i)
      | _ -> ());
    if Hash_set.is_empty widened
    then bits
    else (
      let filtered =
        Core.Set.filter bits ~f:(function
          | Contents (i, Some _) -> not (Hash_set.mem widened i)
          | _ -> true)
      in
      Hash_set.fold widened ~init:filtered ~f:(fun acc i ->
        Core.Set.add acc (Contents (i, None))))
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
    Set.equal a.bits b.bits
    && Option.equal Address.equal a.address b.address
    && Bool.equal a.may_be_external b.may_be_external
  ;;

  let data bits = { bits; address = None; may_be_external = true }
  let clean = data Origin.Set.empty

  let base root =
    { bits = Origin.Set.singleton root
    ; address = Some { root; offset = 0 }
    ; may_be_external = false
    }
  ;;

  let join a b =
    { bits = Origin.union a.bits b.bits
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

  let exact_address t =
    match t.address with
    | Some a
      when (not t.may_be_external)
           && Set.equal t.bits (Origin.Set.singleton a.root) -> Some a
    | _ -> None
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

module Slot_span = struct
  module T = struct
    type t =
      { slot : Allocation.t
      ; span : Span.t
      }
    [@@deriving compare, equal, sexp_of]
  end

  include T
  include Comparable.Make_plain (T)
end

(* Must-information: a mapping [(slot, span) -> addr] holds only when every path
   to this point wrote that exact address without any later overlapping write.
   Joins intersect so imprecise paths fall back to conservative payloads. *)
module Address_facts = struct
  type t = Address.t Slot_span.Map.t

  let empty : t = Slot_span.Map.empty
  let equal a b = Map.equal Address.equal a b

  let clear addrs slot span =
    Map.filter_keys addrs ~f:(fun (k : Slot_span.t) ->
      not
        (Allocation.equal k.slot slot
         && Option.is_some (Span.intersect k.span span)))
  ;;

  let set addrs slot span addr =
    Map.set (clear addrs slot span) ~key:{ Slot_span.slot; span } ~data:addr
  ;;

  let join a b =
    Map.merge a b ~f:(fun ~key:_ -> function
      | `Both (x, y) when Address.equal x y -> Some x
      | `Both _ | `Left _ | `Right _ -> None)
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
    { bits = (if widen then Origin.widen else Origin.union) a.bits b.bits
    ; span = (if Option.equal Span.equal a.span b.span then a.span else None)
    }
  ;;
end

module Runtime_key = Hashable.Make_plain (Runtime_fn)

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
    let union = if widen then Origin.widen else Origin.union in
    { result = union a.result b.result
    ; retained = union a.retained b.retained
    ; writes =
        Map.merge_skewed a.writes b.writes ~combine:(fun ~key:_ ->
          Output.join ~widen)
    }
  ;;

  let of_apply_roles ~ret_ty roles =
    let inputs =
      List.foldi roles ~init:Origin.Set.empty ~f:(fun i acc -> function
        | `Value -> Set.add acc (Origin.Argument i)
        | `Borrowed | `Output -> Set.add acc (Origin.Contents (i, None)))
    in
    let writes =
      List.foldi roles ~init:Int.Map.empty ~f:(fun i acc -> function
        | `Output ->
          Map.set acc ~key:i ~data:{ Output.bits = inputs; span = None }
        | `Value | `Borrowed -> acc)
    in
    let result = if Option.is_some ret_ty then inputs else Origin.Set.empty in
    { result; retained = inputs; writes }
  ;;

  let compute_runtime fn =
    let source = function
      | Local_runtime_effect.Value i -> Origin.Argument i
      | Contents i -> Contents (i, None)
      | Capture_payloads i -> Payloads i
    in
    let bits xs =
      List.fold xs ~init:Origin.Set.empty ~f:(fun acc x ->
        Origin.union acc (Origin.Set.singleton (source x)))
    in
    let e = Local_runtime_effect.of_runtime_fn fn in
    { result = bits e.result
    ; retained = bits e.retained
    ; writes =
        Int.Map.of_alist_exn
          (List.map e.writes ~f:(fun (i, xs) ->
             i, { Output.bits = bits xs; span = None }))
    }
  ;;

  let runtime_table =
    lazy
      (let table =
         Runtime_key.Table.create ~size:(List.length Runtime_fn.all) ()
       in
       List.iter Runtime_fn.all ~f:(fun fn ->
         Hashtbl.set table ~key:fn ~data:(compute_runtime fn));
       table)
  ;;

  let runtime fn = Hashtbl.find_exn (Lazy.force runtime_table) fn
end

module Point = struct
  module T = struct
    type t =
      { block : int
      ; first : int
      ; caught : bool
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
    ; addrs : Address_facts.t
    ; pushed : Exn_slot.Set.t
    ; unarmed : Exn_slot.Set.t
    ; handlers : Exn_slot.Set.t Handler.Map.t
    }

  let empty =
    { mem = Fact.Set.empty
    ; addrs = Address_facts.empty
    ; pushed = Exn_slot.Set.empty
    ; unarmed = Exn_slot.Set.empty
    ; handlers = Handler.Map.empty
    }
  ;;

  let join ~backedge a b =
    { mem = Memory_facts.join ~backedge a.mem b.mem
    ; addrs = Address_facts.join a.addrs b.addrs
    ; pushed = Set.union a.pushed b.pushed
    ; unarmed = Set.union a.unarmed b.unarmed
    ; handlers =
        Map.merge_skewed a.handlers b.handlers ~combine:(fun ~key:_ a b ->
          Set.union a b)
    }
  ;;

  let equal a b =
    Set.equal a.mem b.mem
    && Address_facts.equal a.addrs b.addrs
    && Set.equal a.pushed b.pushed
    && Set.equal a.unarmed b.unarmed
    && Map.equal Set.equal a.handlers b.handlers
  ;;
end

module Signature_key = struct
  module T = struct
    type t =
      { params : Ty.t list
      ; ret : Ty.t option
      }
    [@@deriving compare, equal, hash, sexp_of]
  end

  include T
  include Hashable.Make_plain (T)
end

module Target = struct
  module T = struct
    type t =
      | Direct of Fn_id.t
      | Signature of Signature_key.t
    [@@deriving compare, hash, sexp_of]
  end

  include T
  include Hashable.Make_plain (T)
end

let seed_summary = function
  | Target.Direct _ -> Summary.empty
  | Signature { params; ret } ->
    (match Calling_conv.classify_apply params ret with
     | Some roles -> Summary.of_apply_roles ~ret_ty:ret roles
     | None -> Summary.empty)
;;

exception Escape of Error.t

let reject msg = raise (Escape (Error.create_s msg))

let analyse (fn : Func.t) ~lookup ~signature ~static_bytes =
  let fn_ctx = sprintf "fn %s (fn%d)" fn.name (Fn_id.to_int fn.id) in
  let entry_idx = Block_id.to_int fn.entry in
  if entry_idx < 0 || entry_idx >= Array.length fn.blocks
  then
    reject
      [%message
        "Core_ir.Verify: entry block out of bounds"
          (fn_ctx : string)
          ~entry:(fn.entry : Block_id.t)];
  let summary = ref Summary.empty in
  let types = Vreg.Table.create ()
  and constants = Vreg.Table.create ()
  and zero_i32s = Vreg.Hash_set.create ()
  and targets = Vreg.Table.create ()
  and statics = Vreg.Table.create () in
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
      | Some (v, _), Const_i32 0l -> Hash_set.add zero_i32s v
      | Some (v, _), Fn_addr id -> Hashtbl.set targets ~key:v ~data:id
      | Some (v, _), Static_addr sid -> Hashtbl.set statics ~key:v ~data:sid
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
  (* Only requeue consumers of a widened SSA value or argument write. Every CFG
     cycle contains an edge to an earlier or equal block index, independent of
     block order. *)
  let readers = Vreg.Table.create ()
  and arg_readers = Int.Table.create ()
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
  send ~from:(-1) { block = entry_idx; first = 0; caught = false } State.empty;
  while not (Queue.is_empty queue) do
    let point : Point.t = Queue.dequeue_exn queue in
    Hash_set.remove pending point;
    let bb = fn.blocks.(point.block) in
    let initial : State.t = Hashtbl.find_exn entries point in
    let mem = ref initial.mem
    and addrs = ref initial.addrs
    and pushed = ref initial.pushed
    and unarmed = ref initial.unarmed
    and handlers = ref initial.handlers in
    let state () : State.t =
      { mem = !mem
      ; addrs = !addrs
      ; pushed = !pushed
      ; unarmed = !unarmed
      ; handlers = !handlers
      }
    in
    let ctx = sprintf "%s bb%d term" fn_ctx point.block in
    let block = bb.id in
    let value v : Value.t =
      Hash_set.add
        (Hashtbl.find_or_add readers v ~default:Point.Hash_set.create)
        point;
      match Hashtbl.find values v with
      | Some value -> value
      | None ->
        reject
          [%message
            "Core_ir.Verify: undefined vreg in provenance analysis"
              (ctx : string)
              (v : Vreg.t)]
    in
    let type_of v =
      match Hashtbl.find types v with
      | Some ty -> ty
      | None ->
        reject
          [%message
            "Core_ir.Verify: undefined vreg in provenance analysis"
              (ctx : string)
              (v : Vreg.t)]
    in
    let bits v = (value v).bits in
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
      := { !summary with retained = Origin.union !summary.retained origins }
    in
    let on_exit origins =
      if has_local origins
      then
        reject
          [%message
            "Core_ir.Verify: local address escapes function" (ctx : string)];
      summary := { !summary with result = Origin.union !summary.result origins }
    in
    let check_no_pushed_handlers () =
      if not (Set.is_empty !pushed)
      then
        reject
          [%message
            "Core_ir.Verify: exception handler still pushed on function exit"
              (ctx : string)
              ~pushed:(!pushed : Exn_slot.Set.t)]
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
              ~f:(fun _ source ->
                out := Origin.union !out (Origin.Set.singleton source));
            !out
          | Argument i ->
            Hash_set.add
              (Hashtbl.find_or_add arg_readers i ~default:Point.Hash_set.create)
              point;
            let span = Option.map (shape addr len) ~f:snd in
            let out =
              Origin.union
                acc
                (Origin.Set.singleton (Origin.Contents (i, span)))
            in
            Option.value_map
              (Map.find !summary.writes i)
              ~default:out
              ~f:(fun output ->
                match output.span, span with
                | Some a, Some b when Option.is_none (Span.intersect a b) -> out
                | _ -> Origin.union out output.bits)
          | Contents (i, _) | Payloads i -> Set.add acc (Origin.Payloads i))
    in
    let write ~strong ?src_addr dst (addr : Value.t) len origins =
      if not (Option.equal Int.equal len (Some 0))
      then (
        let precise = shape addr len in
        let local_target =
          match precise with
          | Some (Local slot, span)
            when span.hi <= Allocation.size slot
                 && (not addr.may_be_external)
                 && Set.equal addr.bits (Origin.Set.singleton (Local slot)) ->
            true
          | _ -> false
        in
        if has_local origins && not local_target then escaping_write dst;
        if addr.may_be_external then retain origins;
        Set.iter addr.bits ~f:(function
          | Local slot ->
            let span = range_for addr len slot in
            addrs := Address_facts.clear !addrs slot span;
            if strong && local_target
            then (
              mem := Memory_facts.clear !mem slot span;
              match src_addr, len with
              | Some a, Some 8 -> addrs := Address_facts.set !addrs slot span a
              | _ -> ());
            mem := Memory_facts.add !mem slot span origins
          | Argument i ->
            if has_local origins then escaping_write dst;
            let output =
              { Output.bits = origins; span = Option.map precise ~f:snd }
            in
            let prev = Map.find !summary.writes i in
            let next =
              match prev with
              | None -> output
              | Some prev -> Output.join ~widen:false prev output
            in
            if not (Option.exists prev ~f:(Output.equal next))
            then (
              summary
              := { !summary with
                   writes = Map.set !summary.writes ~key:i ~data:next
                 };
              Option.iter (Hashtbl.find arg_readers i) ~f:(fun uses ->
                Hash_set.iter uses ~f:enqueue))
          | Contents _ | Payloads _ -> retain origins))
    in
    let copy dst src bytes =
      let from = value src
      and dest = value dst
      and len = const bytes in
      match shape from len, shape dest len with
      | Some (Local a, sa), Some (Local b, sb)
        when sa.hi <= Allocation.size a
             && sb.hi <= Allocation.size b
             && (not from.may_be_external)
             && (not dest.may_be_external)
             && Set.equal from.bits (Origin.Set.singleton (Local a))
             && Set.equal dest.bits (Origin.Set.singleton (Local b)) ->
        let before = !mem
        and before_addrs = !addrs in
        mem := Memory_facts.clear before b sb;
        addrs := Address_facts.clear before_addrs b sb;
        Memory_facts.slice before a sa ~f:(fun part origin ->
          let slide i = sb.lo + (i - sa.lo) in
          let span = { Span.lo = slide part.lo; hi = slide part.hi } in
          mem := Set.add !mem { Fact.slot = b; span; origin });
        Map.iteri
          before_addrs
          ~f:(fun ~key:{ Slot_span.slot; span } ~data:addr ->
            if Allocation.equal slot a && span.lo >= sa.lo && span.hi <= sa.hi
            then (
              let slide i = sb.lo + (i - sa.lo) in
              let dst_span = { Span.lo = slide span.lo; hi = slide span.hi } in
              addrs
              := Map.set
                   !addrs
                   ~key:{ Slot_span.slot = b; span = dst_span }
                   ~data:addr))
      | _ -> write ~strong:true dst dest len (read from len)
    in
    let exceptional () =
      if not (Set.is_empty !unarmed)
      then
        reject
          [%message
            "Core_ir.Verify: exception slot pushed without exn_setjmp before \
             raise"
              (ctx : string)
              ~unarmed:(!unarmed : Exn_slot.Set.t)];
      Map.iteri !handlers ~f:(fun ~key:handler ~data:pushed_on_catch ->
        let handlers_on_catch =
          Map.filter_keys !handlers ~f:(fun h -> Set.mem pushed_on_catch h.slot)
        in
        send
          ~from:point.block
          handler.point
          { mem = !mem
          ; addrs = !addrs
          ; pushed = pushed_on_catch
          ; unarmed = Exn_slot.Set.empty
          ; handlers = handlers_on_catch
          })
    in
    let quote_capture_widths (args : Vreg.t array) =
      if Array.length args <> 8
      then None
      else
        let open Option.Let_syntax in
        let%bind sid = Hashtbl.find statics args.(0) in
        let%bind bytes = static_bytes sid in
        let%bind tmpl_len = const args.(1) in
        let%bind count = const args.(7) in
        if tmpl_len <> String.length bytes
        then None
        else (
          match Code_wire.Reader.capture_widths bytes with
          | Error _ -> None
          | Ok widths ->
            if Array.length widths = count then Some widths else None)
    in
    let apply ?capture_widths (s : Summary.t) args =
      let args = Array.of_list args in
      let arg_at i =
        if i >= 0 && i < Array.length args
        then args.(i)
        else
          reject
            [%message
              "Core_ir.Verify: argument index out of bounds"
                (ctx : string)
                (i : int)
                ~arity:(Array.length args : int)]
      in
      let region i = function
        | None -> value (arg_at i), None
        | Some (span : Span.t) ->
          Value.shift (value (arg_at i)) span.lo, Some (span.hi - span.lo)
      in
      let transitive_payloads initial =
        let rec visit seen pending =
          let more = Set.diff (read (Value.data pending) None) seen in
          if Set.is_empty more
          then seen
          else visit (Origin.union seen more) more
        in
        visit Origin.Set.empty initial
      in
      let payloads i =
        let fallback () = transitive_payloads (read (value (arg_at i)) None) in
        match capture_widths with
        | None -> fallback ()
        | Some widths ->
          let n = Array.length widths in
          let table = value (arg_at i) in
          (match shape table (Some (n * 8)) with
           | Some (Local table_slot, table_span)
             when table_span.hi <= Allocation.size table_slot
                  && (not table.may_be_external)
                  && Set.equal
                       table.bits
                       (Origin.Set.singleton (Local table_slot)) ->
             let acc = ref Origin.Set.empty in
             for k = 0 to n - 1 do
               let entry_lo = table_span.lo + (k * 8) in
               let entry_span = { Span.lo = entry_lo; hi = entry_lo + 8 } in
               let entry_bits = read (Value.shift table (k * 8)) (Some 8) in
               if not (Set.is_empty entry_bits)
               then (
                 let width = widths.(k) in
                 let entry_origins =
                   match
                     Map.find
                       !addrs
                       { Slot_span.slot = table_slot; span = entry_span }
                   with
                   | Some exact_addr
                     when width >= 0
                          && Set.equal
                               entry_bits
                               (Origin.Set.singleton exact_addr.root) ->
                     let src_val =
                       { Value.bits = entry_bits
                       ; address = Some exact_addr
                       ; may_be_external = false
                       }
                     in
                     read src_val (Some width)
                   | _ -> transitive_payloads entry_bits
                 in
                 acc := Origin.union !acc entry_origins)
             done;
             !acc
           | _ -> fallback ())
      in
      let resolve origins =
        Set.fold origins ~init:Origin.Set.empty ~f:(fun acc -> function
          | Origin.Argument i -> Origin.union acc (bits (arg_at i))
          | Contents (i, span) ->
            let addr, len = region i span in
            Origin.union acc (read addr len)
          | Payloads i -> Origin.union acc (payloads i)
          | Local _ ->
            reject
              [%message
                "Core_ir.Verify: local address leaked into callee summary"
                  (ctx : string)])
      in
      retain (resolve s.retained);
      (* Output dependencies are unordered. At this call two formal parameters
         may denote the same storage: saturate weak writes before re-checking
         anything retained or returned. No new addresses are generated here:
         destinations are fixed and writes only union existing input facts. *)
      if not (Map.is_empty s.writes)
      then (
        let changed = ref true in
        while !changed do
          let before = !mem
          and before_addrs = !addrs
          and writes = !summary.writes in
          Map.iteri s.writes ~f:(fun ~key:i ~data:(out : Output.t) ->
            let arg = arg_at i in
            let addr, len = region i out.span in
            write ~strong:false arg addr len (resolve out.bits));
          changed
          := not
               (Set.equal !mem before
                && Address_facts.equal !addrs before_addrs
                && Map.equal Output.equal writes !summary.writes)
        done;
        retain (resolve s.retained));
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
          let params = List.map args ~f:type_of in
          (match Hashtbl.find targets fn_ptr with
           | Some id ->
             let ({ Signature_key.params = expected_params; ret = expected_ret }
                   : Signature_key.t)
               =
               signature id
             in
             if not
                  (List.equal Ty.equal params expected_params
                   && Option.equal Ty.equal ret_ty expected_ret)
             then
               reject
                 [%message
                   "Core_ir.Verify: indirect target signature mismatch"
                     (ctx : string)];
             Target.Direct id
           | None ->
             (match Calling_conv.classify_apply params ret_ty with
              | None ->
                reject
                  [%message
                    "Core_ir.Verify: unresolved indirect call does not match \
                     Stag apply ABI"
                      (ctx : string)
                      (params : Ty.t list)
                      (ret_ty : Ty.t option)]
              | Some _ -> Signature { params; ret = ret_ty }))
      in
      apply (lookup target) args
    in
    let width ty = Some (Option.value (Ty.int_bits ty) ~default:64 / 8) in
    let add a b =
      match const b with
      | Some n -> Value.shift (value a) n
      | None -> Value.data (Origin.union (bits a) (bits b))
    in
    let transfer i (op : Instr.Op.t) =
      match op with
      | Scalar_slot_addr slot ->
        let idx = Scalar_slot.to_int slot in
        if idx < 0 || idx >= Array.length fn.scalar_slots
        then
          reject
            [%message
              "Core_ir.Verify: scalar slot out of bounds"
                (ctx : string)
                (slot : Scalar_slot.t)];
        Value.base (Local (Scalar (slot, fn.scalar_slots.(idx).bytes)))
      | Frame_addr ->
        (match fn.frame with
         | Some frame -> Value.base (Local (Frame frame.bytes))
         | None ->
           reject
             [%message
               "Core_ir.Verify: frame_addr in function without frame"
                 (ctx : string)])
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
        Instr.Op.iter_uses op ~f:(fun v -> deps := Origin.union !deps (bits v));
        Value.data !deps
      | Load { ptr; offset; ty } ->
        Value.data (read (Value.shift (value ptr) offset) (width ty))
      | Store { ptr; offset; value = v; ty } ->
        let src_val = value v in
        write
          ~strong:true
          ?src_addr:(Value.exact_address src_val)
          ptr
          (Value.shift (value ptr) offset)
          (width ty)
          src_val.bits;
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
      | Runtime_call { fn = Quote_build_captured as rfn; args } ->
        let capture_widths = quote_capture_widths (Array.of_list args) in
        apply ?capture_widths (Summary.runtime rfn) args
      | Runtime_call { fn = rfn; args } -> apply (Summary.runtime rfn) args
      | Extern_c_call { args; _ } ->
        List.iter args ~f:(fun v ->
          retain (bits v);
          retain (read (value v) None));
        exceptional ();
        Value.clean
      | Exn_push slot ->
        if Set.mem !pushed slot
        then
          reject
            [%message
              "Core_ir.Verify: exception slot pushed while already active"
                (ctx : string)
                (slot : Exn_slot.t)];
        pushed := Set.add !pushed slot;
        unarmed := Set.add !unarmed slot;
        Value.clean
      | Exn_setjmp slot ->
        if not (Set.mem !pushed slot)
        then
          reject
            [%message
              "Core_ir.Verify: exn_setjmp on unpushed exception slot"
                (ctx : string)
                (slot : Exn_slot.t)];
        unarmed := Set.remove !unarmed slot;
        let pushed_on_catch = Set.remove !pushed slot in
        let handler : Handler.t =
          { slot
          ; point = { block = point.block; first = i + 1; caught = true }
          }
        in
        handlers
        := Map.update !handlers handler ~f:(function
             | None -> pushed_on_catch
             | Some prev -> Set.union prev pushed_on_catch);
        Value.clean
      | Exn_pop slot ->
        pushed := Set.remove !pushed slot;
        unarmed := Set.remove !unarmed slot;
        handlers
        := Map.filter_keys !handlers ~f:(fun h ->
             not (Exn_slot.equal slot h.slot));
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
      | Opaque _ -> Value.clean
    in
    let zero_status = Vreg.Table.create ()
    and branch_cond = Vreg.Table.create () in
    if point.caught && point.first > 0
    then
      Option.iter bb.instrs.(point.first - 1).dst ~f:(fun (v, _) ->
        Hashtbl.set zero_status ~key:v ~data:`Nonzero);
    for i = point.first to Array.length bb.instrs - 1 do
      let ins = bb.instrs.(i) in
      let result = transfer i ins.op in
      Option.iter ins.dst ~f:(fun (v, _) ->
        define v result;
        match ins.op with
        | Exn_setjmp _ -> Hashtbl.set zero_status ~key:v ~data:`Zero
        | Icmp { pred = (Eq | Ne) as pred; lhs; rhs } ->
          let status =
            if Hash_set.mem zero_i32s rhs
            then Hashtbl.find zero_status lhs
            else if Hash_set.mem zero_i32s lhs
            then Hashtbl.find zero_status rhs
            else None
          in
          Option.iter status ~f:(fun s ->
            let is_eq = Instr.Icmp.equal pred Eq in
            let is_zero =
              match s with
              | `Zero -> true
              | `Nonzero -> false
            in
            let cond = if Bool.equal is_eq is_zero then `True else `False in
            Hashtbl.set branch_cond ~key:v ~data:cond)
        | _ -> ())
    done;
    let send_target target args =
      let block = Block_id.to_int target in
      if block < 0 || block >= Array.length fn.blocks
      then
        reject
          [%message
            "Core_ir.Verify: block target out of bounds"
              (ctx : string)
              (target : Block_id.t)];
      match
        List.iter2 fn.blocks.(block).params args ~f:(fun (param, _) arg ->
          define param (value arg))
      with
      | Ok () ->
        send ~from:point.block { block; first = 0; caught = false } (state ())
      | Unequal_lengths ->
        reject
          [%message
            "Core_ir.Verify: block argument count mismatch"
              (ctx : string)
              (target : Block_id.t)]
    in
    match bb.term with
    | Return None -> check_no_pushed_handlers ()
    | Return (Some v) ->
      check_no_pushed_handlers ();
      if has_local (bits v)
      then
        reject
          [%message
            "Core_ir.Verify: local address escapes function"
              (ctx : string)
              (v : Vreg.t)];
      on_exit (bits v)
    | Raise v ->
      if has_local (bits v)
      then
        reject
          [%message
            "Core_ir.Verify: local address escapes function"
              (ctx : string)
              (v : Vreg.t)];
      retain (bits v);
      exceptional ()
    | Tail_call { callee; args } ->
      check_no_pushed_handlers ();
      Terminator.iter_uses bb.term ~f:(fun v ->
        if has_local (bits v)
        then
          reject
            [%message
              "Core_ir.Verify: tail_call argument escapes local stack slot"
                (ctx : string)
                (v : Vreg.t)]);
      on_exit (call callee args).bits
    | Jump { target; args } -> send_target target args
    | Branch { cond; then_; then_args; else_; else_args } ->
      (match Hashtbl.find branch_cond cond with
       | Some `True -> send_target then_ then_args
       | Some `False -> send_target else_ else_args
       | None ->
         send_target then_ then_args;
         send_target else_ else_args)
    | Switch { scrutinee; cases; default; default_args } ->
      (match Hashtbl.find zero_status scrutinee with
       | Some `Zero ->
         (match List.find cases ~f:(fun (tag, _, _) -> Int64.equal tag 0L) with
          | Some (_, target, args) -> send_target target args
          | None -> send_target default default_args)
       | Some `Nonzero ->
         List.iter cases ~f:(fun (tag, target, args) ->
           if not (Int64.equal tag 0L) then send_target target args);
         send_target default default_args
       | None ->
         List.iter cases ~f:(fun (_, target, args) -> send_target target args);
         send_target default default_args)
    | Unreachable -> ()
  done;
  !summary
;;

let static_bytes (program : Program.t) sid =
  match Map.find program.statics sid with
  | Some { kind = Bytes str; _ } -> Some str
  | _ -> None
;;

let fn_signature (fn : Func.t) : Signature_key.t =
  { params = List.map fn.params ~f:snd; ret = fn.ret }
;;

module Incremental = struct
  type t =
    { summaries : Summary.t Target.Table.t
    ; callers : Fn_id.Hash_set.t Target.Table.t
    ; fn_deps : Target.Hash_set.t Fn_id.Table.t
    ; sig_members : Fn_id.Hash_set.t Signature_key.Table.t
    ; fn_sig : Signature_key.t Fn_id.Table.t
    ; mutable analyses_performed : int
    }

  let empty () =
    { summaries = Target.Table.create ()
    ; callers = Target.Table.create ()
    ; fn_deps = Fn_id.Table.create ()
    ; sig_members = Signature_key.Table.create ()
    ; fn_sig = Fn_id.Table.create ()
    ; analyses_performed = 0
    }
  ;;

  let is_live t id = Hashtbl.mem t.fn_sig id

  let set_fn_deps t id new_deps =
    Option.iter (Hashtbl.find t.fn_deps id) ~f:(fun old_deps ->
      Hash_set.iter old_deps ~f:(fun dep ->
        Option.iter (Hashtbl.find t.callers dep) ~f:(fun ids ->
          Hash_set.remove ids id;
          if Hash_set.is_empty ids then Hashtbl.remove t.callers dep)));
    Hashtbl.set t.fn_deps ~key:id ~data:new_deps;
    Hash_set.iter new_deps ~f:(fun dep ->
      Hash_set.add
        (Hashtbl.find_or_add t.callers dep ~default:Fn_id.Hash_set.create)
        id)
  ;;

  let add t (program : Program.t) ~new_fns =
    let duplicate_fns =
      Set.filter new_fns ~f:(Hashtbl.mem t.fn_sig) |> Set.to_list
    in
    if not (List.is_empty duplicate_fns)
    then
      Or_error.error_s
        [%message
          "Core_ir.Verify: function already live in incremental verifier"
            ~fns:(duplicate_fns : Fn_id.t list)]
    else (
      (* Direct edges read a single summary. An indirect target is constrained
         by the Stag apply ABI to a function of the same lowered signature,
         seeded with the conservative ABI contract so valid apply functions do
         not wake unrelated indirect callers. *)
      let overlay_summaries = Target.Table.create ()
      and overlay_callers = Target.Table.create ()
      and analysed_deps = Fn_id.Table.create ()
      and analysed_once = Fn_id.Hash_set.create ()
      and queue = Queue.create ()
      and pending = Fn_id.Hash_set.create ()
      and analysed_count = ref 0 in
      let enqueue id =
        if not (Hash_set.mem pending id)
        then (
          Hash_set.add pending id;
          Queue.enqueue queue id)
      in
      let get target =
        match Hashtbl.find overlay_summaries target with
        | Some s -> s
        | None ->
          (match Hashtbl.find t.summaries target with
           | Some s -> s
           | None -> seed_summary target)
      in
      let recursive =
        Local_call_graph.recursive_functions_subset program new_fns
      in
      let publish ~widen target s =
        let old = get target in
        let next = Summary.join ~widen old s in
        if not (Summary.equal old next)
        then (
          Hashtbl.set overlay_summaries ~key:target ~data:next;
          Option.iter (Hashtbl.find t.callers target) ~f:(fun ids ->
            Hash_set.iter ids ~f:(fun caller ->
              if Map.mem program.functions caller then enqueue caller));
          Option.iter (Hashtbl.find overlay_callers target) ~f:(fun ids ->
            Hash_set.iter ids ~f:enqueue))
      in
      let signature id =
        match Map.find program.functions id with
        | Some fn -> fn_signature fn
        | None ->
          reject
            [%message
              "Core_ir.Verify: undefined function in provenance analysis"
                (id : Fn_id.t)]
      in
      Set.iter new_fns ~f:enqueue;
      try
        while not (Queue.is_empty queue) do
          let id = Queue.dequeue_exn queue in
          Hash_set.remove pending id;
          let fn =
            match Map.find program.functions id with
            | Some fn -> fn
            | None ->
              reject
                [%message
                  "Core_ir.Verify: undefined function in provenance analysis"
                    (id : Fn_id.t)]
          in
          let deps = Target.Hash_set.create () in
          let lookup target =
            Hash_set.add deps target;
            Hash_set.add
              (Hashtbl.find_or_add
                 overlay_callers
                 target
                 ~default:Fn_id.Hash_set.create)
              id;
            get target
          in
          incr analysed_count;
          let s =
            analyse fn ~lookup ~signature ~static_bytes:(static_bytes program)
          in
          Hashtbl.set analysed_deps ~key:id ~data:deps;
          let widen_direct =
            Set.mem recursive id
            || ((not (Set.mem new_fns id)) && Hash_set.mem analysed_once id)
          in
          Hash_set.add analysed_once id;
          publish ~widen:widen_direct (Direct id) s;
          publish ~widen:true (Signature (fn_signature fn)) (get (Direct id))
        done;
        Set.iter new_fns ~f:(fun id ->
          let fn = Map.find_exn program.functions id in
          let sig_ = fn_signature fn in
          Hashtbl.set t.fn_sig ~key:id ~data:sig_;
          Hash_set.add
            (Hashtbl.find_or_add
               t.sig_members
               sig_
               ~default:Fn_id.Hash_set.create)
            id;
          Hashtbl.set t.summaries ~key:(Direct id) ~data:(get (Direct id)));
        Hashtbl.iteri overlay_summaries ~f:(fun ~key ~data ->
          Hashtbl.set t.summaries ~key ~data);
        Hashtbl.iteri analysed_deps ~f:(fun ~key:id ~data:new_deps ->
          set_fn_deps t id new_deps);
        t.analyses_performed <- t.analyses_performed + !analysed_count;
        Ok ()
      with
      | Escape err -> Error err)
  ;;

  let create (program : Program.t) =
    let t = empty () in
    let new_fns = Map.keys program.functions |> Fn_id.Set.of_list in
    match add t program ~new_fns with
    | Ok () -> Ok t
    | Error _ as err -> err
  ;;

  let recompute_after_remove t (program : Program.t) ~dirty_fns =
    let dirty_set = Hash_set.fold dirty_fns ~init:Fn_id.Set.empty ~f:Set.add in
    let recursive =
      Local_call_graph.recursive_functions_subset program dirty_set
    in
    let queue = Queue.create ()
    and pending = Fn_id.Hash_set.create ()
    and analysed_count = ref 0 in
    let enqueue id =
      if not (Hash_set.mem pending id)
      then (
        Hash_set.add pending id;
        Queue.enqueue queue id)
    in
    let get target =
      match Hashtbl.find t.summaries target with
      | Some s -> s
      | None -> seed_summary target
    in
    let publish ~widen target s =
      let old = get target in
      let next = Summary.join ~widen old s in
      if not (Summary.equal old next)
      then (
        Hashtbl.set t.summaries ~key:target ~data:next;
        Option.iter (Hashtbl.find t.callers target) ~f:(fun ids ->
          Hash_set.iter ids ~f:(fun caller ->
            if Hash_set.mem dirty_fns caller && Map.mem program.functions caller
            then enqueue caller)))
    in
    let signature id =
      match Map.find program.functions id with
      | Some fn -> fn_signature fn
      | None ->
        reject
          [%message
            "Core_ir.Verify: undefined function in provenance analysis"
              (id : Fn_id.t)]
    in
    Hash_set.iter dirty_fns ~f:enqueue;
    while not (Queue.is_empty queue) do
      let id = Queue.dequeue_exn queue in
      Hash_set.remove pending id;
      match Map.find program.functions id with
      | None -> ()
      | Some fn ->
        let deps = Target.Hash_set.create () in
        let lookup target =
          Hash_set.add deps target;
          get target
        in
        incr analysed_count;
        let s =
          analyse fn ~lookup ~signature ~static_bytes:(static_bytes program)
        in
        set_fn_deps t id deps;
        let widen_direct = Set.mem recursive id in
        publish ~widen:widen_direct (Direct id) s;
        publish ~widen:true (Signature (fn_signature fn)) (get (Direct id))
    done;
    t.analyses_performed <- t.analyses_performed + !analysed_count
  ;;

  let remove t (program : Program.t) ~removed_fns =
    let affected_sigs = Signature_key.Hash_set.create () in
    let shrunk_sigs = Signature_key.Hash_set.create () in
    Set.iter removed_fns ~f:(fun id ->
      let old_direct = Hashtbl.find_and_remove t.summaries (Direct id) in
      Hashtbl.remove t.callers (Direct id);
      Option.iter (Hashtbl.find_and_remove t.fn_deps id) ~f:(fun deps ->
        Hash_set.iter deps ~f:(fun dep ->
          Option.iter (Hashtbl.find t.callers dep) ~f:(fun ids ->
            Hash_set.remove ids id;
            if Hash_set.is_empty ids then Hashtbl.remove t.callers dep)));
      Option.iter (Hashtbl.find_and_remove t.fn_sig id) ~f:(fun sig_ ->
        Hash_set.add affected_sigs sig_;
        let target = Target.Signature sig_ in
        let seed = seed_summary target in
        (match old_direct, Hashtbl.find t.summaries target with
         | Some direct, Some old_sig
           when (not (Summary.equal old_sig seed))
                && not
                     (Summary.equal seed (Summary.join ~widen:true seed direct))
           -> Hash_set.add shrunk_sigs sig_
         | _ -> ());
        Option.iter (Hashtbl.find t.sig_members sig_) ~f:(fun members ->
          Hash_set.remove members id;
          if Hash_set.is_empty members then Hashtbl.remove t.sig_members sig_)));
    let dirty_fns = Fn_id.Hash_set.create () in
    let dirty_sigs = Signature_key.Hash_set.create () in
    let target_queue = Queue.create () in
    Hash_set.iter shrunk_sigs ~f:(fun sig_ ->
      Queue.enqueue target_queue (Target.Signature sig_));
    while not (Queue.is_empty target_queue) do
      let target = Queue.dequeue_exn target_queue in
      Option.iter (Hashtbl.find t.callers target) ~f:(fun callers ->
        Hash_set.iter callers ~f:(fun caller ->
          if Hashtbl.mem t.fn_sig caller
             && Map.mem program.functions caller
             && not (Hash_set.mem dirty_fns caller)
          then (
            Hash_set.add dirty_fns caller;
            Queue.enqueue target_queue (Target.Direct caller);
            Option.iter (Hashtbl.find t.fn_sig caller) ~f:(fun sig_ ->
              if not (Hash_set.mem dirty_sigs sig_)
              then (
                Hash_set.add dirty_sigs sig_;
                Queue.enqueue target_queue (Target.Signature sig_))))))
    done;
    Hash_set.iter dirty_fns ~f:(fun id ->
      Hashtbl.set t.summaries ~key:(Direct id) ~data:Summary.empty);
    let sigs_to_recompute = Signature_key.Hash_set.create () in
    Hash_set.iter affected_sigs ~f:(Hash_set.add sigs_to_recompute);
    Hash_set.iter dirty_sigs ~f:(Hash_set.add sigs_to_recompute);
    Hash_set.iter sigs_to_recompute ~f:(fun sig_ ->
      let target = Target.Signature sig_ in
      let seed = seed_summary target in
      match Hashtbl.find t.sig_members sig_ with
      | None -> Hashtbl.remove t.summaries target
      | Some members ->
        let recomputed =
          Hash_set.fold members ~init:seed ~f:(fun acc id ->
            if Hash_set.mem dirty_fns id
            then acc
            else (
              match Hashtbl.find t.summaries (Direct id) with
              | None -> acc
              | Some s -> Summary.join ~widen:true acc s))
        in
        if Summary.equal recomputed seed
        then Hashtbl.remove t.summaries target
        else Hashtbl.set t.summaries ~key:target ~data:recomputed);
    if not (Hash_set.is_empty dirty_fns)
    then recompute_after_remove t program ~dirty_fns
  ;;

  module For_testing = struct
    let live_fns t = Hashtbl.keys t.fn_sig |> Fn_id.Set.of_list
    let analyses_performed t = t.analyses_performed
  end
end

let check_program (program : Program.t) =
  Or_error.ignore_m (Incremental.create program)
;;
