open! Import
open Type_layout_util
module Addr = Memory.Addr

let string_exn_payload_layout =
  Layout.of_shape (Struct { repr = Default; fields = [ Ptr ] })
  |> Or_error.ok_exn
;;

let store_prim_exn ~state ~dst_p (exn : Prim.Exception.t) =
  let exn_table = Runtime_state.exn_table state in
  match exn with
  | Division_by_zero ->
    let desc =
      Runtime_objects.Exn_table.intern
        exn_table
        ~name:(Prelude_path.canonical "Division_by_zero")
        ~arg_tys:[||]
        ~payload_layout:Slot.unit_layout
    in
    let addr =
      Runtime_state.alloc_exn_block
        state
        ~exn_id:desc.id
        ~payload_layout:Slot.unit_layout
    in
    Memory.store_addr dst_p addr
  | (Invalid_argument msg | Failure msg | Sys_error msg) as exn ->
    let name =
      Prelude_path.canonical
        (match exn with
         | Invalid_argument _ -> "Invalid_argument"
         | Failure _ -> "Failure"
         | Sys_error _ -> "Sys_error"
         | Division_by_zero -> assert false)
    in
    let desc =
      Runtime_objects.Exn_table.intern
        exn_table
        ~name
        ~arg_tys:[| Type.string |]
        ~payload_layout:string_exn_payload_layout
    in
    let rt = Runtime_state.rt state in
    let root = Rt.shadow_push rt ~slots:1 in
    Exn.protect
      ~finally:(fun () -> Rt.shadow_pop_frame rt)
      ~f:(fun () ->
        let str_addr = Runtime_state.alloc_string state msg in
        Memory.store_addr root str_addr;
        let exn_addr =
          Runtime_state.alloc_exn_block
            state
            ~exn_id:desc.id
            ~payload_layout:string_exn_payload_layout
        in
        let p_p =
          Runtime_objects.exn_payload_ptrs string_exn_payload_layout exn_addr
        in
        Memory.store_addr p_p (Memory.load_addr root);
        Memory.store_addr dst_p exn_addr)
;;

let equal_mem_strings a b =
  if Addr.equal a b
  then true
  else (
    let len_a = Header.length (Header.load a) in
    let len_b = Header.length (Header.load b) in
    if len_a <> len_b
    then false
    else (
      let mutable i = 0 in
      let mutable eq = true in
      while i + 8 <= len_a && eq do
        if not
             (Int64_u.equal
                (Memory.load_64 (Addr.add a i))
                (Memory.load_64 (Addr.add b i)))
        then eq <- false;
        i <- i + 8
      done;
      while i < len_a && eq do
        if not
             (Int8_u.equal
                (Memory.load_8 (Addr.add a i))
                (Memory.load_8 (Addr.add b i)))
        then eq <- false;
        i <- i + 1
      done;
      eq))
;;

let compare_mem_strings a b =
  if Addr.equal a b
  then 0
  else (
    let len_a = Header.length (Header.load a) in
    let len_b = Header.length (Header.load b) in
    let min_len = Int.min len_a len_b in
    let mutable i = 0 in
    let mutable cmp = 0 in
    while i < min_len && cmp = 0 do
      let ba = Int8_u.to_int (Memory.load_8 (Addr.add a i)) land 0xff in
      let bb = Int8_u.to_int (Memory.load_8 (Addr.add b i)) land 0xff in
      if ba < bb then cmp <- -1 else if ba > bb then cmp <- 1;
      i <- i + 1
    done;
    if cmp <> 0
    then cmp
    else if len_a < len_b
    then -1
    else if len_a > len_b
    then 1
    else 0)
;;

let[@inline] store_int dst_s n = Memory.store_64 dst_s (Int64_u.of_int n)

let[@inline] store_bool dst_s b =
  Memory.store_8 dst_s (Int8_u.of_int (if b then 1 else 0))
;;

let eval_prim_op
  (op : Compiled.Prim_op.t)
  ~frame_s
  ~frame_p
  ~(arg_slots : Slot.t array)
  ~dst_s
  ~dst_p:_
  ~(raise_prim_exn : Prim.Exception.t -> unit)
  =
  let[@inline] arg_i64_u i =
    Memory.load_64 (Addr.add frame_s arg_slots.(i).scalar_offset)
  in
  let[@inline] store_i64_u n = Memory.store_64 dst_s n in
  let min_i64_u = Int64_u.shift_left #1L 63 in
  let[@inline] arg_u8 i =
    Layout_mem.load_scalar_int I8 (Addr.add frame_s arg_slots.(i).scalar_offset)
  in
  let[@inline] arg_ptr i =
    Memory.load_addr (Addr.add frame_p (arg_slots.(i).ptr_index * 8))
  in
  match op with
  | Int_add -> store_i64_u (Int64_u.add (arg_i64_u 0) (arg_i64_u 1))
  | Int_sub -> store_i64_u (Int64_u.sub (arg_i64_u 0) (arg_i64_u 1))
  | Int_mul -> store_i64_u (Int64_u.mul (arg_i64_u 0) (arg_i64_u 1))
  | Int_div ->
    let a = arg_i64_u 0 in
    let b = arg_i64_u 1 in
    if Int64_u.equal b #0L
    then raise_prim_exn Prim.Exception.Division_by_zero
    else if Int64_u.equal a min_i64_u && Int64_u.equal b (-#1L)
    then store_i64_u min_i64_u
    else store_i64_u (Int64_u.div a b)
  | Int_rem ->
    let a = arg_i64_u 0 in
    let b = arg_i64_u 1 in
    if Int64_u.equal b #0L
    then raise_prim_exn Prim.Exception.Division_by_zero
    else if Int64_u.equal a min_i64_u && Int64_u.equal b (-#1L)
    then store_i64_u #0L
    else store_i64_u (Int64_u.rem a b)
  | Int_neg -> store_i64_u (Int64_u.neg (arg_i64_u 0))
  | Int_equal -> store_bool dst_s (Int64_u.equal (arg_i64_u 0) (arg_i64_u 1))
  | Int_compare ->
    let c = Int64_u.compare (arg_i64_u 0) (arg_i64_u 1) in
    store_int dst_s (if c < 0 then -1 else if c > 0 then 1 else 0)
  | Int_lt -> store_bool dst_s (Int64_u.compare (arg_i64_u 0) (arg_i64_u 1) < 0)
  | Int_le -> store_bool dst_s (Int64_u.compare (arg_i64_u 0) (arg_i64_u 1) <= 0)
  | Int_gt -> store_bool dst_s (Int64_u.compare (arg_i64_u 0) (arg_i64_u 1) > 0)
  | Int_ge -> store_bool dst_s (Int64_u.compare (arg_i64_u 0) (arg_i64_u 1) >= 0)
  | Int_band -> store_i64_u (Int64_u.logand (arg_i64_u 0) (arg_i64_u 1))
  | Int_bor -> store_i64_u (Int64_u.logor (arg_i64_u 0) (arg_i64_u 1))
  | Int_bxor -> store_i64_u (Int64_u.logxor (arg_i64_u 0) (arg_i64_u 1))
  | Int_bnot -> store_i64_u (Int64_u.lognot (arg_i64_u 0))
  | Int_ult ->
    store_bool
      dst_s
      (Int64_u.compare
         (Int64_u.logxor (arg_i64_u 0) min_i64_u)
         (Int64_u.logxor (arg_i64_u 1) min_i64_u)
       < 0)
  | Int_ule ->
    store_bool
      dst_s
      (Int64_u.compare
         (Int64_u.logxor (arg_i64_u 0) min_i64_u)
         (Int64_u.logxor (arg_i64_u 1) min_i64_u)
       <= 0)
  | Int_ugt ->
    store_bool
      dst_s
      (Int64_u.compare
         (Int64_u.logxor (arg_i64_u 0) min_i64_u)
         (Int64_u.logxor (arg_i64_u 1) min_i64_u)
       > 0)
  | Int_uge ->
    store_bool
      dst_s
      (Int64_u.compare
         (Int64_u.logxor (arg_i64_u 0) min_i64_u)
         (Int64_u.logxor (arg_i64_u 1) min_i64_u)
       >= 0)
  | Bool_not -> store_bool dst_s (arg_u8 0 = 0)
  | Bool_equal -> store_bool dst_s (Bool.equal (arg_u8 0 <> 0) (arg_u8 1 <> 0))
  | Char_equal -> store_bool dst_s (Int.equal (arg_u8 0) (arg_u8 1))
  | Char_code -> store_int dst_s (arg_u8 0)
  | Char_of_code ->
    let n = arg_i64_u 0 in
    if Int64_u.compare n #0L >= 0 && Int64_u.compare n #255L <= 0
    then Memory.store_8 dst_s (Int8_u.of_int (Int64_u.to_int n))
    else
      raise_prim_exn
        (Prim.Exception.Invalid_argument
           (sprintf
              "Char.of_code: invalid character code %Ld"
              (Int64_u.to_int64 n)))
  | String_equal -> store_bool dst_s (equal_mem_strings (arg_ptr 0) (arg_ptr 1))
  | String_compare ->
    store_int dst_s (compare_mem_strings (arg_ptr 0) (arg_ptr 1))
  | String_length ->
    let addr = arg_ptr 0 in
    store_int dst_s (Header.length (Header.load addr))
  | String_get ->
    let s_addr = arg_ptr 0 in
    let len = Header.length (Header.load s_addr) in
    let i = arg_i64_u 1 in
    if Int64_u.compare i #0L >= 0 && Int64_u.compare i (Int64_u.of_int len) < 0
    then
      Memory.store_8 dst_s (Memory.load_8 (Addr.add s_addr (Int64_u.to_int i)))
    else
      raise_prim_exn
        (Prim.Exception.Invalid_argument
           (sprintf
              "String.get: index %Ld out of bounds of a string of length %d"
              (Int64_u.to_int64 i)
              len))
;;

let list_canonical_name = Prelude_path.canonical "list"
let option_canonical_name = Prelude_path.canonical "option"

let decode_string_list ~runtime_types ~src_s ~src_p =
  let resolver = Runtime_types.resolver runtime_types in
  let decl =
    Runtime_types.Resolver.find resolver list_canonical_name |> Option.value_exn
  in
  let constructors =
    match decl.kind with
    | Variant ctors -> ctors
    | Record _ | Alias _ | Abstract ->
      raise_s [%message "Prim_eval: prelude list is not a variant"]
  in
  let list_ty = Type.TCon (list_canonical_name, [ ATy Type.string ]) in
  let list_layout = layout_of_ty_exn runtime_types list_ty in
  let pair_ty = Type.TTuple [ Type.string; list_ty ] in
  let pair_layout = layout_of_ty_exn runtime_types pair_ty in
  let disc = Layout.discriminant list_layout |> Option.value_exn in
  let head_place = Layout.place pair_layout [ Field 0 ] in
  let tail_place = Layout.place pair_layout [ Field 1 ] in
  let rec loop acc s p =
    let case = Layout_mem.read_discriminant disc ~src_s:s ~src_p:p in
    let ctor = List.nth_exn constructors case in
    match ctor.name with
    | "Nil" -> List.rev acc
    | "Cons" ->
      let box_place = Layout.place list_layout [ Case case; Field 0 ] in
      let box_addr = Memory.load_addr (Addr.add p (box_place.ptr_index * 8)) in
      let cell_p = Layout_mem.block_ptrs pair_layout box_addr in
      let str_addr =
        Memory.load_addr (Addr.add cell_p (head_place.ptr_index * 8))
      in
      let str = Runtime_state.read_string str_addr in
      loop
        (str :: acc)
        (Addr.add box_addr tail_place.scalar_offset)
        (Addr.add cell_p (tail_place.ptr_index * 8))
    | other ->
      raise_s
        [%message "Prim_eval: unexpected list constructor" (other : string)]
  in
  loop [] src_s src_p
;;

let decode_string_option ~runtime_types ~src_s ~src_p =
  let resolver = Runtime_types.resolver runtime_types in
  let decl =
    Runtime_types.Resolver.find resolver option_canonical_name
    |> Option.value_exn
  in
  let constructors =
    match decl.kind with
    | Variant ctors -> ctors
    | Record _ | Alias _ | Abstract ->
      raise_s [%message "Prim_eval: prelude option is not a variant"]
  in
  let opt_ty = Type.TCon (option_canonical_name, [ ATy Type.string ]) in
  let opt_layout = layout_of_ty_exn runtime_types opt_ty in
  let disc = Layout.discriminant opt_layout |> Option.value_exn in
  let case = Layout_mem.read_discriminant disc ~src_s ~src_p in
  let ctor = List.nth_exn constructors case in
  match ctor.name with
  | "None" -> None
  | "Some" ->
    let place = Layout.place opt_layout [ Case case; Field 0 ] in
    let str_addr = Memory.load_addr (Addr.add src_p (place.ptr_index * 8)) in
    Some (Runtime_state.read_string str_addr)
  | other ->
    raise_s
      [%message "Prim_eval: unexpected option constructor" (other : string)]
;;

let decode_prim_arg ~runtime_types (arg_ty : Type.ty) ~src_s ~src_p
  : Prim.Value.t
  =
  match expand_ty runtime_types arg_ty with
  | TCon ("int", []) -> Int (Int64_u.to_int64 (Memory.load_64 src_s))
  | TCon ("bool", []) -> Bool (Layout_mem.load_scalar_int I8 src_s <> 0)
  | TCon ("char", []) ->
    Char (Char.of_int_exn (Layout_mem.load_scalar_int I8 src_s))
  | TCon ("unit", []) -> Unit
  | TCon ("string", []) ->
    String (Runtime_state.read_string (Memory.load_addr src_p))
  | TCon (name, [ ATy elem_ty ])
    when String.equal name list_canonical_name
         &&
         match expand_ty runtime_types elem_ty with
         | TCon ("string", []) -> true
         | _ -> false ->
    String_list (decode_string_list ~runtime_types ~src_s ~src_p)
  | TCon (name, [ ATy elem_ty ])
    when String.equal name option_canonical_name
         &&
         match expand_ty runtime_types elem_ty with
         | TCon ("string", []) -> true
         | _ -> false ->
    String_option (decode_string_option ~runtime_types ~src_s ~src_p)
  | other ->
    raise_s
      [%message
        "Prim_eval: unsupported prim argument type"
          ~ty:(Type.to_string_hum other : string)]
;;

let apply_decoded
  ~state
  ~runtime_types
  ~io
  ~is_compile_time
  ~loc
  prim
  args
  ~dst_s
  ~dst_p
  ~raise_prim_exn
  =
  if Prim.run_time_only prim && is_compile_time
  then
    Error
      (Runtime_error.to_error
         (Runtime_error.create
            ~loc
            (sprintf "%s can't be called at compile time" (Prim.name prim))))
  else (
    match Prim.apply prim ~io args with
    | Ok result ->
      Syntax_lift.write_prim ~state ~runtime_types ~dst_s ~dst_p result;
      Ok ()
    | Error exn ->
      raise_prim_exn exn;
      Ok ())
;;

let eval_prim_slots
  ~state
  ~runtime_types
  ~io
  ~is_compile_time
  ~loc
  prim
  ~frame_s
  ~frame_p
  ~(arg_slots : Slot.t array)
  ~dst_s
  ~dst_p
  ~raise_prim_exn
  =
  let arg_tys = Prim.args prim in
  if List.length arg_tys <> Array.length arg_slots
  then
    raise_s
      [%message
        "Prim_eval.eval_prim_slots: arity mismatch"
          (prim : Prim.t)
          ~expected:(List.length arg_tys : int)
          ~got:(Array.length arg_slots : int)];
  let args =
    List.mapi arg_tys ~f:(fun i arg_ty ->
      let slot = arg_slots.(i) in
      decode_prim_arg
        ~runtime_types
        arg_ty
        ~src_s:(Addr.add frame_s slot.scalar_offset)
        ~src_p:(Addr.add frame_p (slot.ptr_index * 8)))
  in
  apply_decoded
    ~state
    ~runtime_types
    ~io
    ~is_compile_time
    ~loc
    prim
    args
    ~dst_s
    ~dst_p
    ~raise_prim_exn
;;

let eval_prim_snapshots
  ~state
  ~runtime_types
  ~io
  ~is_compile_time
  ~loc
  prim
  ~applied
  ~last_s
  ~last_p
  ~dst_s
  ~dst_p
  ~raise_prim_exn
  =
  let arg_tys = Prim.args prim in
  let applied = Array.of_list applied in
  let n_applied = Array.length applied in
  if List.length arg_tys <> n_applied + 1
  then
    raise_s
      [%message
        "Prim_eval.eval_prim_snapshots: arity mismatch"
          (prim : Prim.t)
          ~expected:(List.length arg_tys : int)
          ~got:(n_applied + 1 : int)];
  let args =
    List.mapi arg_tys ~f:(fun i arg_ty ->
      if i < n_applied
      then
        Runtime_state.with_snapshot state applied.(i) ~f:(fun ~scalars ~ptrs ->
          decode_prim_arg ~runtime_types arg_ty ~src_s:scalars ~src_p:ptrs)
      else decode_prim_arg ~runtime_types arg_ty ~src_s:last_s ~src_p:last_p)
  in
  apply_decoded
    ~state
    ~runtime_types
    ~io
    ~is_compile_time
    ~loc
    prim
    args
    ~dst_s
    ~dst_p
    ~raise_prim_exn
;;
