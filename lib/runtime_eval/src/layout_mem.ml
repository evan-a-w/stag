open! Import
module Addr = Memory.Addr

let[@cold] fail sexp = raise (Error.to_exn (Error.create_s sexp))
let[@inline] [@zero_alloc] round_up_word n = (n + 7) land -8

let[@inline] copy layout ~src ~dst =
  let bytes = Layout.bytes layout in
  if Int.(bytes > 0) then Memory.copy ~src ~dst ~bytes
;;

let zero_ptrs bitmap ~dst =
  Bitmap.iter_set bitmap ~f:(fun word_idx ->
    Memory.store_addr (Addr.add dst (word_idx * 8)) (Addr.null ()))
;;

let[@inline] [@zero_alloc] load_scalar_int (scalar : Shape.Scalar.t) addr =
  match scalar with
  | I8 -> Int8_u.to_int (Memory.load_8 addr) land 0xff
  | I16 -> Int16_u.to_int (Memory.load_16 addr) land 0xffff
  | I32 -> Int32_u.to_int (Memory.load_32 addr) land 0xffff_ffff
  | I64 -> Int64_u.to_int (Memory.load_64 addr)
  | Code -> Nativeint_u.to_int (Addr.to_word (Memory.load_addr addr))
  | F32 | F64 ->
    fail
      [%message
        "Layout_mem.load_scalar_int: float scalar" (scalar : Shape.Scalar.t)]
;;

let[@inline] [@zero_alloc] store_scalar_int (scalar : Shape.Scalar.t) addr value
  =
  match scalar with
  | I8 -> Memory.store_8 addr (Int8_u.of_int value)
  | I16 -> Memory.store_16 addr (Int16_u.of_int value)
  | I32 -> Memory.store_32 addr (Int32_u.of_int value)
  | I64 -> Memory.store_64 addr (Int64_u.of_int value)
  | Code -> Memory.store_addr addr (Addr.of_word (Nativeint_u.of_int value))
  | F32 | F64 ->
    fail
      [%message
        "Layout_mem.store_scalar_int: float scalar" (scalar : Shape.Scalar.t)]
;;

let[@inline] [@zero_alloc] read_discriminant (disc : Layout.Discriminant.t) ~src
  =
  match disc with
  | Uninhabited -> fail [%message "Layout_mem.read_discriminant: uninhabited"]
  | Single { case } -> case
  | Tag leaf ->
    (match leaf with
     | Scalar { offset; scalar } -> load_scalar_int scalar (Addr.add src offset)
     | Ptr { offset } ->
       Nativeint_u.to_int
         (Addr.to_word (Memory.load_addr (Addr.add src offset))))
  | Niche { leaf; untagged; first; last; start } ->
    (match leaf with
     | Ptr { offset } ->
       let word = Memory.load_addr (Addr.add src offset) in
       if not (Addr.is_non_pointer word)
       then untagged
       else (
         let v = Nativeint_u.to_int (Addr.to_word word) in
         let delta = v - start in
         if Int.(delta >= 0 && delta <= last - first)
         then (
           let c = first + delta in
           if Int.(c = untagged) then untagged else c)
         else untagged)
     | Scalar { offset; scalar } ->
       let v = load_scalar_int scalar (Addr.add src offset) in
       let delta =
         match scalar with
         | I8 -> (v - start) land 0xff
         | I16 -> (v - start) land 0xffff
         | I32 -> (v - start) land 0xffff_ffff
         | I64 | Code | F32 | F64 -> v - start
       in
       if Int.(delta >= 0 && delta <= last - first)
       then (
         let c = first + delta in
         if Int.(c = untagged) then untagged else c)
       else untagged)
;;

let rec zero_offsets ~dst = function
  | [] -> ()
  | off :: rest ->
    Memory.store_addr (Addr.add dst off) (Addr.null ());
    zero_offsets ~dst rest
;;

let[@inline] [@zero_alloc] zero_plan_ptrs
  ({ ptr_offsets; _ } : Layout.Write_plan.t)
  ~dst
  =
  zero_offsets ~dst ptr_offsets
;;

let[@inline] [@zero_alloc] write_plan_tag
  ({ discriminant; _ } : Layout.Write_plan.t)
  ~dst
  =
  match discriminant with
  | None -> ()
  | Some (leaf, value) ->
    (match leaf with
     | Scalar { offset; scalar } ->
       store_scalar_int scalar (Addr.add dst offset) value
     | Ptr { offset } ->
       Memory.store_addr
         (Addr.add dst offset)
         (Addr.of_word (Nativeint_u.of_int value)))
;;

let[@inline] [@zero_alloc] write_discriminant (plan : Layout.Write_plan.t) ~dst =
  zero_plan_ptrs plan ~dst;
  write_plan_tag plan ~dst
;;

let read_bytes addr ~len =
  if len = 0
  then Bytes.create 0
  else (
    let buf = Bytes.create len in
    let mutable i = 0 in
    while i + 8 <= len do
      Stdlib.Bytes.set_int64_le
        buf
        i
        (Int64_u.to_int64 (Memory.load_64 (Addr.add addr i)));
      i <- i + 8
    done;
    while i < len do
      Bytes.unsafe_set
        buf
        i
        (Char.unsafe_of_int
           (Int8_u.to_int (Memory.load_8 (Addr.add addr i)) land 0xff));
      i <- i + 1
    done;
    buf)
;;

let write_bytes buf ~dst =
  let len = Bytes.length buf in
  let mutable i = 0 in
  while i + 8 <= len do
    Memory.store_64
      (Addr.add dst i)
      (Int64_u.of_int64 (Stdlib.Bytes.get_int64_le buf i));
    i <- i + 8
  done;
  while i < len do
    Memory.store_8
      (Addr.add dst i)
      (Int8_u.of_int (Char.to_int (Bytes.unsafe_get buf i)));
    i <- i + 1
  done
;;

let extract_live_ptrs layout buf =
  let bitmap = Layout.ptr_bitmap layout in
  if Bitmap.is_empty bitmap
  then [||]
  else (
    let count = ref 0 in
    Bitmap.iter_set bitmap ~f:(fun word_idx ->
      let w =
        Addr.of_word
          (Nativeint_u.of_nativeint
             (Int64.to_nativeint_exn
                (Stdlib.Bytes.get_int64_le buf (word_idx * 8))))
      in
      if not (Addr.is_non_pointer w) then incr count);
    if !count = 0
    then [||]
    else (
      let out = Array.create ~len:!count (Addr.null ()) in
      let pos = ref 0 in
      Bitmap.iter_set bitmap ~f:(fun word_idx ->
        let w =
          Addr.of_word
            (Nativeint_u.of_nativeint
               (Int64.to_nativeint_exn
                  (Stdlib.Bytes.get_int64_le buf (word_idx * 8))))
        in
        if not (Addr.is_non_pointer w)
        then (
          out.(!pos) <- w;
          incr pos));
      out))
;;

let bitmap_has_data_stack rt bitmap ~addr =
  if Bitmap.is_empty bitmap
  then false
  else (
    let found = ref false in
    Bitmap.iter_set bitmap ~f:(fun word_idx ->
      if not !found
      then (
        let w = Memory.load_addr (Addr.add addr (word_idx * 8)) in
        if (not (Addr.is_non_pointer w)) && Rt.data_stack_contains rt w
        then found := true));
    !found)
;;

let layout_has_data_stack rt layout ~addr =
  bitmap_has_data_stack rt (Layout.ptr_bitmap layout) ~addr
;;
