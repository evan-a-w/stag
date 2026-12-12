open! Import

type t = int64 array

let max_inline_words = 50
let empty : t = [||]
let is_empty t = Array.is_empty t

let normalize (words : int64 array) : t =
  let len = ref (Array.length words) in
  while !len > 0 && Int64.equal words.(!len - 1) 0L do
    decr len
  done;
  if !len = 0
  then empty
  else if !len = Array.length words
  then words
  else Array.sub words ~pos:0 ~len:!len
;;

let of_words words = normalize (Array.copy words)
let to_words t = Array.copy t

let ptrdata_words t =
  let n = Array.length t in
  if n = 0
  then 0
  else (
    let last = t.(n - 1) in
    ((n - 1) * 64) + (64 - Int64.to_int_trunc (Int64.clz last)))
;;

let single i =
  if i < 0 then raise_s [%message "Bitmap.single: negative index" (i : int)];
  let wi = i / 64 in
  let bit = i % 64 in
  let arr = Array.create ~len:(wi + 1) 0L in
  arr.(wi) <- Int64.shift_left 1L bit;
  arr
;;

let all_ones n =
  if n < 0 then raise_s [%message "Bitmap.all_ones: negative count" (n : int)];
  if n = 0
  then empty
  else (
    let full = n / 64 in
    let r = n % 64 in
    let len = if r = 0 then full else full + 1 in
    let arr = Array.create ~len (-1L) in
    if r > 0 then arr.(full) <- Int64.(shift_left 1L r - 1L);
    arr)
;;

let is_all_ones t ~size_words =
  if size_words < 0
  then false
  else if size_words = 0
  then is_empty t
  else (
    let full = size_words / 64 in
    let r = size_words % 64 in
    let expected_len = if r = 0 then full else full + 1 in
    if Array.length t <> expected_len
    then false
    else (
      let ok = ref true in
      for i = 0 to full - 1 do
        if not (Int64.equal t.(i) (-1L)) then ok := false
      done;
      if !ok && r > 0
      then (
        let mask = Int64.(shift_left 1L r - 1L) in
        if not (Int64.equal t.(full) mask) then ok := false);
      !ok))
;;

let mem t i =
  if i < 0
  then false
  else (
    let wi = i / 64 in
    if wi >= Array.length t
    then false
    else Int64.(bit_and t.(wi) (shift_left 1L Int.(i % 64)) <> 0L))
;;

let shift t ~words =
  if words < 0
  then raise_s [%message "Bitmap.shift: negative shift" (words : int)];
  if is_empty t || words = 0
  then t
  else (
    let n = Array.length t in
    let word_shift = words / 64 in
    let bit_shift = words % 64 in
    if bit_shift = 0
    then (
      let arr = Array.create ~len:(n + word_shift) 0L in
      Array.blit ~src:t ~src_pos:0 ~dst:arr ~dst_pos:word_shift ~len:n;
      arr)
    else (
      let arr = Array.create ~len:(n + word_shift + 1) 0L in
      let inv = 64 - bit_shift in
      for i = 0 to n - 1 do
        let w = t.(i) in
        arr.(word_shift + i)
        <- Int64.bit_or arr.(word_shift + i) (Int64.shift_left w bit_shift);
        arr.(word_shift + i + 1) <- Int64.shift_right_logical w inv
      done;
      normalize arr))
;;

let repeat t ~stride_words ~count =
  if stride_words < 0 || count < 0
  then
    raise_s
      [%message
        "Bitmap.repeat: negative argument" (stride_words : int) (count : int)];
  if is_empty t || count = 0
  then empty
  else if count = 1
  then t
  else (
    let max_bit = ((count - 1) * stride_words) + ptrdata_words t - 1 in
    let len = (max_bit / 64) + 1 in
    let arr = Array.create ~len 0L in
    let n = Array.length t in
    for c = 0 to count - 1 do
      let offset = c * stride_words in
      let word_shift = offset / 64 in
      let bit_shift = offset % 64 in
      if bit_shift = 0
      then
        for i = 0 to n - 1 do
          arr.(word_shift + i) <- Int64.bit_or arr.(word_shift + i) t.(i)
        done
      else (
        let inv = 64 - bit_shift in
        for i = 0 to n - 1 do
          let w = t.(i) in
          arr.(word_shift + i)
          <- Int64.bit_or arr.(word_shift + i) (Int64.shift_left w bit_shift);
          let hi = Int64.shift_right_logical w inv in
          if Int64.(hi <> 0L)
          then
            arr.(word_shift + i + 1) <- Int64.bit_or arr.(word_shift + i + 1) hi
        done)
    done;
    normalize arr)
;;

let of_word_range ~first_word ~last_word ~exclude =
  if first_word < 0
  then
    raise_s
      [%message "Bitmap.of_word_range: negative first_word" (first_word : int)];
  if first_word > last_word
  then empty
  else (
    let first_wi = first_word / 64 in
    let last_wi = last_word / 64 in
    let arr = Array.create ~len:(last_wi + 1) 0L in
    let ex_len = Array.length exclude in
    for wi = first_wi to last_wi do
      let lo = if wi = first_wi then first_word % 64 else 0 in
      let hi = if wi = last_wi then last_word % 64 else 63 in
      let hi_mask =
        if hi = 63 then -1L else Int64.(shift_left 1L Int.(hi + 1) - 1L)
      in
      let lo_mask = Int64.shift_left (-1L) lo in
      let mask = Int64.bit_and hi_mask lo_mask in
      let ex = if wi < ex_len then exclude.(wi) else 0L in
      arr.(wi) <- Int64.bit_and mask (Int64.bit_not ex)
    done;
    normalize arr)
;;

let union a b =
  if is_empty a
  then b
  else if is_empty b
  then a
  else (
    let la = Array.length a in
    let lb = Array.length b in
    let len = Int.max la lb in
    let arr = Array.create ~len 0L in
    for i = 0 to len - 1 do
      let wa = if i < la then a.(i) else 0L in
      let wb = if i < lb then b.(i) else 0L in
      arr.(i) <- Int64.bit_or wa wb
    done;
    normalize arr)
;;

let intersects a b =
  let limit = Int.min (Array.length a) (Array.length b) in
  let rec loop i =
    if i >= limit
    then false
    else if Int64.(bit_and a.(i) b.(i) <> 0L)
    then true
    else loop (i + 1)
  in
  loop 0
;;

let iter_set t ~f =
  for wi = 0 to Array.length t - 1 do
    let bits = ref t.(wi) in
    let base = wi * 64 in
    while Int64.(!bits <> 0L) do
      let bit = Int64.to_int_trunc (Int64.ctz !bits) in
      f (base + bit);
      bits := Int64.(bit_and !bits (!bits - 1L))
    done
  done
;;

let to_word_indices t =
  let acc = ref [] in
  iter_set t ~f:(fun i -> acc := i :: !acc);
  List.rev !acc
;;

let fits_inline t ~size_words =
  0 <= size_words
  && size_words <= max_inline_words
  && ptrdata_words t <= size_words
;;

let inline_bits t =
  let pd = ptrdata_words t in
  if pd > max_inline_words
  then
    raise_s
      [%message "Bitmap.inline_bits: exceeds 50-bit inline limit" (pd : int)];
  if is_empty t then 0L else t.(0)
;;

let equal a b = Array.equal Int64.equal a b
let compare a b = Array.compare Int64.compare a b

let hash_fold_t state t =
  let state = Int.hash_fold_t state (Array.length t) in
  Array.fold t ~init:state ~f:Int64.hash_fold_t
;;

let hash t = Ppx_hash_lib.Std.Hash.of_fold hash_fold_t t
let sexp_of_t t = [%sexp (to_word_indices t : int list)]
