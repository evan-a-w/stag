open! Import

(* A bitmap is a word-addressed sequence with an implicit zero suffix. Keep
   repetitions and disjoint slices compressed until the ABI encoder requests
   [to_words]. Slice keys are exclusive ends; a clipped slice retains its
   original [base] so that the phase of repetitions is preserved. *)
type t =
  { extent : int
  ; form : form
  }

and form =
  | Ones
  | Literal of int64 array
  | Repeat of
      { pattern : t
      ; stride : int
      }
  | Slices of slice Int.Map.t
  | Or of t Int.Map.t

and slice =
  { first : int
  ; base : int
  ; bits : t
  }

let max_inline_words = Abi.header_max_inline_words
let extent = Extent.add ~limit:Extent.max_uint32
let empty = { extent = 0; form = Ones }
let is_empty t = t.extent = 0
let ptrdata_words t = t.extent
let all_ones n = { extent = extent n 0; form = Ones }
let work = Work.create "runtime.bitmap"

let of_words words =
  let len = ref (Array.length words) in
  while !len > 0 && Int64.equal words.(!len - 1) 0L do
    decr len
  done;
  if !len = 0
  then empty
  else (
    let last = !len - 1 in
    let extent =
      extent
        (Extent.mul last 64)
        (64 - Int64.to_int_trunc (Int64.clz words.(last)))
    in
    { extent; form = Literal (Array.sub words ~pos:0 ~len:!len) })
;;

(* At the queried index, [bit] holds up to [next]. On the larger interval
   [lo,hi) the sequence has period [period]. A uniform run has period 1. *)
module View = struct
  type t =
    { bit : bool
    ; next : int
    ; lo : int
    ; hi : int
    ; period : int
    }

  let run bit lo hi = { bit; next = hi; lo; hi; period = 1 }
  let rec gcd x y = if y = 0 then x else gcd y (x % y)

  let common_period ~limit x y =
    let quotient = x / gcd x y in
    if quotient > limit / y then None else Some (quotient * y)
  ;;

  (* The common period can be much larger than the span, or even overflow.
     Recurse only when it is smaller than the enclosing proof window. *)
  let union ~bound ~i x y =
    let lo = Int.max x.lo y.lo
    and hi = Int.min x.hi y.hi in
    let bit = x.bit || y.bit in
    let next = Int.min x.next y.next in
    match
      common_period ~limit:(Int.min (bound - 1) (hi - lo)) x.period y.period
    with
    | None -> run bit i next
    | Some period -> { bit; lo; hi; next; period }
  ;;

  let slice t ~base ~first ~stop =
    { t with
      lo = Int.max first (base + t.lo)
    ; hi = Int.min stop (base + Int.min (stop - base) t.hi)
    ; next = base + Int.min (stop - base) t.next
    }
  ;;
end

let witness_work = Work.create "runtime.bitmap.witness"

module Period = struct
  type t =
    { lo : int
    ; hi : int
    ; period : int
    }
end

(* In witness mode also record the enclosing periods during the same descent to
   the constant run. Clip them to their enclosing slices in root coordinates. *)
let rec inspect periods base first enclosing_stop bound t i : View.t =
  let tracing = Option.is_some periods in
  if tracing then Work.incr witness_work;
  let record lo hi period =
    match periods with
    | None -> ()
    | Some acc ->
      acc
      := Period.
           { lo = Int.max first (base + lo)
           ; hi = base + Int.min (enclosing_stop - base) hi
           ; period
           }
         :: !acc
  in
  if i >= t.extent
  then View.run false t.extent Int.max_value
  else (
    match t.form with
    | Ones -> View.run true 0 t.extent
    | Literal words ->
      let w = Int64.shift_right_logical words.(i / 64) (i % 64) in
      let bit = Int64.(bit_and w 1L <> 0L) in
      let n =
        Int64.to_int_trunc (Int64.ctz (if bit then Int64.bit_not w else w))
      in
      View.run bit i (Int.min t.extent (i + Int.min n (64 - (i % 64))))
    | Repeat { pattern; stride } ->
      let index = i % stride in
      let origin = base + i - index in
      if tracing then record 0 t.extent stride;
      let part =
        inspect
          periods
          origin
          (Int.max first origin)
          (Int.min enclosing_stop (Int.min (base + t.extent) (origin + stride)))
          bound
          pattern
          index
      in
      if tracing || stride >= bound
      then
        View.slice
          part
          ~first:(i - index)
          ~base:(i - index)
          ~stop:(Int.min t.extent (i - index + stride))
      else
        { bit = part.bit
        ; next = Int.min t.extent (i - index + Int.min stride part.next)
        ; lo = 0
        ; hi = t.extent
        ; period = stride
        }
    | Slices slices ->
      let stop, s = Option.value_exn (Map.closest_key slices `Greater_than i) in
      if i < s.first
      then (
        let lo =
          match Map.closest_key slices `Less_or_equal_to i with
          | None -> 0
          | Some (stop, _) -> stop
        in
        View.run false lo s.first)
      else
        View.slice
          (inspect
             periods
             (base + s.base)
             (Int.max first (base + s.first))
             (Int.min (base + Int.min stop t.extent) enclosing_stop)
             bound
             s.bits
             (i - s.base))
          ~base:s.base
          ~first:s.first
          ~stop:(Int.min stop t.extent)
    | Or parts ->
      let rec combined bound =
        let v =
          Map.fold
            parts
            ~init:(View.run false 0 t.extent)
            ~f:(fun ~key:_ ~data acc ->
              View.union
                ~bound
                ~i
                acc
                (inspect None 0 0 Int.max_value bound data i))
        in
        if tracing && v.period > 1
        then (
          record v.lo v.hi v.period;
          combined v.period)
        else v
      in
      combined bound)
;;

let view_below bound t i = inspect None 0 0 Int.max_value bound t i
let view = view_below Int.max_value
let mem t i = i >= 0 && (view t i).bit

let iter_ranges t ~f =
  let rec loop i =
    if i < t.extent
    then (
      let v = view t i in
      if v.bit then f i v.next;
      loop v.next)
  in
  loop 0
;;

let iter_set t ~f =
  iter_ranges t ~f:(fun first stop ->
    for i = first to stop - 1 do
      f i
    done)
;;

let iter_set_runs t ~f =
  let pending = ref None in
  iter_ranges t ~f:(fun first stop ->
    match !pending with
    | Some (pfirst, pstop) when pstop = first -> pending := Some (pfirst, stop)
    | Some (pfirst, pstop) ->
      f ~first:pfirst ~count:(pstop - pfirst);
      pending := Some (first, stop)
    | None -> pending := Some (first, stop));
  Option.iter !pending ~f:(fun (first, stop) -> f ~first ~count:(stop - first))
;;

let to_word_indices t =
  let acc = ref [] in
  iter_set t ~f:(fun i -> acc := i :: !acc);
  List.rev !acc
;;

let to_words t =
  match t.form with
  | Literal words -> Array.copy words
  | _ ->
    let arr = Array.create ~len:((t.extent + 63) / 64) 0L in
    iter_ranges t ~f:(fun first stop ->
      let last = stop - 1 in
      for wi = first / 64 to last / 64 do
        let lo = if wi = first / 64 then first % 64 else 0 in
        let hi = if wi = last / 64 then last % 64 else 63 in
        let mask =
          Int64.bit_and
            (Int64.shift_left (-1L) lo)
            (Int64.shift_right_logical (-1L) (63 - hi))
        in
        arr.(wi) <- Int64.bit_or arr.(wi) mask
      done);
    arr
;;

(* A repeated pattern can itself contain long periodic regions. At a mismatch,
   open each enclosing period down to the constant run. Keep the enclosing
   witnesses too: the inner ones let us jump across a long child, the outer ones
   across many copies of that child. *)
let witnesses t i =
  let acc = ref [] in
  let run = inspect (Some acc) 0 0 Int.max_value Int.max_value t i in
  run, !acc
;;

(* Two periodic sequences which agree for p+q consecutive positions agree
   throughout their common periodic interval (Fine-Wilf). This comparison also
   returns the phase information needed to skip rejected placements. *)
let difference a ~a_base b ~b_base ~first ~stop =
  let rec scan bound stop i =
    if i >= stop
    then None
    else (
      let a_view = view_below bound a (i - a_base)
      and b_view = view_below bound b (i - b_base) in
      let end_ =
        Int.min
          stop
          (Int.min
             (a_base + Int.min (stop - a_base) a_view.hi)
             (b_base + Int.min (stop - b_base) b_view.hi))
      in
      Work.incr work;
      if not (Bool.equal a_view.bit b_view.bit)
      then Some (i, a_view, b_view)
      else (
        let period = Int.max a_view.period b_view.period in
        if period = 1
        then scan bound stop end_
        else (
          (* Recurse on a single proof window, opening the outer repetition
             rather than flattening any compressed patterns inside it. *)
          let limit =
            Int.min
              end_
              (i
               +
               if a_view.period = b_view.period
               then period
               else a_view.period + b_view.period)
          in
          match scan period limit i with
          | None -> scan bound stop end_
          | Some (j, _, _) ->
            Some
              ( j
              , view_below bound a (j - a_base)
              , view_below bound b (j - b_base) ))))
  in
  scan Int.max_value stop first
;;

let compare a b =
  if phys_equal a b
  then 0
  else if a.extent <> b.extent
  then Int.compare a.extent b.extent
  else (
    match difference a ~a_base:0 b ~b_base:0 ~first:0 ~stop:a.extent with
    | None -> 0
    | Some (_, x, y) -> Bool.compare x.bit y.bit)
;;

let equal a b = compare a b = 0

let is_all_ones t ~size_words =
  size_words = t.extent && equal t (all_ones size_words)
;;

let shift t ~words =
  if words < 0
  then raise_s [%message "Bitmap.shift: negative shift" (words : int)];
  if words = 0 || is_empty t
  then t
  else (
    let extent = extent words t.extent in
    { extent
    ; form =
        Slices
          (Int.Map.singleton extent { first = words; base = words; bits = t })
    })
;;

let single i = shift (all_ones 1) ~words:i

(* Non-overlapping additions, including frame construction, extend the interval
   tree rather than creating nested binary OR expressions. *)
let slices t =
  match t.form with
  | Slices s when fst (Map.max_elt_exn s) = t.extent -> s
  | _ -> Int.Map.singleton t.extent { first = 0; base = 0; bits = t }
;;

(* Flat, persistent collection: repeated overlapping ORs cannot form a left-deep
   spine. Union is commutative, so only reindex the smaller side. *)
let disjunction a b =
  let parts t =
    match t.form with
    | Or ps -> ps
    | _ -> Int.Map.singleton 0 t
  in
  let a = parts a
  and b = parts b in
  let large, small = if Map.length a >= Map.length b then a, b else b, a in
  Or
    (Map.fold small ~init:large ~f:(fun ~key:_ ~data acc ->
       Map.set acc ~key:(Map.length acc) ~data))
;;

let same_leaf a b =
  phys_equal a b
  ||
  match a.form, b.form with
  | Ones, Ones -> a.extent = b.extent
  | _ -> false
;;

let union a b =
  if is_empty a
  then b
  else if is_empty b || phys_equal a b
  then a
  else (
    let left, right = if a.extent <= b.extent then a, b else b, a in
    let r = slices right in
    if left.extent <= (snd (Map.min_elt_exn r)).first
    then (
      let l = slices left in
      let big, small = if Map.length l >= Map.length r then l, r else r, l in
      { extent = right.extent
      ; form =
          Slices
            (Map.fold small ~init:big ~f:(fun ~key ~data acc ->
               Map.set acc ~key ~data))
      })
    else (
      let l = slices left in
      match Map.length l with
      | 1 ->
        let s_stop, s = Map.min_elt_exn l in
        (match Map.closest_key r `Greater_than s.first with
         | Some (_, next_s) when s_stop <= next_s.first ->
           { extent = right.extent
           ; form = Slices (Map.set r ~key:s_stop ~data:s)
           }
         | Some (next_stop, next_s)
           when s_stop = next_stop
                && s.first = next_s.first
                && s.base = next_s.base
                && same_leaf s.bits next_s.bits -> right
         | _ -> { extent = right.extent; form = disjunction a b })
      | _ -> { extent = right.extent; form = disjunction a b }))
;;

let dense_repeat_limit = 4096

let or_bits ~src ~src_first ~dst ~dst_first ~len =
  let rec loop s d rem =
    if rem > 0
    then (
      let s_bit = s % 64 in
      let d_bit = d % 64 in
      let chunk = Int.min rem (Int.min (64 - s_bit) (64 - d_bit)) in
      let mask = Int64.shift_right_logical (-1L) (64 - chunk) in
      let bits =
        Int64.bit_and (Int64.shift_right_logical src.(s / 64) s_bit) mask
      in
      let di = d / 64 in
      dst.(di) <- Int64.bit_or dst.(di) (Int64.shift_left bits d_bit);
      loop (s + chunk) (d + chunk) (rem - chunk))
  in
  loop src_first dst_first len
;;

(* Computes [up[i] = OR_{d >= 0, i - d * stride >= 0} words[i - d * stride]]
   over [[0, len)]. *)
let prefix_or words ~len ~stride =
  let n = Array.length words in
  let up = Array.copy words in
  if stride < 64
  then (
    let carry_shift = 64 - stride in
    for wi = 0 to n - 1 do
      let w = ref up.(wi) in
      if wi > 0
      then
        w := Int64.bit_or !w (Int64.shift_right_logical up.(wi - 1) carry_shift);
      let shift = ref stride in
      while !shift < 64 do
        w := Int64.bit_or !w (Int64.shift_left !w !shift);
        shift := !shift * 2
      done;
      up.(wi) <- !w
    done)
  else (
    let ws = stride / 64 in
    let bs = stride % 64 in
    for wi = ws to n - 1 do
      let shifted =
        if bs = 0
        then up.(wi - ws)
        else (
          let hi = Int64.shift_left up.(wi - ws) bs in
          if wi > ws
          then
            Int64.bit_or
              hi
              (Int64.shift_right_logical up.(wi - ws - 1) (64 - bs))
          else hi)
      in
      up.(wi) <- Int64.bit_or up.(wi) shifted
    done);
  let tail = len % 64 in
  if tail <> 0
  then (
    let mask = Int64.shift_right_logical (-1L) (64 - tail) in
    up.(n - 1) <- Int64.bit_and up.(n - 1) mask);
  up
;;

(* Computes [down[j] = OR_{d >= 0, j + d * stride < len} words[j + d * stride]],
   relying on bits [>= len] in normalized [words] being zero. *)
let suffix_or words ~stride =
  let n = Array.length words in
  let down = Array.copy words in
  if stride < 64
  then (
    let carry_shift = 64 - stride in
    for wi = n - 1 downto 0 do
      let w = ref down.(wi) in
      if wi + 1 < n
      then w := Int64.bit_or !w (Int64.shift_left down.(wi + 1) carry_shift);
      let shift = ref stride in
      while !shift < 64 do
        w := Int64.bit_or !w (Int64.shift_right_logical !w !shift);
        shift := !shift * 2
      done;
      down.(wi) <- !w
    done)
  else (
    let ws = stride / 64 in
    let bs = stride % 64 in
    for wi = n - 1 - ws downto 0 do
      let shifted =
        if bs = 0
        then down.(wi + ws)
        else (
          let lo = Int64.shift_right_logical down.(wi + ws) bs in
          if wi + ws + 1 < n
          then Int64.bit_or lo (Int64.shift_left down.(wi + ws + 1) (64 - bs))
          else lo)
      in
      down.(wi) <- Int64.bit_or down.(wi) shifted
    done);
  down
;;

(* The final [stride] bits of [up] hold each residue modulo [stride] exactly
   once; rotate them into canonical residue positions [0 .. stride - 1]. *)
let extract_tile_words up ~len ~stride =
  let tile_words = Array.create ~len:((stride + 63) / 64) 0L in
  let offset = len % stride in
  let first_len = stride - offset in
  or_bits
    ~src:up
    ~src_first:(len - stride)
    ~dst:tile_words
    ~dst_first:offset
    ~len:first_len;
  if offset > 0
  then
    or_bits
      ~src:up
      ~src_first:(len - offset)
      ~dst:tile_words
      ~dst_first:0
      ~len:offset;
  of_words tile_words
;;

(* Returns the normalized bitmap of bits in [[first, stop)], shifted down so
   that index [first] becomes [0]. Preserves [base >= 0] on all slices. *)
let rec clip_range t ~first ~stop =
  let stop = Int.min stop t.extent in
  if first >= stop
  then empty
  else if first = 0 && stop = t.extent
  then t
  else (
    let len = stop - first in
    match t.form with
    | Ones -> all_ones len
    | Literal words ->
      let dst = Array.create ~len:((len + 63) / 64) 0L in
      or_bits ~src:words ~src_first:first ~dst ~dst_first:0 ~len;
      of_words dst
    | Repeat { pattern; stride } ->
      let rem = first % stride in
      if rem = 0
      then (
        let full = len / stride in
        let tail = len % stride in
        let last_tail =
          if tail = 0 then empty else clip_range pattern ~first:0 ~stop:tail
        in
        if not (is_empty last_tail)
        then
          if full = 0
          then last_tail
          else
            { extent = (full * stride) + last_tail.extent
            ; form = Repeat { pattern; stride }
            }
        else if full = 0
        then empty
        else if full = 1
        then pattern
        else
          { extent = ((full - 1) * stride) + pattern.extent
          ; form = Repeat { pattern; stride }
          })
      else (
        let head_len = Int.min len (stride - rem) in
        let head = clip_range pattern ~first:rem ~stop:(rem + head_len) in
        if head_len = len
        then head
        else (
          let rest = clip_range t ~first:(first + head_len) ~stop in
          union head (shift rest ~words:head_len)))
    | Slices slices ->
      let rec loop pos acc =
        if pos >= stop
        then acc
        else (
          match Map.closest_key slices `Greater_than pos with
          | None -> acc
          | Some (s_stop, s) ->
            if s.first >= stop
            then acc
            else (
              let lo = Int.max pos s.first in
              let hi = Int.min stop s_stop in
              let piece =
                clip_range s.bits ~first:(lo - s.base) ~stop:(hi - s.base)
              in
              let acc =
                if is_empty piece
                then acc
                else union acc (shift piece ~words:(lo - first))
              in
              loop hi acc))
      in
      loop first empty
    | Or parts ->
      Map.fold parts ~init:empty ~f:(fun ~key:_ ~data acc ->
        union acc (clip_range data ~first ~stop)))
;;

(* Repeats normalized [pattern] (with [pattern.extent <= stride]) on [[0, len)]. *)
let repeat_clipped pattern ~stride ~len =
  if is_empty pattern || len <= 0
  then empty
  else if len <= stride
  then clip_range pattern ~first:0 ~stop:len
  else if is_all_ones pattern ~size_words:stride
  then all_ones len
  else (
    let full = len / stride in
    let tail = len % stride in
    let last_tail =
      if tail = 0 then empty else clip_range pattern ~first:0 ~stop:tail
    in
    if not (is_empty last_tail)
    then
      { extent = (full * stride) + last_tail.extent
      ; form = Repeat { pattern; stride }
      }
    else if full = 1
    then pattern
    else
      { extent = ((full - 1) * stride) + pattern.extent
      ; form = Repeat { pattern; stride }
      })
;;

let rotate_mod t ~shift:r ~modulus:g =
  if is_empty t || r = 0
  then t
  else (
    let split = g - r in
    let lo = clip_range t ~first:0 ~stop:split in
    let hi = clip_range t ~first:split ~stop:g in
    union hi (shift lo ~words:r))
;;

(* Combine the three disjoint regions of an overlapping repetition: ramp-up
   [[0, mid_start)], periodic middle [[mid_start, mid_stop)] repeating [tile]
   aligned to index 0 with period [stride], and ramp-down [[mid_stop, total_extent)]. *)
let assemble_periodic
  ~prefix
  ~tile
  ~suffix
  ~stride
  ~mid_start
  ~mid_stop
  ~total_extent
  =
  let tile_all_ones = is_all_ones tile ~size_words:stride in
  let suffix_len = total_extent - mid_stop in
  if tile_all_ones
     && is_all_ones prefix ~size_words:mid_start
     && is_all_ones suffix ~size_words:suffix_len
  then all_ones total_extent
  else (
    let acc = Int.Map.empty in
    let acc =
      if is_empty prefix
      then acc
      else
        Map.set
          acc
          ~key:prefix.extent
          ~data:{ first = 0; base = 0; bits = prefix }
    in
    let acc =
      if tile_all_ones
      then
        Map.set
          acc
          ~key:mid_stop
          ~data:
            { first = mid_start
            ; base = mid_start
            ; bits = all_ones (mid_stop - mid_start)
            }
      else (
        let full = mid_stop / stride in
        let tail = mid_stop % stride in
        let last_tail =
          if tail = 0 then empty else clip_range tile ~first:0 ~stop:tail
        in
        let rep_extent =
          if not (is_empty last_tail)
          then (full * stride) + last_tail.extent
          else if full > 0
          then ((full - 1) * stride) + tile.extent
          else 0
        in
        if rep_extent > mid_start
        then
          Map.set
            acc
            ~key:rep_extent
            ~data:
              { first = mid_start
              ; base = 0
              ; bits =
                  { extent = rep_extent
                  ; form = Repeat { pattern = tile; stride }
                  }
              }
        else acc)
    in
    let acc =
      Map.set
        acc
        ~key:total_extent
        ~data:{ first = mid_stop; base = mid_stop; bits = suffix }
    in
    { extent = total_extent; form = Slices acc })
;;

let repeat_words words ~len ~stride ~count ~total_extent =
  let mid_start = len - stride in
  let mid_stop = count * stride in
  if mid_start >= mid_stop
  then (
    let dst = Array.create ~len:((total_extent + 63) / 64) 0L in
    let cur = Array.create ~len:(Array.length dst) 0L in
    Array.blit
      ~src:words
      ~src_pos:0
      ~dst:cur
      ~dst_pos:0
      ~len:(Array.length words);
    let rec loop cur_len step rem offset =
      if rem > 0
      then (
        let offset =
          if rem % 2 = 1
          then (
            or_bits ~src:cur ~src_first:0 ~dst ~dst_first:offset ~len:cur_len;
            offset + step)
          else offset
        in
        let rem = rem / 2 in
        if rem > 0
        then (
          let tmp = Array.sub cur ~pos:0 ~len:((cur_len + 63) / 64) in
          or_bits ~src:tmp ~src_first:0 ~dst:cur ~dst_first:step ~len:cur_len;
          loop (cur_len + step) (step * 2) rem offset))
    in
    loop len stride count 0;
    of_words dst)
  else (
    let up = prefix_or words ~len ~stride in
    let prefix_words = Array.create ~len:((mid_start + 63) / 64) 0L in
    or_bits ~src:up ~src_first:0 ~dst:prefix_words ~dst_first:0 ~len:mid_start;
    let prefix = of_words prefix_words in
    let tile = extract_tile_words up ~len ~stride in
    let down = suffix_or words ~stride in
    let suffix_len = len - stride in
    let suffix_words = Array.create ~len:((suffix_len + 63) / 64) 0L in
    or_bits
      ~src:down
      ~src_first:stride
      ~dst:suffix_words
      ~dst_first:0
      ~len:suffix_len;
    let suffix = of_words suffix_words in
    assemble_periodic
      ~prefix
      ~tile
      ~suffix
      ~stride
      ~mid_start
      ~mid_stop
      ~total_extent)
;;

let copies_doubling t ~stride ~count =
  let rec copies n =
    if n = 1
    then t
    else (
      let half = n / 2 in
      let chunk = copies half in
      let both = union chunk (shift chunk ~words:(half * stride)) in
      if n % 2 = 0 then both else union both (shift t ~words:((n - 1) * stride)))
  in
  copies count
;;

let rec fold_mod t ~stride:g =
  if is_empty t || t.extent <= g
  then t
  else if g = 1
  then all_ones 1
  else (
    match t.form with
    | Ones -> all_ones g
    | Literal words ->
      let up = prefix_or words ~len:t.extent ~stride:g in
      extract_tile_words up ~len:t.extent ~stride:g
    | _ when t.extent <= dense_repeat_limit ->
      let up = prefix_or (to_words t) ~len:t.extent ~stride:g in
      extract_tile_words up ~len:t.extent ~stride:g
    | Or parts ->
      Map.fold parts ~init:empty ~f:(fun ~key:_ ~data acc ->
        union acc (fold_mod data ~stride:g))
    | Slices slices ->
      Map.fold slices ~init:empty ~f:(fun ~key:stop ~data:s acc ->
        let stop = Int.min stop t.extent in
        if s.first >= stop
        then acc
        else (
          let piece =
            clip_range s.bits ~first:(s.first - s.base) ~stop:(stop - s.base)
          in
          let folded = fold_mod piece ~stride:g in
          union acc (rotate_mod folded ~shift:(s.first % g) ~modulus:g)))
    | Repeat { pattern; stride = inner } ->
      let g2 = View.gcd inner g in
      let p2 = inner / g2 in
      let q2 = g / g2 in
      let d_full = t.extent / g in
      let k = (t.extent + inner - 1) / inner in
      let tail_len = t.extent - ((k - 1) * inner) in
      let full_copies = if tail_len >= pattern.extent then k else k - 1 in
      if p2 <= d_full || full_copies >= q2
      then (
        let base = fold_mod pattern ~stride:g2 in
        if is_empty base
        then empty
        else if g2 = g
        then base
        else if is_all_ones base ~size_words:g2
        then all_ones g
        else
          { extent = ((q2 - 1) * g2) + base.extent
          ; form = Repeat { pattern = base; stride = g2 }
          })
      else if k = 1
      then fold_mod (clip_range pattern ~first:0 ~stop:t.extent) ~stride:g
      else if k <= 64
      then (
        let base = fold_mod pattern ~stride:g in
        let rem = inner % g in
        let rec loop j acc =
          if j >= k - 1
          then acc
          else
            loop
              (j + 1)
              (union acc (rotate_mod base ~shift:(j * rem % g) ~modulus:g))
        in
        let acc = loop 0 empty in
        let last =
          if tail_len >= pattern.extent
          then base
          else fold_mod (clip_range pattern ~first:0 ~stop:tail_len) ~stride:g
        in
        union acc (rotate_mod last ~shift:((k - 1) * rem % g) ~modulus:g))
      else if inner < g
      then (
        (* The [d_full] complete blocks of length [g] cover [pattern] at shifts
           [+d * r (mod inner)] where [r = g % inner < inner]. Reversing [d]
           turns left shifts into right shifts of stride [r], reducing the
           modulus from [g] to [inner] in one Euclidean step. *)
        let r = g % inner in
        let h = fold_mod_shifted pattern ~step:r ~count:d_full ~modulus:inner in
        let sh = (inner - ((d_full - 1) * r % inner)) % inner in
        let tile = rotate_mod h ~shift:sh ~modulus:inner in
        let full_body = repeat_clipped tile ~stride:inner ~len:g in
        let rem_tail = t.extent % g in
        if rem_tail = 0
        then full_body
        else (
          let tail_piece = clip_range t ~first:(d_full * g) ~stop:t.extent in
          union full_body tail_piece))
      else (
        let rem = inner % g in
        let base = fold_mod pattern ~stride:g in
        let body =
          fold_mod_shifted base ~step:rem ~count:full_copies ~modulus:g
        in
        if tail_len >= pattern.extent
        then body
        else (
          let last =
            fold_mod (clip_range pattern ~first:0 ~stop:tail_len) ~stride:g
          in
          union body (rotate_mod last ~shift:((k - 1) * rem % g) ~modulus:g))))

(* Computes
   [OR_{j = 0}^{count - 1} rotate_mod base ~shift:(j * step % modulus) ~modulus]
   for [base.extent <= modulus], [0 < step < modulus], and
   [1 <= count < modulus / gcd(step, modulus)]. Every recursive [fold_mod] call
   reduces the modulus strictly below [modulus]. *)
and fold_mod_shifted base ~step ~count ~modulus =
  if is_empty base || count = 0
  then empty
  else if count = 1
  then base
  else if count <= 64
  then (
    let rec loop j acc =
      if j >= count
      then acc
      else
        loop
          (j + 1)
          (union acc (rotate_mod base ~shift:(j * step % modulus) ~modulus))
    in
    loop 0 empty)
  else if base.extent <= step
  then (
    let unwrapped =
      { extent = ((count - 1) * step) + base.extent
      ; form = Repeat { pattern = base; stride = step }
      }
    in
    fold_mod unwrapped ~stride:modulus)
  else (
    let total = ((count - 1) * step) + base.extent in
    if total <= 2 * modulus
    then (
      let unwrapped = repeat base ~stride_words:step ~count in
      if unwrapped.extent <= modulus
      then unwrapped
      else
        union
          (clip_range unwrapped ~first:0 ~stop:modulus)
          (clip_range unwrapped ~first:modulus ~stop:unwrapped.extent))
    else (
      let mid_start = base.extent - step in
      let mid_stop = count * step in
      let c_ramp = (base.extent - 1) / step in
      let ramp = repeat base ~stride_words:step ~count:c_ramp in
      let prefix = clip_range ramp ~first:0 ~stop:mid_start in
      let suffix = clip_range ramp ~first:(c_ramp * step) ~stop:ramp.extent in
      let suffix_rot = rotate_mod suffix ~shift:(mid_stop % modulus) ~modulus in
      let tile = fold_mod base ~stride:step in
      let mid_folded =
        if is_empty tile
        then empty
        else (
          let mid_len = mid_stop - mid_start in
          if is_all_ones tile ~size_words:step
          then
            if mid_len >= modulus
            then all_ones modulus
            else
              rotate_mod
                (all_ones mid_len)
                ~shift:(mid_start % modulus)
                ~modulus
          else (
            let shift_back = (step - (mid_start % step)) % step in
            let tile_aligned =
              rotate_mod tile ~shift:shift_back ~modulus:step
            in
            let mid_rep =
              repeat_clipped tile_aligned ~stride:step ~len:mid_len
            in
            rotate_mod
              (fold_mod mid_rep ~stride:modulus)
              ~shift:(mid_start % modulus)
              ~modulus))
      in
      union (union prefix mid_folded) suffix_rot))

and repeat_symbolic_periodic t ~stride ~count ~total_extent =
  let e = t.extent in
  let mid_start = e - stride in
  let mid_stop = count * stride in
  let k_ramp = (e - 1) / stride in
  let prefix =
    let rec loop m acc =
      if m >= k_ramp
      then acc
      else (
        let piece = clip_range t ~first:0 ~stop:(mid_start - (m * stride)) in
        loop (m + 1) (union acc (shift piece ~words:(m * stride))))
    in
    loop 0 empty
  in
  let tile = fold_mod t ~stride in
  let suffix =
    let rec loop d acc =
      if d > k_ramp
      then acc
      else (
        let piece = clip_range t ~first:(d * stride) ~stop:e in
        loop (d + 1) (union acc piece))
    in
    loop 1 empty
  in
  assemble_periodic
    ~prefix
    ~tile
    ~suffix
    ~stride
    ~mid_start
    ~mid_stop
    ~total_extent

and repeat t ~stride_words:stride ~count =
  if stride < 0 || count < 0
  then
    raise_s
      [%message "Bitmap.repeat: negative argument" (stride : int) (count : int)];
  if is_empty t || count = 0
  then empty
  else if count = 1 || stride = 0
  then t
  else (
    let total_extent = extent (Extent.mul (count - 1) stride) t.extent in
    if stride <= t.extent && is_all_ones t ~size_words:t.extent
    then all_ones total_extent
    else if stride < t.extent
    then (
      (* Decompose overlapping repetitions into periodic pieces rather than a
         logarithmic tree of [Or] nodes that would lose period witnesses. *)
      match t.form with
      | Ones -> all_ones total_extent
      | Slices slices when (snd (Map.min_elt_exn slices)).first > 0 ->
        let lead = (snd (Map.min_elt_exn slices)).first in
        let trimmed = clip_range t ~first:lead ~stop:t.extent in
        shift (repeat trimmed ~stride_words:stride ~count) ~words:lead
      | Literal words ->
        repeat_words words ~len:t.extent ~stride ~count ~total_extent
      | _ when t.extent <= dense_repeat_limit ->
        repeat_words (to_words t) ~len:t.extent ~stride ~count ~total_extent
      | Or parts ->
        Map.fold parts ~init:empty ~f:(fun ~key:_ ~data acc ->
          union acc (repeat data ~stride_words:stride ~count))
      | Slices slices ->
        if t.extent <= 64 * Map.length slices
        then
          repeat_words (to_words t) ~len:t.extent ~stride ~count ~total_extent
        else
          Map.fold slices ~init:empty ~f:(fun ~key:stop ~data:s acc ->
            let stop = Int.min stop t.extent in
            if s.first >= stop
            then acc
            else (
              let piece =
                clip_range s.bits ~first:(s.first - s.base) ~stop:(stop - s.base)
              in
              if is_empty piece
              then acc
              else
                union
                  acc
                  (shift
                     (repeat piece ~stride_words:stride ~count)
                     ~words:s.first)))
      | Repeat { pattern; stride = inner } ->
        let g = View.gcd inner stride in
        let p = inner / g in
        let k = (t.extent + inner - 1) / inner in
        if p = 1
        then { extent = total_extent; form = t.form }
        else if k <= 64
        then (
          let tail_len = t.extent - ((k - 1) * inner) in
          let rep_pat = repeat pattern ~stride_words:stride ~count in
          let rec loop j acc =
            if j >= k - 1
            then acc
            else loop (j + 1) (union acc (shift rep_pat ~words:(j * inner)))
          in
          let acc = loop 0 empty in
          let last_rep =
            if tail_len >= pattern.extent
            then rep_pat
            else (
              let last = clip_range pattern ~first:0 ~stop:tail_len in
              repeat last ~stride_words:stride ~count)
          in
          union acc (shift last_rep ~words:((k - 1) * inner)))
        else if ((count - 1) * stride) + pattern.extent <= inner
        then (
          let tail_len = t.extent - ((k - 1) * inner) in
          let rep_pat = repeat pattern ~stride_words:stride ~count in
          if tail_len >= pattern.extent
          then repeat rep_pat ~stride_words:inner ~count:k
          else (
            let body = repeat rep_pat ~stride_words:inner ~count:(k - 1) in
            let last = clip_range pattern ~first:0 ~stop:tail_len in
            let last_rep = repeat last ~stride_words:stride ~count in
            union body (shift last_rep ~words:((k - 1) * inner))))
        else if count >= p && p <= t.extent / stride
        then (
          let ramp_len = (p - 1) * stride in
          let suffix_start = ((count - p) * stride) + t.extent in
          let prefix, suffix =
            if p <= 64
            then (
              let prefix =
                let rec loop j acc =
                  if j >= p - 1
                  then acc
                  else (
                    let piece =
                      clip_range t ~first:0 ~stop:(ramp_len - (j * stride))
                    in
                    loop (j + 1) (union acc (shift piece ~words:(j * stride))))
                in
                loop 0 empty
              in
              let suffix =
                let rec loop u acc =
                  if u >= p - 1
                  then acc
                  else (
                    let piece =
                      clip_range
                        t
                        ~first:(t.extent - ((u + 1) * stride))
                        ~stop:t.extent
                    in
                    loop (u + 1) (union acc piece))
                in
                loop 0 empty
              in
              prefix, suffix)
            else (
              let t_head = clip_range t ~first:0 ~stop:ramp_len in
              let prefix =
                clip_range
                  (repeat t_head ~stride_words:stride ~count:(p - 1))
                  ~first:0
                  ~stop:ramp_len
              in
              let t_tail =
                clip_range t ~first:(t.extent - ramp_len) ~stop:t.extent
              in
              let tail_rep =
                repeat t_tail ~stride_words:stride ~count:(p - 1)
              in
              let suffix =
                clip_range
                  tail_rep
                  ~first:(ramp_len - stride)
                  ~stop:tail_rep.extent
              in
              prefix, suffix)
          in
          let tile = fold_mod pattern ~stride:g in
          assemble_periodic
            ~prefix
            ~tile
            ~suffix
            ~stride:g
            ~mid_start:ramp_len
            ~mid_stop:suffix_start
            ~total_extent)
        else if p <= 64 || count <= 64
        then (
          let branches = Int.min count p in
          let rec loop b acc =
            if b >= branches
            then acc
            else (
              let c_b = ((count - 1 - b) / p) + 1 in
              let piece =
                if c_b = 1
                then t
                else repeat t ~stride_words:(p * stride) ~count:c_b
              in
              loop (b + 1) (union acc (shift piece ~words:(b * stride))))
          in
          loop 0 empty)
        else if (t.extent - 1) / stride <= 64
                && t.extent - stride < count * stride
        then repeat_symbolic_periodic t ~stride ~count ~total_extent
        else if k < count || (k = count && inner > stride)
        then (
          let tail_len = t.extent - ((k - 1) * inner) in
          let rep_pat = repeat pattern ~stride_words:stride ~count in
          if tail_len >= pattern.extent
          then repeat rep_pat ~stride_words:inner ~count:k
          else (
            let body = repeat rep_pat ~stride_words:inner ~count:(k - 1) in
            let last = clip_range pattern ~first:0 ~stop:tail_len in
            let last_rep = repeat last ~stride_words:stride ~count in
            union body (shift last_rep ~words:((k - 1) * inner))))
        else copies_doubling t ~stride ~count)
    else (
      match t.form with
      | Repeat { pattern; stride = inner }
        when stride % inner = 0 && stride - t.extent = inner - pattern.extent ->
        { extent = total_extent; form = t.form }
      | _ -> { extent = total_extent; form = Repeat { pattern = t; stride } }))
;;

module Occupancy = struct
  type bitmap = t

  type t =
    { occupied : slice Int.Map.t
    ; pointers : int
    }

  let empty = { occupied = Int.Map.empty; pointers = 0 }

  let bitmap t =
    if t.pointers = 0
    then all_ones 0
    else { extent = t.pointers; form = Slices t.occupied }
  ;;

  (* Keep a consecutive window of rejected starts per period. Every interval in
     the window repeats until at least [expiry] (exclusive). A full period
     covers all residues, so no start before that common expiry can work.
     Storing windows rather than individual phases also keeps long runs cheap. *)
  module Search = struct
    (* Enclose every word used to prove rejection, with candidate positions
       relative to its start and occupied positions absolute. An outer
       repetition may translate a whole inner proof only within its bounds. *)
    module Support = struct
      type t =
        { x0 : int
        ; x1 : int
        ; y0 : int
        ; y1 : int
        }

      let join a b =
        { x0 = Int.min a.x0 b.x0
        ; x1 = Int.max a.x1 b.x1
        ; y0 = Int.min a.y0 b.y0
        ; y1 = Int.max a.y1 b.y1
        }
      ;;
    end

    module Window = struct
      type t =
        { start : int
        ; stop : int
        ; expiry : int
        ; support : Support.t
        }
    end

    type t =
      { exact : Window.t Int.Map.t
      ; common : (int * Window.t) option
      }

    let empty = { exact = Int.Map.empty; common = None }

    let adjacent (prev : Window.t) offset =
      prev.start <= offset && offset <= prev.stop && offset < prev.expiry
    ;;

    let join (prev : Window.t) (current : Window.t) : Window.t =
      { start = prev.start
      ; stop = Int.max current.stop prev.stop
      ; expiry = Int.min current.expiry prev.expiry
      ; support = Support.join current.support prev.support
      }
    ;;

    let exclude (t : t) ~offset ~period ~stop ~distance ~support =
      let width = stop - offset in
      let expiry = stop + distance in
      if width >= period
      then t, expiry, support
      else if expiry = stop
      then t, stop, support
      else (
        let current : Window.t = { start = offset; stop; expiry; support } in
        let window =
          match Map.find t.exact period with
          | Some prev when adjacent prev offset -> join prev current
          | _ -> current
        in
        (* Adjacent witnesses need not have the same stride. Their union repeats
           at any common multiple until the earliest expiry. Keep the exact
           windows too: an extra witness with a large period should never
           destroy a shorter proof. *)
        let common, mixed =
          match t.common with
          | Some (p, prev) when adjacent prev offset ->
            if prev.stop >= stop
            then p, prev
            else (
              let w = join prev current in
              match View.common_period ~limit:(w.expiry - w.start) p period with
              | Some common -> common, w
              | None -> period, window)
          | _ -> period, window
        in
        let take (best, proof) p (w : Window.t) =
          if w.stop - w.start >= p && w.expiry > best
          then w.expiry, w.support
          else best, proof
        in
        let next, proof =
          take (take (stop, support) period window) common mixed
        in
        ( { exact = Map.set t.exact ~key:period ~data:window
          ; common = Some (common, mixed)
          }
        , next
        , proof ))
    ;;

    let extend ~first ~side ~base (search, best, support) (v : Period.t) =
      let open Support in
      let fits s =
        match side with
        | `Candidate -> s.x0 >= v.lo && s.x1 <= v.hi
        | `Occupied -> s.y0 >= v.lo && s.y1 <= v.hi
      in
      let stop, s = if fits support then best, support else base in
      if not (fits s)
      then search, best, support
      else (
        let available =
          match side with
          | `Candidate -> s.x0 - v.lo
          | `Occupied -> v.hi - s.y1
        in
        let distance = available / v.period * v.period in
        let translated =
          match side with
          | `Candidate -> { s with x0 = s.x0 - distance }
          | `Occupied -> { s with y1 = s.y1 + distance }
        in
        let search, next, proof =
          exclude
            search
            ~offset:first
            ~period:v.period
            ~stop
            ~distance
            ~support:translated
        in
        if next > best then search, next, proof else search, best, support)
    ;;
  end

  (* The disjoint interval map is both the occupancy index and the final pointer
     map. An accepted case fills only the gaps: existing overlaps have just been
     proved identical, including their padding. *)
  let place t ~first ~stop ~bits ~aligned ~search =
    if first < 0
       || stop <= first
       || bits.extent > stop - first
       || ((not aligned) && not (is_empty bits))
    then
      raise_s
        [%message
          "Bitmap.Occupancy.place: invalid footprint"
            (first : int)
            (stop : int)
            ~extent:(bits.extent : int)];
    let add_gap occupied i end_ =
      if i >= end_
      then occupied
      else Map.set occupied ~key:end_ ~data:{ first = i; base = first; bits }
    in
    let finish occupied =
      let pointers =
        if is_empty bits
        then t.pointers
        else Int.max t.pointers (extent first bits.extent)
      in
      Ok { occupied; pointers }
    in
    let rec loop occupied i =
      if i >= stop
      then finish occupied
      else (
        match Map.closest_key t.occupied `Greater_than i with
        | None -> finish (add_gap occupied i stop)
        | Some (end_, s) ->
          let start = Int.max s.first i in
          let limit = Int.min stop end_ in
          let occupied = add_gap occupied i (Int.min start stop) in
          (match
             difference
               bits
               ~a_base:first
               s.bits
               ~b_base:s.base
               ~first:start
               ~stop:limit
           with
           | None -> loop occupied limit
           | Some (j, _, y) ->
             let prev = View.slice y ~first:s.first ~base:s.base ~stop:end_ in
             if not aligned
             then Error (prev.next, search)
             else (
               (* The candidate's constant run to the left and the occupied run
                  to the right conflict for their entire relative sweep. That
                  interval repeats while either run can be translated by a whole
                  period without crossing its own periodic boundary. *)
               let local = j - first in
               let left, xs = witnesses bits local in
               let right, ys = witnesses s.bits (j - s.base) in
               let clip v =
                 View.slice v ~first:s.first ~base:s.base ~stop:end_
               in
               let next = (clip right).next in
               let support : Search.Support.t =
                 { x0 = left.lo; x1 = local + 1; y0 = j; y1 = next }
               in
               let stop = first + (local - left.lo) + (next - j) in
               let extend = Search.extend ~first ~base:(stop, support) in
               let init =
                 List.fold
                   xs
                   ~init:(search, stop, support)
                   ~f:(extend ~side:`Candidate)
               in
               let search, best, _ =
                 List.fold ys ~init ~f:(fun acc (v : Period.t) ->
                   extend
                     ~side:`Occupied
                     acc
                     { v with
                       lo = Int.max s.first (s.base + v.lo)
                     ; hi = s.base + Int.min (end_ - s.base) v.hi
                     })
               in
               Error (best, search))))
    in
    loop t.occupied first
  ;;
end

let of_runs ~ptrdata_words ~run =
  let stop = extent 0 ptrdata_words in
  let rec loop occupied i =
    if i = stop
    then Occupancy.bitmap occupied
    else (
      let bit, next = run i in
      if next <= i || next > stop
      then
        raise_s [%message "Bitmap.of_runs: invalid run" (i : int) (next : int)];
      if not bit
      then loop occupied next
      else (
        match
          Occupancy.place
            occupied
            ~first:i
            ~stop:next
            ~bits:(all_ones (next - i))
            ~aligned:true
            ~search:Occupancy.Search.empty
        with
        | Ok occupied -> loop occupied next
        | Error _ -> assert false))
  in
  loop Occupancy.empty 0
;;

let of_word_range ~first_word ~last_word ~exclude =
  if first_word < 0
  then
    raise_s
      [%message "Bitmap.of_word_range: negative first_word" (first_word : int)];
  if first_word > last_word
  then empty
  else (
    let stop = extent last_word 1 in
    of_runs ~ptrdata_words:stop ~run:(fun i ->
      if i < first_word
      then false, first_word
      else (
        let v = view exclude i in
        not v.bit, Int.min v.next stop)))
;;

let intersects a b =
  let rec loop i =
    if i >= a.extent || i >= b.extent
    then false
    else (
      let x = view a i
      and y = view b i in
      (x.bit && y.bit)
      || loop
           (Int.max (if x.bit then i else x.next) (if y.bit then i else y.next)))
  in
  loop 0
;;

let fits_inline t ~size_words =
  t.extent <= size_words && size_words <= max_inline_words
;;

let inline_bits t =
  let pd = ptrdata_words t in
  if pd > max_inline_words
  then
    raise_s
      [%message "Bitmap.inline_bits: exceeds 50-bit inline limit" (pd : int)];
  if pd = 0 then 0L else (to_words t).(0)
;;

(* Hash and diagnostics must depend on content rather than segmentation, and
   must remain bounded even for billion-word repeated layouts. *)
let prefix t ~limit =
  let rec loop i left acc =
    if i >= t.extent || left = 0
    then List.rev acc
    else (
      let v = view t i in
      if v.bit then loop (i + 1) (left - 1) (i :: acc) else loop v.next left acc)
  in
  loop 0 limit []
;;

(* A polynomial over every bit, evaluated modulo the native integer width.
   Associativity makes segmentation irrelevant. Exponentiating the affine
   transformation of a period costs log(count), not count applications. *)
module Fingerprint = struct
  type t =
    { scale : int
    ; value : int
    }

  let empty = { scale = 1; value = 0 }

  let append x y =
    { scale = x.scale * y.scale; value = (x.value * y.scale) + y.value }
  ;;

  let rec power x count =
    if count = 0
    then empty
    else if count = 1
    then x
    else (
      let half = power x (count / 2) in
      let both = append half half in
      if count % 2 = 0 then both else append both x)
  ;;

  let of_bitmap bits =
    let rec scan bound stop i acc =
      if i >= stop
      then acc
      else (
        let v = view_below bound bits i in
        let end_ = Int.min stop v.hi in
        let period = Int.min (end_ - i) v.period in
        let count = (end_ - i) / period in
        (* Split the period at the final partial copy. Its prefix can then be
           reused, rather than rehashing the last child at every nesting level. *)
        let split = i + ((end_ - i) % period) in
        let prefix = scan v.period split i empty in
        let block =
          if period = 1
          then { scale = 1_000_003; value = Bool.to_int v.bit }
          else scan v.period (i + period) split prefix
        in
        scan bound stop end_ (append (append acc (power block count)) prefix))
    in
    (scan Int.max_value bits.extent 0 empty).value
  ;;
end

let hash_fold_t state t =
  let state = Int.hash_fold_t state t.extent in
  Int.hash_fold_t state (Fingerprint.of_bitmap t)
;;

let hash t = Ppx_hash_lib.Std.Hash.of_fold hash_fold_t t

let sexp_of_t t =
  let indices = prefix t ~limit:128 in
  if List.is_empty indices || List.last_exn indices = t.extent - 1
  then [%sexp (indices : int list)]
  else
    [%message
      "Bitmap"
        ~ptrdata_words:(t.extent : int)
        ~first_indices:(indices : int list)]
;;
