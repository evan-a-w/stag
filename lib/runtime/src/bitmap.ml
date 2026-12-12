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
  | Or of t * t

and slice =
  { first : int
  ; base : int
  ; bits : t
  }

let max_inline_words = 50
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

  let slice t ~base ~first ~stop =
    { t with
      lo = Int.max first (base + t.lo)
    ; hi = Int.min stop (base + Int.min (stop - base) t.hi)
    ; next = base + Int.min (stop - base) t.next
    }
  ;;
end

let rec view t i : View.t =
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
      let part = view pattern index in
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
          (view s.bits (i - s.base))
          ~base:s.base
          ~first:s.first
          ~stop:(Int.min stop t.extent)
    | Or (a, b) ->
      let x = view a i in
      if x.bit
      then View.run true i x.next
      else (
        let y = view b i in
        View.run y.bit i (if y.bit then y.next else Int.min x.next y.next)))
;;

let mem t i = i >= 0 && (view t i).bit

(* Two periodic sequences which agree for p+q consecutive positions agree
   throughout their common periodic interval (Fine-Wilf). This comparison also
   returns the phase information needed to skip rejected placements. *)
let difference a ~a_base b ~b_base ~first ~stop =
  let rec scan i =
    if i >= stop
    then None
    else (
      let a_view = view a (i - a_base)
      and b_view = view b (i - b_base) in
      let end_ =
        Int.min
          stop
          (Int.min
             (a_base + Int.min (stop - a_base) a_view.hi)
             (b_base + Int.min (stop - b_base) b_view.hi))
      in
      let limit = Int.min end_ (i + a_view.period + b_view.period) in
      check i limit end_ a_view b_view)
  and check i limit end_ (x : View.t) (y : View.t) =
    Work.incr work;
    if not (Bool.equal x.bit y.bit)
    then Some (i, x, y)
    else (
      let next =
        Int.min
          (a_base + Int.min (limit - a_base) x.next)
          (b_base + Int.min (limit - b_base) y.next)
      in
      if next >= limit
      then scan end_
      else
        check next limit end_ (view a (next - a_base)) (view b (next - b_base)))
  in
  scan first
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

let union a b =
  if is_empty a
  then b
  else if is_empty b || phys_equal a b
  then a
  else { extent = Int.max a.extent b.extent; form = Or (a, b) }
;;

let repeat t ~stride_words:stride ~count =
  if stride < 0 || count < 0
  then
    raise_s
      [%message "Bitmap.repeat: negative argument" (stride : int) (count : int)];
  if is_empty t || count = 0
  then empty
  else if count = 1 || stride = 0
  then t
  else (
    let extent = extent (Extent.mul (count - 1) stride) t.extent in
    if stride <= t.extent && is_all_ones t ~size_words:t.extent
    then all_ones extent
    else if stride < t.extent
    then (
      (* Overlapping copies are ORed, unlike array elements. *)
      let rec copies n =
        if n = 1
        then t
        else (
          let half = n / 2 in
          let chunk = copies half in
          let both = union chunk (shift chunk ~words:(half * stride)) in
          if n % 2 = 0
          then both
          else union both (shift t ~words:((n - 1) * stride)))
      in
      copies count)
    else (
      match t.form with
      | Repeat { pattern; stride = inner }
        when stride % inner = 0 && stride - t.extent = inner - pattern.extent ->
        { extent; form = t.form }
      | _ -> { extent; form = Repeat { pattern = t; stride } }))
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

  (* A witness rejects not just this offset, but its entire residue class until
     the candidate or occupied periodic span is exhausted. Once all residues are
     covered we can jump to the earliest expiration. *)
  module Search = struct
    type t = int Int.Map.t Int.Map.t

    let empty = Int.Map.empty

    let exclude (t : t) ~offset ~period ~last =
      if last - offset < period
      then t, offset + 1
      else if period = 1
      then t, last + 1
      else (
        let residues =
          Option.value (Map.find t period) ~default:Int.Map.empty
        in
        let residues =
          Map.update residues (offset % period) ~f:(function
            | None -> last
            | Some prev -> Int.max prev last)
        in
        let next =
          if Map.length residues < period
          then offset + 1
          else
            1
            + Map.fold residues ~init:last ~f:(fun ~key:_ ~data acc ->
              Int.min data acc)
        in
        Map.set t ~key:period ~data:residues, Int.max (offset + 1) next)
    ;;
  end

  (* The disjoint interval map is both the occupancy index and the final pointer
     map. An accepted case fills only the gaps: existing overlaps have just been
     proved identical, including their padding. *)
  let place t ~first ~stop ~bits ~aligned ~search =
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
           | Some (j, x, y) ->
             let prev = View.slice y ~first:s.first ~base:s.base ~stop:end_ in
             if not aligned
             then Error (prev.next, search)
             else (
               let search, a =
                 Search.exclude
                   search
                   ~offset:first
                   ~period:x.period
                   ~last:(j - x.lo)
               in
               let search, b =
                 Search.exclude
                   search
                   ~offset:first
                   ~period:y.period
                   ~last:(first + (prev.hi - j) - 1)
               in
               Error (Int.max (first + (prev.next - j)) (Int.max a b), search))))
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

let hash_fold_t state t =
  let state = Int.hash_fold_t state t.extent in
  List.fold (prefix t ~limit:32) ~init:state ~f:Int.hash_fold_t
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
