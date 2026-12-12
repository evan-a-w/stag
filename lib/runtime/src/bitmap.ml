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

let union a b =
  if is_empty a
  then b
  else if is_empty b || phys_equal a b
  then a
  else (
    let left, right = if a.extent <= b.extent then a, b else b, a in
    let r = slices right in
    let form =
      if left.extent <= (snd (Map.min_elt_exn r)).first
      then (
        let l = slices left in
        let big, small = if Map.length l >= Map.length r then l, r else r, l in
        Slices
          (Map.fold small ~init:big ~f:(fun ~key ~data acc ->
             Map.set acc ~key ~data)))
      else disjunction a b
    in
    { extent = right.extent; form })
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
