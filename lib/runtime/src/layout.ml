open! Import

let hash_fold_array hash_fold_elt state arr =
  let state = Int.hash_fold_t state (Array.length arr) in
  Array.fold arr ~init:state ~f:hash_fold_elt
;;

module Path = struct
  module Step = struct
    type t =
      | Field of int
      | Case of int
      | Index of int
    [@@deriving sexp_of, compare, equal, hash]
  end

  type t = Step.t list [@@deriving sexp_of, compare, equal, hash]
end

module Leaf = struct
  type t =
    | Scalar of
        { offset : int
        ; scalar : Shape.Scalar.t
        }
    | Ptr of { offset : int }
  [@@deriving sexp_of, compare, equal, hash]

  let offset = function
    | Scalar { offset; _ } | Ptr { offset } -> offset
  ;;

  let bytes = function
    | Scalar { scalar; _ } -> Shape.Scalar.bytes scalar
    | Ptr _ -> 8
  ;;

  let shift t ~offset:by =
    match t with
    | Scalar { offset; scalar } -> Scalar { offset = offset + by; scalar }
    | Ptr { offset } -> Ptr { offset = offset + by }
  ;;
end

(* Values of a leaf of [bytes], modulo 2^(8 * bytes); [None] for 8 bytes, whose
   values ints only cover in part. *)
let modulus bytes = if bytes >= 8 then None else Some (1 lsl (8 * bytes))

let wrap ~bytes v =
  match modulus bytes with
  | None -> v
  | Some m -> ((v % m) + m) % m
;;

module Niche = struct
  type t =
    { leaf : Leaf.t
    ; start : int
    ; available : int
    }
  [@@deriving sexp_of, compare, equal, hash]

  let shift t ~offset = { t with leaf = Leaf.shift t.leaf ~offset }

  let non_pointers leaf =
    { leaf; start = 0; available = Memory.Addr.non_pointer_bound }
  ;;

  (* What is left after taking [count] values. *)
  let take t ~count =
    if t.available = count
    then None
    else
      Some
        { t with
          start = wrap ~bytes:(Leaf.bytes t.leaf) (t.start + count)
        ; available = t.available - count
        }
  ;;

  let available = function
    | None -> 0
    | Some t -> t.available
  ;;
end

module Discriminant = struct
  type t =
    | Uninhabited
    | Single of { case : int }
    | Tag of Leaf.t
    | Niche of
        { leaf : Leaf.t
        ; untagged : int
        ; first : int
        ; last : int
        ; start : int
        }
  [@@deriving sexp_of, compare, equal, hash]
end

type t =
  { bytes : int
  ; align : int
  ; ptr_bitmap : Bitmap.t
  ; inhabited : bool
  ; niche : Niche.t option [@sexp.option]
  ; desc : desc
  }

and desc =
  | Scalar of Shape.Scalar.t
  | Ptr
  | Struct of
      { repr : Shape.Repr.t
      ; places : place array
      }
  | Union of
      { cases : place array
      ; discriminant : Discriminant.t
      }
  | Array of
      { elt : t
      ; length : int
      }

and place =
  { offset : int
  ; layout : t
  }
[@@deriving sexp_of, compare, equal, hash]

module Place = struct
  type nonrec t = place =
    { offset : int
    ; layout : t
    }
  [@@deriving sexp_of, compare, equal, hash]
end

module Element = struct
  type nonrec t =
    { stride : int
    ; layout : t
    }
  [@@deriving sexp_of, compare, equal, hash]
end

module Write_plan = struct
  type t =
    { ptr_offsets : int list
    ; discriminant : (Leaf.t * int) option
    }
  [@@deriving sexp_of, compare, equal, hash]
end

let bytes t = t.bytes
let align t = t.align
let ptr_bitmap t = t.ptr_bitmap
let ptrdata t = Bitmap.ptrdata_words t.ptr_bitmap * 8
let has_ptrs t = not (Bitmap.is_empty t.ptr_bitmap)

let is_ptr_only t =
  t.bytes > 0
  && t.bytes % 8 = 0
  && Bitmap.is_all_ones t.ptr_bitmap ~size_words:(t.bytes / 8)
;;

let inhabited t = t.inhabited

let transmutable a b =
  a.bytes = b.bytes
  && a.align = b.align
  && Bitmap.equal a.ptr_bitmap b.ptr_bitmap
;;

let niche t = t.niche
let at_start layout = { offset = 0; layout }

exception Invalid of Sexp.t

let invalid sexp = raise (Invalid sexp)

let scalar (scalar : Shape.Scalar.t) ~valid =
  let bytes = Shape.Scalar.bytes scalar in
  let leaf = Leaf.Scalar { offset = 0; scalar } in
  let niche : Niche.t option =
    match valid, scalar with
    | None, Code -> Some (Niche.non_pointers leaf)
    | None, _ -> None
    | Some _, Code -> invalid [%message "a valid range on Code"]
    | Some (min, max), _ ->
      let fits =
        match modulus bytes with
        | None -> true
        | Some m -> max < m
      in
      if min < 0 || min > max || not fits
      then
        invalid
          [%message
            "invalid range" (scalar : Shape.Scalar.t) (min : int) (max : int)];
      let available =
        match modulus bytes with
        | Some m -> m - (max - min + 1)
        | None -> Int.max_value
      in
      if available = 0
      then None
      else Some { leaf; start = wrap ~bytes (max + 1); available }
  in
  { bytes
  ; align = bytes
  ; ptr_bitmap = Bitmap.empty
  ; inhabited = true
  ; niche
  ; desc = Scalar scalar
  }
;;

let ptr =
  { bytes = 8
  ; align = 8
  ; ptr_bitmap = Bitmap.single 0
  ; inhabited = true
  ; niche = Some (Niche.non_pointers (Ptr { offset = 0 }))
  ; desc = Ptr
  }
;;

let place_niche { offset; layout } =
  Option.map layout.niche ~f:(Niche.shift ~offset)
;;

(* The first of the largest. *)
let largest_niche places =
  Array.fold places ~init:None ~f:(fun best place ->
    match place_niche place with
    | Some niche when niche.available > Niche.available best -> Some niche
    | _ -> best)
;;

let struct_ (repr : Shape.Repr.t) (fields : t list) =
  let fields = Array.of_list fields in
  let end_ = ref 0 in
  let align = ref 1 in
  let ptr_bitmap = ref Bitmap.empty in
  let places =
    Array.map fields ~f:(fun field ->
      let offset = round_up !end_ ~align:field.align in
      end_ := offset + field.bytes;
      align := Int.max !align field.align;
      if has_ptrs field
      then
        ptr_bitmap
        := Bitmap.union
             !ptr_bitmap
             (Bitmap.shift field.ptr_bitmap ~words:(offset / 8));
      { offset; layout = field })
  in
  { bytes = round_up !end_ ~align:!align
  ; align = !align
  ; ptr_bitmap = !ptr_bitmap
  ; inhabited = Array.for_all fields ~f:(fun field -> field.inhabited)
  ; niche = largest_niche places
  ; desc = Struct { repr; places }
  }
;;

let array elt ~length =
  if length < 0 then invalid [%message "negative array length" (length : int)];
  let ptr_bitmap =
    if length = 0 || not (has_ptrs elt)
    then Bitmap.empty
    else
      Bitmap.repeat elt.ptr_bitmap ~stride_words:(elt.bytes / 8) ~count:length
  in
  { bytes = length * elt.bytes
  ; align = elt.align
  ; ptr_bitmap
  ; inhabited = length = 0 || elt.inhabited
  ; niche = (if length > 0 then elt.niche else None)
  ; desc = Array { elt; length }
  }
;;

(* Non-pointer words (including padding) and pointer words occupied by [layout]
   when placed at [offset]. Treating all non-pointer words inside [layout] as
   scalar-occupied ensures whole-value [memcpy] of a case can never overwrite
   another case's pointer word with padding or scalar bytes. *)
let layout_word_sets (layout : t) ~offset =
  if layout.bytes = 0
  then Bitmap.empty, Bitmap.empty
  else (
    let first_word = offset / 8 in
    let last_word = (offset + layout.bytes - 1) / 8 in
    let ptrs =
      if Bitmap.is_empty layout.ptr_bitmap
      then Bitmap.empty
      else Bitmap.shift layout.ptr_bitmap ~words:first_word
    in
    let scalars = Bitmap.of_word_range ~first_word ~last_word ~exclude:ptrs in
    scalars, ptrs)
;;

let find_case_offset
  (layout : t)
  ~min_offset
  ~reserved_range
  ~used_scalar_words
  ~used_ptr_words
  =
  if layout.bytes = 0
  then min_offset, Bitmap.empty, Bitmap.empty
  else (
    let rec search off =
      let off = round_up off ~align:layout.align in
      match reserved_range with
      | Some (r_start, r_end) when off < r_end && off + layout.bytes > r_start
        -> search r_end
      | _ ->
        let case_scalars, case_ptrs = layout_word_sets layout ~offset:off in
        if (not (Bitmap.intersects case_ptrs used_scalar_words))
           && not (Bitmap.intersects case_scalars used_ptr_words)
        then off, case_scalars, case_ptrs
        else (
          let next_off =
            if layout.align >= 8
            then off + layout.align
            else (
              let w = ref (off / 8) in
              let last_w = (off + layout.bytes - 1) / 8 in
              while !w <= last_w && not (Bitmap.mem used_ptr_words !w) do
                incr w
              done;
              (!w + 1) * 8)
          in
          search next_off)
    in
    search min_offset)
;;

let place_union_cases
  cases
  ~should_place
  ~min_offset
  ~reserved_range
  ~init_scalar_words
  ~init_ptr_words
  =
  let used_scalars = ref init_scalar_words in
  let used_ptrs = ref init_ptr_words in
  let places =
    Array.mapi cases ~f:(fun i layout ->
      if not (should_place i)
      then at_start layout
      else (
        let offset, case_scalars, case_ptrs =
          find_case_offset
            layout
            ~min_offset
            ~reserved_range
            ~used_scalar_words:!used_scalars
            ~used_ptr_words:!used_ptrs
        in
        used_scalars := Bitmap.union !used_scalars case_scalars;
        used_ptrs := Bitmap.union !used_ptrs case_ptrs;
        { offset; layout }))
  in
  places, !used_ptrs
;;

let of_places places ~ptr_bitmap ~discriminant ~min_bytes ~min_align ~niche =
  let end_, align =
    Array.fold
      places
      ~init:(min_bytes, min_align)
      ~f:(fun (end_, align) { offset; layout } ->
        Int.max end_ (offset + layout.bytes), Int.max align layout.align)
  in
  { bytes = round_up end_ ~align
  ; align
  ; ptr_bitmap
  ; inhabited = Array.exists places ~f:(fun place -> place.layout.inhabited)
  ; niche
  ; desc = Union { cases = places; discriminant }
  }
;;

let tag_of_count count : Shape.Scalar.t =
  if count <= 1 lsl 8 then I8 else if count <= 1 lsl 16 then I16 else I32
;;

let tag_niche leaf ~count ~(tag : Shape.Scalar.t) : Niche.t option =
  let available = (1 lsl (8 * Shape.Scalar.bytes tag)) - count in
  if available > 0 then Some { leaf; start = count; available } else None
;;

let tagged cases ~present =
  let count = Array.length cases in
  let tag = tag_of_count count in
  let tag_bytes = Shape.Scalar.bytes tag in
  let leaf = Leaf.Scalar { offset = 0; scalar = tag } in
  let places, ptr_bitmap =
    place_union_cases
      cases
      ~should_place:(fun i -> present.(i))
      ~min_offset:0
      ~reserved_range:(Some (0, tag_bytes))
      ~init_scalar_words:(Bitmap.single 0)
      ~init_ptr_words:Bitmap.empty
  in
  of_places
    places
    ~ptr_bitmap
    ~discriminant:(Tag leaf)
    ~min_bytes:tag_bytes
    ~min_align:tag_bytes
    ~niche:(tag_niche leaf ~count ~tag)
;;

(* As C: a 32-bit tag at offset 0, then cases starting at
   [round_up 4 ~align:max_case_align] (shifting individual cases only when
   needed to keep scalar and pointer words disjoint). *)
let c_tagged cases =
  let count = Array.length cases in
  let tag : Shape.Scalar.t = I32 in
  let tag_bytes = Shape.Scalar.bytes tag in
  let leaf = Leaf.Scalar { offset = 0; scalar = tag } in
  let max_case_align =
    Array.fold cases ~init:1 ~f:(fun acc case -> Int.max acc case.align)
  in
  let min_offset = round_up tag_bytes ~align:max_case_align in
  let places, ptr_bitmap =
    place_union_cases
      cases
      ~should_place:(fun _ -> true)
      ~min_offset
      ~reserved_range:(Some (0, min_offset))
      ~init_scalar_words:(Bitmap.single 0)
      ~init_ptr_words:Bitmap.empty
  in
  of_places
    places
    ~ptr_bitmap
    ~discriminant:(Tag leaf)
    ~min_bytes:tag_bytes
    ~min_align:tag_bytes
    ~niche:(tag_niche leaf ~count ~tag)
;;

(* With [untagged] stored as itself at offset 0, the other present cases as
   values of its niche, placed disjoint from the niche leaf and with disjoint
   pointer/scalar words. *)
let niche_filled_with cases ~present ~untagged =
  let untagged_layout = cases.(untagged) in
  let niche = Option.value_exn untagged_layout.niche in
  let others =
    List.filter
      (List.init (Array.length cases) ~f:Fn.id)
      ~f:(fun i -> present.(i) && i <> untagged)
  in
  let first = List.hd_exn others in
  let last = List.last_exn others in
  let used = last - first + 1 in
  if used > niche.available
  then None
  else (
    let init_scalar_words, init_ptr_words =
      layout_word_sets untagged_layout ~offset:0
    in
    let niche_off = Leaf.offset niche.leaf in
    let niche_end = niche_off + Leaf.bytes niche.leaf in
    let places, ptr_bitmap =
      place_union_cases
        cases
        ~should_place:(fun i -> present.(i) && i <> untagged)
        ~min_offset:0
        ~reserved_range:(Some (niche_off, niche_end))
        ~init_scalar_words
        ~init_ptr_words
    in
    Some
      (of_places
         places
         ~ptr_bitmap
         ~discriminant:
           (Niche
              { leaf = niche.leaf; untagged; first; last; start = niche.start })
         ~min_bytes:0
         ~min_align:1
         ~niche:(Niche.take niche ~count:used)))
;;

let key t = t.bytes, -Niche.available t.niche
let work = Work.create "runtime.layout"

let niche_filled cases ~present =
  Array.foldi cases ~init:None ~f:(fun untagged best case ->
    Work.incr work;
    if not (present.(untagged) && Option.is_some case.niche)
    then best
    else (
      match niche_filled_with cases ~present ~untagged, best with
      | None, _ -> best
      | Some candidate, None -> Some candidate
      | Some candidate, Some prev ->
        if [%compare: int * int] (key candidate) (key prev) < 0
        then Some candidate
        else best))
;;

let rec unplaced_zero_size (t : t) : t =
  let desc =
    match t.desc with
    | Struct { repr; places } ->
      Struct
        { repr
        ; places =
            Array.map places ~f:(fun p ->
              { offset = 0; layout = unplaced_zero_size p.layout })
        }
    | Union { cases; discriminant } ->
      Union
        { cases =
            Array.map cases ~f:(fun p ->
              { offset = 0; layout = unplaced_zero_size p.layout })
        ; discriminant
        }
    | Array { elt; length } ->
      Array
        { elt = (if length = 0 then elt else unplaced_zero_size elt); length }
    | (Scalar _ | Ptr) as d -> d
  in
  { t with align = 1; desc }
;;

let union (repr : Shape.Repr.t) (cases : t list) =
  let cases = Array.of_list cases in
  match repr with
  | C ->
    if Array.is_empty cases then invalid [%message "repr C union with no cases"];
    c_tagged cases
  | Default ->
    let present =
      Array.map cases ~f:(fun case -> case.inhabited || case.bytes > 0)
    in
    let cases =
      Array.mapi cases ~f:(fun i case ->
        if present.(i) then case else unplaced_zero_size case)
    in
    (match
       List.filter
         (List.init (Array.length cases) ~f:Fn.id)
         ~f:(fun i -> present.(i))
     with
     | [] ->
       { bytes = 0
       ; align = 1
       ; ptr_bitmap = Bitmap.empty
       ; inhabited = false
       ; niche = None
       ; desc =
           Union
             { cases = Array.map cases ~f:at_start; discriminant = Uninhabited }
       }
     | [ case ] ->
       let layout = cases.(case) in
       { layout with
         desc =
           Union
             { cases = Array.map cases ~f:at_start
             ; discriminant = Single { case }
             }
       }
     | _ ->
       let tagged = tagged cases ~present in
       (match niche_filled cases ~present with
        | Some niche_filled
          when [%compare: int * int] (key niche_filled) (key tagged) < 0 ->
          niche_filled
        | Some _ | None -> tagged))
;;

let rec of_shape_exn (shape : Shape.t) =
  Work.incr work;
  match shape with
  | Scalar { scalar = s; valid } -> scalar s ~valid
  | Ptr -> ptr
  | Struct { repr; fields } -> struct_ repr (List.map fields ~f:of_shape_exn)
  | Union { repr; cases } -> union repr (List.map cases ~f:of_shape_exn)
  | Array { elt; length } -> array (of_shape_exn elt) ~length
;;

let of_shape shape =
  match of_shape_exn shape with
  | t -> Ok t
  | exception Invalid sexp ->
    Or_error.error_s [%message "Layout.of_shape" ~_:(sexp : Sexp.t)]
;;

let step t (step : Path.Step.t) =
  let out_of_range () =
    raise_s [%message "Layout.place: no such step" (step : Path.Step.t) (t : t)]
  in
  match step, t.desc with
  | Field i, Struct { places; _ } when i >= 0 && i < Array.length places ->
    places.(i)
  | Case i, Union { cases; _ } when i >= 0 && i < Array.length cases ->
    cases.(i)
  | Index i, Array { elt; length } when i >= 0 && i < length ->
    { offset = i * elt.bytes; layout = elt }
  | (Field _ | Case _ | Index _), _ -> out_of_range ()
;;

let place t path =
  List.fold path ~init:(at_start t) ~f:(fun outer s ->
    let inner = step outer.layout s in
    { offset = outer.offset + inner.offset; layout = inner.layout })
;;

let address_offset t path =
  match path with
  | [] -> 0
  | _ :: _ ->
    let { offset; layout } = place t path in
    if layout.bytes = 0 then 0 else offset
;;

let element t : Element.t option =
  match t.desc with
  | Array { elt; _ } -> Some { stride = elt.bytes; layout = elt }
  | Scalar _ | Ptr | Struct _ | Union _ -> None
;;

let discriminant t =
  match t.desc with
  | Union { discriminant; _ } -> Some discriminant
  | Scalar _ | Ptr | Struct _ | Array _ -> None
;;

let write_plan t path ~case : Write_plan.t =
  let at = place t path in
  let fail message =
    raise_s
      [%message
        "Layout.write_plan" message (path : Path.t) (case : int) (t : t)]
  in
  match at.layout.desc with
  | Union { cases; discriminant } ->
    if case < 0 || case >= Array.length cases then fail "no such case";
    let layout = cases.(case).layout in
    if (not layout.inhabited) && layout.bytes = 0
    then fail "a case that is never stored";
    let shift leaf = Leaf.shift leaf ~offset:at.offset in
    let discriminant =
      match discriminant with
      | Uninhabited -> fail "uninhabited"
      | Single { case = only } ->
        if case <> only then fail "a case that is never stored";
        None
      | Tag leaf -> Some (shift leaf, case)
      | Niche { leaf; untagged; first; last; start } ->
        if case = untagged
        then None
        else if case < first || case > last
        then fail "a case that is never stored"
        else
          Some (shift leaf, wrap ~bytes:(Leaf.bytes leaf) (start + case - first))
    in
    let ptr_offsets =
      List.map (Bitmap.to_word_indices at.layout.ptr_bitmap) ~f:(fun w ->
        at.offset + (w * 8))
    in
    { ptr_offsets; discriminant }
  | Scalar _ | Ptr | Struct _ | Array _ -> fail "not a union"
;;
