open! Import
open Layout_helpers

module Result_layout = struct
  type t =
    { offsets : int array
    ; bytes : int
    ; align : int
    ; ptrdata : int
    ; pointers : int list
    }
  [@@deriving equal, sexp_of]
end

(* Try every aligned offset, including padding in the case footprint. A reserved
   leaf excludes bytes; pointer status constrains entire words, even at the
   ends. *)
let naive cases ~minimum ~reserved ~untagged =
  let first = Layout.Leaf.offset reserved in
  let stop = first + Layout.Leaf.bytes reserved in
  (* Even placing each case in fresh words fits. *)
  let len =
    Array.fold cases ~init:1 ~f:(fun n case ->
      n + ((Layout.bytes case + 7) / 8))
  in
  let words = Array.create ~len None in
  let record case offset =
    let bitmap = Layout.ptr_bitmap case in
    for i = 0 to Layout.bytes case - 1 do
      words.((offset + i) / 8) <- Some (Bitmap.mem bitmap (i / 8))
    done
  in
  Option.iter untagged ~f:(fun i -> record cases.(i) 0);
  let offsets =
    Array.mapi cases ~f:(fun i case ->
      if Option.equal Int.equal untagged (Some i)
      then 0
      else (
        let bitmap = Layout.ptr_bitmap case in
        let fits offset =
          let ok = ref true in
          for j = 0 to Layout.bytes case - 1 do
            let byte = offset + j in
            if first <= byte && byte < stop then ok := false;
            Option.iter
              words.(byte / 8)
              ~f:(fun ptr ->
                if not (Bool.equal ptr (Bitmap.mem bitmap (j / 8)))
                then ok := false)
          done;
          !ok
        in
        let offset = ref minimum in
        while not (fits !offset) do
          offset := !offset + Layout.align case
        done;
        record case !offset;
        !offset))
  in
  let align =
    Array.fold cases ~init:(Layout.Leaf.bytes reserved) ~f:(fun n case ->
      Int.max n (Layout.align case))
  in
  let extent =
    Array.foldi cases ~init:stop ~f:(fun i n case ->
      Int.max n (offsets.(i) + Layout.bytes case))
  in
  let pointers =
    Array.filter_mapi words ~f:(fun i -> function
      | Some true -> Some i
      | Some false | None -> None)
    |> Array.to_list
  in
  let ptrdata = List.fold pointers ~init:0 ~f:(fun _ i -> (i + 1) * 8) in
  { Result_layout.offsets
  ; bytes = (extent + align - 1) / align * align
  ; align
  ; ptrdata
  ; pointers
  }
;;

(* Test placement given the chosen encoding, not the policy for choosing between
   equally good niches. Get the reservation from the standalone case. *)
let check ?host_index ~c shapes =
  let shape = if c then c_union shapes else union shapes in
  let cases = Array.of_list_map shapes ~f:layout in
  let minimum =
    if c && Array.exists cases ~f:(fun case -> Layout.align case = 8)
    then 8
    else if c
    then 4
    else 0
  in
  if c
  then (
    let reserved = Layout.Leaf.Scalar { offset = 0; scalar = I32 } in
    let expected = naive cases ~minimum ~reserved ~untagged:None in
    let conflicts =
      Array.existsi cases ~f:(fun i case ->
        Layout.bytes case > 0 && expected.offsets.(i) <> minimum)
    in
    match Layout.of_shape shape with
    | Error err ->
      let msg = Error.to_string_hum err in
      if not
           (conflicts
            && String.is_substring
                 msg
                 ~substring:
                   "repr C union has conflicting pointer and scalar fields")
      then
        raise_s
          [%message
            "unexpected repr C union error"
              (shape : Shape.t)
              (conflicts : bool)
              (err : Error.t)]
    | Ok root ->
      if conflicts
      then
        raise_s
          [%message
            "expected repr C union conflict rejection"
              (shape : Shape.t)
              (expected : Result_layout.t)];
      let actual =
        { Result_layout.offsets =
            Array.mapi cases ~f:(fun i _ ->
              (Layout.place root [ Case i ]).offset)
        ; bytes = Layout.bytes root
        ; align = Layout.align root
        ; ptrdata = Layout.ptrdata root
        ; pointers = Bitmap.to_word_indices (Layout.ptr_bitmap root)
        }
      in
      if not (Result_layout.equal expected actual)
      then
        raise_s
          [%message
            "repr C union placement"
              (shape : Shape.t)
              (expected : Result_layout.t)
              (actual : Result_layout.t)])
  else (
    let root = layout shape in
    let discriminant = Option.value_exn (Layout.discriminant root) in
    let reserved, untagged =
      match discriminant with
      | Tag leaf when Option.is_none host_index ->
        let expected = Layout.Leaf.Scalar { offset = 0; scalar = I8 } in
        [%test_eq: Layout.Leaf.t] expected leaf;
        expected, None
      | Niche { untagged; leaf; _ } ->
        Option.iter host_index ~f:(fun i -> [%test_eq: int] i untagged);
        let expected =
          (Option.value_exn (Layout.niche cases.(untagged))).leaf
        in
        [%test_eq: Layout.Leaf.t] expected leaf;
        expected, Some untagged
      | _ ->
        raise_s
          [%message
            "unexpected encoding"
              (shape : Shape.t)
              (discriminant : Layout.Discriminant.t)]
    in
    let expected = naive cases ~minimum ~reserved ~untagged in
    let actual =
      { Result_layout.offsets =
          Array.mapi cases ~f:(fun i _ -> (Layout.place root [ Case i ]).offset)
      ; bytes = Layout.bytes root
      ; align = Layout.align root
      ; ptrdata = Layout.ptrdata root
      ; pointers = Bitmap.to_word_indices (Layout.ptr_bitmap root)
      }
    in
    if not (Result_layout.equal expected actual)
    then
      raise_s
        [%message
          "union placement"
            (shape : Shape.t)
            (discriminant : Layout.Discriminant.t)
            (expected : Result_layout.t)
            (actual : Result_layout.t)])
;;

let patterns =
  List.concat_map [ 1; 2; 3 ] ~f:(fun length ->
    List.init (1 lsl length) ~f:(fun mask ->
      struct_
        (List.init length ~f:(fun i ->
           if mask land (1 lsl i) = 0 then i64 else ptr))))
;;

let%test_unit "containment and partial overlaps: all ordered triples of 1-3 \
               word maps"
  =
  List.iter patterns ~f:(fun a ->
    List.iter patterns ~f:(fun b ->
      List.iter patterns ~f:(fun c -> check ~c:true [ a; b; c ])))
;;

let tails = List.init 17 ~f:(fun i -> array i8 ~length:(i + 1)) @ [ i16; i32 ]

let%test_unit "scalar tails before and after mixed cases" =
  List.iter patterns ~f:(fun words ->
    List.iter tails ~f:(fun tail ->
      List.iter [ true; false ] ~f:(fun c ->
        check ~c [ words; tail; ptr ];
        check ~c [ tail; words; ptr ])))
;;

let%test_unit "reservations inside a case placed before its peers" =
  (* Each tail fits within the host, whereas adding a tag grows it. *)
  let hosts =
    [ struct_ [ i64; ptr; i64; i64; i64 ]
    ; struct_ [ i32; scalar I32 ~valid:(0, 1); i64; i64; i64; ptr ]
    ]
  in
  List.iter hosts ~f:(fun host ->
    List.iter tails ~f:(fun a ->
      List.iter tails ~f:(fun b -> check ~host_index:1 ~c:false [ a; host; b ])))
;;

let%test_unit "periodic case searches across an interior niche" =
  (* The final copy guarantees a fit without growing the host. When the prefix
     conflicts, even a scalar-compatible overlap must avoid the reserved high
     half of the next word. *)
  List.iter patterns ~f:(fun prefix ->
    List.iter patterns ~f:(fun pattern ->
      let candidate = array pattern ~length:4 in
      let host =
        struct_
          [ array prefix ~length:8; i32; scalar I32 ~valid:(0, 1); candidate ]
      in
      check ~host_index:1 ~c:false [ candidate; host ]))
;;

module Occupancy = Bitmap.Occupancy

(* Generate the reference words directly from the mask, never by asking the
   compressed bitmap for its bits. Include the final stride and extra padding. *)
let periodic_maps =
  List.concat_map [ 1; 2; 3; 4 ] ~f:(fun stride ->
    List.init (1 lsl stride) ~f:(fun mask ->
      let count = 5 in
      let pattern = Bitmap.of_words [| Int64.of_int mask |] in
      let bits = Bitmap.repeat pattern ~stride_words:stride ~count in
      let dense =
        Array.init
          ((count * stride) + 2)
          ~f:(fun i ->
            i < count * stride && mask land (1 lsl (i % stride)) <> 0)
      in
      bits, dense))
;;

let add_region used ~base (bits, dense) ~clip =
  let put used first stop bits =
    match
      Occupancy.place
        used
        ~first
        ~stop
        ~bits
        ~aligned:true
        ~search:Occupancy.Search.empty
    with
    | Ok used -> used
    | Error _ -> failwith "compatible occupancy rejected"
  in
  (* Pre-fill a word so that the following insertion leaves two slices of the
     same repetition, with neither slice boundary necessarily in phase. *)
  let used =
    match clip with
    | Some i ->
      put
        used
        (base + i)
        (base + i + 1)
        (if dense.(i) then Bitmap.single 0 else Bitmap.empty)
    | None -> used
  in
  put used base (base + Array.length dense) bits
;;

let check_skips
  ?first_fit
  used
  occupied
  ~start
  ~align
  ~bytes
  ~bits
  ~candidate
  ~reserved
  =
  let at i =
    if i < 2 || i >= Array.length occupied + 2
    then None
    else Some occupied.(i - 2)
  in
  let fits off =
    let ok = ref true in
    for j = 0 to bytes - 1 do
      let byte = off + j in
      if reserved <= byte && byte < reserved + 3 then ok := false;
      match at (byte / 8) with
      | Some ptr when not (Bool.equal ptr candidate.(j / 8)) -> ok := false
      | _ -> ()
    done;
    !ok
  in
  let expected = ref start in
  while not (fits !expected) do
    expected := !expected + align
  done;
  Option.iter first_fit ~f:(fun word -> [%test_eq: int] (word * 8) !expected);
  let fail off =
    raise_s
      [%message
        "incorrect first fit"
          (off : int)
          (!expected : int)
          (occupied : bool array)
          (candidate : bool array)
          (bytes : int)
          (start : int)
          (reserved : int)]
  in
  let rec retry off search =
    if off > !expected then fail off;
    if off < reserved + 3 && off + bytes > reserved
    then retry (off + align) search
    else (
      let first = off / 8 in
      match
        Occupancy.place
          used
          ~first
          ~stop:((off + bytes + 7) / 8)
          ~bits
          ~aligned:(off % 8 = 0)
          ~search
      with
      | Error (next, search) ->
        if next <= first then fail off;
        retry (next * 8) search
      | Ok result ->
        if off <> !expected then fail off;
        let union =
          List.init
            (Int.max
               (Array.length occupied + 2)
               (first + Array.length candidate))
            ~f:Fn.id
          |> List.filter ~f:(fun i ->
            Option.value (at i) ~default:false
            || (i >= first
                && i - first < Array.length candidate
                && candidate.(i - first)))
        in
        [%test_eq: int list]
          union
          (Bitmap.to_word_indices (Occupancy.bitmap result)))
  in
  retry start Occupancy.Search.empty
;;

let%test_unit "occupancy retries never skip the first compatible footprint" =
  List.iter periodic_maps ~f:(fun ((_, occupied) as map) ->
    List.iter [ None; Some 3 ] ~f:(fun clip ->
      let used = add_region Occupancy.empty ~base:2 map ~clip in
      List.iter periodic_maps ~f:(fun (bits, candidate) ->
        (* A three-byte reservation ending at zero excludes nothing. *)
        List.iter
          [ 0, -3; 24, -3; 0, 115 ]
          ~f:(fun (start, reserved) ->
            check_skips
              used
              occupied
              ~start
              ~align:8
              ~bytes:(8 * Array.length candidate)
              ~bits
              ~candidate
              ~reserved));
      List.iter [ 1; 7; 17 ] ~f:(fun start ->
        for bytes = 1 to 17 do
          check_skips
            used
            occupied
            ~start
            ~align:1
            ~bytes
            ~bits:Bitmap.empty
            ~candidate:(Array.create ~len:((bytes + 7) / 8) false)
            ~reserved:35
        done)))
;;

let%test_unit "nested repeats across independently clipped regions" =
  let nested =
    List.concat_map [ 2; 3 ] ~f:(fun stride ->
      List.init stride ~f:(fun phase ->
        let inner =
          Bitmap.repeat (Bitmap.single phase) ~stride_words:stride ~count:3
        in
        let outer = (3 * stride) + 1 in
        let bits = Bitmap.repeat inner ~stride_words:outer ~count:3 in
        let dense =
          Array.init (3 * outer) ~f:(fun i ->
            let j = i % outer in
            j < 3 * stride && j % stride = phase)
        in
        bits, dense))
  in
  List.iter nested ~f:(fun ((_, a) as left) ->
    List.iter nested ~f:(fun ((_, b) as right) ->
      let boundary = 2 + Array.length a in
      let used = add_region Occupancy.empty ~base:2 left ~clip:(Some 5) in
      let used = add_region used ~base:boundary right ~clip:(Some 13) in
      List.iter nested ~f:(fun (bits, candidate) ->
        List.iter
          [ 0; 6; boundary - 4; boundary + 1 ]
          ~f:(fun word ->
            check_skips
              used
              (Array.append a b)
              ~start:(8 * word)
              ~align:8
              ~bytes:(8 * Array.length candidate)
              ~bits
              ~candidate
              ~reserved:(-3)))))
;;

let%test_unit "first legal start at the expiry of the shorter periodic region" =
  (* A scalar followed by [stride - 1] pointers repeats until the trailing
     all-pointer region. A full stride of pointers first fits immediately after
     the final scalar, not at the end of either region. *)
  List.iter [ 2; 3; 5 ] ~f:(fun stride ->
    let length = 7 * stride in
    let pattern = Bitmap.shift (Bitmap.all_ones (stride - 1)) ~words:1 in
    let bits = Bitmap.repeat pattern ~stride_words:stride ~count:7 in
    let a = Array.init length ~f:(fun i -> i % stride <> 0) in
    let b = Array.create ~len:(length + 3) true in
    let used = add_region Occupancy.empty ~base:2 (bits, a) ~clip:None in
    let used =
      add_region
        used
        ~base:(2 + length)
        (Bitmap.all_ones (Array.length b), b)
        ~clip:None
    in
    let first_fit = 2 + length - stride + 1 in
    List.iter
      [ stride; stride + 1 ]
      ~f:(fun n ->
        check_skips
          ~first_fit
          used
          (Array.append a b)
          ~start:16
          ~align:8
          ~bytes:(8 * n)
          ~bits:(Bitmap.all_ones n)
          ~candidate:(Array.create ~len:n true)
          ~reserved:(-3)))
;;

let%test_unit "unequal phase expiries across a change of polarity" =
  (* Every trial straddles the join until the first legal start. Even starts
     disagree on the left and odd starts on the right, so extending both
     exclusions to the later boundary would skip the join itself. *)
  let alternating phase count =
    ( Bitmap.repeat (Bitmap.single phase) ~stride_words:2 ~count
    , Array.init (2 * count) ~f:(fun i -> i % 2 = phase) )
  in
  List.iter [ 0; 1 ] ~f:(fun phase ->
    let ((_, a) as left) = alternating phase 5 in
    let ((_, b) as right) = alternating (1 - phase) 13 in
    let bits, candidate = alternating (1 - phase) 8 in
    let boundary = 2 + Array.length a in
    let used = add_region Occupancy.empty ~base:2 left ~clip:None in
    let used = add_region used ~base:boundary right ~clip:None in
    check_skips
      ~first_fit:boundary
      used
      (Array.append a b)
      ~start:16
      ~align:8
      ~bytes:(8 * Array.length candidate)
      ~bits
      ~candidate
      ~reserved:(-3))
;;

let%test_unit "occupancy rejects invalid footprints before searching" =
  let reject first stop bits ~aligned =
    match
      Or_error.try_with (fun () ->
        Occupancy.place
          Occupancy.empty
          ~first
          ~stop
          ~bits
          ~aligned
          ~search:Occupancy.Search.empty)
    with
    | Error _ -> ()
    | Ok _ ->
      raise_s
        [%message
          "invalid footprint accepted"
            (first : int)
            (stop : int)
            (aligned : bool)]
  in
  reject (-1) 1 Bitmap.empty ~aligned:true;
  reject 2 1 Bitmap.empty ~aligned:true;
  reject 2 2 Bitmap.empty ~aligned:true;
  reject 2 3 (Bitmap.single 1) ~aligned:true;
  reject 2 3 (Bitmap.single 0) ~aligned:false
;;

let%test_unit "overlapping repeats never skip the first compatible footprint" =
  let make_overlapping mask extent stride count =
    let pattern = Bitmap.of_words [| Int64.of_int mask |] in
    let bits = Bitmap.repeat pattern ~stride_words:stride ~count in
    let total = ((count - 1) * stride) + extent in
    let dense = Array.create ~len:(total + 2) false in
    for m = 0 to count - 1 do
      for b = 0 to extent - 1 do
        if mask land (1 lsl b) <> 0 then dense.((m * stride) + b) <- true
      done
    done;
    bits, dense
  in
  let overlapping_maps =
    [ make_overlapping 0b1001 4 2 6
    ; make_overlapping 0b10001 5 3 6
    ; make_overlapping 0b1000011 7 3 6
    ; make_overlapping 0b100001 6 2 2
    ; make_overlapping 0b10001 5 2 5
    ]
  in
  let candidates =
    overlapping_maps
    @ [ ( Bitmap.repeat (Bitmap.single 0) ~stride_words:3 ~count:5
        , Array.init 15 ~f:(fun i -> i % 3 = 0) )
      ; Bitmap.all_ones 3, Array.create ~len:3 true
      ]
  in
  List.iter overlapping_maps ~f:(fun ((_, occupied) as map) ->
    List.iter [ None; Some 3 ] ~f:(fun clip ->
      let used = add_region Occupancy.empty ~base:2 map ~clip in
      List.iter candidates ~f:(fun (bits, candidate) ->
        List.iter [ 0; 24 ] ~f:(fun start ->
          check_skips
            used
            occupied
            ~start
            ~align:8
            ~bytes:(8 * Array.length candidate)
            ~bits
            ~candidate
            ~reserved:(-3)))))
;;
