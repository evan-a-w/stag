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
let check ?(require_niche = false) ~c shapes =
  let shape = if c then c_union shapes else union shapes in
  let root = layout shape in
  let cases = Array.of_list_map shapes ~f:layout in
  let minimum =
    if c && Array.exists cases ~f:(fun case -> Layout.align case = 8)
    then 8
    else if c
    then 4
    else 0
  in
  let discriminant = Option.value_exn (Layout.discriminant root) in
  let reserved, untagged =
    match discriminant with
    | Tag leaf when not require_niche ->
      let expected =
        Layout.Leaf.Scalar { offset = 0; scalar = (if c then I32 else I8) }
      in
      [%test_eq: Layout.Leaf.t] expected leaf;
      expected, None
    | Niche { untagged; leaf; _ } when not c ->
      let expected = (Option.value_exn (Layout.niche cases.(untagged))).leaf in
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
          (actual : Result_layout.t)]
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
      List.iter tails ~f:(fun b ->
        check ~require_niche:true ~c:false [ a; host; b ])))
;;
