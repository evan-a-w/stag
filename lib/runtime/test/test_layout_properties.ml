open! Import
open Layout_helpers

(* Random shapes, laid out in the single-base mixed layout; random values of
   them, written into a flat byte-array memory model (initially random garbage)
   by their layout, unions by [Layout.write_plan], and read back. Writing checks
   each place is in bounds, that no two parts of a value share memory (including
   discriminants), that scalar bytes NEVER touch any pointer word in
   [ptr_bitmap], that pointer words NEVER lie outside [ptr_bitmap], and that
   every pointer word in [ptr_bitmap] is written or nulled before GC sees it. *)

module Value = struct
  type t =
    | Scalar of int
    | Ptr of int
    | Struct of t list
    | Union of int * t
    | Array of t list
  [@@deriving sexp_of, equal]
end

let ranged random (s : Shape.Scalar.t) =
  let bits = Int.min 62 (8 * Shape.Scalar.bytes s) in
  let top = (1 lsl bits) - 1 in
  match Random.State.int random 3 with
  | 0 -> scalar s ~valid:(0, Random.State.int random 3)
  | 1 ->
    let min = Random.State.int random (Int.min top 1000) in
    scalar s ~valid:(min, min + Random.State.int random 1000)
  | _ -> scalar s ~valid:(top - Random.State.int random 1000, top)
;;

let rec gen_shape random ~depth : Shape.t =
  let leaf () : Shape.t =
    match Random.State.int random 10 with
    | 0 -> ptr
    | 1 -> code
    | 2 -> scalar I8 ~valid:(0, Random.State.int random 3)
    | 3 ->
      let min = Random.State.int random 100 in
      scalar I8 ~valid:(min, min + Random.State.int random 100)
    | 4 ->
      if Random.State.bool random
      then scalar I32 ~valid:(0, 0x10FFFF)
      else
        (* Its niche, from near the top, wraps round to 0. *)
        scalar
          I8
          ~valid:
            (10 + Random.State.int random 50, 252 + Random.State.int random 3)
    | 5 ->
      ranged
        random
        (List.random_element_exn
           ~random_state:random
           [ Shape.Scalar.I16; I32; I64 ])
    | _ ->
      scalar
        (List.random_element_exn
           ~random_state:random
           [ Shape.Scalar.I8; I16; I32; I64; F32; F64 ])
  in
  let children n =
    List.init n ~f:(fun _ -> gen_shape random ~depth:(depth - 1))
  in
  let repr () : Shape.Repr.t =
    if Random.State.int random 6 = 0 then C else Default
  in
  if depth = 0
  then leaf ()
  else (
    match Random.State.int random 10 with
    | 0 | 1 | 2 -> leaf ()
    | 3 | 4 ->
      Struct { repr = repr (); fields = children (Random.State.int random 4) }
    | 5 | 6 | 7 ->
      Union { repr = repr (); cases = children (Random.State.int random 5) }
    | 8 when Random.State.bool random ->
      union
        (leaf () :: List.init (1 + Random.State.int random 4) ~f:(fun _ -> unit))
    | 8 ->
      enum
        (1
         + Random.State.int random (if Random.State.bool random then 4 else 300)
        )
    | _ ->
      Array
        { elt = gen_shape random ~depth:(depth - 1)
        ; length = Random.State.int random 3
        })
;;

let scalar_bytes (scalar : Shape.Scalar.t) = Shape.Scalar.bytes scalar

let gen_scalar random (scalar : Shape.Scalar.t) ~valid =
  match valid, scalar with
  | Some (min, max), _ ->
    (match Random.State.int random 4 with
     | 0 -> min
     | 1 -> max
     | _ -> min + Random.State.int random (Int.min (max - min + 1) (1 lsl 30)))
  | None, Code -> 4096 + Random.State.int random 1_000_000
  | None, _ ->
    let bits = Int.min 30 (8 * scalar_bytes scalar) in
    (match Random.State.int random 4 with
     | 0 -> 0
     | 1 -> (1 lsl bits) - 1
     | _ -> Random.State.int random (1 lsl bits))
;;

let rec gen_value random (shape : Shape.t) : Value.t option =
  match shape with
  | Scalar { scalar; valid } -> Some (Scalar (gen_scalar random scalar ~valid))
  | Ptr -> Some (Ptr (4096 + (8 * Random.State.int random 1_000_000)))
  | Struct { fields; _ } ->
    Option.all (List.map fields ~f:(gen_value random))
    |> Option.map ~f:(fun v -> Value.Struct v)
  | Array { elt; length } ->
    Option.all (List.init length ~f:(fun _ -> gen_value random elt))
    |> Option.map ~f:(fun v -> Value.Array v)
  | Union { cases; _ } ->
    let inhabited =
      List.filter_mapi cases ~f:(fun i case ->
        Option.map (gen_value random case) ~f:(fun v -> Value.Union (i, v)))
    in
    List.random_element ~random_state:random inhabited
;;

module Memory_model = struct
  module Ptr_slot = struct
    type t =
      | Garbage
      | Nulled
      | Written of string
  end

  type t =
    { bytes : int array
    ; byte_owner : string option array
    ; ptr_bitmap : Bitmap.t
    ; ptr_slots : Ptr_slot.t array
    }

  let create random layout =
    let total_bytes = Layout.bytes layout in
    let total_words = (total_bytes + 7) / 8 in
    { bytes = Array.init total_bytes ~f:(fun _ -> Random.State.int random 256)
    ; byte_owner = Array.create ~len:total_bytes None
    ; ptr_bitmap = Layout.ptr_bitmap layout
    ; ptr_slots = Array.create ~len:total_words Ptr_slot.Garbage
    }
  ;;

  let write t (leaf : Layout.Leaf.t) value ~owner =
    match leaf with
    | Scalar { offset; scalar } ->
      for i = 0 to scalar_bytes scalar - 1 do
        let byte = offset + i in
        if byte >= Array.length t.bytes
        then raise_s [%message "scalar out of bounds" owner (byte : int)];
        if Bitmap.mem t.ptr_bitmap (byte / 8)
        then
          raise_s
            [%message "scalar write overlaps pointer word!" owner (byte : int)];
        (match t.byte_owner.(byte) with
         | Some with_ -> raise_s [%message "overlap" owner with_]
         | None -> ());
        t.bytes.(byte) <- (value lsr (8 * i)) land 0xff;
        t.byte_owner.(byte) <- Some owner
      done
    | Ptr { offset } ->
      if offset % 8 <> 0 || offset + 8 > Array.length t.bytes
      then raise_s [%message "ptr out of bounds/unaligned" owner (offset : int)];
      let w = offset / 8 in
      if not (Bitmap.mem t.ptr_bitmap w)
      then raise_s [%message "ptr write outside ptr_bitmap!" owner (w : int)];
      (match t.ptr_slots.(w) with
       | Written with_ -> raise_s [%message "ptr overlap" owner with_]
       | Garbage | Nulled -> ());
      for i = 0 to 7 do
        let byte = offset + i in
        (match t.byte_owner.(byte) with
         | Some with_ -> raise_s [%message "ptr byte overlap" owner with_]
         | None -> ());
        t.bytes.(byte) <- (value lsr (8 * i)) land 0xff;
        t.byte_owner.(byte) <- Some owner
      done;
      t.ptr_slots.(w) <- Written owner
  ;;

  let zero_ptrs t ~ptr_offsets ~owner =
    List.iter ptr_offsets ~f:(fun offset ->
      if offset % 8 <> 0 || offset + 8 > Array.length t.bytes
      then raise_s [%message "zero_ptrs out of bounds" owner (offset : int)];
      let w = offset / 8 in
      if not (Bitmap.mem t.ptr_bitmap w)
      then raise_s [%message "zero_ptrs outside ptr_bitmap" owner (w : int)];
      (match t.ptr_slots.(w) with
       | Written with_ -> raise_s [%message "zeroed a written ptr" owner with_]
       | Garbage | Nulled -> ());
      for i = 0 to 7 do
        t.bytes.(offset + i) <- 0
      done;
      t.ptr_slots.(w) <- Nulled)
  ;;

  (* Every pointer word in [ptr_bitmap] was written or nulled, never garbage! *)
  let check_no_garbage t =
    Bitmap.iter_set t.ptr_bitmap ~f:(fun w ->
      match t.ptr_slots.(w) with
      | Garbage -> raise_s [%message "garbage pointer word" (w : int)]
      | Nulled | Written _ -> ())
  ;;

  let read t (leaf : Layout.Leaf.t) =
    let offset = Layout.Leaf.offset leaf in
    let n = Layout.Leaf.bytes leaf in
    List.init n ~f:(fun i -> t.bytes.(offset + i) lsl (8 * i))
    |> List.fold ~init:0 ~f:( lor )
  ;;
end

let shift_leaf leaf ~offset =
  match (leaf : Layout.Leaf.t) with
  | Scalar { offset = o; scalar } ->
    Layout.Leaf.Scalar { offset = o + offset; scalar }
  | Ptr { offset = o } -> Ptr { offset = o + offset }
;;

let wrap leaf v =
  let n = Layout.Leaf.bytes leaf in
  if n >= 8 then v else v land ((1 lsl (8 * n)) - 1)
;;

let rec encode memory root (shape : Shape.t) (value : Value.t) path =
  let at = Layout.place root path in
  let owner = path_to_string path in
  match shape, value with
  | Scalar { scalar; _ }, Scalar v ->
    Memory_model.write memory (Scalar { offset = at.offset; scalar }) v ~owner
  | Ptr, Ptr v ->
    Memory_model.write memory (Ptr { offset = at.offset }) v ~owner
  | Struct { fields; _ }, Struct values ->
    List.iteri (List.zip_exn fields values) ~f:(fun i (field, value) ->
      encode memory root field value (path @ [ Field i ]))
  | Array { elt; _ }, Array values ->
    List.iteri values ~f:(fun i value ->
      encode memory root elt value (path @ [ Index i ]))
  | Union { cases; _ }, Union (case, value) ->
    let plan = Layout.write_plan root path ~case in
    Memory_model.zero_ptrs memory ~ptr_offsets:plan.ptr_offsets ~owner;
    encode memory root (List.nth_exn cases case) value (path @ [ Case case ]);
    Option.iter plan.discriminant ~f:(fun (leaf, v) ->
      Memory_model.write memory leaf v ~owner:(owner ^ " discriminant"))
  | _ -> raise_s [%message "value of another shape" (value : Value.t)]
;;

let rec decode memory root (shape : Shape.t) path : Value.t =
  let at = Layout.place root path in
  match shape with
  | Scalar { scalar; _ } ->
    Scalar (Memory_model.read memory (Scalar { offset = at.offset; scalar }))
  | Ptr -> Ptr (Memory_model.read memory (Ptr { offset = at.offset }))
  | Struct { fields; _ } ->
    Struct
      (List.mapi fields ~f:(fun i field ->
         decode memory root field (path @ [ Field i ])))
  | Array { elt; length } ->
    Array
      (List.init length ~f:(fun i ->
         decode memory root elt (path @ [ Index i ])))
  | Union { cases; _ } ->
    let case =
      match Option.value_exn (Layout.discriminant at.layout) with
      | Uninhabited -> raise_s [%message "decoded an uninhabited value"]
      | Single { case } -> case
      | Tag leaf -> Memory_model.read memory (shift_leaf leaf ~offset:at.offset)
      | Niche { leaf; untagged; first; last; start } ->
        let k =
          wrap
            leaf
            (Memory_model.read memory (shift_leaf leaf ~offset:at.offset)
             - start)
        in
        if k >= 0 && k <= last - first && first + k <> untagged
        then first + k
        else untagged
    in
    Union
      (case, decode memory root (List.nth_exn cases case) (path @ [ Case case ]))
;;

let check_niche memory layout =
  Option.iter (Layout.niche layout) ~f:(fun { leaf; start; available } ->
    let k = wrap leaf (Memory_model.read memory leaf - start) in
    if k >= 0 && k < available
    then raise_s [%message "a valid value in the niche" (k : int)])
;;

(* Every place of every path of [shape] lies within [root], aligned, and its
   pointer words match [root]'s bitmap (so whole-value [memcpy] of any part
   never clobbers a pointer word with scalar/padding bytes). *)
let rec check_bounds root (shape : Shape.t) path =
  let at = Layout.place root path in
  let align = Layout.align at.layout in
  let bytes = Layout.bytes at.layout in
  let fits =
    at.offset >= 0
    && at.offset + bytes <= Layout.bytes root
    && bytes % align = 0
    && at.offset % align = 0
    && Layout.align root % align = 0
    && ((not (Layout.has_ptrs at.layout)) || align >= 8)
    && Layout.ptrdata at.layout <= bytes
    && Layout.address_offset root path >= 0
  in
  if not fits then raise_s [%message "out of bounds" (path : Layout.Path.t)];
  if bytes > 0
  then (
    let first_w = at.offset / 8 in
    let last_w = (at.offset + bytes - 1) / 8 in
    let sub_ptrs =
      if Layout.has_ptrs at.layout
      then Bitmap.shift (Layout.ptr_bitmap at.layout) ~words:first_w
      else Bitmap.empty
    in
    let root_ptrs = Layout.ptr_bitmap root in
    for w = first_w to last_w do
      if Bool.(Bitmap.mem sub_ptrs w <> Bitmap.mem root_ptrs w)
      then
        raise_s
          [%message
            "bitmap mismatch between sub-layout and root"
              (path : Layout.Path.t)
              (w : int)]
    done);
  match shape with
  | Scalar _ | Ptr -> ()
  | Struct { fields; _ } ->
    List.iteri fields ~f:(fun i field ->
      check_bounds root field (path @ [ Field i ]))
  | Union { cases; _ } ->
    List.iteri cases ~f:(fun i case ->
      check_bounds root case (path @ [ Case i ]))
  | Array { elt; length } ->
    List.init length ~f:Fn.id
    |> List.iter ~f:(fun i -> check_bounds root elt (path @ [ Index i ]))
;;

let rec count_discriminants root (shape : Shape.t) path counts =
  match shape with
  | Scalar _ | Ptr -> ()
  | Struct { fields; _ } ->
    List.iteri fields ~f:(fun i field ->
      count_discriminants
        root
        field
        (path @ [ Layout.Path.Step.Field i ])
        counts)
  | Array { elt; length } ->
    if length > 0 then count_discriminants root elt (path @ [ Index 0 ]) counts
  | Union { repr; cases } ->
    let kind =
      match
        ( repr
        , Option.value_exn (Layout.discriminant (Layout.place root path).layout)
        )
      with
      | _, Uninhabited -> "uninhabited"
      | _, Single _ -> "single"
      | C, Tag _ -> "repr C tag"
      | _, Tag _ -> "tag"
      | _, Niche { leaf = Scalar _ as leaf; first; last; start; _ } ->
        let n = Layout.Leaf.bytes leaf in
        if n < 8 && start + last - first >= 1 lsl (8 * n)
        then "wrapping scalar niche"
        else "scalar niche"
      | _, Niche { leaf = Ptr _; _ } -> "ptr niche"
    in
    Hashtbl.incr counts kind;
    List.iteri cases ~f:(fun i case ->
      count_discriminants root case (path @ [ Case i ]) counts)
;;

let%expect_test "random shapes: in bounds, bitmap-sound, no overlap, round trip"
  =
  let random = Random.State.make [| 42 |] in
  let shapes = ref 0 in
  let values = ref 0 in
  let errors = String.Table.create () in
  let unions = String.Table.create () in
  for _ = 1 to 3000 do
    let shape = gen_shape random ~depth:(1 + Random.State.int random 4) in
    match Layout.of_shape shape with
    | Error error ->
      let error = Error.to_string_hum error in
      if String.is_substring error ~substring:"repr C union with no cases"
      then Hashtbl.incr errors "repr C union with no cases"
      else if String.is_substring
                error
                ~substring:
                  "repr C union has conflicting pointer and scalar fields"
      then
        Hashtbl.incr
          errors
          "repr C union has conflicting pointer and scalar fields"
      else raise_s [%message (error : string)]
    | Ok layout ->
      incr shapes;
      check_bounds layout shape [];
      count_discriminants layout shape [] unions;
      for _ = 1 to 10 do
        match gen_value random shape with
        | None -> ()
        | Some value ->
          incr values;
          let memory = Memory_model.create random layout in
          (match
             encode memory layout shape value [];
             Memory_model.check_no_garbage memory;
             check_niche memory layout;
             decode memory layout shape []
           with
           | decoded ->
             if not (Value.equal value decoded)
             then
               raise_s
                 [%message
                   "round trip"
                     (shape : Shape.t)
                     (value : Value.t)
                     (decoded : Value.t)]
           | exception exn ->
             raise_s
               [%message "" (shape : Shape.t) (value : Value.t) (exn : exn)])
      done
  done;
  print_s
    [%message
      (shapes : int ref)
        (values : int ref)
        (errors : int String.Table.t)
        (unions : int String.Table.t)];
  [%expect
    {|
    ((shapes 2859) (values 26910)
     (errors
      (("repr C union has conflicting pointer and scalar fields" 57)
       ("repr C union with no cases" 84)))
     (unions
      (("ptr niche" 180) ("repr C tag" 209) ("scalar niche" 703) (single 391)
       (tag 657) (uninhabited 299) ("wrapping scalar niche" 12))))
    |}]
;;

let%expect_test "random blocks: fixed and array headers match layouts" =
  let rt = Rt.create () in
  let random = Random.State.make [| 7 |] in
  let fixed_count = ref 0 in
  let array_count = ref 0 in
  let kinds = String.Table.create () in
  let gen_layout () =
    match
      Layout.of_shape (gen_shape random ~depth:(Random.State.int random 3))
    with
    | Ok layout -> Some layout
    | Error _ -> None
  in
  for _ = 1 to 2000 do
    match gen_layout () with
    | None -> ()
    | Some elt ->
      (* Fixed block *)
      let fb = Block.fixed elt in
      let fh =
        Block.header
          fb
          ~length:0
          ~alloc_type_desc:(Rt.alloc_type_desc rt)
          ~alloc_array_desc:(Rt.alloc_array_desc rt)
          Unmarked
      in
      incr fixed_count;
      let fkind =
        "fixed:" ^ Sexp.to_string [%sexp (Header.kind fh : Header.Kind.t)]
      in
      Hashtbl.incr kinds fkind;
      let expected_words = (Layout.bytes elt + 7) / 8 in
      if Header.size_words fh <> expected_words
      then
        raise_s
          [%message
            "fixed size_words mismatch"
              (elt : Layout.t)
              (fh : Header.t)
              (expected_words : int)];
      (* Array block *)
      let ab = Block.array elt in
      let length = Random.State.int random 20 in
      let ah =
        Block.header
          ab
          ~length
          ~alloc_type_desc:(Rt.alloc_type_desc rt)
          ~alloc_array_desc:(Rt.alloc_array_desc rt)
          Unmarked
      in
      incr array_count;
      let akind =
        "array:"
        ^ Sexp.to_string [%sexp (Header.kind ah : Header.Kind.t)]
        ^ if Block.has_capacity_word ab then "+cap" else ""
      in
      Hashtbl.incr kinds akind;
      if not (Block.has_capacity_word ab)
      then
        if Block.length ab ah <> length
        then
          raise_s
            [%message
              "array length round-trip mismatch"
                (elt : Layout.t)
                (length : int)
                (ah : Header.t)]
  done;
  Rt.destroy rt;
  print_s
    [%message
      (fixed_count : int ref)
        (array_count : int ref)
        (kinds : int String.Table.t)];
  [%expect
    {|
    ((fixed_count 1955) (array_count 1955)
     (kinds
      ((array:Bytes 1546) (array:Bytes+cap 190) (array:Desc_array+cap 90)
       (array:Ptr_only 129) (fixed:Bytes 1736) (fixed:Inline_bitmap 90)
       (fixed:Ptr_only 129))))
    |}]
;;

let%expect_test "uninhabited zero-size union cases do not inflate alignment" =
  let never8 : Shape.t =
    Struct
      { repr = Default
      ; fields =
          [ Array { elt = Scalar { scalar = I64; valid = None }; length = 0 }
          ; Union { repr = Default; cases = [] }
          ]
      }
  in
  let i8 : Shape.t = Scalar { scalar = I8; valid = None } in
  let bool_ : Shape.t = Scalar { scalar = I8; valid = Some (0, 1) } in
  let unit_ : Shape.t = Struct { repr = Default; fields = [] } in
  let check_union name cases =
    let shape : Shape.t = Union { repr = Default; cases } in
    let layout = Or_error.ok_exn (Layout.of_shape shape) in
    check_bounds layout shape [];
    printf
      "%s: bytes=%d align=%d inhabited=%b\n"
      name
      (Layout.bytes layout)
      (Layout.align layout)
      (Layout.inhabited layout)
  in
  check_union "Union [I8; never8]" [ i8; never8 ];
  check_union "Union [I8; I8; never8]" [ i8; i8; never8 ];
  check_union "Union [Bool; Unit; never8]" [ bool_; unit_; never8 ];
  check_union "Union [never8]" [ never8 ];
  [%expect
    {|
    Union [I8; never8]: bytes=1 align=1 inhabited=true
    Union [I8; I8; never8]: bytes=2 align=1 inhabited=true
    Union [Bool; Unit; never8]: bytes=1 align=1 inhabited=true
    Union [never8]: bytes=0 align=1 inhabited=false
    |}]
;;
