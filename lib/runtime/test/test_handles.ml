open! Import
module Addr = Memory.Addr

let name_kind =
  Handle_kind.create ~name:"name" String.sexp_of_t ~refs:(fun _ -> [||])
;;

let other_kind =
  Handle_kind.create ~name:"other name" String.sexp_of_t ~refs:(fun _ -> [||])
;;

(* Captured Stag blocks, such as a closure's. *)
let captures_kind =
  Handle_kind.create
    ~name:"captures"
    (fun (_ : Addr.t array) -> Sexp.Atom "<captures>")
    ~refs:Fn.id
;;

(* Code naming other code, as a staged code object naming another. *)
module Code = struct
  type t =
    { name : string
    ; calls : Rt.Handle_ref.t list
    }
  [@@deriving sexp_of]

  let kind =
    Handle_kind.create ~name:"code" sexp_of_t ~refs:(fun t ->
      let calls = Array.of_list t.calls in
      let refs = Array.create ~len:(Array.length calls) (Addr.null ()) in
      for i = 0 to Array.length calls - 1 do
        refs.(i) <- Rt.Handle_ref.addr calls.(i)
      done;
      refs)
  ;;

  (* Breaks [Handle_kind]'s rules: its calls are not kept alive. *)
  let kind_without_refs =
    Handle_kind.create ~name:"code without refs" sexp_of_t ~refs:(fun _ -> [||])
  ;;
end

let create_rt ?config () = Rt.create ?gc_config:config ()
let word block = Int64_u.to_int (Memory.load_64 block)
let store_word block n = Memory.store_64 block (Int64_u.of_int n)

let live rt block =
  (not (Addr.is_null block)) && Addr.equal (Rt.heap_block_start rt block) block
;;

let normalize_addrs s =
  let len = String.length s in
  let buf = Buffer.create len in
  let is_hex c =
    Char.is_digit c
    || (Char.( >= ) c 'a' && Char.( <= ) c 'f')
    || (Char.( >= ) c 'A' && Char.( <= ) c 'F')
  in
  let rec loop i =
    if i >= len
    then ()
    else if i + 2 < len
            && Char.equal s.[i] '0'
            && Char.equal s.[i + 1] 'x'
            && is_hex s.[i + 2]
    then (
      Buffer.add_string buf "<addr>";
      let rec skip j =
        if j < len && is_hex s.[j] then skip (j + 1) else loop j
      in
      skip (i + 2))
    else (
      Buffer.add_char buf s.[i];
      loop (i + 1))
  in
  loop 0;
  Buffer.contents buf
;;

let report rt =
  match Rt.check_invariants rt with
  | Ok () -> print_endline "ok"
  | Error error -> print_endline (normalize_addrs (Error.to_string_hum error))
;;

let scanned rt = Rt.gc_alloc rt (Header.ptr_only ~size_words:1 Unmarked)

let%expect_test "handle reachability and slot reuse" =
  let rt = create_rt () in
  let root = Rt.shadow_push rt ~slots:2 in
  let parent = scanned rt in
  Memory.store_addr root parent;
  let kept = Rt.alloc_handle rt name_kind "kept" in
  Memory.store_addr parent kept;
  let dead = Rt.alloc_handle rt name_kind "dead" in
  (* Rooted until there are no more allocations before the collection. *)
  Memory.store_addr (Addr.add root 8) dead;
  let old_id = word dead in
  Memory.store_addr (Addr.add root 8) (Addr.null ());
  let collect () =
    let stats = Rt.gc_collect rt in
    Rt.check_invariants rt |> ok_exn;
    print_s
      [%message
        ""
          ~marked:(stats.marked_blocks : int)
          ~freed:(stats.freed_blocks : int)
          ~handles:(Rt.handle_count rt : int)]
  in
  collect ();
  print_s
    [%message
      ""
        ~kept:(Rt.get_handle rt name_kind kept : string option)
        ~dead:(Rt.get_handle rt name_kind dead : string option)
        ~other_kind:(Rt.get_handle rt other_kind kept : string option)
        ~interior:(Rt.get_handle rt name_kind (Addr.add kept 1) : string option)];
  let fresh = Rt.alloc_handle rt name_kind "fresh" in
  print_s
    [%message
      ""
        ~reused:(Addr.equal dead fresh : bool)
        ~new_id:(word fresh > old_id : bool)
        ~fresh:(Rt.get_handle rt name_kind fresh : string option)];
  Rt.shadow_pop_frame rt;
  collect ();
  let _ = Rt.alloc_handle rt name_kind "released at destroy" in
  print_s [%sexp (Rt.handle_count rt : int)];
  Rt.destroy rt;
  print_s [%sexp (Rt.handle_count rt : int)];
  [%expect
    {|
    ((marked 2) (freed 1) (handles 1))
    ((kept (kept)) (dead ()) (other_kind ()) (interior ()))
    ((reused true) (new_id true) (fresh (fresh)))
    ((marked 0) (freed 3) (handles 0))
    1
    0
    |}]
;;

let%expect_test "handle allocation may collect" =
  let rt = create_rt ~config:{ space_overhead = 0; min_words = 2 } () in
  let root = Rt.shadow_push rt ~slots:1 in
  let first = Rt.alloc_handle rt name_kind "first" in
  Memory.store_addr root first;
  let second = Rt.alloc_handle rt name_kind "second" in
  print_s
    [%message
      ""
        ~collections:(Rt.gc_collections rt : int)
        ~first:(Rt.get_handle rt name_kind first : string option)
        ~second:(Rt.get_handle rt name_kind second : string option)];
  Rt.shadow_pop_frame rt;
  Rt.destroy rt;
  [%expect {| ((collections 1) (first (first)) (second (second))) |}]
;;

let%expect_test "refs keep their blocks alive, and die with the handle" =
  let rt = create_rt () in
  let root = Rt.shadow_push rt ~slots:1 in
  let capture =
    Rt.gc_alloc rt (Header.inline_bitmap ~size_words:2 ~bitmap:#2L Unmarked)
  in
  store_word capture 42;
  let handle = Rt.alloc_handle rt captures_kind [| capture |] in
  print_s
    [%message
      ""
        ~size_words:(Header.size_words (Header.load handle) : int)
        ~has_ptrs:(Header.has_ptrs (Header.load handle) : bool)
        ~ref_is_capture:
          (Addr.equal (Memory.load_addr (Addr.add handle 8)) capture : bool)];
  (* The handle is the capture's only root. *)
  let collect () =
    let stats = Rt.gc_collect rt in
    Rt.check_invariants rt |> ok_exn;
    print_s
      [%message
        ""
          ~marked:(stats.marked_blocks : int)
          ~freed:(stats.freed_blocks : int)
          ~capture:(live rt capture : bool)
          ~handle:
            (Option.is_some (Rt.get_handle rt captures_kind handle) : bool)]
  in
  Memory.store_addr root handle;
  collect ();
  Rt.shadow_pop_frame rt;
  collect ();
  Rt.destroy rt;
  [%expect
    {|
    ((size_words 2) (has_ptrs true) (ref_is_capture true))
    ((marked 2) (freed 0) (capture true) (handle true))
    ((marked 0) (freed 2) (capture false) (handle false))
    |}]
;;

let%expect_test "alloc_handle roots refs only its payload holds across the \
                 collection it runs"
  =
  let rt = create_rt ~config:{ space_overhead = 0; min_words = 1 } () in
  (* Nothing but the payload refers to [capture]: it would be collected were it
     not rooted across [alloc_handle]. *)
  let capture = scanned rt in
  store_word capture 7;
  let handle = Rt.alloc_handle rt captures_kind [| capture |] in
  let root = Rt.shadow_push rt ~slots:1 in
  Memory.store_addr root handle;
  print_s
    [%message
      ""
        ~collections:(Rt.gc_collections rt : int)
        ~capture:(live rt capture : bool)
        ~word:(word capture : int)];
  let stats = Rt.gc_collect rt in
  report rt;
  print_s [%sexp (stats.marked_blocks : int), (live rt capture : bool)];
  Rt.shadow_pop_frame rt;
  Rt.destroy rt;
  [%expect
    {|
    ((collections 2) (capture true) (word 7))
    ok
    (2 true)
    |}]
;;

let%expect_test "many refs, in a large block" =
  let rt = create_rt () in
  let root = Rt.shadow_push rt ~slots:1 in
  (* 1200 refs -> size_words = 1201 > 1024: genuine large Handle block. *)
  let n = 1200 in
  let ref_roots = Rt.shadow_push rt ~slots:n in
  for i = 0 to n - 1 do
    Memory.store_addr (Addr.add ref_roots (i * 8)) (scanned rt)
  done;
  let refs = Array.create ~len:n (Addr.null ()) in
  for i = 0 to n - 1 do
    refs.(i) <- Memory.load_addr (Addr.add ref_roots (i * 8))
  done;
  let handle = Rt.alloc_handle rt captures_kind refs in
  Rt.shadow_pop_frame rt;
  Memory.store_addr root handle;
  let stats = Rt.gc_collect rt in
  Rt.check_invariants rt |> ok_exn;
  print_s
    [%message
      ""
        ~size_words:(Header.size_words (Header.load handle) : int)
        ~marked:(stats.marked_blocks : int)
        ~marked_words:(stats.marked_words : int)];
  Rt.shadow_pop_frame rt;
  let stats2 = Rt.gc_collect rt in
  Rt.check_invariants rt |> ok_exn;
  print_s
    [%message
      "" ~freed:(stats2.freed_blocks : int) ~handles:(Rt.handle_count rt : int)];
  Rt.destroy rt;
  [%expect
    {|
    ((size_words 1201) (marked 1201) (marked_words 2401))
    ((freed 1201) (handles 0))
    |}]
;;

let%expect_test "a handle named only by another's payload lives as long as it" =
  let rt = create_rt () in
  let root = Rt.shadow_push rt ~slots:1 in
  let callee = Rt.alloc_handle rt Code.kind { name = "callee"; calls = [] } in
  let callee_ref = Rt.handle_ref rt callee in
  let caller =
    Rt.alloc_handle rt Code.kind { name = "caller"; calls = [ callee_ref ] }
  in
  Memory.store_addr root caller;
  let show () =
    let stats = Rt.gc_collect rt in
    report rt;
    print_s
      [%message
        ""
          ~freed:(stats.freed_blocks : int)
          ~caller:(Rt.get_handle rt Code.kind caller : Code.t option)
          ~callee:
            (Rt.get_handle_checked rt Code.kind callee_ref : Code.t option)]
  in
  show ();
  Memory.store_addr root (Addr.null ());
  show ();
  Rt.shadow_pop_frame rt;
  Rt.destroy rt;
  [%expect
    {|
    ok
    ((freed 0) (caller (((name caller) (calls (0)))))
     (callee (((name callee) (calls ())))))
    ok
    ((freed 2) (caller ()) (callee ()))
    |}]
;;

(* A payload naming a handle its kind doesn't count as a ref (which a correct
   kind can't do): once the handle is swept, its slot goes to another handle. A
   bare address then finds the other's payload, but a [Handle_ref.t] nothing. *)
let%expect_test "a stale handle reference" =
  let rt = create_rt () in
  let root = Rt.shadow_push rt ~slots:2 in
  let callee = Rt.alloc_handle rt Code.kind { name = "callee"; calls = [] } in
  (* Rooted until there are no more allocations before the collection. *)
  Memory.store_addr (Addr.add root 8) callee;
  let callee_ref = Rt.handle_ref rt callee in
  let caller =
    Rt.alloc_handle
      rt
      Code.kind_without_refs
      { name = "caller"; calls = [ callee_ref ] }
  in
  Memory.store_addr root caller;
  Memory.store_addr (Addr.add root 8) (Addr.null ());
  let stats = Rt.gc_collect rt in
  report rt;
  let other = Rt.alloc_handle rt Code.kind { name = "other"; calls = [] } in
  print_s
    [%message
      ""
        ~freed:(stats.freed_blocks : int)
        ~reused:(Addr.equal other callee : bool)
        ~by_address:(Rt.get_handle rt Code.kind callee : Code.t option)
        ~checked:(Rt.get_handle_checked rt Code.kind callee_ref : Code.t option)
        ~other:
          (Rt.get_handle_checked rt Code.kind (Rt.handle_ref rt other)
           : Code.t option)];
  Rt.shadow_pop_frame rt;
  Rt.destroy rt;
  [%expect
    {|
    ok
    ((freed 1) (reused true) (by_address (((name other) (calls ()))))
     (checked ()) (other (((name other) (calls ())))))
    |}]
;;

let%expect_test "get_handle_checked of a handle with a corrupt ID" =
  let rt = create_rt () in
  let root = Rt.shadow_push rt ~slots:1 in
  let handle = Rt.alloc_handle rt name_kind "handle" in
  Memory.store_addr root handle;
  let handle_ref = Rt.handle_ref rt handle in
  let get () =
    print_s
      [%message
        ""
          ~by_addr:(Rt.get_handle rt name_kind handle : string option)
          ~checked:
            (Rt.get_handle_checked rt name_kind handle_ref : string option)]
  in
  get ();
  store_word handle 99;
  get ();
  store_word handle (Rt.Handle_ref.id handle_ref);
  get ();
  Rt.shadow_pop_frame rt;
  Rt.destroy rt;
  [%expect
    {|
    ((by_addr (handle)) (checked (handle)))
    ((by_addr ()) (checked ()))
    ((by_addr (handle)) (checked (handle)))
    |}]
;;

let%expect_test "handle_ref of anything but a handle raises" =
  let rt = create_rt () in
  let root = Rt.shadow_push rt ~slots:1 in
  let block = scanned rt in
  Memory.store_addr root block;
  let handle = Rt.alloc_handle rt name_kind "handle" in
  let raises addr =
    Expect_test_helpers_core.require_does_raise (fun () ->
      Rt.handle_ref rt addr)
  in
  raises block;
  raises (Addr.add handle 8);
  raises (Addr.null ());
  print_s [%sexp (Rt.handle_ref rt handle : Rt.Handle_ref.t)];
  Rt.shadow_pop_frame rt;
  Rt.destroy rt;
  [%expect
    {|
    "Rt.handle_ref: block is not a Handle"
    "Rt.handle_ref: address is not a live block"
    "Rt.handle_ref: address is not a live block"
    0
    |}]
;;

let%expect_test "alloc_handle rejects a ref into the heap but no block" =
  let rt = create_rt () in
  let block = scanned rt in
  let root = Rt.shadow_push rt ~slots:1 in
  Memory.store_addr root block;
  let swept = scanned rt in
  ignore (Rt.gc_collect rt : Rt.Gc_stats.t);
  let alloc_raises payload =
    Expect_test_helpers_core.require_does_raise (fun () ->
      ignore (Addr.is_null (Rt.alloc_handle rt captures_kind payload) : bool))
  in
  alloc_raises [| swept |];
  alloc_raises [| block; Addr.add block (-8) |];
  print_s [%message "" ~handles:(Rt.handle_count rt : int)];
  report rt;
  Rt.shadow_pop_frame rt;
  Rt.destroy rt;
  [%expect
    {|
    ("Rt.alloc_handle: ref points into heap but not a live block" (kind captures))
    ("Rt.alloc_handle: ref points into heap but not a live block" (kind captures))
    (handles 0)
    ok
    |}]
;;

let%expect_test "check_invariants reports refs a handle lacks" =
  let rt = create_rt () in
  let root = Rt.shadow_push rt ~slots:4 in
  let slot i = Addr.add root (i * 8) in
  let first = scanned rt in
  Memory.store_addr (slot 2) first;
  let second = scanned rt in
  Memory.store_addr (slot 3) second;
  let payload = [| first; second |] in
  let handle = Rt.alloc_handle rt captures_kind payload in
  Memory.store_addr (slot 0) handle;
  report rt;
  (* A ref word overwritten, as through a typed block accessor. *)
  let other = scanned rt in
  Memory.store_addr (slot 1) other;
  Memory.store_addr (Addr.add handle 16) other;
  report rt;
  Memory.store_addr (Addr.add handle 16) second;
  report rt;
  (* The payload's Stag pointers changed after creation: [Handle_kind]'s rules
     ask for a Stag block among the refs to be mutated instead. *)
  payload.(0) <- other;
  report rt;
  payload.(0) <- first;
  (* A ref word to no block. *)
  Memory.store_addr (Addr.add handle 8) (Addr.add first (-8));
  report rt;
  Rt.shadow_pop_frame rt;
  Rt.destroy rt;
  [%expect
    {|
    ok
    ("Rt.check_invariants: handle errors"
     (errors
      (("handle payload ref missing from handle block" (id 0) (kind captures)))))
    ok
    ("Rt.check_invariants: handle errors"
     (errors
      (("handle payload ref missing from handle block" (id 0) (kind captures)))))
    heap block[0] word[1]: pointer into heap (<addr>) does not point to an allocated block
    |}]
;;

let%expect_test "metadata consistency" =
  let rt = create_rt () in
  let root = Rt.shadow_push rt ~slots:2 in
  let first = Rt.alloc_handle rt name_kind "first" in
  Memory.store_addr root first;
  let second = Rt.alloc_handle rt name_kind "second" in
  Memory.store_addr (Addr.add root 8) second;
  report rt;
  (* [first] claims [second]'s ID. *)
  store_word first (word second);
  report rt;
  ignore (Rt.gc_collect rt : Rt.Gc_stats.t);
  report rt;
  (* A block that claims to be a handle, with no metadata. *)
  let orphan = scanned rt in
  Header.store orphan (Header.handle ~refs:0);
  store_word orphan 99;
  print_s [%sexp (Header.load orphan : Header.t)];
  report rt;
  Rt.shadow_pop_frame rt;
  Rt.destroy rt;
  [%expect
    {|
    ok
    ("Rt.check_invariants: handle errors"
     (errors
      (("a handle block whose metadata is another's" (id 1))
       ("handle ID mismatch" (id 0) (stored_id 1)))))
    ("Rt.check_invariants: handle errors"
     (errors
      (("a handle block whose metadata is another's" (id 1))
       ("handle ID mismatch" (id 0) (stored_id 1)))))
    (Handle (size_words 1) (color Unmarked))
    ("Rt.check_invariants: handle errors"
     (errors
      (("a handle block whose metadata is another's" (id 1))
       ("a handle block with no metadata" (id 99))
       ("handle blocks and metadata entries of different counts" (blocks 3)
        (entries 2))
       ("handle ID mismatch" (id 0) (stored_id 1)))))
    |}]
;;

let%expect_test "a corrupt ID does not remove another block's metadata, but \
                 leaks its own"
  =
  let rt = create_rt () in
  let root = Rt.shadow_push rt ~slots:2 in
  let doomed = Rt.alloc_handle rt name_kind "doomed" in
  (* Rooted until there are no more allocations before the collection. *)
  Memory.store_addr (Addr.add root 8) doomed;
  let kept = Rt.alloc_handle rt name_kind "kept" in
  Memory.store_addr root kept;
  Memory.store_addr (Addr.add root 8) (Addr.null ());
  (* [doomed] claims [kept]'s ID, and is swept. Its own entry, under the ID it
     had, is never removed. *)
  store_word doomed (word kept);
  let stats = Rt.gc_collect rt in
  print_s
    [%message
      ""
        ~freed:(stats.freed_blocks : int)
        ~handles:(Rt.handle_count rt : int)
        ~kept:(Rt.get_handle rt name_kind kept : string option)];
  report rt;
  Rt.shadow_pop_frame rt;
  Rt.destroy rt;
  [%expect
    {|
    ((freed 1) (handles 2) (kept (kept)))
    ("Rt.check_invariants: handle errors"
     (errors
      (("handle blocks and metadata entries of different counts" (blocks 1)
        (entries 2))
       ("handle table entry is not live in heap" (id 0) (kind name)))))
    |}]
;;

let%expect_test "alloc_handle rejects a ref into the data stack" =
  let rt = create_rt () in
  let alloc_raises payload =
    Expect_test_helpers_core.require_does_raise (fun () ->
      ignore (Addr.is_null (Rt.alloc_handle rt captures_kind payload) : bool))
  in
  let mark = Rt.region_enter rt in
  let local = Rt.region_alloc rt (Header.ptr_only ~size_words:1 Unmarked) in
  alloc_raises [| local |];
  Rt.region_exit rt mark;
  alloc_raises [| Rt.empty_block (); local |];
  print_s [%message "" ~handles:(Rt.handle_count rt : int)];
  report rt;
  Rt.destroy rt;
  [%expect
    {|
    ("Rt.alloc_handle: ref points into data stack" (kind captures))
    ("Rt.alloc_handle: ref points into data stack" (kind captures))
    (handles 0)
    ok
    |}]
;;

let%expect_test "alloc_handle calls refs once" =
  (* An impure [refs], breaking [Handle_kind]'s rules: [[||]], then [x]. *)
  let rt = create_rt () in
  let root = Rt.shadow_push rt ~slots:2 in
  let x = scanned rt in
  Memory.store_addr root x;
  let calls = ref 0 in
  let kind =
    Handle_kind.create ~name:"impure" Unit.sexp_of_t ~refs:(fun () ->
      incr calls;
      if !calls = 1 then [||] else [| x |])
  in
  let handle = Rt.alloc_handle rt kind () in
  Memory.store_addr (Addr.add root 8) handle;
  print_s
    [%message
      ""
        ~calls:(!calls : int)
        ~ref_words:(Header.size_words (Header.load handle) - 1 : int)];
  report rt;
  Rt.shadow_pop_frame rt;
  Rt.destroy rt;
  [%expect
    {|
    ((calls 1) (ref_words 0))
    ("Rt.check_invariants: handle errors"
     (errors
      (("handle payload ref missing from handle block" (id 0) (kind impure)))))
    |}]
;;

let%expect_test "alloc_handle rejects refs that collect the referenced block" =
  let rt = create_rt () in
  (* Keep a sibling on the same page rooted so collecting frees [x] without
     returning its page to the arena free list. *)
  let sibling = scanned rt in
  let root = Rt.shadow_push rt ~slots:1 in
  Memory.store_addr root sibling;
  let x = scanned rt in
  let collected = ref false in
  let kind =
    Handle_kind.create ~name:"collecting" Unit.sexp_of_t ~refs:(fun () ->
      if not !collected
      then (
        collected := true;
        ignore (Rt.gc_collect rt : Rt.Gc_stats.t));
      [| x |])
  in
  Expect_test_helpers_core.require_does_raise (fun () ->
    ignore (Addr.is_null (Rt.alloc_handle rt kind ()) : bool));
  print_s
    [%message "" ~handles:(Rt.handle_count rt : int) ~x_live:(live rt x : bool)];
  report rt;
  Rt.shadow_pop_frame rt;
  Rt.destroy rt;
  [%expect
    {|
    ("Rt.alloc_handle: refs collected" (kind collecting))
    ((handles 0) (x_live false))
    ok
    |}]
;;

let%expect_test "alloc_handle rejects refs that destroy the runtime" =
  let rt = create_rt () in
  let kind =
    Handle_kind.create ~name:"destroying" Unit.sexp_of_t ~refs:(fun () ->
      Rt.destroy rt;
      [||])
  in
  Expect_test_helpers_core.require_does_raise (fun () ->
    ignore (Addr.is_null (Rt.alloc_handle rt kind ()) : bool));
  print_s
    [%message
      ""
        ~destroyed:(Rt.is_destroyed rt : bool)
        ~handles:(Rt.handle_count rt : int)];
  [%expect
    {|
    ("Rt: destroyed" (name alloc_handle))
    ((destroyed true) (handles 0))
    |}]
;;

let%expect_test "alloc rejects handle headers" =
  let rt = create_rt () in
  let handle = Header.handle ~refs:0 in
  Expect_test_helpers_core.require_does_raise (fun () ->
    ignore (Addr.is_null (Rt.gc_alloc rt handle) : bool));
  Expect_test_helpers_core.require_does_raise (fun () ->
    ignore (Addr.is_null (Rt.region_alloc rt handle) : bool));
  Expect_test_helpers_core.require_does_raise (fun () ->
    ignore (Addr.is_null (Rt.static_alloc rt handle) : bool));
  print_s [%message "" ~handles:(Rt.handle_count rt : int)];
  report rt;
  Rt.destroy rt;
  [%expect
    {|
    ("Rt.gc_alloc: use Rt.alloc_handle" (
      header (
        Handle
        (size_words 1)
        (color      Unmarked))))
    ("Rt.region_alloc: a Handle header" (
      header (
        Handle
        (size_words 1)
        (color      Unmarked))))
    ("Rt.static_alloc: a Handle header" (
      header (
        Handle
        (size_words 1)
        (color      Unmarked))))
    (handles 0)
    ok
    |}]
;;

let%expect_test "a swept handle's payload is given to its kind's on_free" =
  let freed = Queue.create () in
  let kind =
    Handle_kind.create
      ~on_free:(Queue.enqueue freed)
      ~name:"freed"
      String.sexp_of_t
      ~refs:(fun _ -> [||])
  in
  let rt = create_rt () in
  let root = Rt.shadow_push rt ~slots:1 in
  Memory.store_addr root (Rt.alloc_handle rt kind "kept");
  let (_ : Addr.t) = Rt.alloc_handle rt kind "dropped" in
  let collect () =
    let (_ : Rt.Gc_stats.t) = Rt.gc_collect rt in
    print_s [%sexp (Queue.to_list freed : string list)]
  in
  collect ();
  Memory.store_addr root (Addr.null ());
  collect ();
  collect ();
  Rt.shadow_pop_frame rt;
  Rt.destroy rt;
  [%expect {|
    (dropped)
    (dropped kept)
    (dropped kept)
    |}]
;;
