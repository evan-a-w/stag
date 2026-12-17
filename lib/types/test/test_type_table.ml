open! Import

let table_of tys =
  let builder = Type_table.Builder.create () in
  let roots = List.map tys ~f:(Type_table.Builder.ty builder) in
  roots, Type_table.Builder.finish builder ~fix:(fun _ -> Int.Map.empty)
;;

(* Each type entry of [table] made by a materialiser of its own (so starting
   from it) and written again: the table it is in. *)
let from_each_entry table =
  Array.iteri (Type_table.entries table) ~f:(fun index _ ->
    if Type_table.is_ty table index
    then (
      let materialiser =
        Type_table.Materialiser.create table (Fresh.conservative ())
      in
      let ty = Type_table.Materialiser.ty materialiser index ~rank:0 in
      let roots, again = table_of [ ty ] in
      print_s
        [%message
          ""
            (index : int)
            (roots : int list)
            ~entries:(Type_table.entries again : Type_table.Entry.t array)]))
;;

let linked target_of =
  let fresh = Fresh.conservative () in
  let var = Fresh.var fresh ~rank:0 in
  Type.Var.set_state var (Link (target_of (Type.TVar var)));
  Type.TVar var, fresh
;;

let reads table =
  print_s
    [%sexp
      (Type_table.of_entries (Type_table.entries table) |> Or_error.ignore_m
       : unit Or_error.t)]
;;

(* No type the checker makes: it is written, but no table may have it. *)
let%expect_test "a cycle through only a tuple" =
  let ty, _ = linked (fun self -> TTuple [ Type.int; self ]) in
  let roots, table = table_of [ ty ] in
  print_s [%message (roots : int list) (table : Type_table.t)];
  reads table;
  [%expect
    {|
    ((roots (1)) (table ((entries ((Con int ()) (Tuple (0 1)))))))
    (Error ("Type_table: a cycle through no type constructor" (index 1)))
    |}]
;;

let%expect_test "a cycle through an arrow" =
  let ty, _ = linked (fun self -> Type.arrow Type.int self) in
  let roots, table = table_of [ ty ] in
  print_s [%message (roots : int list) (table : Type_table.t)];
  reads table;
  from_each_entry table;
  [%expect
    {|
    ((roots (1))
     (table
      ((entries
        ((Con int ())
         (Arrow (arg 0) (res 1)
          (arg_mode
           (Fixed
            ((stage Nonportable) (provenance Gc) (locality Global)
             (access Writable) (ownership Owned))))
          (res_mode
           (Fixed
            ((stage Nonportable) (provenance Gc) (locality Global)
             (access Writable) (ownership Owned))))
          (curry
           (Fixed
            ((stage Nonportable) (provenance Gc) (locality Regional)
             (access Writable) (ownership Owned))))))))))
    (Ok ())
    ((index 0) (roots (0)) (entries ((Con int ()))))
    ((index 1) (roots (1))
     (entries
      ((Con int ())
       (Arrow (arg 0) (res 1)
        (arg_mode
         (Fixed
          ((stage Nonportable) (provenance Gc) (locality Global)
           (access Writable) (ownership Owned))))
        (res_mode
         (Fixed
          ((stage Nonportable) (provenance Gc) (locality Global)
           (access Writable) (ownership Owned))))
        (curry
         (Fixed
          ((stage Nonportable) (provenance Gc) (locality Regional)
           (access Writable) (ownership Owned))))))))
    |}]
;;

let%expect_test "a cycle through a record, reached first through a link" =
  let ty, _ =
    linked (fun self ->
      let fresh = Fresh.conservative () in
      let record =
        Fresh.record
          fresh
          (RExtend ("next", Present, Present, None, self, REmpty))
      in
      TTuple [ record; Type.int ])
  in
  let roots, table = table_of [ ty ] in
  print_s [%message (roots : int list) (table : Type_table.t)];
  from_each_entry table;
  [%expect
    {|
    ((roots (2))
     (table
      ((entries
        ((Record 4) Present (Tuple (0 5)) Row_empty
         (Row_extend (label next) (presence 1) (assigned 1) (modes ()) (ty 2)
          (rest 3))
         (Con int ()))))))
    ((index 0) (roots (0))
     (entries
      ((Record 5) Present (Con int ()) (Tuple (0 2)) Row_empty
       (Row_extend (label next) (presence 1) (assigned 1) (modes ()) (ty 3)
        (rest 4)))))
    ((index 2) (roots (2))
     (entries
      ((Record 4) Present (Tuple (0 5)) Row_empty
       (Row_extend (label next) (presence 1) (assigned 1) (modes ()) (ty 2)
        (rest 3))
       (Con int ()))))
    ((index 5) (roots (0)) (entries ((Con int ()))))
    |}]
;;

let%expect_test "malformed tables are errors" =
  List.iter
    [ [| Type_table.Entry.Tuple [ 1 ] |]
    ; [| Tuple [ 1 ]; Row_empty |]
    ; [| Record 0 |]
    ; [| Tuple [ 0 ] |]
    ; [| Record 1
       ; Row_extend
           { label = "a"
           ; presence = 2
           ; assigned = 2
           ; modes = None
           ; ty = 0
           ; rest = 1
           }
       ; Present
      |]
    ]
    ~f:(fun entries ->
      print_s
        [%sexp
          (Type_table.of_entries entries |> Or_error.ignore_m : unit Or_error.t)]);
  [%expect
    {|
    (Error ("Type_table: no such entry" (index 0) (child 1)))
    (Error
     ("Type_table: an entry of another kind" (index 0) (child 1) (kind Row)
      (expected Ty)))
    (Error
     ("Type_table: an entry of another kind" (index 0) (child 0) (kind Ty)
      (expected Row)))
    (Error ("Type_table: a cycle through no type constructor" (index 0)))
    (Error ("Type_table: a cycle through no type constructor" (index 1)))
    |}]
;;
