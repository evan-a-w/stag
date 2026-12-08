open! Import

(* Per parameter, whether it is stored by value. *)
let builtins =
  Canonical_name.Map.of_alist_exn
    [ Type.ptr_name, [ false; false ]
    ; Type.box_name, [ false ]
    ; Type.array_name, [ false ]
    ; (* A byte offset. *)
      Type.offset_name, [ false; false; false ]
    ; (* A handle to a type's description. *)
      Type.stag_type_name, [ false ]
    ]
;;

let stored_parameters name =
  Map.find builtins name
  |> Option.map ~f:(fun stored ->
    List.filter_mapi stored ~f:(fun index stored -> Option.some_if stored index)
    |> Int.Set.of_list)
;;
