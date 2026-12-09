let () =
  print_string
    (Stag_code_wire_tags.Code_wire_tags.C_header.to_string
       ~intrinsics:
         (Core.List.map Stag_ir.Intrinsic.all ~f:(fun intrinsic ->
            Sexplib0.Sexp.to_string (Stag_ir.Intrinsic.sexp_of_t intrinsic))))
;;
