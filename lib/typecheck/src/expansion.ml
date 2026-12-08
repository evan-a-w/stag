open! Import

module Status = struct
  type t =
    | Up_to_date
    | Stale of { generated : string }
  [@@deriving sexp_of]
end

type t =
  { loc : Loc.t
  ; expansion : Syntax.Toplevel.t list Located.t
  ; status : Status.t
  }
[@@deriving sexp_of]

let status ~written generated ~column ~path =
  let print = Printer.program ~width:(Int.max 1 (78 - column)) in
  let generated =
    List.map generated ~f:(fun toplevel ->
      Decl_paths.map toplevel ~f:(fun namespace ~modules ~locals decl_path ->
        let shortest () = path namespace ~modules ~locals decl_path.txt in
        let path : Syntax.Decl_path.t =
          match decl_path.txt with
          | Path _ | Resolved_module _ -> decl_path.txt
          | Root _ -> Option.value (shortest ()) ~default:decl_path.txt
          | Resolved decl ->
            Option.value_or_thunk (shortest ()) ~default:(fun () ->
              Path
                (Syntax.Path.name
                   (sprintf
                      "<%s>"
                      (Canonical_name.to_string
                         (Canonical_name.public decl.name)))))
        in
        { decl_path with txt = path }))
    |> print
  in
  if String.equal (print written) generated
  then Status.Up_to_date
  else Stale { generated }
;;
