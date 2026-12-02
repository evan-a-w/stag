open! Import

let dir = "_stag" ^/ "checked"

let checker =
  lazy
    (Option.try_with (fun () ->
       Md5.to_hex (Md5.digest_file_blocking Sys_unix.executable_name))
     |> Option.value ~default:"")
;;

module Key = struct
  type t = string

  let create project (target : Project.Target.t) ~hidden ~(limits : Limits.t) =
    (* A C call at compile time depends on the C libraries the checker resolves
       it in, and on whatever it reads: no key covers them. *)
    let calls_c =
      List.exists
        (Project.closure project target @ [ target ])
        ~f:(fun (target : Project.Target.t) ->
          target.stanza.compile_time_c_calls)
    in
    match Program.prelude_choice project target with
    | Checkout _ -> None
    | Embedded when calls_c -> None
    | Embedded ->
      let root = Project.root project in
      let targets =
        List.map
          (Project.closure project target @ [ target ])
          ~f:(fun (target : Project.Target.t) ->
            let files =
              List.filter target.files ~f:(fun (file : Source_file.t) ->
                not (Set.mem hidden (root ^/ file.path)))
            in
            [%sexp
              { stanza : Stanza.t = target.stanza
              ; files : (string * string) list =
                  List.map files ~f:(fun (file : Source_file.t) ->
                    file.path, file.contents)
              }])
      in
      Some
        (Md5.to_hex
           (Md5.digest_string
              (Sexp.to_string
                 [%sexp
                   { checker : string = force checker
                   ; fuel : int option = limits.fuel
                   ; max_depth : int option = limits.max_depth
                   ; time_limit : Time_ns.Span.t option = limits.time_limit
                   ; targets : Sexp.t list
                   }])))
  ;;
end

let path project target =
  Project.root project ^/ dir ^/ Project.Target.name target
;;

let is_current project target key =
  match In_channel.read_all (path project target) with
  | recorded -> String.equal (String.strip recorded) key
  | exception _ -> false
;;

let record project target key =
  Fs.try_
    ~path:(dir ^/ Project.Target.name target)
    (fun () ->
      Core_unix.mkdir_p (Project.root project ^/ dir);
      Out_channel.write_all (path project target) ~data:(key ^ "\n"))
  |> Result.iter_error ~f:(fun (_ : Diagnostic.t) -> ())
;;
