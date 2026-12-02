(* Each [x.stag] is run as a test, sealed by [x.stagi] if there is one, and the
   [[%%generated]] blocks of each [x.stagi] are diffed against the inferred
   interface, so [dune promote] accepts the corrections of either. *)
let stag_rule ~interfaces file =
  let interface = file ^ "i" in
  Printf.sprintf
    {|(rule
 (deps ../%s%s)
 (action
  (with-stdout-to
   %s.corrected
   (chdir
    ..
    (run %%{bin:stag} test -print-corrected -fuel 100000000 -time-limit 120s -max-depth 100000 %s)))))

(rule
 (alias runtest)
 (action
  (diff ../%s %s.corrected)))
|}
    file
    (if List.mem interface interfaces then " ../" ^ interface else "")
    file
    file
    file
    file
;;

let stagi_rule interface =
  let file = Filename.chop_suffix interface "i" in
  Printf.sprintf
    {|(rule
 (deps ../%s ../%s)
 (action
  (with-stdout-to
   %s.corrected
   (chdir
    ..
    (run %%{bin:stag} print-interface -corrected %s)))))

(rule
 (alias runtest)
 (action
  (diff ../%s %s.corrected)))
|}
    file
    interface
    interface
    file
    interface
    interface
;;

let () =
  let files = Array.to_list Sys.argv |> List.tl |> List.map Filename.basename in
  let interfaces, files =
    List.partition (fun file -> Filename.check_suffix file ".stagi") files
  in
  List.map (stag_rule ~interfaces) files @ List.map stagi_rule interfaces
  |> String.concat "\n"
  |> print_string
;;
