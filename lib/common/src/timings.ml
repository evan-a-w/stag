open! Import

module Phase = struct
  type t =
    | Parse
    | Module_scope
    | Typecheck
    | Generalize
    | Compile_time
    | Signature
    | Eval
    | Tests
    | Lower
    | Core_ir
    | Llvm
    | Clang
  [@@deriving sexp_of, enumerate, variants]

  let name t = String.lowercase (Sexp.to_string (sexp_of_t t))
end

module Totals = struct
  type t =
    { mutable ns : int
    ; mutable words : int
    ; mutable entries : int
    }

  let create () = { ns = 0; words = 0; entries = 0 }
end

let enabled = ref false

(* Indexed by [Phase.Variants.to_rank], then the rest. *)
let totals =
  Array.init (List.length Phase.all + 1) ~f:(fun _ -> Totals.create ())
;;

let other = List.length Phase.all
let stack = ref []
let since_ns = ref 0
let since_words = ref 0
let now_ns () = Time_ns.to_int_ns_since_epoch (Time_ns.now ())

let allocated_words () =
  Gc.minor_words () + Gc.major_words () - Gc.promoted_words ()
;;

(* Charges what was spent since the last switch to the innermost phase. *)
let switch () =
  let ns = now_ns () in
  let words = allocated_words () in
  let index =
    match !stack with
    | phase :: _ -> Phase.Variants.to_rank phase
    | [] -> other
  in
  let totals = totals.(index) in
  totals.ns <- totals.ns + (ns - !since_ns);
  totals.words <- totals.words + (words - !since_words);
  since_ns := ns;
  since_words := words
;;

let enable () =
  if not !enabled
  then (
    enabled := true;
    since_ns := now_ns ();
    since_words := allocated_words ())
;;

let record phase f =
  if not !enabled
  then f ()
  else (
    switch ();
    let totals = totals.(Phase.Variants.to_rank phase) in
    totals.entries <- totals.entries + 1;
    let outer = !stack in
    stack := phase :: outer;
    Exn.protect ~f ~finally:(fun () ->
      switch ();
      stack := outer))
;;

module Report = struct
  module Row = struct
    type t =
      { name : string
      ; ns : int
      ; words : int
      ; entries : int
      }
  end

  type t = Row.t list

  let current () =
    if !enabled then switch ();
    List.filter_map
      (List.map Phase.all ~f:(fun phase ->
         Phase.name phase, Phase.Variants.to_rank phase)
       @ [ "other", other ])
      ~f:(fun (name, index) ->
        let { Totals.ns; words; entries } = totals.(index) in
        Option.some_if
          (ns > 0 || words > 0 || entries > 0)
          { Row.name; ns; words; entries })
  ;;

  let words_hum words =
    let words = Float.of_int words in
    if Float.( >= ) words 1e9
    then sprintf "%.2fG" (words /. 1e9)
    else if Float.( >= ) words 1e6
    then sprintf "%.1fM" (words /. 1e6)
    else if Float.( >= ) words 1e3
    then sprintf "%.1fk" (words /. 1e3)
    else sprintf "%.0f" words
  ;;

  let to_string_hum t =
    let total_ns = List.sum (module Int) t ~f:(fun row -> row.Row.ns) in
    let total_words = List.sum (module Int) t ~f:(fun row -> row.Row.words) in
    let line name ~ns ~words ~entries =
      sprintf
        "%-13s %9.3fs %6.1f%% %10s %8s\n"
        name
        (Float.of_int ns /. 1e9)
        (100. *. Float.of_int ns /. Float.of_int (Int.max total_ns 1))
        (words_hum words)
        entries
    in
    String.concat
      ((sprintf
          "%-13s %10s %7s %10s %8s\n"
          "phase"
          "time"
          "share"
          "allocated"
          "entries"
        :: List.map t ~f:(fun { name; ns; words; entries } ->
          line name ~ns ~words ~entries:(Int.to_string entries)))
       @ [ line "total" ~ns:total_ns ~words:total_words ~entries:"" ])
  ;;

  let sexp_of_counts t =
    [%sexp
      (List.map t ~f:(fun { Row.name; entries; ns = _; words = _ } ->
         name, entries)
       : (string * int) list)]
  ;;
end

let param =
  let%map.Command timings =
    Command.Param.flag
      "timings"
      Command.Param.no_arg
      ~doc:" print the time and allocation of each phase to stderr at exit"
  in
  if timings
  then (
    enable ();
    Stdlib.at_exit (fun () ->
      try
        Out_channel.output_string
          stderr
          (Report.to_string_hum (Report.current ()));
        Out_channel.flush stderr
      with
      | Sys_error _ -> ()))
;;
