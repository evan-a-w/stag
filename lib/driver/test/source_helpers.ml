open! Import

type t =
  { driver : Driver.t
  ; prelude : Syntax.Program.t
  }

let file = "t.stag"

let limits =
  { Limits.fuel = Some 1_000_000; max_depth = Some 10_000; time_limit = None }
;;

let typechecker () =
  let stamps = Stamp_counter.create () in
  let interpreter = Interpreter.create Treewalk.interpreter ~stamps in
  Interpreter.set_limits interpreter limits;
  Typecheck.create ~stamps ~interpreter ()
;;

let prelude =
  {|let add (x : int) (y : int) : int = x
let eq (x : int) (y : int) : bool = true
let cond (c : bool) x y = cond c y x; x
let id x = x
|}
;;

(* Every program parsed from source is also checked to round trip through
   [Printer], which is silent unless it does not. Only at one width, and not for
   long sources (eg. the deep nesting of [test_limits]), to keep tests fast. *)
let round_trip ~source program =
  if String.length source <= 10_000
  then Round_trip.program ~widths:[ 80 ] program
;;

let parse ?(file = file) source =
  let result = Parser.program ~file source in
  Result.iter result ~f:(round_trip ~source);
  result
;;

let parse_exn ?file source =
  match parse ?file source with
  | Ok program -> program
  | Error error -> raise_s [%sexp (Parser.Error.to_string error : string)]
;;

let prelude_program = lazy (parse_exn ~file:"prelude.stag" prelude)
let prelude_if prelude = if prelude then force prelude_program else []
let program ?(prelude = true) source = prelude_if prelude @ parse_exn source
let driver t = t.driver
let checked t = Driver.checked t.driver

let typecheck_program
  ?(limits = limits)
  ?compile_time_c_calls
  ?(prelude = true)
  program
  =
  let prelude = prelude_if prelude in
  match
    Driver.check
      ~interpreter:Treewalk.interpreter
      ~limits
      ?compile_time_c_calls
      (prelude @ program)
  with
  | Error error ->
    List.iter (error : Typecheck.Failed.t).errors ~f:(fun error ->
      print_s [%sexp (error : Typecheck_error.t)]);
    None
  | Ok driver -> Some { driver; prelude }
;;

let typecheck ?limits ?compile_time_c_calls ?prelude source =
  match parse source with
  | Error error ->
    print_endline (Parser.Error.to_string error);
    None
  | Ok program ->
    typecheck_program ?limits ?compile_time_c_calls ?prelude program
;;

let check_files ?(limits = limits) files =
  let parse (path, contents) =
    let%map.Result (toplevel : Syntax.Toplevel.t) =
      Source_file.parse { path; contents }
    in
    (match toplevel.txt with
     | Module (_, toplevels) -> round_trip ~source:contents toplevels
     | _ -> ());
    Driver.Module_group.File toplevel
  in
  let result =
    let%bind.Result modules =
      List.map files ~f:parse
      |> Result.all
      |> Result.map_error ~f:(fun error -> [ Driver.Error.Source error ])
    in
    Driver.check_modules ~interpreter:Treewalk.interpreter ~limits modules
    |> Result.map_error
         ~f:(fun ({ errors; partial = _ } : Typecheck.Failed.t) ->
           List.map errors ~f:(fun error -> Driver.Error.Typecheck error))
  in
  match result with
  | Error error ->
    List.iter error ~f:(fun error -> print_s [%sexp (error : Driver.Error.t)]);
    None
  | Ok driver -> Some { driver; prelude = [] }
;;

(* Toplevels get stamps in program order, from 0, so the test prelude's come
   first. The real prelude's are named within it. *)
let is_prelude t (ident : Typed.Toplevel_ident.t) =
  Typed.Toplevel_ident.stamp ident < List.length t.prelude
  ||
  match (Typed.Toplevel_ident.name ident).module_.root with
  | Prelude -> true
  | Program | Self _ | Local _ -> false
;;

let members t =
  List.concat_map (checked t).program.sccs ~f:(fun scc -> scc.members)
  |> List.filter ~f:(fun (member : Typed.Toplevel.t) ->
    not (is_prelude t member.ident))
;;

let print_signature t =
  print_string
    (Signature.to_string_hum
       (List.drop (checked t).signature (List.length t.prelude)))
;;

let print_bodies ?only t =
  List.iter (members t) ~f:(fun { ident; body; _ } ->
    if Option.for_all only ~f:(fun only ->
         List.mem
           (List.map only ~f:Canonical_form.canonical_name)
           (Typed.Toplevel_ident.name ident)
           ~equal:Canonical_name.equal)
    then print_s [%sexp (ident : Typed.Toplevel_ident.t), (body : Typed.Expr.t)])
;;

let print_values t =
  List.iter (members t) ~f:(fun { ident; _ } ->
    match Interpreter.find_toplevel (Driver.interpreter t.driver) ~ident with
    | Ok value ->
      print_s
        [%sexp
          (Toplevel (Typed.Toplevel_ident.name ident) : Value_name.t)
          , (value : Interpreter.Value.t)]
    | Error _ -> ())
;;

let eval_and_print_values ?(limits = limits) t =
  let result = Driver.eval ~limits t.driver in
  print_values t;
  match result with
  | Ok () -> ()
  | Error error -> print_s [%sexp (error : Error.t)]
;;

(* With those of the code of toplevel splices, which they evaluated. *)
let rec locals (body : Typed.Expr.t) =
  let splices = ref [] in
  let rec go (expr : Typed.Expr.t) =
    (match expr.desc with
     | Toplevel_splice { code; _ } -> splices := code :: !splices
     | _ -> ());
    Typed.Expr.iter_children expr ~f:(fun _ child -> go child)
  in
  go body;
  Hash_set.to_list (Typed.Expr.locals body) @ List.concat_map !splices ~f:locals
;;

let program_infos ~bodies (sccs : Typed.Scc.t list) =
  let members = List.concat_map sccs ~f:(fun scc -> scc.members) in
  let binders =
    List.concat_map members ~f:(fun member ->
      Typed.Toplevel_ident.to_ident member.ident
      ::
      (match member.kind with
       | Function args -> Nonempty_list.to_list args
       | Value | Mut -> []))
    @ List.concat_map
        (List.map members ~f:(fun member -> member.body) @ bodies)
        ~f:locals
  in
  List.filter_map binders ~f:(fun ident ->
    Option.map (Typed.Ident.find_info ident) ~f:(fun info -> ident, info))
  |> Typed.Ident.Map.of_alist_reduce ~f:(fun first _ -> first)
;;

let print_typed ?(idents = false) t =
  let program = (checked t).program in
  List.iter program.sccs ~f:(fun (scc : Typed.Scc.t) ->
    if not
         (List.for_all scc.members ~f:(fun member -> is_prelude t member.ident))
    then print_s [%sexp (scc : Typed.Scc.t)]);
  if idents
  then (
    let own =
      List.filter program.sccs ~f:(fun (scc : Typed.Scc.t) ->
        not
          (List.for_all scc.members ~f:(fun member -> is_prelude t member.ident)))
    in
    print_s
      [%sexp
        (program_infos
           ~bodies:
             (List.map program.expect_tests ~f:(fun test -> test.body)
              @ List.map program.benches ~f:(fun bench -> bench.body))
           own
         |> Map.map
              ~f:
                (fun
                  { Typed.Ident_info.ty; level; mode = _; polymorphic = _ } ->
                Type.to_string_hum ty, level)
         : (string * int) Typed.Ident.Map.t)])
;;

let print_run ?limits ?(bodies = []) ?(eval = true) t =
  print_signature t;
  print_bodies ~only:bodies t;
  print_endline "-- evaluated at compile time";
  print_values t;
  if eval
  then (
    print_endline "-- evaluated";
    eval_and_print_values ?limits t)
;;

let check ?limits ?prelude source =
  Option.iter (typecheck ?limits ?prelude source) ~f:print_signature
;;

let check_program ?limits ?prelude program =
  Option.iter (typecheck_program ?limits ?prelude program) ~f:print_signature
;;

let run ?limits ?compile_time_c_calls ?prelude ?bodies ?eval source =
  Option.iter
    (typecheck ?limits ?compile_time_c_calls ?prelude source)
    ~f:(print_run ?limits ?bodies ?eval)
;;

let run_program ?limits ?prelude ?bodies ?eval program =
  Option.iter
    (typecheck_program ?limits ?prelude program)
    ~f:(print_run ?limits ?bodies ?eval)
;;
