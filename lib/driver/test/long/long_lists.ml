open! Import

let n = 1_000_000

let prelude =
  {|
let sexp_of_ints l = Core.Sexp.sexp_of_list Core.Sexp.sexp_of_int l
let double n = Core.Int.mul n 2
let ok x = Ok x
let odd n = Core.Bool.not (is_even n)
let scramble i = Core.Int.rem (Core.Int.mul i 7919) 100003
let is_even n = Core.Int.equal (Core.Int.rem n 2) 0

let check name l =
  let length = Core.List.length l in
  print_endline
    (Core.String.concat " "
       (Cons (Box.make ( (name, Cons (Box.make ( (Core.Int.to_string length,
        Cons (Box.make ( (Core.Sexp.to_string (sexp_of_ints (Core.List.take 3 l)),
        Cons (Box.make ( (Core.Sexp.to_string (Core.Sexp.sexp_of_option Core.Sexp.sexp_of_int (Core.List.last l)),
        Nil))))))))))))))

let l = Core.List.init LENGTH Core.Int.succ
|}
;;

module Part = struct
  type t =
    | Map
    | Append
    | Sort
    | Sort_two_runs
    | Fold
    | Result
  [@@deriving enumerate, sexp_of]

  let test = function
    | Map ->
      {|
let%expect_test "Map" =
  check "init" l;
  check "map" (Core.List.map double l);
  check "filter" (Core.List.filter is_even l)
|}
    | Append ->
      {|
let%expect_test "Append" =
  check "append" (Core.List.append l l);
  check "concat_map" (Core.List.concat_map Core.List.singleton l)
|}
    | Sort ->
      {|
let%expect_test "Sort" =
  check "sort reversed" (Core.List.sort Core.Int.compare (Core.List.rev l));
  let scrambled = Core.List.init 100000 scramble in
  check "sort scrambled" (Core.List.sort Core.Int.compare scrambled)
|}
    | Sort_two_runs ->
      {|
let%expect_test "Sort_two_runs" =
  let evens_then_odds =
    Core.List.append (Core.List.filter is_even l) (Core.List.filter odd l)
  in
  check "sort two runs" (Core.List.sort Core.Int.compare evens_then_odds)
|}
    | Fold ->
      {|
let%expect_test "Fold" =
  print_endline (Core.Int.to_string (Core.List.fold_right Core.Int.add l 0));
  match Core.List.zip l l with
  | Some pairs -> (
    match Core.List.unzip pairs with
    | (a, _) -> check "zip, unzip" a)
  | None -> print_endline "zip failed"
|}
    | Result ->
      {|
let%expect_test "Result" =
  match Core.Result.all (Core.List.map ok l) with
  | Ok l -> check "Result.all" l
  | Error () -> print_endline "Result.all failed"
|}
  ;;

  let fuel_per_element = function
    | Map -> 200
    | Append -> 260
    | Sort -> 180
    | Sort_two_runs -> 500
    | Fold -> 180
    | Result -> 160
  ;;
end

let toplevel_fuel_per_element = 20

module Message = struct
  type t =
    | Output of string
    | Error of Runtime_error.Report.t
  [@@deriving bin_io]
end

let limits ~fuel_per_element =
  { Limits.fuel = Some (fuel_per_element * n)
  ; max_depth = Some 10_000
  ; time_limit = None
  }
;;

let run () =
  let source =
    String.substr_replace_all
      (prelude ^ String.concat (List.map Part.all ~f:Part.test))
      ~pattern:"LENGTH"
      ~with_:(Int.to_string n)
  in
  let limits_of_toplevel = limits ~fuel_per_element:toplevel_fuel_per_element in
  match
    Driver.check_files
      ~limits:limits_of_toplevel
      ~output:print_string
      [ { Source_file.path = "t.stag"; contents = source } ]
  with
  | Error error ->
    List.iter error ~f:(fun error -> print_s [%sexp (error : Driver.Error.t)])
  | Ok driver ->
    (match Driver.eval ~limits:limits_of_toplevel driver with
     | Error error -> print_s [%sexp (error : Error.t)]
     | Ok () ->
       (* The tests are the parts', in order. *)
       let parts =
         List.zip_exn Part.all (Expect_test_runner.tests driver)
         |> List.mapi ~f:(fun i (part, test) -> i, part, test)
       in
       let messages = Array.of_list_map parts ~f:(fun _ -> Queue.create ()) in
       Worker_pool.run
         ~jobs:3
         (module Message)
         parts
         ~work:(fun (_, part, test) worker ->
           Expect_test_runner.evaluate
             ~limits:(limits ~fuel_per_element:(Part.fuel_per_element part))
             driver
             test
             ~output:(fun output ->
               Worker_pool.Worker.send worker (Output output))
             ~expect:ignore
           |> Result.iter_error ~f:(fun error ->
             Worker_pool.Worker.send worker (Error error)))
         ~on_message:(fun (i, _, _) message ~scratch_dir:_ ->
           Queue.enqueue messages.(i) message)
         ~on_exit:(fun (_, part, _) ending ~output ~scratch_dir:_ ->
           (match ending with
            | Exited (Ok ()) -> ()
            | Exited (Error _) | Timed_out ->
              print_s
                [%message
                  "a part's process failed"
                    (part : Part.t)
                    (ending : Worker_pool.Ending.t)
                    output]);
           [])
         ();
       List.iter parts ~f:(fun (i, part, _) ->
         print_s [%sexp (part : Part.t)];
         Queue.iter messages.(i) ~f:(function
           | Output output -> print_string output
           | Error error -> print_s [%sexp (error : Runtime_error.Report.t)])))
;;
