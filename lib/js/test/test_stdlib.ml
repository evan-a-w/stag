open! Import
open Test_helpers

let%expect_test "stdlib Core.List, Core.Map, Core.String" =
  check_same
    {|
let _ =
  (* Core.List *)
  let xs = [1; 2; 3; 4; 5] in
  let doubled = Core.List.map (fun x -> Int.mul x 2) xs in
  let evens = Core.List.filter (fun x -> Int.equal (Int.rem x 4) 0) doubled in
  let sum = Core.List.fold_left (fun acc x -> Int.add acc x) 0 evens in
  print_endline (Int.to_string sum);
  print_endline (Int.to_string (Core.List.length (Core.List.rev doubled)));
  (* Core.Map *)
  let m1 =
    Core.Map.of_list
      Int.compare
      [(3, "three"); (1, "one"); (2, "two"); (4, "four")]
  in
  let m2 = Core.Map.remove Int.compare m1 2 in
  let m3 = Core.Map.add Int.compare m2 5 "five" in
  print_endline (Int.to_string (Core.Map.cardinal m3));
  (match Core.Map.find Int.compare m3 3 with
   | Some s -> print_endline s
   | None -> print_endline "missing");
  (match Core.Map.find Int.compare m3 2 with
   | Some s -> print_endline s
   | None -> print_endline "missing");
  let pairs = Core.Map.to_list m3 in
  Core.List.iter
    (fun p ->
      match p with
      | (k, v) ->
        print_endline (String.append (Int.to_string k) (String.append "=" v)))
    pairs;
  (* Core.String *)
  print_endline (Core.String.concat "-" ["a"; "bb"; "ccc"]);
  print_endline (Int.to_string (Core.String.length "hello"))
|};
  [%expect
    {|
    12
    5
    4
    three
    missing
    1=one
    3=three
    4=four
    5=five
    a-bb-ccc
    5
    |}]
;;

let%expect_test "stdlib Core.Sexp, Core.Sexp_parser, Core.Sexp_printer, \
                 Core.Lru"
  =
  check_same
    {|
let _ =
  (* Core.Sexp parser + printer roundtrip *)
  let input = "(define (fact n) (if (= n 0) 1 (* n (fact (- n 1)))))" in
  (match Core.Sexp_parser.one input with
   | Error _ -> print_endline "parse_error"
   | Ok sexp ->
     print_endline (Core.Sexp_printer.to_string sexp);
     print_endline (Core.Sexp_printer.to_string_hum sexp));
  (* Core.Lru cache eviction *)
  let cache = Core.Lru.create 2 (fun (a @ local) (b @ local) -> Core.String.compare a b) in
  Core.Lru.add cache "a" 1;
  Core.Lru.add cache "b" 2;
  (* Touch "a" so "b" becomes LRU *)
  let _ = Core.Lru.find cache "a" in
  Core.Lru.add cache "c" 3;
  print_endline (Int.to_string (Core.Lru.length cache));
  let show_opt o =
    match o with
    | None -> "None"
    | Some n -> String.append "Some:" (Int.to_string n)
  in
  print_endline (show_opt (Core.Lru.find cache "a"));
  print_endline (show_opt (Core.Lru.find cache "b"));
  print_endline (show_opt (Core.Lru.find cache "c"))
|};
  [%expect
    {|
    (define(fact n)(if(= n 0)1(* n(fact(- n 1)))))
    (define (fact n) (if (= n 0) 1 (* n (fact (- n 1)))))
    2
    Some:1
    None
    Some:3
    |}]
;;

let%expect_test "implicit keys, worklists and packed words" =
  check_same
    {|
let _ =
  let t : Core.Hashtbl.t[string * int, int] = Core.Hashtbl.create 0 in
  Core.Hashtbl.set t ("a", 3) 9;
  print_endline (Int.to_string (Core.Hashtbl.find_exn t ("a", 3)));
  let w : Core.Worklist.t[string] = Core.Worklist.create () in
  Core.Worklist.enqueue w "parse";
  Core.Worklist.enqueue w "parse";
  print_endline (Int.to_string (Core.Worklist.length w));
  let bits = Core.Bitset.create 65 in
  Core.Bitset.add bits 63;
  Core.Bitset.add bits 64;
  Core.List.iter (fun i -> print_endline (Int.to_string i)) (Core.Bitset.to_list bits)
|};
  [%expect {|
    9
    1
    63
    64
    |}]
;;
