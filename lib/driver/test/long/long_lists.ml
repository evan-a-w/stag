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
    | Sort_scrambled
    | Fold
    | Result
  [@@deriving enumerate, sexp_of]

  let checks = function
    | Map ->
      {|
let a = check "init" l
let b = check "map" (Core.List.map double l)
let e = check "filter" (Core.List.filter is_even l)
|}
    | Append ->
      {|
let f = check "append" (Core.List.append l l)
let g = check "concat_map" (Core.List.concat_map Core.List.singleton l)
|}
    | Sort ->
      {|
let h = check "sort reversed" (Core.List.sort Core.Int.compare (Core.List.rev l))
|}
    | Sort_two_runs ->
      {|
let evens_then_odds =
  Core.List.append (Core.List.filter is_even l) (Core.List.filter odd l)
let h2 = check "sort two runs" (Core.List.sort Core.Int.compare evens_then_odds)
|}
    | Sort_scrambled ->
      {|
let scrambled =
  Core.List.init 100000 scramble
let h3 = check "sort scrambled" (Core.List.sort Core.Int.compare scrambled)
|}
    | Fold ->
      {|
let i = print_endline (Core.Int.to_string (Core.List.fold_right Core.Int.add l 0))
let j =
  match Core.List.zip l l with
  | Some pairs -> (
    match Core.List.unzip pairs with
    | (a, _) -> check "zip, unzip" a)
  | None -> print_endline "zip failed"
|}
    | Result ->
      {|
let k =
  match Core.Result.all (Core.List.map ok l) with
  | Ok l -> check "Result.all" l
  | Error () -> print_endline "Result.all failed"
|}
  ;;

  let fuel_per_element = function
    | Map -> 220
    | Append -> 260
    | Sort -> 110
    | Sort_two_runs -> 500
    | Sort_scrambled -> 70
    | Fold -> 180
    | Result -> 160
  ;;
end

let run part =
  let source =
    String.substr_replace_all
      (prelude ^ Part.checks part)
      ~pattern:"LENGTH"
      ~with_:(Int.to_string n)
  in
  let limits =
    { Limits.fuel = Some (Part.fuel_per_element part * n)
    ; max_depth = Some 10_000
    ; time_limit = None
    }
  in
  match
    Driver.check_files
      ~limits
      ~output:print_string
      [ { Source_file.path = "t.stag"; contents = source } ]
  with
  | Error error ->
    List.iter error ~f:(fun error -> print_s [%sexp (error : Driver.Error.t)])
  | Ok driver ->
    (match Driver.eval ~limits driver with
     | Ok () -> ()
     | Error error -> print_s [%sexp (error : Error.t)])
;;
