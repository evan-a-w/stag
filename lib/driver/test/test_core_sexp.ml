open! Import

let%expect_test "Core.Sexp prints as Sexplib" =
  let sexps, inputs = Core_sexp_check.cases () in
  Core_sexp_check.check ~sexps ~inputs:[];
  let outcomes =
    List.map inputs ~f:(fun s ->
      match Parsexp.Many.parse_string s with
      | Ok _ -> "Ok"
      | Error e -> Parsexp.Parse_error.message e)
    |> List.sort_and_group ~compare:String.compare
    |> List.map ~f:(fun group -> List.hd_exn group, List.length group)
  in
  print_s [%message "Parsexp.Many outcomes" (outcomes : (string * int) list)];
  [%expect
    {|
    305 sexps of 116273 bytes (119 printed on several lines), 0 inputs, 610 results, 0 mismatches
    ("Parsexp.Many outcomes"
     (outcomes
      ((Ok 896) ("comment tokens in unquoted atom" 134)
       ("escape sequence in quoted string out of range" 10)
       ("illegal end of comment" 90) ("unclosed parentheses at end of input" 63)
       ("unexpected character after carriage return" 234)
       ("unexpected character: ')'" 124)
       ("unexpected end of input after carriage return" 54)
       ("unterminated block comment" 76)
       ("unterminated decimal escape sequence" 12)
       ("unterminated hexadecimal escape sequence" 21)
       ("unterminated quoted string" 86) ("unterminated sexp comment" 19))))
    |}]
;;
