open! Import
open Prelude_sharing
module Prelude_units = Stag_typecheck.Prelude_units

let%expect_test "each unit is checked once across checks" =
  Prelude_units.clear_shared ();
  let program =
    ( "sexp_use.stag"
    , List.Assoc.find_exn inline "sexp_use.stag" ~equal:String.equal )
  in
  let checks ?prelude_checking n =
    let (_ : (string * string) list), counts =
      Stag_common.Work.Private.measure (fun () ->
        List.init n ~f:(fun _ -> results ?prelude_checking program))
    in
    Map.find counts "typecheck.prelude_units" |> Option.value ~default:0
  in
  let first = checks 1 in
  let next = checks 5 in
  let unshared = checks ~prelude_checking:unshared_units 5 in
  print_s
    [%message
      (first : int) ~next_five:(next : int) ~five_unshared:(unshared : int)];
  [%expect {| ((first 19) (next_five 0) (five_unshared 95)) |}]
;;

let%expect_test "empty prelude does not crash shared ephemeron table" =
  Prelude_units.clear_shared ();
  let stamps = Stamp_counter.create () in
  let interpreter = Interpreter.create Stag_runtime_eval.interpreter ~stamps in
  let typecheck = Typecheck.create ~stamps ~interpreter ~prelude:[] () in
  let program =
    match Stag_syntax.Parser.program ~file:"t.stag" "let x = 1" with
    | Ok p -> p
    | Error _ -> assert false
  in
  (match Typecheck.typecheck typecheck ~program with
   | Ok checked -> print_string (Signature.to_string_hum checked.signature)
   | Error failed -> print_s [%sexp (failed.errors : Typecheck_error.t list)]);
  [%expect {| val x : int |}]
;;
