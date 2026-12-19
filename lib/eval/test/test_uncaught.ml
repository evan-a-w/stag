open! Import
module Uncaught = Stag_eval.Runtime_error.Uncaught

let%expect_test "differential checks use exception identity and available \
                 payloads"
  =
  let e = Canonical_name.toplevel "E" in
  let report ?(name = Some e) ?(diagnostic = "E") payload : Uncaught.t =
    { name; payload; diagnostic }
  in
  let check label a b = printf "%s: %b\n" label (Uncaught.compatible a b) in
  let a = report (Integer 42L) in
  check "different display" a (report ~diagnostic:"E 42" (Integer 42L));
  check "different integers" a (report (Integer 43L));
  check "different bytes" (report (Text "a\000b")) (report (Text "a\000c"));
  check "empty string vs no argument" (report (Text "")) (report Empty);
  check "unavailable payload" a (report Unreported);
  check
    "different root"
    a
    (report ~name:(Some (Canonical_name.prelude [] "E")) Unreported);
  check "unknown identity" a (report ~name:None Unreported);
  [%expect
    {|
    different display: true
    different integers: false
    different bytes: false
    empty string vs no argument: false
    unavailable payload: true
    different root: false
    unknown identity: false
    |}]
;;
