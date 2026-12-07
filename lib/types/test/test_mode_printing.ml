open! Import
module Mode_printing = Stag_types.Mode_printing

let ok_exn = function
  | Ok () -> ()
  | Error err -> raise_s [%message "mode error" (err : Mode.Error.t)]
;;

let%expect_test "settle marks weak when an internal meet node has an outer \
                 constraint"
  =
  let ids = Mode.Id_source.create () in
  let reason = Mode.Reason.create "test" in
  let outer = Mode.Var.create ids ~rank:0 in
  let a = Mode.Var.create ids ~rank:1 in
  let b = Mode.Var.create ids ~rank:1 in
  let internal = Mode.Var.create ids ~rank:1 in
  ok_exn (Mode.Var.submode_meets_on a b internal Locality reason);
  ok_exn (Mode.Var.submode_on internal outer Locality reason);
  Mode.Var.generalize [ a; b ] ~rank:0;
  let mp = Mode_printing.create () in
  Mode_printing.count mp a ~side:`Arg ~reads_access:true;
  Mode_printing.count mp b ~side:`Arg ~reads_access:true;
  Mode_printing.settle mp;
  print_s
    [%message
      "with outer constraint on internal meet node"
        ~a_has_outer:
          (Mode.Var.Node.has_outer_constraint (Mode.Var.node a Locality) : bool)
        ~b_has_outer:
          (Mode.Var.Node.has_outer_constraint (Mode.Var.node b Locality) : bool)
        ~internal_has_outer:
          (Mode.Var.Node.has_outer_constraint (Mode.Var.node internal Locality)
           : bool)
        ~weak:(Mode_printing.weak mp : bool)];
  [%expect
    {|
    ("with outer constraint on internal meet node" (a_has_outer false)
     (b_has_outer false) (internal_has_outer true) (weak true))
    |}];
  (* Control: without the outer constraint, the printed scheme is not weak. *)
  let a2 = Mode.Var.create ids ~rank:1 in
  let b2 = Mode.Var.create ids ~rank:1 in
  let internal2 = Mode.Var.create ids ~rank:1 in
  ok_exn (Mode.Var.submode_meets_on a2 b2 internal2 Locality reason);
  Mode.Var.generalize [ a2; b2 ] ~rank:0;
  let mp2 = Mode_printing.create () in
  Mode_printing.count mp2 a2 ~side:`Arg ~reads_access:true;
  Mode_printing.count mp2 b2 ~side:`Arg ~reads_access:true;
  Mode_printing.settle mp2;
  print_s
    [%message "without outer constraint" ~weak:(Mode_printing.weak mp2 : bool)];
  [%expect {| ("without outer constraint" (weak false)) |}]
;;
