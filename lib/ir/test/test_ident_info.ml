open! Import

let%expect_test "only the check owning a binder gives it info and mode, once \
                 each"
  =
  let stamps = Stamp_counter.create () in
  let owner = Typed.Ident.Owner.create () in
  let other = Typed.Ident.Owner.create () in
  let info : Typed.Ident_info.t =
    { ty = Type.int; level = 0; mode = None; polymorphic = false }
  in
  let mode = Mode.Var.create (Mode.Id_source.create ()) ~rank:0 in
  let try_ what f =
    print_s
      [%message
        what
          ~_:
            (Or_error.try_with f |> Or_error.map ~f:(fun () -> "ok")
             : string Or_error.t)]
  in
  let x = Typed.Ident.fresh ~owner stamps "x" in
  try_ "mode before info" (fun () -> Typed.Ident.set_mode x ~owner mode);
  try_ "info by another check" (fun () ->
    Typed.Ident.set_info x ~owner:other info);
  try_ "info" (fun () -> Typed.Ident.set_info x ~owner info);
  try_ "info again" (fun () -> Typed.Ident.set_info x ~owner info);
  try_ "mode by another check" (fun () ->
    Typed.Ident.set_mode x ~owner:other mode);
  try_ "mode" (fun () -> Typed.Ident.set_mode x ~owner mode);
  try_ "mode again" (fun () -> Typed.Ident.set_mode x ~owner mode);
  let copied = Typed.Ident.fresh stamps "y" ~info in
  try_ "mode of a copy no check owns" (fun () ->
    Typed.Ident.set_mode copied ~owner mode);
  [%expect
    {|
    ("mode before info" (Error ("Typed.Ident.set_mode: it has no info" (t x/0))))
    ("info by another check"
     (Error ("Typed.Ident.set_info: a binder another check made" (t x/0))))
    (info (Ok ok))
    ("info again" (Error ("Typed.Ident.set_info: its info is set" (t x/0))))
    ("mode by another check"
     (Error ("Typed.Ident.set_mode: a binder another check made" (t x/0))))
    (mode (Ok ok))
    ("mode again" (Error ("Typed.Ident.set_mode: its mode is set" (t x/0))))
    ("mode of a copy no check owns"
     (Error ("Typed.Ident.set_mode: a binder another check made" (t y/1))))
    |}]
;;
