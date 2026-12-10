open! Import

let attribute_name = "interface stub"

let is_stub (attributes : Syntax.Attribute.t list) =
  List.exists attributes ~f:(fun attribute ->
    String.equal attribute.name.txt attribute_name)
;;

let declare (name : Syntax.Name.t) (mty : Syntax.Module_type.t) =
  Located.create
    ~loc:name.loc
    (Syntax.Toplevel.Attributed
       ( Located.create
           ~loc:name.loc
           (Syntax.Toplevel.Sealed_module (name, mty, []))
       , { name = Located.create ~loc:name.loc attribute_name; payload = None }
       ))
;;

let is_error (error : Typecheck_error.t) =
  Typecheck_error.is_interface_stub_use error
  ||
  match Typecheck_error.splice_evaluation_error error with
  | None -> false
  | Some runtime_error ->
    (match Runtime_error.of_error runtime_error with
     | Some { kind = Abstract_type _; loc = _ } -> true
     | Some { kind = Message _ | Raised _ | Reached_error | Exited _; loc = _ }
     | None -> false)
;;
