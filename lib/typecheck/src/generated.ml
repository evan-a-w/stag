open! Import

type t =
  { splice : Loc.t
  ; declaration : string
  ; generated : Syntax.Toplevel.t option [@sexp.opaque]
  }
[@@deriving sexp_of]

let create splice (toplevel : Syntax.Toplevel.t) =
  let rec declaration (toplevel : Syntax.Toplevel.t) =
    match toplevel.txt with
    | Attributed (toplevel, _) -> declaration toplevel
    | Attribute attribute -> sprintf "[@@@%s]" attribute.name.txt
    | Let (name, _, _, _, _) -> "let " ^ name.txt
    | Let_nonrec (name, _, _, _, _) -> "let nonrec " ^ name.txt
    | Let_mut (name, _, _) -> "let mut " ^ name.txt
    | Type decl ->
      (if decl.nonrec_ then "type nonrec " else "type ") ^ decl.name.txt
    | Exception (name, _) | Malformed_exception (name, _) ->
      "exception " ^ name.txt
    | External { name; _ } -> "external " ^ name.txt
    | Module (name, _)
    | Sealed_module (name, _, _)
    | Module_alias (name, _, _)
    | Module_splice (name, _, _)
    | Functor { name; _ }
    | Module_apply { name; _ } -> "module " ^ name.txt
    | Implicit_module { name; _ } -> "implicit module " ^ name.txt
    | Module_type (name, _) -> "module type " ^ name.txt
    | Include _ | Include_apply _ -> "include"
    | Apply (_, inner) -> declaration inner
    | Default_apply _ -> "default %apply"
    | Apply_rest _ -> "%%apply"
    | Expect_test { name; _ } -> sprintf "let%%expect_test %S" name.txt
    | Bench { name; _ } -> sprintf "let%%bench %S" name.txt
  in
  let declaration = declaration toplevel in
  { splice = Module_scope.Splice.loc splice
  ; declaration
  ; generated = Some toplevel
  }
;;

let for_sig_item ~splice (item : Syntax.Module_type.Item.t) =
  let rec declaration (item : Syntax.Module_type.Item.t) =
    match item.txt with
    | Type decl ->
      (if decl.nonrec_ then "type nonrec " else "type ") ^ decl.name.txt
    | Val { name; mut_; ty = _ } ->
      (if mut_ then "val mut " else "val ") ^ name.txt
    | Exception (name, _) -> "exception " ^ name.txt
    | Module (name, _) | Module_alias (name, _) -> "module " ^ name.txt
    | Implicit_module { name; _ } -> "implicit module " ^ name.txt
    | Module_type (name, _) -> "module type " ^ name.txt
    | Include _ | Include_splice _ | Include_apply _ -> "include"
    | Default_modality _ -> "default @@"
    | Default_apply _ -> "default %apply"
    | Apply_rest _ -> "%%apply"
    | Apply (_, inner) -> declaration inner
  in
  let declaration = declaration item in
  { splice; declaration; generated = None }
;;

let wrap_error t (error : Typecheck_error.t) =
  match error.kind with
  | In_generated_declaration _ -> error
  | _ when not (Loc.equal error.loc t.splice) -> error
  | kind ->
    { error with
      loc = t.splice
    ; kind =
        In_generated_declaration
          { declaration = t.declaration; generated = t.generated; error = kind }
    }
;;
