open! Import

module Param = struct
  type t =
    { ident : Typed.Ident.t
    ; ty : Type.ty
    ; binding_name : string option
    }
end

module Level = struct
  type t =
    { args : (Typed.Ident.t * Type.ty) list
    ; annots : (Typed.Ident.t * Syntax.Annot.t) list
    ; ty : Type.ty
    ; loc : Loc.t
    }
end

type t =
  { args : (Typed.Ident.t * Type.ty) list
  ; annots : (Typed.Ident.t * Syntax.Annot.t) list
  ; inner : Level.t list
  ; params : Param.t list
  ; body : Source.Expr.t
  ; result_annot : Syntax.Type_expr.t option
  ; res_ty : Type.ty
  ; ty : Type.ty
  ; arg_modes : Mode.Var.t list
  ; res_mode : Mode.Var.t
  ; partial_modes : Mode.Var.t list
  ; export_c_ints : (C_int.t option list * C_int.t option) option
  }

let params t = t.params

(* [fun]s directly nested in [body], each with its arguments and location, and
   the innermost body. *)
let rec nested_funs (body : Source.Expr.t) =
  match Source.Expr.view body with
  | Fun { implicit_params = []; args; body = inner } ->
    let levels, innermost = nested_funs inner in
    (args, Source.Expr.loc body) :: levels, innermost
  | _ -> [], body
;;

let create
  ?(merge = true)
  ?(result = `Fresh)
  ?(c_export = false)
  t
  (scope : Scope.t)
  ~(args : (Source.Binder.t * Syntax.Annot.t) list)
  ~annot
  ~res_mode
  ~(body : Source.Expr.t)
  ~loc
  =
  let levels, body =
    match annot, res_mode with
    | None, None when merge && not (List.is_empty args) -> nested_funs body
    | _ -> [], body
  in
  List.iter (args :: List.map levels ~f:fst) ~f:(fun args ->
    Duplicates.report
      scope
      (List.filter_map args ~f:(fun ((binder : Source.Binder.t), _) ->
         match binder with
         | Name name -> Some name
         | Wildcard _ | Ident _ -> None))
      ~error:(fun name -> Duplicate_parameter name));
  let arity = List.length args in
  let level_arities = List.map levels ~f:(fun (args, _) -> List.length args) in
  let args = args @ List.concat_map levels ~f:fst in
  List.iter args ~f:(fun (_, (annot : Syntax.Annot.t)) ->
    Option.iter
      annot.ty
      ~f:(Type_env.Annotation_vars.pre_register_unsized scope.annotation_vars));
  Option.iter
    annot
    ~f:(Type_env.Annotation_vars.pre_register_unsized scope.annotation_vars);
  let annot_type = function
    | None -> Scope.fresh_ty t scope, None, None
    | Some annot ->
      (match Scope.elaborate_resolved scope annot with
       | Ok (ty, resolved) ->
         if c_export
         then (
           match C_signature.c_int ty with
           | Some ci -> Type.int, Some resolved, Some ci
           | None -> ty, Some resolved, None)
         else ty, Some resolved, None
       | Error error ->
         ignore (Scope.report scope error : Error_sink.Reported.t);
         Scope.fresh_ty t scope, None, None)
  in
  let moded annot =
    Mode_rules.annotated (Scope.modes scope) annot ~var:(Scope.mode_var scope)
  in
  let require_sized ~loc ty =
    if not scope.check_modes
    then ty
    else (
      match Package_sig.require_sized_result t scope.program.type_env ty with
      | Ok () -> ty
      | Error error ->
        ignore
          (Scope.report scope (Typecheck_error.unification_error ~loc error)
           : Error_sink.Reported.t);
        Type.error)
  in
  let args_with_c =
    List.map args ~f:(fun (binder, (annot : Syntax.Annot.t)) ->
      let ty, resolved, c_int = annot_type annot.ty in
      let ty =
        require_sized ~loc:(Source.Binder.loc binder ~enclosing:loc) ty
      in
      let mode = moded annot.mode in
      Program_env.add_parameter_mode scope.program mode;
      (binder, ty, { annot with ty = resolved }, mode), c_int)
  in
  let args = List.map args_with_c ~f:fst in
  let parameters = List.map args ~f:(fun (_, ty, _, mode) -> ty, mode) in
  let arg_c_ints = List.map args_with_c ~f:snd in
  let res_ty, result_annot, res_c_int =
    match result, annot with
    | `Join, None -> Scope.join_ty t scope, None, None
    | (`Fresh | `Join), _ -> annot_type annot
  in
  let res_ty =
    match annot, args with
    | Some _, _ | None, _ :: _ -> require_sized ~loc res_ty
    | None, [] -> res_ty
  in
  (match Type_env.Annotation_vars.verify_unsized scope.annotation_vars with
   | Ok () -> ()
   | Error err -> ignore (Scope.report scope err : Error_sink.Reported.t));
  let export_c_ints = if c_export then Some (arg_c_ints, res_c_int) else None in
  let res_mode = moded res_mode in
  let partial_modes =
    List.drop_last parameters
    |> Option.value ~default:[]
    |> List.map ~f:(fun _ -> Scope.arrow_mode scope)
  in
  (* The type after each number of arguments, the full type first. *)
  let tys =
    let results =
      if List.is_empty parameters
      then []
      else
        List.map partial_modes ~f:(fun partial ->
          partial, Scope.arrow_mode scope)
        @ [ res_mode, Mode_rules.Function.result_curry (Scope.modes scope) ~loc
          ]
    in
    List.fold_right
      (List.zip_exn parameters results)
      ~init:[ res_ty ]
      ~f:(fun ((arg_ty, arg_mode), (res_mode, curry)) tys ->
        Type.TArrow
          ( arg_ty
          , List.hd_exn tys
          , { arg = Var arg_mode; res = Var res_mode; curry = Var curry } )
        :: tys)
  in
  let arg_modes = List.map parameters ~f:snd in
  let bound =
    List.map args ~f:(fun (binder, ty, resolved, _) ->
      let ident = Program_env.bind scope.program binder ty ~level:scope.level in
      ( { Param.ident; ty; binding_name = Source.Binder.binding_name binder }
      , Option.some_if (not (Syntax.Annot.is_none resolved)) (ident, resolved) ))
  in
  let params = List.map bound ~f:fst in
  let level bound =
    let args, annots = List.unzip bound in
    ( List.map args ~f:(fun (param : Param.t) -> param.ident, param.ty)
    , List.filter_opt annots )
  in
  let args, annots = level (List.take bound arity) in
  let inner =
    List.folding_map
      (List.zip_exn level_arities (List.map levels ~f:snd))
      ~init:arity
      ~f:(fun start (count, loc) ->
        let args, annots = level (List.sub bound ~pos:start ~len:count) in
        start + count, { Level.args; annots; ty = List.nth_exn tys start; loc })
  in
  { args
  ; annots
  ; inner
  ; params
  ; body
  ; result_annot
  ; res_ty
  ; ty = List.hd_exn tys
  ; arg_modes
  ; res_mode
  ; partial_modes
  ; export_c_ints
  }
;;

let prepend scope fn evidence =
  let partial_modes = List.map evidence ~f:(fun _ -> Scope.arrow_mode scope) in
  let ty =
    List.fold_right
      (List.zip_exn evidence partial_modes)
      ~init:fn.ty
      ~f:(fun ((_, arg_ty, arg), res) rest ->
        Type.TArrow
          ( arg_ty
          , rest
          , { arg = Var arg
            ; res = Var res
            ; curry = Var (Scope.arrow_mode scope)
            } ))
  in
  let params =
    List.map evidence ~f:(fun (ident, ty, mode) ->
      Program_env.add_parameter_mode scope.Scope.program mode;
      { Param.ident; ty; binding_name = None })
  in
  { fn with
    ty
  ; params = params @ fn.params
  ; args = List.map evidence ~f:(fun (ident, ty, _) -> ident, ty) @ fn.args
  ; arg_modes = List.map evidence ~f:(fun (_, _, mode) -> mode) @ fn.arg_modes
  ; partial_modes = partial_modes @ fn.partial_modes
  ; export_c_ints =
      Option.map fn.export_c_ints ~f:(fun (args, res) ->
        List.map evidence ~f:(fun _ -> None) @ args, res)
  }
;;
