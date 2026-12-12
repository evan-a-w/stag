open! Import

module Arg = struct
  type t =
    | Int
    | Bool
    | Char
    | C_int of C_int.t
    | String
    | Raw_ptr
  [@@deriving sexp_of, equal, compare, hash]
end

module Result = struct
  type t =
    | Int
    | Bool
    | Char
    | Unit
    | C_int of C_int.t
    | Raw_ptr
  [@@deriving sexp_of, equal, compare, hash]
end

type t =
  { args : Arg.t list
  ; result : Result.t
  }
[@@deriving sexp_of, equal, compare, hash]

let arity t = Int.max 1 (List.length t.args)

module Problem = struct
  type t =
    | Not_a_function
    | Argument of Type.ty
    | Result of Type.ty
    | Unit_argument
    | Pointer of Type.ty
    | Pointer_result of Type.ty
  [@@deriving sexp_of]
end

let con_name ty =
  match Type.canonical_ty ty with
  | TCon (name, []) -> Some name
  | _ -> None
;;

let builtin_kind ty =
  match Type.canonical_ty ty with
  | TCon (name, args) ->
    (match Builtin_type.find name with
     | Some ({ by_value_indirection = true; _ } as b) -> Some b.kind
     | Some b when List.is_empty args -> Some b.kind
     | Some _ | None -> None)
  | _ -> None
;;

let c_int ty = Option.bind (con_name ty) ~f:C_int.of_type_name

let arrows ty =
  let rec go seen ty acc =
    match ty with
    | Type.TVar { id; state = Link target; _ } ->
      if Set.mem seen id
      then List.rev acc, ty
      else go (Set.add seen id) target acc
    | Type.TArrow (arg, res, _) -> go seen res (arg :: acc)
    | _ -> List.rev acc, ty
  in
  go Int.Set.empty ty []
;;

let of_type ty : (t, Problem.t) Core.Result.t =
  let open Core.Result.Let_syntax in
  match arrows ty with
  | [], _ -> Error Not_a_function
  | args, result ->
    let%bind result =
      match c_int result, builtin_kind result with
      | Some c_int, _ -> Ok (Result.C_int c_int)
      | None, Some Int -> Ok Result.Int
      | None, Some Bool -> Ok Result.Bool
      | None, Some Char -> Ok Result.Char
      | None, Some Unit -> Ok Result.Unit
      | None, Some Raw_ptr -> Ok Result.Raw_ptr
      | None, Some (String | Ptr | Array | Box) ->
        Error (Problem.Pointer_result result)
      | None, Some (Exn | Exn_tag | Error | Offset) | None, None ->
        Error (Problem.Result result)
    in
    (match args with
     | [ arg ]
       when Option.equal Builtin_type.Kind.equal (builtin_kind arg) (Some Unit)
       -> Ok { args = []; result }
     | args ->
       let%map args =
         List.map args ~f:(fun arg : (Arg.t, Problem.t) Core.Result.t ->
           match c_int arg, builtin_kind arg with
           | Some c_int, _ -> Ok (C_int c_int)
           | None, Some Int -> Ok Int
           | None, Some Bool -> Ok Bool
           | None, Some Char -> Ok Char
           | None, Some String -> Ok String
           | None, Some Raw_ptr -> Ok Raw_ptr
           | None, Some (Ptr | Array | Box) -> Error (Pointer arg)
           | None, Some Unit -> Error Unit_argument
           | None, Some (Exn | Exn_tag | Error | Offset) | None, None ->
             Error (Argument arg))
         |> Core.Result.all
       in
       { args; result })
;;

let value_type ty =
  let rec go seen ty =
    match ty with
    | Type.TVar { id; state = Link target; _ } ->
      if Set.mem seen id then ty else go (Set.add seen id) target
    | Type.TArrow (arg, res, modes) ->
      let int_if_c ty = if Option.is_some (c_int ty) then Type.int else ty in
      Type.TArrow (int_if_c arg, go seen res, modes)
    | ty -> if Option.is_some (c_int ty) then Type.int else ty
  in
  go Int.Set.empty ty
;;

module Marshalling_error = struct
  let nul_in_string ~symbol ~index =
    sprintf "The external %s: argument %d contains a NUL byte" symbol index
  ;;

  let arg_out_of_range ~symbol ~index ~c_int =
    sprintf
      "The external %s: argument %d is out of range of C.%s"
      symbol
      index
      (C_int.name c_int)
  ;;

  let result_out_of_range ~symbol =
    sprintf
      "The external %s: returned value out of signed 64-bit int range"
      symbol
  ;;
end
