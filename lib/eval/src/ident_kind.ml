open! Import

type t =
  | Lower
  | Binder
  | Upper
  | Label
  | Tyvar
[@@deriving sexp_of]

let describe = function
  | Lower -> "a lowercase identifier"
  | Binder -> "a lowercase identifier or _"
  | Upper -> "a capitalized identifier"
  | Label -> "a label"
  | Tyvar -> "a type variable name"
;;

let accepts t text =
  let prefix =
    match t with
    | Lower | Binder | Upper -> ""
    | Label -> "`"
    | Tyvar -> "'"
  in
  let written = prefix ^ text in
  match Lexer.tokenize ~file:"" written with
  | Ok [| { token; loc }; { token = Eof; _ } |] ->
    loc.start.#offset = 0
    && loc.stop.#offset = String.length written
    &&
      (match t, token with
      | (Lower | Binder), Lident _ | Binder, Underscore -> true
      | Upper, Uident _ | Label, Label _ | Tyvar, Tyvar _ -> true
      | _ -> false)
  | Ok _ | Error _ -> false
;;

(* An argument's modules may also be a [struct] argument's, [M#1]. *)
let rec accepts_module ~in_arg name =
  accepts Upper name
  || (in_arg
      &&
      match String.rsplit2 name ~on:'#' with
      | Some (module_, i) ->
        accepts Upper module_
        && (not (String.is_empty i))
        && String.for_all i ~f:Char.is_digit
      | None -> false)
  ||
  match Dotted.application name with
  | Some (functor_, (_ :: _ as args)) ->
    accepts Upper functor_
    && List.for_all args ~f:(fun arg ->
      let arg =
        Option.value (String.chop_prefix arg ~prefix:".") ~default:arg
      in
      List.for_all (Dotted.split arg) ~f:(accepts_module ~in_arg:true))
  | Some (_, []) | None -> false
;;

let parse_path t text =
  let root, text =
    match String.chop_prefix text ~prefix:"." with
    | Some text -> true, text
    | None -> false, text
  in
  let names = Dotted.split text in
  let #(modules, last) = List.split_n names (List.length names - 1) in
  if List.for_all modules ~f:(accepts_module ~in_arg:false)
     && List.for_all last ~f:(accepts t)
  then (
    let path = Syntax.Path.of_list_exn names in
    Some (if root then Syntax.Decl_path.Root path else Path path))
  else None
;;
