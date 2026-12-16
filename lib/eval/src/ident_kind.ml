open! Import

type t =
  | Lower
  | Type_name
  | Frame_name
  | Binder
  | Upper
  | Label
  | Tyvar
[@@deriving sexp_of]

let describe = function
  | Lower -> "a lowercase identifier"
  | Type_name -> "a type name"
  | Frame_name -> "a frame name"
  | Binder -> "a lowercase identifier or _"
  | Upper -> "a capitalized identifier"
  | Label -> "a label"
  | Tyvar -> "a type variable name"
;;

let token_name (t : t) (token : Token.t) =
  match t, token with
  | (Lower | Type_name | Frame_name | Binder), Lident name -> Some name
  | (Type_name | Frame_name), Yield -> Some "yield"
  | Frame_name, Uident name -> Some name
  | Binder, Underscore -> Some "_"
  | Upper, Uident name -> Some name
  | Label, Label name -> Some name
  | Tyvar, Tyvar name -> Some name
  | _ -> None
;;

let accepts t text =
  let prefix =
    match t with
    | Lower | Type_name | Frame_name | Binder | Upper -> ""
    | Label -> "`"
    | Tyvar -> "'"
  in
  let written = prefix ^ text in
  match Lexer.tokenize ~file:"" written with
  | Ok [| { token; loc }; { token = Eof; _ } |] ->
    loc.start.#offset = 0
    && loc.stop.#offset = String.length written
    && Option.is_some (token_name t token)
  | Ok _ | Error _ -> false
;;

module Decl_path_kind = struct
  type outer = t

  type t =
    | Lower
    | Type
    | Frame
    | Upper
    | Module
  [@@deriving sexp_of]

  let to_ident_kind : t -> outer = function
    | Lower -> Lower
    | Type -> Type_name
    | Frame -> Frame_name
    | Upper | Module -> Upper
  ;;

  let describe = function
    | Lower -> describe Lower
    | Type -> describe Type_name
    | Frame -> describe Frame_name
    | Upper -> describe Upper
    | Module -> "a module name or functor application"
  ;;
end

(* A recursive descent over a written path: its segments, separated by [.] (but
   in parentheses); each a module's (a capitalized identifier, applied to
   parenthesized paths, or, in an argument, a [struct] argument's [M#1]), the
   last as [kind] accepts. *)
let parse_decl_path (kind : Decl_path_kind.t) text =
  let length = String.length text in
  let exception Malformed in
  let ident pos =
    let stop =
      Option.value
        (String.lfindi text ~pos ~f:(fun _ c ->
           match c with
           | '.' | '(' | ')' | '#' -> true
           | _ -> false))
        ~default:length
    in
    String.sub text ~pos ~len:(stop - pos), stop
  in
  let rec decl_path pos ~(last : Decl_path_kind.t option)
    : Syntax.Decl_path.t * int
    =
    let root, pos =
      if pos < length && Char.equal text.[pos] '.'
      then true, pos + 1
      else false, pos
    in
    let segments, pos = segments pos ~last ~in_arg:(Option.is_none last) [] in
    let path = Syntax.Path.of_segments_exn segments in
    (if root then Root path else Path path), pos
  and segments pos ~last ~in_arg acc =
    let name, pos = ident pos in
    let at c pos = pos < length && Char.equal text.[pos] c in
    if at '#' pos
    then (
      if not (in_arg && accepts Upper name) then raise Malformed;
      let digits, pos = ident (pos + 1) in
      if String.is_empty digits || not (String.for_all digits ~f:Char.is_digit)
      then raise Malformed;
      match Int.of_string_opt digits with
      | Some n when n >= 1 ->
        more
          (Syntax.Path.Segment.Struct_arg (name, n - 1))
          pos
          ~last
          ~in_arg
          acc
      | _ -> raise Malformed)
    else if at '(' pos
    then (
      if not (accepts Upper name) then raise Malformed;
      let rec args pos acc =
        if at '(' pos
        then (
          let arg, pos = decl_path (pos + 1) ~last:None in
          if not (at ')' pos) then raise Malformed;
          args (pos + 1) (arg :: acc))
        else List.rev acc, pos
      in
      let args, pos = args pos [] in
      more (Apply (name, args)) pos ~last ~in_arg acc)
    else if at '.' pos
    then (
      if not (accepts Upper name) then raise Malformed;
      segments (pos + 1) ~last ~in_arg (Syntax.Path.Segment.Name name :: acc))
    else (
      (match last with
       | Some kind ->
         if not (accepts (Decl_path_kind.to_ident_kind kind) name)
         then raise Malformed
       | None -> if not (accepts Upper name) then raise Malformed);
      List.rev (Syntax.Path.Segment.Name name :: acc), pos)
  and more segment pos ~last ~in_arg acc =
    if pos < length && Char.equal text.[pos] '.'
    then segments (pos + 1) ~last ~in_arg (segment :: acc)
    else (
      match last, segment with
      | None, _ | Some Module, Apply _ -> List.rev (segment :: acc), pos
      | Some (Lower | Type | Frame | Upper | Module), _ -> raise Malformed)
  in
  match decl_path 0 ~last:(Some kind) with
  | path, pos when pos = length -> Some path
  | _ | (exception Malformed) -> None
;;
