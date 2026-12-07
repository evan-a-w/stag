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

let token_name (t : t) (token : Token.t) =
  match t, token with
  | (Lower | Binder), Lident name -> Some name
  | Binder, Underscore -> Some "_"
  | Upper, Uident name -> Some name
  | Label, Label name -> Some name
  | Tyvar, Tyvar name -> Some name
  | _ -> None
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
    && Option.is_some (token_name t token)
  | Ok _ | Error _ -> false
;;

module Decl_path_kind = struct
  type outer = t

  type t =
    | Lower
    | Upper
  [@@deriving sexp_of]

  let to_ident_kind : t -> outer = function
    | Lower -> Lower
    | Upper -> Upper
  ;;

  let describe t = describe (to_ident_kind t)
end

let parse_decl_path (kind : Decl_path_kind.t) text : Syntax.Decl_path.t option =
  let ident_kind = Decl_path_kind.to_ident_kind kind in
  match Lexer.tokenize ~file:"" text with
  | Error _ -> None
  | Ok tokens ->
    let len = Array.length tokens in
    let rec loop i expected_offset acc =
      if i >= len
      then None
      else (
        let ({ token; loc } : Lexer.Located.t) = tokens.(i) in
        if loc.start.#offset <> expected_offset
        then None
        else (
          let next_offset = loc.stop.#offset in
          let next_is_eof =
            i + 1 < len
            && Token.equal tokens.(i + 1).token Eof
            && next_offset = String.length text
          in
          if next_is_eof
          then (
            match token_name ident_kind token with
            | Some last ->
              Some (Syntax.Path.of_list_exn (List.rev (last :: acc)))
            | None -> None)
          else (
            match token with
            | Uident m when i + 1 < len ->
              let ({ token = dot; loc = dot_loc } : Lexer.Located.t) =
                tokens.(i + 1)
              in
              if Token.equal dot Dot && dot_loc.start.#offset = next_offset
              then loop (i + 2) dot_loc.stop.#offset (m :: acc)
              else None
            | _ -> None)))
    in
    if len < 2
    then None
    else (
      let ({ token = first; loc = first_loc } : Lexer.Located.t) = tokens.(0) in
      match first with
      | Root when first_loc.start.#offset = 0 ->
        Option.map (loop 1 first_loc.stop.#offset []) ~f:(fun path ->
          Syntax.Decl_path.Root path)
      | _ ->
        Option.map (loop 0 0 []) ~f:(fun path -> Syntax.Decl_path.Path path))
;;
