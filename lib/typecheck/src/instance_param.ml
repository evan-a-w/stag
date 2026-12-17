open! Import

type t =
  { name : string
  ; argument : Local_module.t
  ; members : string list list
  ; apart : string list list
  }

let rec vals (sig_ : Compiled_sig.t) ~own_vars =
  match sig_ with
  | Functor _ -> []
  | Sig { items; _ } ->
    let own =
      List.filter_map items ~f:(function
        | Val v when Bool.equal own_vars (Type.has_generic_variable v.scheme) ->
          Some [ v.name ]
        | Val _
        | Type _
        | Exception _
        | Module _
        | Module_alias _
        | Module_type _
        | Implicit_module _ -> None)
    in
    let of_modules =
      List.concat_map items ~f:(function
        | Module { name; sig_; _ } ->
          List.map (vals sig_ ~own_vars) ~f:(fun path -> name :: path)
        | Val _
        | Type _
        | Exception _
        | Module_alias _
        | Module_type _
        | Implicit_module _ -> [])
    in
    own @ of_modules
;;

let create ~name ~sig_ ~argument =
  { name
  ; argument
  ; members = vals sig_ ~own_vars:false
  ; apart = vals sig_ ~own_vars:true
  }
;;
