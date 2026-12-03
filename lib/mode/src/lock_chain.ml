open! Import

module Lock = struct
  type t =
    | Closure of Var.t
    | Region
    | Exclave
  [@@deriving sexp_of]

  let equal a b =
    match a, b with
    | Closure x, Closure y -> Var.id x = Var.id y
    | Region, Region | Exclave, Exclave -> true
    | (Closure _ | Region | Exclave), _ -> false
  ;;
end

let locality_map ?(assign = false) (locks : Lock.t list) =
  List.fold locks ~init:Locality_map.id ~f:(fun inner lock ->
    let map : Locality_map.t =
      match lock, assign with
      | (Closure _ | Region), false | Exclave, true -> Locality_map.borrow
      | Exclave, false | (Closure _ | Region), true -> Locality_map.release
    in
    if assign
    then Locality_map.compose inner map
    else Locality_map.compose map inner)
;;

let apply
  ~ids
  ~rank
  ~crossing
  ~assign
  ~name
  ?loc
  (locks : Lock.t list)
  ~outer
  ~inner
  =
  let reason fmt = ksprintf (Reason.create ?loc) fmt in
  if not assign
  then (
    let%bind.Result () =
      List.foldi locks ~init:(Ok ()) ~f:(fun index acc lock ->
        let%bind.Result () = acc in
        match lock with
        | Lock.Closure closure ->
          Var.submode
            ~crossing
            outer
            closure
            (reason "%s is captured by a closure" name)
        | Exclave ->
          let ended = Var.create ids ~rank in
          let outside = List.drop locks (index + 1) in
          let%bind.Result () =
            Var.submode
              ~crossing
              ~locality:(locality_map ~assign:false outside)
              outer
              ended
              (reason "%s is used in an [exclave_]" name)
          in
          Var.at_most
            ended
            Locality
            Regional
            (Reason.create ?loc "the [exclave_] has ended its region")
        | Region -> Ok ())
    in
    Var.submode
      ~crossing
      ~locality:(locality_map ~assign:false locks)
      outer
      inner
      (reason "%s is used" name))
  else (
    let%bind.Result () =
      if List.exists locks ~f:(function
           | Lock.Closure _ -> true
           | Region | Exclave -> false)
      then
        Var.at_most
          ~crossing
          inner
          Locality
          Global
          (reason
             "it is assigned to %s from a closure, which may be called from a \
              shorter region"
             name)
      else Ok ()
    in
    let%bind.Result () =
      List.foldi locks ~init:(Ok ()) ~f:(fun index acc lock ->
        let%bind.Result () = acc in
        match lock with
        | Lock.Region ->
          let ended = Var.create ids ~rank in
          let%bind.Result () =
            Var.submode
              ~crossing
              ~locality:(locality_map ~assign:true (List.take locks index))
              inner
              ended
              (reason "it is assigned to %s" name)
          in
          Var.at_most
            ended
            Locality
            Regional
            (reason "%s outlives the [region_], which it is assigned in" name)
        | Closure _ | Exclave -> Ok ())
    in
    Var.submode
      ~crossing
      ~locality:(locality_map ~assign:true locks)
      inner
      outer
      (reason "it is assigned to %s" name))
;;
