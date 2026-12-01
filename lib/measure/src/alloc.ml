open! Import

module Ocaml = struct
  type t =
    { minor_words : float
    ; promoted_words : float
    ; major_words : float
    ; minor_collections : float
    ; major_collections : float
    }
  [@@deriving sexp]

  let zero =
    { minor_words = 0.
    ; promoted_words = 0.
    ; major_words = 0.
    ; minor_collections = 0.
    ; major_collections = 0.
    }
  ;;

  let map2 a b ~f =
    { minor_words = f a.minor_words b.minor_words
    ; promoted_words = f a.promoted_words b.promoted_words
    ; major_words = f a.major_words b.major_words
    ; minor_collections = f a.minor_collections b.minor_collections
    ; major_collections = f a.major_collections b.major_collections
    }
  ;;
end

module Stag = struct
  type t =
    { heap_words : float
    ; stack_words : float
    ; collections : float
    }
  [@@deriving sexp]

  let map2 a b ~f =
    { heap_words = f a.heap_words b.heap_words
    ; stack_words = f a.stack_words b.stack_words
    ; collections = f a.collections b.collections
    }
  ;;
end

type t =
  | Ocaml of Ocaml.t
  | Stag of Stag.t
[@@deriving sexp]

let read () =
  let s = Gc.quick_stat () in
  Ocaml
    { minor_words = Stdlib.Gc.minor_words ()
    ; promoted_words = Gc.Stat.promoted_words s
    ; major_words = Gc.Stat.major_words s
    ; minor_collections = Float.of_int (Gc.Stat.minor_collections s)
    ; major_collections = Float.of_int (Gc.Stat.major_collections s)
    }
;;

let map2 a b ~f =
  match a, b with
  | Ocaml a, Ocaml b -> Ocaml (Ocaml.map2 a b ~f)
  | Stag a, Stag b -> Stag (Stag.map2 a b ~f)
  | Ocaml _, Stag _ | Stag _, Ocaml _ ->
    raise_s [%message "Alloc: counters of different runtimes" (a : t) (b : t)]
;;

let diff after before = map2 after before ~f:( -. )
let add = map2 ~f:( +. )
let div t ~by = map2 t t ~f:(fun x _ -> x /. by)
