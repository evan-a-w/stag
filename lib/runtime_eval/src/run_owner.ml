open! Import
module Id = Int

type t =
  { id : Id.t
  ; mutable handle : Memory.Addr.t
  ; mutable persistent : Typed.Ident.t list
  ; freed : t Queue.t
  }

let sexp_of_t t = [%sexp (t.id : Id.t)]
let next_id = ref 0

let create ~freed =
  let id = !next_id in
  next_id := id + 1;
  { id; handle = Memory.Addr.null (); persistent = []; freed }
;;

let id t = t.id
let equal t t' = Id.equal t.id t'.id
let handle t = t.handle
let set_handle t addr = t.handle <- addr
let persistent t = t.persistent
let add_persistent t ident = t.persistent <- ident :: t.persistent

let handle_kind =
  Handle_kind.create
    ~on_free:(fun t -> Queue.enqueue t.freed t)
    ~name:"run owner"
    sexp_of_t
    ~refs:(fun _ -> [||])
;;
