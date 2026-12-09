open! Import

module Site = struct
  type t =
    { bytes : int
    ; static : Static_id.t
    }
  [@@deriving sexp_of]
end

type t = Site.t Queue.t [@@deriving sexp_of]

let create () = Queue.create ()
let is_empty = Queue.is_empty

module Cursor = struct
  type static_bufs = t

  type t =
    { sites : static_bufs
    ; mutable next : int
    }

  let create sites = { sites; next = 0 }

  let next t ~bytes ~add =
    let index = t.next in
    t.next <- index + 1;
    if index < Queue.length t.sites
    then (
      let site = Queue.get t.sites index in
      if site.bytes <> bytes
      then
        raise_s
          [%message
            "Static_bufs: a call site lowered again has another size"
              (index : int)
              (site : Site.t)
              (bytes : int)];
      site.static)
    else (
      let static = add () in
      Queue.enqueue t.sites { Site.bytes; static };
      static)
  ;;

  let finish t =
    if t.next >= Queue.length t.sites
    then Ok ()
    else
      Or_error.error_s
        [%message
          "Static_bufs: the code lowered again reached fewer call sites"
            ~reached:(t.next : int)
            ~before:(Queue.length t.sites : int)]
  ;;
end
