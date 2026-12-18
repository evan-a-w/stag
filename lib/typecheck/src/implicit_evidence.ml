open! Import

(* Addresses are relative to the obligation, never to a transient inference
   variable, stamp, or the concrete arguments of a particular instance. *)
type source =
  | Static of Module_path.t
  | Binder of
      { level : int
      ; slot : int
      ; loc : Loc.t
      ; alias : Module_path.t option
      }
  | Target_companion of
      { target : string
      ; alias_depth : int
      ; member : string
      }
  | Sig_companion of
      { sig_index : int
      ; sig_name : string
      ; member : string
      }
[@@deriving equal, sexp_of]

type shape =
  | Leaf
  | Box
  | Tuple
  | Record of string list * bool
  | Variant of string list * bool
  | Recursive_self of int
[@@deriving equal, sexp_of]

type t =
  | Candidate of source * t list
  | Synthesis of Canonical_name.t * shape * t list
[@@deriving equal, sexp_of]

module Slot = struct
  type t =
    | Parameter of int
    | Row_field of int * string
    | Conditional_binding
    | Frame_members
  [@@deriving compare, equal, hash, sexp_of]
end

module Decision = struct
  type proof = t [@@deriving equal, sexp_of]

  type t =
    | Selected of proof
    | Introduce of Canonical_name.t
  [@@deriving equal, sexp_of]

  (* [t] with its [Self] ids renumbered in order of first occurrence, so two
     decisions made by checks that differ only in their fresh self ids are
     equal. *)
  let canonical_selfs t =
    let ids = Int.Table.create () in
    let path p =
      Module_path.remap_self p ~f:(fun id ->
        Hashtbl.find_or_add ids id ~default:(fun () -> Hashtbl.length ids))
    in
    let name (cn : Canonical_name.t) = { cn with module_ = path cn.module_ } in
    let source = function
      | Static p -> Static (path p)
      | Binder b -> Binder { b with alias = Option.map b.alias ~f:path }
      | (Target_companion _ | Sig_companion _) as s -> s
    in
    let rec proof = function
      | Candidate (s, args) ->
        let s = source s in
        Candidate (s, List.map args ~f:proof)
      | Synthesis (cn, shape, args) ->
        let cn = name cn in
        Synthesis (cn, shape, List.map args ~f:proof)
    in
    match t with
    | Selected p -> Selected (proof p)
    | Introduce cn -> Introduce (name cn)
  ;;

  let equal_modulo_self a b = equal (canonical_selfs a) (canonical_selfs b)
end
