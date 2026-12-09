open! Import

type t =
  | Jump of
      { target : Block_id.t
      ; args : Vreg.t list
      }
  | Branch of
      { cond : Vreg.t
      ; then_ : Block_id.t
      ; then_args : Vreg.t list
      ; else_ : Block_id.t
      ; else_args : Vreg.t list
      }
  | Switch of
      { scrutinee : Vreg.t
      ; cases : (int64 * Block_id.t * Vreg.t list) list
      ; default : Block_id.t
      ; default_args : Vreg.t list
      }
  | Return of Vreg.t option
  | Tail_call of
      { callee : Instr.Callee.t
      ; args : Vreg.t list
      }
  | Raise of Vreg.t
  | Unreachable
[@@deriving sexp_of, compare, equal]

let iter_uses t ~f =
  match t with
  | Jump { target = _; args } -> List.iter args ~f
  | Branch { cond; then_ = _; then_args; else_ = _; else_args } ->
    f cond;
    List.iter then_args ~f;
    List.iter else_args ~f
  | Switch { scrutinee; cases; default = _; default_args } ->
    f scrutinee;
    List.iter cases ~f:(fun (_, _, args) -> List.iter args ~f);
    List.iter default_args ~f
  | Return None | Unreachable -> ()
  | Return (Some v) | Raise v -> f v
  | Tail_call { callee; args } ->
    (match callee with
     | Direct _ -> ()
     | Indirect { fn_ptr; ret_ty = _ } -> f fn_ptr);
    List.iter args ~f
;;

let iter_targets t ~f =
  match t with
  | Jump { target; args } -> f target args
  | Branch { cond = _; then_; then_args; else_; else_args } ->
    f then_ then_args;
    f else_ else_args
  | Switch { scrutinee = _; cases; default; default_args } ->
    List.iter cases ~f:(fun (_, target, args) -> f target args);
    f default default_args
  | Return _ | Tail_call _ | Raise _ | Unreachable -> ()
;;

let iter_names t ~(f : Name.t -> unit) =
  match t with
  | Tail_call { callee = Direct fid; args = _ } -> f (Fn fid)
  | Tail_call { callee = Indirect _; args = _ }
  | Jump _ | Branch _ | Switch _ | Return _ | Raise _ | Unreachable -> ()
;;
