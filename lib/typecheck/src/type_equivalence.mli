open! Import

(** Equivalence of types elaborated separately, each side with variables of its
    own: whether each is an instance of the other, so the same up to a renaming
    of their variables and the expansion of abbreviations, with the same bounds,
    layouts and modes.

    [equivalent t ~rank sides] runs [sides], which elaborates the pairs of
    arguments to relate, once for each side taken as the more general one.
    Taking a side so, it unifies each pair and checks, as a signature's [val] is
    checked against its implementation, that the side's unbound type, row and
    presence variables ([Type.iter_ty]) are still distinct unbound variables of
    the ranks they had, its [where] bounds entail those the other side gives
    them ([Seal_bounds]), its type variables allow any layout they did
    ([Layout_generality]) and its mode variables are as general as they were at
    [rank] ([Mode.Var.Generality]). Everything [sides] and the check change is
    undone. *)
val equivalent
  :  Fresh.t
  -> rank:Type.Rank.t
  -> (unit -> ((Type.arg * Type.arg) list, 'e) Result.t)
  -> (bool, 'e) Result.t
