open! Import

(** Equivalence of types elaborated separately, each side with variables of its
    own: whether each is an instance of the other, so the same up to a renaming
    of their variables and the expansion of abbreviations.

    [equivalent t ~rank sides] runs [sides], which elaborates the pairs of
    arguments to relate, then unifies each pair. The two are equivalent if
    unification succeeds and leaves the unbound type, row and presence variables
    each side reaches ([Type.iter_ty]) distinct unbound variables of the ranks
    they had, the two sides' in bijection, and each side's mode variables as
    general as they were at [rank] ([Mode.Var.Generality]). Everything [sides]
    and the check change is undone. *)
val equivalent
  :  Fresh.t
  -> rank:Type.Rank.t
  -> (unit -> ((Type.arg * Type.arg) list, 'e) Result.t)
  -> (bool, 'e) Result.t
