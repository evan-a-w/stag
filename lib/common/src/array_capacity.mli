open! Import

(** Logical limit for dynamic arrays, even when elements occupy no bytes.
    Layouts requiring a backing buffer may have a smaller physical limit. *)
val max_length : int

val initial : int
val growth_factor : int

(** Capacity on pushing to a full array, clamped to the layout-specific [limit],
    or [None] if [cap] is already at or above [limit]. *)
val grow : limit:int -> int -> int option
