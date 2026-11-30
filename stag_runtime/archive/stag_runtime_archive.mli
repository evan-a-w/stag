(** Raw bytes of [libstag_rt_stag.a] (the freestanding Stag runtime archive),
    embedded at build time for linking native Stag binaries without Dune
    dependency cycles. *)
val content : string
