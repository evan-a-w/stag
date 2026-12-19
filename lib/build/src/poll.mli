open! Import

(** Waiting on many file descriptors at once, without [select]'s limit on their
    numbers. *)

(** Those of [fds] that are readable, at their end, or failed, once some are,
    or by [timeout] (forever without one). None if a signal interrupted the
    wait, once its handler ran. *)
val readable
  :  Core_unix.File_descr.t list
  -> timeout:Time_ns.Span.t option
  -> Core_unix.File_descr.t list
