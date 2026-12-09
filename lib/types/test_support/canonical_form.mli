open! Core
open Stag_types

(** Names written in tests in their canonical forms ([Module_path.to_string],
    [Canonical_name.to_string]), read back. Raise on what those never give. *)

val module_path : string -> Module_path.t
val module_path_opt : string -> Module_path.t option
val canonical_name : string -> Canonical_name.t
