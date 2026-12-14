open! Import

(** Viewpoint- and seal-respecting queries over the signature-indexed implicit
    module environment.

    These queries form the Phase 2 foundation that Phase 3's implicit resolution
    builds on:
    - [module_implicits] returns the implicit modules exported by a single
      module as seen from [viewpoint] (respecting seals, [.stagi] interfaces,
      and outer views).
    - [lexical_implicits] walks outward from the current scope through enclosing
      modules and the prelude root (innermost first, preserving precedence
      levels).
    - [companion_implicits] resolves a nominal type's defining module
      ([Module_path.t]), lazily importing its prelude unit if needed, and
      returns its exported implicits as seen from [viewpoint]. *)

val module_implicits
  :  ?sig_name:Canonical_name.t
  -> Fresh.t
  -> Program_env.t
  -> viewpoint:Module_scope.t
  -> Module_scope.t
  -> Implicit_entry.t list

val lexical_implicits
  :  ?sig_name:Canonical_name.t
  -> Fresh.t
  -> Program_env.t
  -> Module_scope.t
  -> Implicit_entry.t list list

val companion_implicits
  :  ?sig_name:Canonical_name.t
  -> Fresh.t
  -> Program_env.t
  -> viewpoint:Module_scope.t
  -> Module_path.t
  -> Implicit_entry.t list

val find_entry
  :  Fresh.t
  -> Program_env.t
  -> viewpoint:Module_scope.t
  -> Module_path.t
  -> Implicit_entry.t option

val alias_target
  :  Fresh.t
  -> Program_env.t
  -> viewpoint:Module_scope.t
  -> Module_scope.t
  -> (Compiled_sig.t * (string * Type.arg) list * Compiled_sig.Param.t list)
       option
