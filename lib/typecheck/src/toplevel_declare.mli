open! Import

(** Declares the types and toplevels of the declaration [toplevel] of [module_]
    as it is added, returning the checks of its signatures, to run once the
    declarations added with it are declared (which their types may name). [seal]
    runs the check of a seal (with the module it seals, to match, if any),
    [alias] the check of an alias's signature. With [defer_module_types], a
    module type is compiled by a [seal] check, else by the declarations' check. *)
val declare
  :  ?seal:
       (Seal_check.t
        -> match_:(Module_scope.t * string) option
        -> check:(unit -> unit)
        -> unit)
  -> ?alias:(Seal_check.t -> check:(unit -> unit) -> unit)
  -> ?defer_module_types:bool
  -> Fresh.t
  -> Program_env.t
  -> in_prelude:bool
  -> Module_scope.t
  -> Syntax.Toplevel.t
  -> generated_by:Module_scope.Splice.t option
  -> unit
  -> unit
