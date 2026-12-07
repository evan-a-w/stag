open! Import

(** Builds a [Viewpoint_seal.t] backed by [Type_env] and [Module_scope]. *)
val create : Fresh.t -> Type_env.t -> Module_scope.t -> Viewpoint_seal.t
