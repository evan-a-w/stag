open! Import

(** A module checked against its interface only: [declare name mty] declares the
    module [name] as made of [mty]'s items, compiled ([Compiled_sig.t]) and
    declared when first opened, as a functor's parameter's are. Its values have
    no code: they can't be run at compile time
    ([Typecheck_error.Kind.Compile_time_use_of_interface_stub]), and it is not
    matched against [mty]. Code using it from outside sees only the interface,
    so it is checked as it would be against the real implementation, but can't
    be run. *)
val declare : Syntax.Name.t -> Syntax.Module_type.t -> Syntax.Toplevel.t

(** Whether a sealed module with these attributes is declared by [declare]. *)
val is_stub : Syntax.Attribute.t list -> bool

(** Whether [error] comes from compile-time code that needed what checking
    against an interface leaves out: a stubbed module's values, or the
    representation of a type its interface makes abstract. *)
val is_error : Typecheck_error.t -> bool
