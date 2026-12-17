open! Import

(** Resolution of JS external module paths into valid POSIX ESM import
    specifiers relative to the generated output [.mjs] file. *)

(** Pure lexical POSIX relative ESM import specifier from absolute directory
    [from_dir] to absolute file path [target]. Always starts with ["./"] or
    ["../"] after collapsing [.] and [..] segments. *)
val relative_specifier : from_dir:string -> target:string -> string

(** Converts a JS external [specifier] into a valid ESM import specifier as seen
    from [output_dir]:
    - URL specifiers ([file:], [node:], [data:], [http:], [https:]) are kept as
      written.
    - Explicit package specifiers prefixed with [pkg:] have the prefix stripped
      and are kept as bare specifiers.
    - Filesystem paths (absolute, starting with [./] or [../], ending in [.mjs],
      [.js], or [.cjs], or existing on disk relative to [base_dir]) are resolved
      relative to [output_dir] starting with [./] or [../].
    - Other non-path specifiers (such as bare npm package names) are preserved
      as written.

    When [canonicalize] is true (default), existing directory prefixes are
    resolved via [realpath] so symlinked roots (such as [/var] vs [/private/var]
    on macOS) compute clean relative paths. *)
val resolve
  :  ?canonicalize:bool
  -> base_dir:string
  -> output_dir:string
  -> string
  -> string

(** Convenience wrapper around [resolve] for an [output] file path interpreted
    relative to [cwd] (default [Sys_unix.getcwd ()]). *)
val resolve_for_output
  :  ?cwd:string
  -> ?canonicalize:bool
  -> base_dir:string
  -> output:string
  -> string
  -> string
