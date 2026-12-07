open! Import

(** [textDocument/documentSymbol]: the outline of a file's toplevels. *)
val of_toplevels
  :  Text.t
  -> Syntax.Toplevel.t list
  -> Lsp_types.DocumentSymbol.t list

(** [textDocument/documentSymbol]: the outline of an interface file. *)
val of_interface : Text.t -> Interface.t -> Lsp_types.DocumentSymbol.t list
