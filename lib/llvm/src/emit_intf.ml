open! Import

module type S = sig
  type result

  val emit : ?freestanding:bool -> Core_ir.Program.t -> result Or_error.t
end
