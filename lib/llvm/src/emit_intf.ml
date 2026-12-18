open! Import

module type S = sig
  type result

  (** [gc_debug] (default: [Gc_debug.enabled ()]) fills the frame words the GC
      doesn't trace with junk when a frame is allocated. *)
  val emit
    :  ?freestanding:bool
    -> ?linking:Linking.t
    -> ?gc_debug:bool
    -> Core_ir.Program.t
    -> result Or_error.t
end
