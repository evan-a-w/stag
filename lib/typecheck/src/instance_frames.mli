open! Import

(** The frames a functor's body seals are, in each instance of the functor, the
    instance's: [F(M).make]'s frame is [F.make]'s, with [F] made [F(M)] in what
    it stands for and where its instances are made. *)

(** Records the frames of the instances in [program.functor_instances] whose
    functors' frames are recorded, returning whether it recorded any. *)
val record : Fresh.t -> Program_env.t -> bool
