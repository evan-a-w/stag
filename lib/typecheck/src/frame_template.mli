open! Import

(** The instances of a sealed frame, made where its implementation is ([owner]):
    for each of [Free] and, if [ability] allows, [Copy], a function
    [{A_1 : K with type t = 'a_1} ... -> frame['a_1, ...] -> ...] of the
    implementation's frame, whose instance is resolved in [owner] given those of
    what the frame is over. A use applies it to the user's instances of what the
    frame is over, as any function of implicit parameters is: specialised for
    static instances, inline for local ones. [None] for an [Opaque] frame. *)
val create
  :  Program_env.t
  -> owner:Module_scope.t
  -> loc:Loc.t
  -> Frame_witness.t
  -> Frame_ability.t
  -> Frames.Sealed.Instances.t option
