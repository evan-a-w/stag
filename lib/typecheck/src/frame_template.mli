open! Import

(** The instances of a sealed frame, made where its implementation is ([owner]):
    for each of [Free] and, if its ability allows, [Copy], a function
    [{A_1 : K with type t = 'a_1} ... -> frame['a_1, ...] -> ...] of the
    implementation's frame, whose instance is resolved in [owner] given those of
    what the frame is over ([arity] of them). A use applies it to the user's
    instances of what the frame is over, as any function of implicit parameters
    is: specialised for static instances, inline for local ones.

    Made once per frame ([Program_env.frame_instances]), maybe before the seal
    is matched: its type is the signature's, and the implementation's frame it
    takes is declared (matching the seal) when its body is checked. [None] for
    an [Opaque] frame, or one in a functor's body. *)
val create
  :  Program_env.t
  -> owner:Module_scope.t
  -> loc:Loc.t
  -> Frame_id.t
  -> arity:int
  -> Frames.Sealed.Instances.t option

(** The instances of a sealed frame whose implementation is known by its
    interface only ([Interface_stub]): declared, without code, of the types the
    signature gives them, [fn_ty kind frame['a_1, ...]], as its other values
    are. Checking against them is as against [create]'s: the instances of what
    the frame is over are resolved by the use either way. *)
val create_interface
  :  Program_env.t
  -> owner:Module_scope.t
  -> fn_ty:([ `Free | `Copy ] -> Type.ty -> Type.ty)
  -> Frame_id.t
  -> arity:int
  -> Frames.Sealed.Instances.t option
