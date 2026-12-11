open! Import

(** Whether [expected], a signature's type, bounds a curry on the result spine
    that [got], its implementation's, leaves unbounded: as of a curried
    function's partial applications, which a signature may bound more than its
    implementation does (its own uses may need them unbounded). [got] bounding
    one [expected] leaves unbounded returns a function value where [expected]
    has a curried function. *)
val relate : got:Type.ty -> expected:Type.ty -> bool
