open! Import

(** [Stag.Layout.size_of] on the JavaScript backend: the bytes of a value as
    this backend represents it (see "Sizes on JavaScript" in
    docs/semantics.md).

    Each value is a slot of 8 bytes: a JS primitive ([int] a BigInt, [bool], a
    [char] number, [unit] [undefined], a string) or a reference to what the
    value does not hold ([ptr], [box], [array], closures, exceptions, packages,
    meta values). A value native code holds inline (a tuple, record,
    constructor, structural variant or coroutine frame) is an object or array
    the backend allocates for it, which it holds: 16 bytes of header and its
    properties or elements as values.
    - a tuple is an array of its components, and a record an object of its
      fields;
    - a constructor is an object of its tag and arguments, as large as the
      variant's largest; a structural variant an object of its tag and payload
      (a slot even without one);
    - a frame is an object of its step, state, captures and live values: the
      captures an array of what it captures, the live values an array of what
      is live at a suspension, as large as the largest suspension's. A cell, a
      polymorphic local and an implicit argument's value are held by
      reference. *)
val bytes : Runtime_types.Repr.t -> int
