A value read from an array, pointer, box, field, or offset is coerced to the
type it is expected at (here, forgetting that a function takes its argument
local), whether by an annotation, a binding's type, or a parameter's:

  $ cat > reads.stag <<'X'
  > type r = { fld : string @ local -> string }
  > let ann_arr (a : array[string @ local -> string]) = (a.[0] : string -> string)
  > let ann_ptr (p : ptr[string @ local -> string]) = (p.* : string -> string)
  > let ann_box (b : box[string @ local -> string]) = (b.* : string -> string)
  > let ann_fld (x : r) = (x.fld : string -> string)
  > let let_arr (a : array[string @ local -> string]) = let x : string -> string = a.[0] in x
  > let let_ptr (p : ptr[string @ local -> string]) = let x : string -> string = p.* in x
  > let let_box (b : box[string @ local -> string]) = let x : string -> string = b.* in x
  > let let_fld (x : r) = let y : string -> string = x.fld in y
  > let g (_ : string -> string) = ()
  > let arg_arr (a : array[string @ local -> string]) = g a.[0]
  > let arg_ptr (p : ptr[string @ local -> string]) = g p.*
  > let arg_box (b : box[string @ local -> string]) = g b.*
  > let arg_fld (x : r) = g x.fld
  > let ann_ptr_fld (p : ptr[r]) = (p.*.fld : string -> string)
  > let ann_at (p : ptr[r]) = (p.*.@(.fld) : string -> string)
  > let let_at (p : ptr[r]) = let x : string -> string = p.*.@(.fld) in x
  > let arg_at (p : ptr[r]) = g p.*.@(.fld)
  > X
  $ stag check reads.stag
  module Reads : sig
    type r = { fld : string @ local -> string }
    val ann_arr : array[string @ local -> string] -> string -> string
    val ann_ptr : ptr[string @ local -> string] -> string -> string
    val ann_box : box[string @ local -> string] -> string -> string
    val ann_fld : r -> string -> string
    val let_arr : array[string @ local -> string] -> string -> string
    val let_ptr : ptr[string @ local -> string] -> string -> string
    val let_box : box[string @ local -> string] -> string -> string
    val let_fld : r -> string -> string
    val g : (string -> string) -> unit
    val arg_arr : array[string @ local -> string] -> unit
    val arg_ptr : ptr[string @ local -> string] -> unit
    val arg_box : box[string @ local -> string] -> unit
    val arg_fld : r -> unit
    val ann_ptr_fld : ptr[r] -> string -> string
    val ann_at : ptr[r] -> string -> string
    val let_at : ptr[r] -> string -> string
    val arg_at : ptr[r] -> unit
  end

The other way round is still an error:

  $ cat > reads_bad.stag <<'X'
  > let f (a : array[string -> string]) = (a.[0] : string @ local -> string)
  > let g (p : ptr[string -> string]) = (p.* : int)
  > X
  $ stag check reads_bad.stag
  File "reads_bad.stag", line 1, characters 38-72:
  1 | let f (a : array[string -> string]) = (a.[0] : string @ local -> string)
                                            ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Error: This expression has type string -> string but an expression was expected of type string @ local -> string
  Their modes differ: This is local, because it is annotated local (at reads_bad.stag:1:56-61), but must be at most global, because its type is written without a mode (at reads_bad.stag:1:17-23)
  File "reads_bad.stag", line 2, characters 36-47:
  2 | let g (p : ptr[string -> string]) = (p.* : int)
                                          ^^^^^^^^^^^
  Error: This expression has type string -> string but an expression was expected of type int
  [1]
