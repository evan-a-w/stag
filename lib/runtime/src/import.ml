include Core
module Native_pointer = Ocaml_intrinsics.Native_pointer
module Int8_u = Stdlib_stable.Int8_u
module Int16_u = Stdlib_stable.Int16_u
module Int32_u = Stdlib_upstream_compatible.Int32_u
module Int64_u = Stdlib_upstream_compatible.Int64_u
module Nativeint_u = Stdlib_upstream_compatible.Nativeint_u
module Float_u = Stdlib_upstream_compatible.Float_u
module Float32_u = Stdlib_stable.Float32_u

module Extent = struct
  exception Overflow of Sexp.t [@@deriving sexp]

  let max_uint32 = (1 lsl 32) - 1

  let add ?(limit = Int.max_value) a b =
    if a < 0 || b < 0 || a > limit - b
    then
      raise
        (Overflow
           [%message "size addition overflow" (a : int) (b : int) (limit : int)]);
    a + b
  ;;

  let mul a b =
    if a < 0 || b < 0 || (b <> 0 && a > Int.max_value / b)
    then
      raise
        (Overflow [%message "size multiplication overflow" (a : int) (b : int)]);
    a * b
  ;;

  let round_up n ~align =
    let rem = n % align in
    if rem = 0 then n else add n (align - rem)
  ;;
end

module Work = Stag_common.Work
