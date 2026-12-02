Without a modes printer (`stag check`, error messages), a curried result
written with a mode prints the axes where it differs from the arguments'
join, which is what the bare form means, so its output reads back as the
type it printed. Mode-monomorphic values read back exactly: sealing them
with the printed signature, then with print-interface's, accepts both ways.

  $ cat > mono.stag <<'X'
  > let b : ptr[int] @ external -> (int -> int) @ gc = fun (p : ptr[int] @ external) -> let f = fun (y : int) -> y in f
  > let c : ptr[int] @ local nonportable -> (int -> int) @ portable = fun (p : ptr[int] @ local nonportable) -> let f = fun (y : int) -> y in f
  > let g : ptr[int] @ local -> (int -> int) @ global = fun (p : ptr[int] @ local) -> let f = fun (y : int) -> y in f
  > let x : ptr[int] @ external -> int -> int = fun (p : ptr[int] @ external) -> let f = fun (y : int) -> y in f
  > let s : ptr[int] @ local external -> (int -> int) @ local gc portable = fun (p : ptr[int] @ local external) -> exclave_ stack_ (fun (y : int) -> y)
  > X
  $ stag check mono.stag
  module Mono : sig
    val b : ptr[int] @ external -> (int -> int) @ gc
    val c : ptr[int] @ local -> (int -> int) @ local portable
    val g : ptr[int] @ local -> (int -> int) @ global
    val x : ptr[int] @ external -> (int -> int) @ external
    val s : ptr[int] @ local external -> (int -> int) @ local portable gc
  end
  $ { echo "module S : sig"; stag check mono.stag | sed '1d;$d'; echo "end = Mono"
  >   echo "module P : sig"; stag print-interface mono.stag | sed 's/ @@ const//'; echo "end = S"; } > rt.stag
  $ stag check mono.stag rt.stag | sed -n '/^module Rt/,$p'
  module Rt : sig
    module S : sig
      val b : ptr[int] @ external -> (int -> int) @ gc
      val c : ptr[int] @ local -> (int -> int) @ local portable
      val g : ptr[int] @ local -> (int -> int) @ global
      val x : ptr[int] @ external -> int -> int
      val s : ptr[int] @ local external -> (int -> int) @ local portable gc
    end
    module P : sig
      val b : ptr[int] @ external -> (int -> int) @ gc
      val c : ptr[int] @ local -> (int -> int) @ local portable
      val g : ptr[int] @ local -> (int -> int) @ global
      val x : ptr[int] @ external -> int -> int
      val s : ptr[int] @ local external -> (int -> int) @ local portable gc
    end
  end

Mode-polymorphic values print an instance, which they match, and which reads
back as itself:

  $ cat > poly.stag <<'X'
  > let e (p : ptr[int] @ external) (y : int) = y
  > let r (p : ptr[int] @ read_only) (y : int) = Int.add p.* y
  > let l (p : ptr[int] @ local external) (y : int) = Int.add p.* y
  > let three (p : ptr[int] @ external) (q : ptr[int] @ local) (y : int) = y
  > X
  $ { echo "module Q : sig"; stag check poly.stag | sed '1d;$d'; echo "end = Poly"
  >   echo "module R : sig"; stag check poly.stag | sed '1d;$d'; echo "end = Q"; } > rtp.stag
  $ stag check poly.stag rtp.stag | sed -n '/^module Rtp/,$p'
  module Rtp : sig
    module Q : sig
      val e : ptr[int] @ external -> int -> int
      val r : ptr[int] @ read_only -> (int -> int) @ writable
      val l : ptr[int] @ local external -> (int -> int) @ local external
      val three : ptr[int] @ external -> ptr[int] @ local -> (int -> int) @ local external
    end
    module R : sig
      val e : ptr[int] @ external -> int -> int
      val r : ptr[int] @ read_only -> (int -> int) @ writable
      val l : ptr[int] @ local external -> (int -> int) @ local external
      val three : ptr[int] @ external -> ptr[int] @ local -> (int -> int) @ local external
    end
  end

A mismatch shows the written mode:

  $ cat > a.stag <<'X'
  > module A : sig
  >   val d : ptr[int] @ external -> (int -> int) @ gc
  > end = struct
  >   let d (p : ptr[int] @ external) = fun (y : int) -> y
  > end
  > X
  $ stag check a.stag 2>&1 | grep Error
  Error: The value d has type ptr[int] @ external -> (int -> int) @ external, which is not as general as the type ptr[int] @ external -> (int -> int) @ gc of the signature
