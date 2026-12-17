GC parity across both runtime implementations:

  $ ./test_gc_c.exe
  duplicate roots: most recent removed, other registrations preserved
  mixed root APIs: pointer-free registrations do not mask earlier roots
  small heap, large heap and data stack: overrun and overflow rejected
  immortal, marked and registered static invariants: parity ok
  $ ./test_gc_stag.exe
  duplicate roots: most recent removed, other registrations preserved
  mixed root APIs: pointer-free registrations do not mask earlier roots
  small heap, large heap and data stack: overrun and overflow rejected
  immortal, marked and registered static invariants: parity ok

The Stag runtime's own code pushes no shadow frames inline: compiled code's
inline pushes call it to cross chunks, which must not recurse.

  $ nm -u ../stag_rt_stag.o | grep -c stag_shadow_current
  0
  [1]
