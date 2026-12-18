How many run objects of poly_run_local.stag (see runtime_codegen_free.t) are
unloaded, and how many are loaded at once, with the default GC configuration
(not with STAG_GC_DEBUG, which collects at every allocation):

  $ stag compile -runtime-codegen poly_run_local.stag -o poly_run_local
  $ STAG_JIT_DEBUG=1 ./poly_run_local 2> poly_run_local.log
  30 42
  $ stag compile -runtime-codegen -runtime stag poly_run_local.stag -o poly_run_local_stag_rt
  $ STAG_JIT_DEBUG=1 ./poly_run_local_stag_rt 2> poly_run_local_stag_rt.log
  30 42
  $ for log in poly_run_local.log poly_run_local_stag_rt.log; do
  >   echo "$(grep -c 'unloading' $log) unloaded"
  >   max_loaded=$(sed -n 's/.*(\([0-9]*\) loaded)$/\1/p' $log | sort -n | tail -1)
  >   echo "at most $max_loaded loaded at once"
  > done
  43 unloaded
  at most 21 loaded at once
  43 unloaded
  at most 21 loaded at once
